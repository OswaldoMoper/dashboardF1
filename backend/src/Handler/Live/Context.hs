-- | Área Live timing — orquestación del caso de uso.
--
-- Coordina las dos fuentes —'Handler.Feed.Manager' y 'Handler.Live.Manager'— con
-- 'Handler.Live.Helper' (mapeo puro) para producir 'Common.Types.LiveTable', y la
-- cache STM del 'Env' como respaldo de las dos.
--
-- __El directo sale del feed__, y el estado de la sesión
-- ('Common.Types.sessionIsLive') decide si lo que trae se sirve como directo: el feed
-- sigue contestando con la sesión ya acabada (2026-09-13 (b)), durante días con la
-- clasificación final, y solo más tarde se queda sin filas. El único que sirve la
-- tabla sin sesión es el respaldo estático, que no salió de ninguna — y eso es «no se
-- sabe», distinto de una sesión en blanco. La cache la conserva, porque la guardó
-- junto a sus filas.
--
-- __Y antes de nada se mira si toca preguntarle__ ('Handler.Live.Helper.feedWindowOpen'):
-- la foto cuesta 16-23 s y fuera de sesión no trae nada que servir, así que el
-- calendario de OpenF1 dice cuándo abre la ventana y el propio feed, al dar la
-- sesión por finalizada, dice cuándo se cierra. Con la ventana cerrada se sirve lo
-- guardado y el refresco deja de pagar la foto.
--
-- __Entre sesiones la caja la lleva el relevo__ ('relay', con la regla
-- 'Handler.Live.Helper.handover'): la tabla final del feed mientras la dé y, cuando
-- se vacía, la de FastF1. Lo pide un reloj propio ('liveClock') con alguien mirando,
-- con la foto cada 'Handler.Live.Helper.handoverPhotoPeriod'; el endpoint solo lee la
-- caja, y únicamente sale a la red cuando está vacía. Con sesión, la página pide su
-- foto a su ritmo; el mismo reloj la pide solo cuando nadie lo ha hecho en su
-- periodo, también sin nadie mirando.
--
-- Cada peldaño devuelve además __de dónde salió el dato__ —el peldaño y la fuente,
-- que son dos preguntas ('Common.Origin')— y, lo que sale de lo guardado, __cuándo
-- llegó__.
module Handler.Live.Context where

import           App                         (Env (..), FeedWindow (..),
                                              ScheduledSession (..),
                                              SectorMemory,
                                              WeatherHistory (..))
import           Common.Origin               (Origin (..), Source (..))
import           Common.RaceControl          (RaceControl)
import           Common.Radio                (RadioMessage)
import           Common.Session              (SessionKey (..), renderSessionKey)
import           Common.Types                (DriverStatus (..), LiveTable (..),
                                              LiveTimingRow (..), UpNext (..),
                                              emptyLiveRow)
import           Common.Weather              (Weather)
import           Config                      (Config (..))
import           Control.Concurrent          (threadDelay)
import           Control.Concurrent.MVar     (withMVar)
import           Control.Concurrent.STM      (atomically, modifyTVar', readTVar,
                                              readTVarIO, swapTVar, writeTVar)
import           Control.Exception           (SomeException, displayException,
                                              throwIO, try)
import           Control.Monad               (forM_, forever, void, when)
import qualified Data.ByteString             as BS
import           Data.Map.Strict             (Map)
import qualified Data.Map.Strict             as Map
import           Data.Maybe                  (fromMaybe, listToMaybe, mapMaybe)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import qualified Data.Text.IO                as TIO
import           Data.Time.Clock             (UTCTime, getCurrentTime)
import qualified Handler.Drivers.Manager     as Drivers
import           Handler.Feed.Helper         (FeedLive (..), FeedSession)
import qualified Handler.Feed.Manager        as Feed
import qualified Handler.Historical.Manager  as Historical
import           Handler.Live.Helper         (CalendarEntry, ClockVerdict (..),
                                              FastF1CalendarSession, FastF1Stints, FeedVerdict (..),
                                              Handover (..), handover,
                                              handoverPhotoDue, relayServed, carryHeard,
                                              Of1Interval,
                                              Of1Meeting (..),
                                              assembleRows, calendarEntries,
                                              clockVerdict, closesFeedWindow,
                                              fastf1Lap, fastf1Session,
                                              feedRaceControl, feedRadio,
                                              feedVerdict, feedWindowOpen,
                                              fetchFailure, finaliseBox,
                                              freezeClock,
                                              needsOpenF1Stints,
                                              openf1ClockPeriod,
                                              orderedPositions,
                                              pastRaceControl, pastStints,
                                              pastWeather, rawDriverOf1,
                                              readWeatherLines, rememberSectors, rememberEnd,
                                              rememberWeather, upcomingSchedule,
                                              sessionStart, weatherFile, weatherLine,
                                              addedSamples, newRadio, radioLine,
                                              pastRadio, radioFileOf, readRadioLines,
                                              storedRadio,
                                              servedFromBox,
                                              stillRecent, upNext,
                                              withEndedAgo, withLapSectors)
import qualified Handler.Live.Manager        as Manager
import           Handler.OpenF1.Helper       (Of1Driver, Of1Stint,
                                              assembleStints)
import           Handler.Query.Helper        (sessionKeyParam)
import           Handler.Season.Context      (getSeasonForKey)
import           Handler.Season.Helper       (readJolpica)
import           Network.HTTP.Req            (Option, Scheme (..))
import           Outcome                     (Outcome (..), classify,
                                              httpStatusOf)
import           Provenance                  (Provenanced (..), isoInstant)
import           Sync                        (trySync)
import           System.Directory           (createDirectoryIfMissing,
                                              doesFileExist)
import           System.FilePath             ((</>))
import           System.IO                   (IOMode (..), SeekMode (..), hFileSize,
                                              hSeek, stderr, withBinaryFile)

-- | La tabla de live timing con su procedencia.
type LiveResult = Provenanced LiveTable

-- | La tabla de live timing, por la escalera de cuatro peldaños.
--
-- Antes de la escalera se mira la ventana del feed; cerrada, se sirve lo guardado
-- sin pagar la foto ('fromOpenF1'). Solo está cerrada cuando el calendario dice que
-- no hay sesión o cuando el feed dio la última por finalizada (2026-09-15 (c) y (d)).
--
-- Con la ventana abierta decide lo que devuelve el feed (2026-09-12 (u) y
-- 2026-09-14 (i)):
--
-- * __filas de una sesión viva__ → se sirven: es la única fuente que las tiene;
-- * __filas de una sesión finalizada__ → lo guardado, finalizado ('fromFeed');
-- * __tabla vacía__ → lo guardado, aunque el feed nombre una sesión;
-- * __excepción__ (microservicio apagado, @503@ del feed o techo vencido) → la
--   cache ('fromCache').
--
-- Con la caja vacía, en los dos casos de lo guardado, la llena el relevo ('warmUp').
--
-- El instante de la puerta no es el de servir: entre uno y otro puede haber medio
-- minuto de foto, y el reloj de la sesión se resuelve al responder.
getLiveTiming :: Env -> IO LiveResult
getLiveTiming env = do
  now <- getCurrentTime
  atomically $ writeTVar (envLiveAsked env) (Just now)
  window <- readTVarIO (envFeedWindow env)
  result <-
    if feedWindowOpen now (map ssStart (fwSessions window)) (fwFinalisedAt window)
      then do
        feed <-
          try (Feed.fetchFeedLive (envConfig env))
            :: IO (Either SomeException FeedLive)
        either (const (fromCache env)) (fromFeed env) feed
      else fromOpenF1 env
  withUpNext env result >>= withEnd env

-- | @\/api\/live@ con su @?session=@: sin él, 'getLiveTiming'; con una clave, la sesión
-- pasada ('getPastTiming'); vacío, @latest@ o lo que no es una clave, el rechazo de
-- 'Handler.Query.Helper.sessionKeyParam'.
getLive :: Env -> Maybe Text -> IO (Outcome LiveResult)
getLive env param = case sessionKeyParam param of
  Left rejection   -> pure (Refused rejection)
  Right Nothing    -> Served <$> getLiveTiming env
  Right (Just key) -> getPastTiming env key

-- | La tabla de una sesión pasada: de lo guardado si alguna vez salió entera
-- ('Common.Origin.Recent'); si no, de FastF1 ('pastFromFastF1'). Una sesión que el
-- microservicio no resuelve se rechaza con su @404@ ('Outcome.classify'); si FastF1 no
-- contesta, el dato de ejemplo.
--
-- No toca la escalera del directo: ni su caja ni 'envLiveAsked'.
getPastTiming :: Env -> SessionKey -> IO (Outcome LiveResult)
getPastTiming env key = do
  kept <- Map.lookup key <$> readTVarIO (envPastCache env)
  result <- case kept of
    Just k  -> pure (Served (servePast k))
    Nothing -> askPast env key
  case result of
    Served r  -> Served <$> withUpNext env r
    Refused r -> pure (Refused r)
  where
    servePast (at, source, table) = Provenanced Recent (Just source) (Just at) table

askPast :: Env -> SessionKey -> IO (Outcome LiveResult)
askPast env key = do
  fast <- tryAny (pastFromFastF1 env key)
  case fast of
    Right (table, whole) -> Served <$> keep table whole
    Left e | Just rejection <- classify e -> pure (Refused rejection)
           | otherwise -> Served sample <$ noteFailure what e
  where
    what = "la sesión " <> renderSessionKey key

    keep table whole = do
      now <- getCurrentTime
      when whole $
        atomically $ modifyTVar' (envPastCache env) (Map.insert key (now, FastF1, table))
      pure (Provenanced Fresh (Just FastF1) Nothing table)

-- | Una sesión pasada de FastF1, por el microservicio (2026-11-14 (c)): de qué sesión
-- habla, su clasificación (la posición, por el orden), sus vueltas, su parrilla y sus
-- stints ('pastStintsOf', sin OpenF1), y si salió entera. Sin intervalos: los huecos
-- salen de la clasificación ('Handler.Live.Helper.classificationGaps').
--
-- Una sesión aún no corrida da la tabla sin filas con su nombre, y no se guarda
-- (2026-11-14 (f)); una que no existe lanza el @404@ del microservicio.
pastFromFastF1 :: Env -> SessionKey -> IO (LiveTable, Bool)
pastFromFastF1 env key = do
  let cfg = envConfig env
      rendered = renderSessionKey key
  info    <- Manager.fetchFastF1Session cfg rendered
  results <- Manager.fetchFastF1Results cfg rendered
  grid    <- Drivers.fetchDrivers cfg rendered
  laps    <- Manager.fetchFastF1Laps cfg rendered
  (stints, whole) <- uncurry pastStints <$> pastStintsOf Manager.fetchFastF1Stints cfg key Nothing
  let drivers = mapMaybe rawDriverOf1 grid
      rows = assembleRows drivers (orderedPositions results) [] (mapMaybe fastf1Lap laps) results
      table = LiveTable (Just (fastf1Session key info)) rows (assembleStints drivers stints) NextUnknown Nothing
  pure (table, whole && not (null rows))

-- | Lo que contestan sobre los stints de una sesión pasada ('Nothing', no contestó o no se
-- preguntó): FastF1 primero, con @fromFastF1@ (de él sale el techo:
-- 'Manager.fetchFastF1Stints' o 'Manager.fetchLatestStints'), y OpenF1 solo si hace falta
-- ('needsOpenF1Stints') y hay sesión de OpenF1 que preguntar. La elección es de
-- 'pastStints'.
pastStintsOf :: (Config -> Text -> IO FastF1Stints) -> Config -> SessionKey -> Maybe (Option 'Https)
             -> IO (Maybe FastF1Stints, Maybe [Of1Stint])
pastStintsOf fromFastF1 cfg key session = do
  fast <- attempt "los stints de FastF1" (fromFastF1 cfg (renderSessionKey key))
  open <- case session of
    Just s | needsOpenF1Stints fast -> attempt "los stints de OpenF1" (Manager.fetchStints cfg s)
    _                               -> pure Nothing
  pure (fast, open)

-- | Un fetch que no tumba nada: 'Nothing' si no sale, y la línea de 'noteFailure'.
attempt :: Text -> IO a -> IO (Maybe a)
attempt what action =
  either (\e -> Nothing <$ noteFailure what e) (pure . Just) =<< tryAny action

tryAny :: IO a -> IO (Either SomeException a)
tryAny = try

-- | El calendario que la instancia tiene guardado, sin salir a la red.
--
-- __No cuenta como alguien mirando__: a diferencia de 'getLiveTiming', no toca
-- 'envLiveAsked'. Vacío mientras el calendario no haya llegado nunca
-- ('refreshFeedWindow').
getCalendar :: Env -> IO [CalendarEntry]
getCalendar env = calendarEntries . fwSessions <$> readTVarIO (envFeedWindow env)

-- | Los avisos de control de carrera. Sin @?session=@, los de la sesión en directo, o
-- de la última que sirvió el feed, sin salir a la red ('envRaceControl'): vacío hasta
-- la primera foto con sesión. Con una clave, los de esa sesión pasada
-- ('getPastRaceControl'); vacío, @latest@ o lo que no es una clave, el rechazo de
-- 'Handler.Query.Helper.sessionKeyParam'.
--
-- Como 'getCalendar', __no cuenta como alguien mirando__.
getRaceControl :: Env -> Maybe Text -> IO (Outcome [RaceControl])
getRaceControl env param = case sessionKeyParam param of
  Left rejection   -> pure (Refused rejection)
  Right Nothing    -> Served <$> readTVarIO (envRaceControl env)
  Right (Just key) -> getPastRaceControl env key

-- | Las radios de equipo. Sin @?session=@, las de la sesión en directo, o de la última
-- que sirvió el feed, sin salir a la red ('envRadio'): vacío hasta la primera foto con
-- sesión. __Con una clave__, las de esa sesión pasada, del disco o del archivo
-- ('getPastRadio'). Vacío,
-- @latest@ o lo que no es una clave, el rechazo de 'Handler.Query.Helper.sessionKeyParam'.
--
-- Como 'getRaceControl', __no cuenta como alguien mirando__.
getRadio :: Env -> Maybe Text -> IO (Outcome [RadioMessage])
getRadio env param = case sessionKeyParam param of
  Left rejection   -> pure (Refused rejection)
  Right Nothing    -> Served <$> readTVarIO (envRadio env)
  Right (Just key) -> getPastRadio env key

-- | Las radios de una sesión pasada: las guardadas en disco ('getStoredRadio') y, si no
-- hay ninguna ('storedRadio'), las del archivo de la F1 por el microservicio, sin
-- guardarlas; lo que el microservicio rechaza se rechaza igual y sus fallos son vacío,
-- como en 'getPastRaceControl'.
getPastRadio :: Env -> SessionKey -> IO (Outcome [RadioMessage])
getPastRadio env key = do
  stored <- getStoredRadio env key
  case storedRadio stored of
    Just found -> pure (Served found)
    Nothing    ->
      pastList ("las radios del archivo de " <> renderSessionKey key)
        (pastRadio <$> Manager.fetchFastF1Radio (envConfig env) (renderSessionKey key))

-- | Las radios guardadas de una sesión pasada: el fichero lo nombra la hora de inicio del
-- calendario de Jolpica de su año ('radioFileOf'). Vacío si no hay @WEATHER_DIR@, ronda,
-- sesión o fichero; cualquier fallo de Jolpica, también un 400 o 404, es vacío con la
-- línea de 'noteFailure', nunca un rechazo.
getStoredRadio :: Env -> SessionKey -> IO [RadioMessage]
getStoredRadio env key
  | null base = pure []
  | otherwise = fromMaybe [] <$> attempt ("las radios de " <> renderSessionKey key) (do
      races <-
        either (throwIO . userError) pure . readJolpica
          =<< Historical.fetchSeasonOf (envConfig env) (skYear key)
      maybe (pure []) (readRadioFile . ((base </> "radio") </>)) (radioFileOf key races))
  where
    base = cfgWeatherDir (envConfig env)

-- | Los avisos de una sesión pasada, por el microservicio y con la ventana del directo
-- ('pastRaceControl'), sin guardarlos. Lo que el microservicio rechaza (@404@ si no
-- resuelve la sesión, @400@) se rechaza igual ('Outcome.classify'); si no contesta o
-- contesta otra forma, la lista vacía, que no se distingue de una sesión sin avisos.
getPastRaceControl :: Env -> SessionKey -> IO (Outcome [RaceControl])
getPastRaceControl env key =
  pastList ("los avisos de " <> renderSessionKey key)
    (pastRaceControl <$> Manager.fetchFastF1RaceControl (envConfig env) (renderSessionKey key))

-- | El tiempo. Sin @?session=@, el de la sesión del feed tal como ha ido llegando, sin
-- salir a la red ('envWeather'): vacío hasta la primera foto con tiempo, y tras un
-- reinicio, también hasta la primera foto, que trae lo guardado ('keepWeather'). Con
-- una clave, el de esa sesión pasada ('getPastWeather'); vacío, @latest@ o lo que no
-- es una clave, el rechazo de 'Handler.Query.Helper.sessionKeyParam'.
--
-- Como 'getCalendar', __no cuenta como alguien mirando__.
getWeather :: Env -> Maybe Text -> IO (Outcome [Weather])
getWeather env param = case sessionKeyParam param of
  Left rejection   -> pure (Refused rejection)
  Right Nothing    -> Served . whSamples <$> readTVarIO (envWeather env)
  Right (Just key) -> getPastWeather env key

-- | El tiempo de una sesión pasada, por el microservicio, sin guardarlo; los rechazos y
-- los fallos, como en 'getPastRaceControl'.
getPastWeather :: Env -> SessionKey -> IO (Outcome [Weather])
getPastWeather env key =
  pastList ("el tiempo de " <> renderSessionKey key)
    (pastWeather <$> Manager.fetchFastF1Weather (envConfig env) (renderSessionKey key))

-- | Una lista de una sesión pasada que pide el microservicio: lo que el microservicio
-- rechaza se rechaza igual ('Outcome.classify'); cualquier otro fallo es la lista vacía
-- y la línea de 'noteFailure'.
pastList :: Text -> IO [a] -> IO (Outcome [a])
pastList what action = do
  found <- tryAny action
  case found of
    Right items -> pure (Served items)
    Left e | Just rejection <- classify e -> pure (Refused rejection)
           | otherwise -> Served [] <$ noteFailure what e

-- | Deja dicho en el log por qué no salió un fetch.
--
-- __Existe porque un @try@ que devuelve el respaldo convierte cuatro causas en una
-- sola cara.__ Conexión rechazada, techo vencido, respuesta con otra forma y
-- rechazo por ritmo salen todas como «sirvo lo guardado», y desde fuera no hay
-- forma de saber cuál fue: hasta el 2026-09-17 la del ritmo hubo que deducirla
-- midiendo la API por separado.
--
-- __Es el único efecto de esto__; qué dice la línea lo decide
-- 'Handler.Live.Helper.fetchFailure', que es pura. Va a @stderr@ y no a @stdout@
-- porque es un aviso y no la salida del programa — 'Main' imprime ahí su única
-- línea, la del arranque.
--
-- __No atrapa nada ni cambia el desenlace:__ quien llama sigue decidiendo qué se
-- sirve, y esto solo lo cuenta.
--
-- __El reloj se lee aquí y no lo recibe el llamador__, que es la excepción al «el
-- instante se toma una vez»: en el camino del fallo no hay nada más que fechar —no
-- se sella cache ni se resuelve reloj de sesión—, así que una segunda lectura no
-- puede contradecir a ninguna.
noteFailure :: Text -> SomeException -> IO ()
noteFailure what e = do
  now <- getCurrentTime
  TIO.hPutStrLn stderr $
    fetchFailure now what (fst <$> httpStatusOf e) (T.pack (displayException e))

-- | Resuelve qué viene después, __lo último antes de servir__.
--
-- __Va aquí y no en cada peldaño__ por dos razones. La primera es que así lo tienen
-- los cuatro, incluidos la cache y el dato de ejemplo: lo que viene después no
-- depende de qué fuente trajo las filas. La segunda es que __depende de «ahora»__, y
-- calcularlo antes de la foto del feed —que cuesta 16-23 s— serviría una cuenta
-- atrás con esos segundos de retraso.
--
-- __Por eso el instante es propio y no el de la puerta.__ Es el mismo motivo por el
-- que 'freezeClock' existe: un número que depende del reloj y se guarda, envejece.
-- Aquí ni siquiera se guarda — se recalcula en cada respuesta.
--
-- __El calendario se relee__, y no se hereda el de la puerta: entre una cosa y otra
-- puede haber pasado un 'noteFinalised' que lo haya refrescado.
withUpNext :: Env -> LiveResult -> IO LiveResult
withUpNext env result = do
  now <- getCurrentTime
  window <- readTVarIO (envFeedWindow env)
  let table = pvBody result
      next = upNext now (liveSession table) (fwSessions window)
  pure result {pvBody = table {liveNext = next}}

-- | Apunta en 'envSessionEnd' si la sesión del directo dejó de rodar y pone
-- 'liveEndedAgo'. Solo lo llama el directo: una sesión pasada ('getPastTiming') ni
-- escribe la memoria ni lee de ella.
withEnd :: Env -> LiveResult -> IO LiveResult
withEnd env result = do
  now <- getCurrentTime
  let table = pvBody result
  ended <- atomically $ do
    modifyTVar' (envSessionEnd env) (rememberEnd now table)
    readTVar (envSessionEnd env)
  pure result {pvBody = withEndedAgo now ended table}

-- | Guarda cuándo se vio que el feed daba la sesión por finalizada, y vuelve a
-- pedir el calendario.
--
-- __Las dos cosas juntas y en este orden__, porque son el mismo suceso: la señal
-- cierra la ventana de la sesión que acaba, y el calendario nuevo es el que dice
-- cuándo abre la siguiente.
--
-- __Se ejecuta más de una vez sin daño__: el campo de estado repite @Finalised@
-- (2026-09-14 (k)), y tanto guardar el instante como releer el calendario dan lo
-- mismo aplicados dos veces. En la práctica ocurre una sola, porque lo que guarda
-- es justo lo que cierra la ventana.
noteFinalised :: Env -> UTCTime -> IO ()
noteFinalised env at = do
  atomically $
    modifyTVar' (envFeedWindow env) (\w -> w {fwFinalisedAt = Just at})
  refreshFeedWindow env

-- | Pide el calendario, le pone el nombre de cada gran premio y lo guarda.
--
-- Un fallo conserva lo que había (2026-09-15 (d)), y las dos peticiones caen
-- juntas: nunca se guarda un calendario sin sus nombres (2026-09-17 (d)).
--
-- Al arrancar el proceso la lista está vacía, así que hasta que esto salga bien una
-- vez se pregunta al feed siempre (2026-09-15 (d)).
--
-- Los nombres de gran premio de la misma respuesta se guardan también para
-- 'grandPrixName', en la misma transacción que el calendario (2026-09-18 (b)).
refreshFeedWindow :: Env -> IO ()
refreshFeedWindow env = do
  now <- getCurrentTime
  result <-
    try (fetchSchedule (envConfig env) now)
      :: IO (Either SomeException ([ScheduledSession], Map Int Text))
  either
    (noteFailure "el calendario")
    (\(sessions, names) ->
       atomically $ do
         modifyTVar' (envFeedWindow env) (\w -> w {fwSessions = sessions})
         modifyTVar' (envMeetingNames env) (Map.union names))
    result

-- | El calendario sin acabar (upcomingSchedule), con el nombre de cada gran premio
-- indexado por su ronda ('fetchUpcoming' sobre el microservicio).
fetchSchedule :: Config -> UTCTime -> IO ([ScheduledSession], Map Int Text)
fetchSchedule cfg now = do
  sessions <- fetchUpcoming (Manager.fetchCalendar cfg) now
  pure (sessions, Map.fromList [(ssMeeting s, ssGrandPrix s) | s <- sessions])

-- | 'upcomingSchedule' con esa petición de un año. El fallo de la del año en curso
-- sale de aquí como excepción, sin @try@: lo pone quien llama. El de la del año
-- siguiente cuenta como un calendario vacío y se anota en @stderr@ ('noteFailure').
fetchUpcoming :: (Integer -> IO [FastF1CalendarSession]) -> UTCTime -> IO [ScheduledSession]
fetchUpcoming fetch = upcomingSchedule fetch nextYear
  where
    nextYear year =
      trySync (fetch year)
        >>= either (\e -> [] <$ noteFailure ("el calendario de " <> T.pack (show year)) e) pure

-- | El peldaño del feed: despacha sobre lo que 'feedVerdict' decidió.
--
-- __El instante se toma una vez y sirve para las dos cosas:__ resolver el reloj de
-- la sesión y sellar la cache.
--
-- Con el feed vacío o la sesión finalizada se sirve lo guardado ('fromBox'), sin
-- refrescarlo con la tabla del feed; con la sesión finalizada, esa tabla pasa a
-- decirlo ('finaliseBox'). Si no hay nada guardado, la llena el relevo con esta
-- misma foto ('warmUp').
--
-- __Toda foto guarda los sectores de sus vueltas__ ('rememberPhoto'), también la que
-- pide el reloj sin nadie mirando, y la tabla que se sirve lleva los de la mejor, y
-- los de la última si la foto no los trae ('withLapSectors').
--
-- __La que sirve o finaliza una sesión guarda también sus avisos, sus radios y su
-- tiempo__ ('keepSession'); la vacía no, y así quedan los de la última sesión.
fromFeed :: Env -> FeedLive -> IO LiveResult
fromFeed env live = do
  now <- getCurrentTime
  memory <- rememberPhoto env live
  case feedVerdict now live of
    FeedServes table        -> do
      keepSession env now live
      serveFresh env now Feed (withLapSectors memory table)
    FeedEmpty               -> fromBox env (Just live)
    FeedFinalised reading _ -> do
      keepSession env now live
      atomically $ modifyTVar' (envLiveCache env) (fmap (finaliseBox reading))
      when (closesFeedWindow reading) (noteFinalised env now)
      fromBox env (Just live)

-- | Guarda los sectores de las vueltas de una foto ('rememberSectors') y devuelve lo
-- guardado. Pasar la misma foto dos veces no cambia nada.
rememberPhoto :: Env -> FeedLive -> IO SectorMemory
rememberPhoto env live = atomically $ do
  modifyTVar' (envLapSectors env) (rememberSectors live)
  readTVar (envLapSectors env)

-- | Los avisos de control de carrera ('envRaceControl'), las radios (en memoria,
-- 'envRadio', y en disco, 'keepRadio') y el tiempo (en memoria y en disco,
-- 'keepWeather') de la sesión de una foto. Una foto sin sesión no toca nada.
keepSession :: Env -> UTCTime -> FeedLive -> IO ()
keepSession env now live = forM_ (flSession live) $ \fs -> do
  let radio = feedRadio fs
  previous <- atomically $ do
    writeTVar (envRaceControl env) (feedRaceControl fs)
    swapTVar (envRadio env) radio
  keepRadio env fs previous radio
  keepWeather env now fs

-- | Guarda el tiempo de una foto ('rememberWeather') en memoria y en el fichero de su
-- sesión, dentro de @WEATHER_DIR@ ('Config.cfgWeatherDir'; vacío, sin disco).
--
-- La primera foto de una sesión que la memoria no tiene __lee antes su fichero__, y
-- así un reinicio sigue donde se quedó y no repite la última lectura. Al fichero se
-- añaden solo las lecturas nuevas ('addedSamples'). Un fallo del disco va al log
-- ('noteFailure') y deja la memoria como si no hubiera disco; nunca corta el servicio.
-- Dos fotos a la vez pueden escribir sus líneas en otro orden que el de la memoria.
keepWeather :: Env -> UTCTime -> FeedSession -> IO ()
keepWeather env now fs = do
  stored <- readTVarIO (envWeather env)
  loaded <- case sessionStart fs of
    Just s | not (null dir), whStart stored /= Just s ->
      Just . WeatherHistory (Just s) <$> readWeatherDisk dir s
    _ -> pure Nothing
  (start, added) <- atomically $ do
    current <- readTVar (envWeather env)
    let base = case loaded of
          Just h | whStart current /= whStart h -> h
          _                                    -> current
        next = rememberWeather now fs base
    writeTVar (envWeather env) next
    pure (whStart next, addedSamples base next)
  forM_ start $ \s -> when (not (null dir) && not (null added)) $
    appendWeatherDisk dir s added
  where
    dir = cfgWeatherDir (envConfig env)

-- | Las lecturas guardadas de la sesión que empieza en ese instante: ninguna si no hay
-- fichero o no se puede leer; una línea que no se entiende se salta y se cuenta en
-- @stderr@.
readWeatherDisk :: FilePath -> UTCTime -> IO [Weather]
readWeatherDisk dir start = do
  let file = dir </> weatherFile start
  found <- tryAny $ do
    exists <- doesFileExist file
    if exists then readWeatherLines <$> BS.readFile file else pure (0, [])
  case found of
    Right (skipped, ws) -> do
      when (skipped > 0) $ do
        now <- getCurrentTime
        TIO.hPutStrLn stderr $
          isoInstant now <> " [live] el tiempo guardado en " <> T.pack file <> ": "
            <> T.pack (show skipped) <> " líneas que no se entienden, saltadas"
      pure ws
    Left e   -> [] <$ noteFailure ("el tiempo guardado en " <> T.pack file) e

-- | Añade esas lecturas al fichero de su sesión, creando el directorio si falta. Si el
-- fichero acaba en una línea a medias, la cierra antes, para no pegarle la siguiente.
appendWeatherDisk :: FilePath -> UTCTime -> [Weather] -> IO ()
appendWeatherDisk dir start added = do
  let file = dir </> weatherFile start
  done <- tryAny $ do
    createDirectoryIfMissing True dir
    cut <- endsMidLine file
    BS.appendFile file ((if cut then "\n" else "") <> foldMap weatherLine added)
  either (noteFailure ("guardar el tiempo en " <> T.pack file)) pure done

-- | Si el fichero existe, no está vacío y su último byte no es un salto de línea.
endsMidLine :: FilePath -> IO Bool
endsMidLine file = do
  exists <- doesFileExist file
  if not exists then pure False else withBinaryFile file ReadMode $ \h -> do
    size <- hFileSize h
    if size == 0 then pure False else do
      hSeek h AbsoluteSeek (size - 1)
      (/= "\n") <$> BS.hGet h 1

-- | Añade al fichero de su sesión las radios de una foto (@current@) que no estaban en la
-- anterior (@previous@) ni están ya en el fichero ('newRadio'). El fichero se llama como
-- el del tiempo ('weatherFile') y vive en la carpeta @radio@ de @WEATHER_DIR@
-- ('Config.cfgWeatherDir'; vacío, sin disco). Sin inicio de sesión, nada. Un fallo del
-- disco va al log ('noteFailure') y nunca corta el servicio; esas radios no se vuelven a
-- intentar mientras sigan en la memoria.
keepRadio :: Env -> FeedSession -> [RadioMessage] -> [RadioMessage] -> IO ()
keepRadio env fs previous current =
  forM_ (sessionStart fs) $ \s -> do
    let fresh = newRadio previous current
    when (not (null base) && not (null fresh)) $ do
      stored <- readRadioDisk dir s
      appendRadioDisk dir s (newRadio stored fresh)
  where
    base = cfgWeatherDir (envConfig env)
    dir = base </> "radio"

-- | Las radios guardadas de la sesión que empieza en ese instante, en el orden del
-- fichero: ninguna si no hay fichero o no se puede leer; una línea que no se entiende se
-- salta y se cuenta en @stderr@.
readRadioDisk :: FilePath -> UTCTime -> IO [RadioMessage]
readRadioDisk dir start = readRadioFile (dir </> weatherFile start)

-- | Las radios de ese fichero, con las reglas de 'readRadioDisk'.
readRadioFile :: FilePath -> IO [RadioMessage]
readRadioFile file = do
  found <- tryAny $ do
    exists <- doesFileExist file
    if exists then readRadioLines <$> BS.readFile file else pure (0, [])
  case found of
    Right (skipped, ms) -> do
      when (skipped > 0) $ do
        now <- getCurrentTime
        TIO.hPutStrLn stderr $
          isoInstant now <> " [live] las radios guardadas en " <> T.pack file <> ": "
            <> T.pack (show skipped) <> " líneas que no se entienden, saltadas"
      pure ms
    Left e -> [] <$ noteFailure ("las radios guardadas en " <> T.pack file) e

-- | Añade esas radios al fichero de su sesión, como 'appendWeatherDisk'; sin radios, no
-- toca el disco.
appendRadioDisk :: FilePath -> UTCTime -> [RadioMessage] -> IO ()
appendRadioDisk _ _ [] = pure ()
appendRadioDisk dir start added = do
  let file = dir </> weatherFile start
  done <- tryAny $ do
    createDirectoryIfMissing True dir
    cut <- endsMidLine file
    BS.appendFile file ((if cut then "\n" else "") <> foldMap radioLine added)
  either (noteFailure ("guardar las radios en " <> T.pack file)) pure done

-- | Entre sesiones (ventana cerrada): lo guardado, sin salir a la red, con el sello de
-- 'Handler.Live.Helper.relayServed' —al día mientras el relevo lo confirme—; con la
-- caja vacía, el relevo ('warmUp').
fromOpenF1 :: Env -> IO LiveResult
fromOpenF1 env = do
  cached <- readTVarIO (envLiveCache env)
  maybe (warmUp env Nothing) serveRelayed cached
  where
    serveRelayed entry@(fetchedAt, source, _) = do
      now <- getCurrentTime
      seen <- readTVarIO (envRelaySeen env)
      let (origin, served) = relayServed now seen entry
      pure (Provenanced origin (Just source) (Just fetchedAt) served)

-- | Lo guardado, venga de la fuente que venga, __sin salir a la red__; solo con la caja
-- vacía se sale, por el relevo ('warmUp'), con la foto del feed que ya se tiene.
--
-- __El sello lo pone la edad de lo guardado__ ('Handler.Live.Helper.servedFromBox'):
-- 'Common.Origin.Recent' hasta 'Handler.Live.Helper.openf1BoxStale',
-- 'Common.Origin.Cached' después.
fromBox :: Env -> Maybe FeedLive -> IO LiveResult
fromBox env photo = do
  cached <- readTVarIO (envLiveCache env)
  maybe (warmUp env photo) serveBox cached

-- | Lo guardado, con el sello y el reloj que le toquen por su edad.
--
-- Qué sello y qué reloj no se decide aquí: lo decide
-- 'Handler.Live.Helper.servedFromBox', que es pura y tiene sus casos. Esto solo lee
-- el reloj del sistema y arma la respuesta.
serveBox :: (UTCTime, Source, LiveTable) -> IO LiveResult
serveBox (fetchedAt, source, table) = do
  now <- getCurrentTime
  let (origin, served) = servedFromBox now fetchedAt table
  pure (Provenanced origin (Just source) (Just fetchedAt) served)

-- | La caja vacía: la llena el relevo ('relay') con la foto dada o, sin ella, con una
-- nueva, y sirve lo que haya dejado como 'Common.Origin.Fresh'; si no dejó nada, el
-- respaldo ('fromCache').
--
-- __Se entra de uno en uno__ ('App.envLiveGate') y, dentro, se vuelve a mirar la
-- caja: si otra petición la llenó mientras se esperaba, se sirve sin salir.
--
-- __El freno cuenta desde el intento, no desde el acierto__ ('App.envLiveTried',
-- 'Handler.Live.Helper.stillRecent'): frenado, el respaldo. Una foto dada con filas no
-- se frena: ya está pagada y basta guardarla.
warmUp :: Env -> Maybe FeedLive -> IO LiveResult
warmUp env photo = withMVar (envLiveGate env) $ \_ -> do
  cached <- readTVarIO (envLiveCache env)
  case cached of
    Just entry -> serveBox entry
    Nothing    -> do
      now <- getCurrentTime
      tried <- readTVarIO (envLiveTried env)
      let withRows = maybe False (not . null . flRows) photo
      if not withRows && maybe False (stillRecent now) tried
        then fromCache env
        else do
          atomically $ writeTVar (envLiveTried env) (Just now)
          live <- maybe (attempt "la foto del feed" (Feed.fetchFeedLive (envConfig env)))
                        (pure . Just) photo
          mapM_ (relay env) live
          filled <- readTVarIO (envLiveCache env)
          maybe (fromCache env) servedNow filled
  where
    servedNow (_, source, table) = pure (Provenanced Fresh (Just source) Nothing table)

-- | El relevo entre sesiones con una foto del feed: qué hacer con la caja lo decide
-- 'handover'; esto pone los efectos, y solo toca la caja y 'App.envRelaySeen'.
--
-- * 'HandoverStore' → la tabla del feed, con los sectores de lo guardado
--   ('withLapSectors'). Si es la misma que la guardada, la caja no cambia, ni su hora.
-- * 'HandoverFastF1' → la tabla de FastF1 de esa sesión ('pastFromFastF1'), con el
--   «finalizada» oído de lo guardado ('carryHeard'), con fuente 'FastF1' y __solo si
--   salió entera__; si no, o si FastF1 falla (con su línea de 'noteFailure'), la caja
--   no cambia.
-- * 'HandoverNothing' → nada.
--
-- En los dos primeros casos, guardada o sin cambios, apunta la confirmación.
--
-- No mira la ventana del feed: quien llama solo lo hace con la ventana cerrada o con la
-- caja vacía.
relay :: Env -> FeedLive -> IO ()
relay env live = do
  now <- getCurrentTime
  memory <- rememberPhoto env live
  let verdict = feedVerdict now live
  races <- case verdict of
    FeedEmpty -> getSeasonForKey env
    _         -> pure []
  box <- readTVarIO (envLiveCache env)
  case handover now races box verdict of
    HandoverStore (at, source, table) -> do
      let stored = withLapSectors memory table
          same = fmap (\(_, s, t) -> (s, t)) box == Just (source, stored)
      atomically $ do
        when (not same) $ writeTVar (envLiveCache env) (Just (at, source, stored))
        writeTVar (envRelaySeen env) (Just now)
    HandoverFastF1 key -> do
      fast <- attempt ("la sesión " <> renderSessionKey key) (pastFromFastF1 env key)
      forM_ fast $ \(table, whole) -> when whole $ do
        at <- getCurrentTime
        atomically $ do
          writeTVar (envLiveCache env) (Just (at, FastF1, carryHeard box table))
          writeTVar (envRelaySeen env) (Just at)
    HandoverNothing -> pure ()

-- | El relevo que pide el reloj, con la ventana cerrada y alguien mirando: una foto
-- nueva solo si toca. Con la caja vacía, con el freno de 'warmUp'
-- ('Handler.Live.Helper.stillRecent'); con algo guardado, 'handoverPhotoDue'. Un fallo
-- de la foto deja su línea de 'noteFailure' y la caja como estaba.
relayTick :: Env -> IO ()
relayTick env = do
  now <- getCurrentTime
  tried <- readTVarIO (envLiveTried env)
  box <- readTVarIO (envLiveCache env)
  let due = case box of
        Nothing             -> not (maybe False (stillRecent now) tried)
        Just (_, source, _) -> handoverPhotoDue now tried (Just source)
  when due $ do
    atomically $ writeTVar (envLiveTried env) (Just now)
    live <- attempt "la foto del feed" (Feed.fetchFeedLive (envConfig env))
    mapM_ (relay env) live

-- | El reloj del directo: con sesión, pide la foto del feed si nadie la pidió en su
-- periodo; entre sesiones y con alguien mirando, el relevo ('relayTick'). Qué toca en
-- cada tic lo decide 'Handler.Live.Helper.clockVerdict'.
--
-- __El respiro va antes del primer tic y fuera del @try@__: al arrancar, llenar la
-- caja es de la primera petición, y un tic que revienta espera igual que uno que sale
-- bien. Un tic que sale bien no deja línea; uno que revienta entero, la de
-- 'noteFailure'.
liveClock :: Env -> IO ()
liveClock env = forever $ do
  threadDelay tickDelay
  outcome <- try (tick env) :: IO (Either SomeException ())
  either (noteFailure "el reloj del directo") pure outcome
  where
    tickDelay = round (realToFrac openf1ClockPeriod * 1e6 :: Double)

-- | Un tic: mirar qué toca —el relevo o la foto del feed— y hacerlo.
--
-- El resultado se tira porque lo que importa es su efecto — dejar la caja al día y,
-- con la foto, ver el «finalizada» que cierra la ventana—, y de servirla se encarga
-- quien pregunte después. __La foto no anota lector__ ('envLiveAsked'): el reloj no
-- es nadie mirando.
tick :: Env -> IO ()
tick env = do
  now <- getCurrentTime
  window <- readTVarIO (envFeedWindow env)
  asked <- readTVarIO (envLiveAsked env)
  let feedOpen =
        feedWindowOpen now (map ssStart (fwSessions window)) (fwFinalisedAt window)
  case clockVerdict now feedOpen asked of
    ClockAsks      -> relayTick env
    ClockFeedPhoto -> Feed.fetchFeedLive (envConfig env) >>= void . fromFeed env
    ClockFeedAsked -> pure ()
    ClockIdle      -> pure ()

-- | Sirve lo que acaba de llegar y refresca la cache con su fuente.
--
-- __La cache guarda la tabla entera, sesión incluida__, para que lo guardado siga
-- diciendo de qué sesión era: filas de una sesión bajo el nombre de otra es peor
-- que filas sin nombre.
serveFresh :: Env -> UTCTime -> Source -> LiveTable -> IO LiveResult
serveFresh env now source table = do
  atomically (writeTVar (envLiveCache env) (Just (now, source, table)))
  pure (Provenanced Fresh (Just source) Nothing table)

-- | El respaldo: la última respuesta buena con su fuente y su instante, y si nunca
-- la hubo, el dummy — que no tiene fuente ni sesión porque no salió de ninguna.
--
-- __El reloj de lo guardado se congela__
-- ('Handler.Live.Helper.freezeClock'): el restante se resolvió al instante de
-- guardarlo, y seguir descontándolo afirmaría que el dato es de ahora. El nombre y
-- la vuelta sí se sirven tal cual — no caducan mientras la sesión sea la misma.
fromCache :: Env -> IO LiveResult
fromCache env = do
  cached <- readTVarIO (envLiveCache env)
  pure (maybe sample fromEntry cached)
  where
    fromEntry (fetchedAt, source, table) =
      Provenanced Cached (Just source) (Just fetchedAt) (frozen table)
    frozen table = table { liveSession = freezeClock <$> liveSession table }

-- | El dato de ejemplo, sin fuente ni sesión porque no salió de ninguna.
sample :: LiveResult
sample = Provenanced Sample Nothing Nothing (LiveTable Nothing dummy [] NextUnknown Nothing)

-- | Los GET de OpenF1 de una sesión, con la parrilla ya pedida, y el ensamblado puro a
-- @[LiveTimingRow]@. @\/position@, @\/laps@ y @\/session_result@ son «todo o nada»;
-- @\/intervals@ no ('fetchIntervalsOrEmpty'): fuera de carrera no existe.
fetchRowsOf :: Config -> Option 'Https -> [Of1Driver] -> IO [LiveTimingRow]
fetchRowsOf cfg session drivers = do
  positions <- Manager.fetchPositions cfg session
  intervals <- fetchIntervalsOrEmpty cfg session
  laps      <- Manager.fetchLaps cfg session
  results   <- Manager.fetchResults cfg session
  pure (assembleRows drivers positions intervals laps results)

-- | El nombre de un gran premio, preguntándolo __solo si no se sabía__: un gran premio
-- no se renombra a mitad de fin de semana.
--
-- __Lo que se pregunta no se guarda si vino en blanco.__ @\/meetings@ puede devolver
-- el arreglo vacío, y guardar esa cadena convertiría un fallo de un momento en uno
-- permanente: no saberlo hoy no es saber que no lo tiene.
--
-- __Un fallo de la petición no se atrapa aquí__: lo decide quien llama.
grandPrixName :: Env -> Int -> IO Text
grandPrixName env key = do
  known <- readTVarIO (envMeetingNames env)
  case Map.lookup key known of
    Just name -> pure name
    Nothing   -> do
      meetings <- Manager.fetchMeeting (envConfig env) key
      let name = maybe "" omName (listToMaybe meetings)
      if T.null name
        then pure name
        else do
          atomically $
            modifyTVar' (envMeetingNames env) (Map.insert key name)
          pure name

-- | @\/intervals@ con su propio @try@: una lista vacía si el GET no sale, en vez de
-- propagar y tirar los otros cuatro.
--
-- __La ausencia de intervalos es el caso normal, no la excepción.__ Medido el
-- 2026-09-12: el endpoint da @404 «No results found»@ en las tres prácticas y en la
-- Qualy, y solo la carrera lo publica — cuatro de las cinco sesiones del fin de
-- semana. Con los cinco GET en un @try@ común, ese 404 tiraba la tabla entera y la
-- página enseñaba el dummy con la red viva.
--
-- __La lista vacía no vacía las columnas:__ 'Handler.Live.Helper.assembleRows' las
-- rellena entonces desde la clasificación. Y la procedencia sigue siendo @Fresh@,
-- porque lo que se sirve acaba de llegar.
--
-- __Es el único @try@ de este módulo que calla__, y por lo mismo que no es un fallo:
-- hablaría en cada refresco de cuatro sesiones de cada cinco para contar lo previsto,
-- y un log que avisa siempre deja de leerse.
fetchIntervalsOrEmpty :: Config -> Option 'Https -> IO [Of1Interval]
fetchIntervalsOrEmpty cfg session = do
  result <-
    try (Manager.fetchIntervals cfg session) :: IO (Either SomeException [Of1Interval])
  pure (either (const []) id result)

-- | Top 3 estático (respaldo cuando aún no hay respuesta real de ninguna fuente).
--
-- Los tres van 'Running': el dummy representa una sesión en marcha, y marcar un
-- abandono inventado haría creer en un incidente que nadie reportó.
dummy :: [LiveTimingRow]
dummy =
  [ row 1 "3" "VER" "Red Bull" "LEADER" "-" "1:29.345"
  , row 2 "16" "LEC" "Ferrari" "+1.234" "+1.234" "1:29.512"
  , row 3 "1" "NOR" "McLaren" "+3.877" "+2.643" "1:29.701"
  ]
  where
    row pos car driver team gap interval lap =
      emptyLiveRow
        { ltPosition = pos
        , ltCar      = car
        , ltDriver   = driver
        , ltTeam     = team
        , ltGap      = gap
        , ltInterval = interval
        , ltLastLap  = lap
        , ltStatus   = Running
        , ltBestLap  = lap
        }
