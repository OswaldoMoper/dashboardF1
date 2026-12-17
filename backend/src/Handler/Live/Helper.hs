-- | Área Live timing — lógica pura.
--
-- Traduce a 'LiveTimingRow' lo que llega de las __dos fuentes__, y el trabajo que
-- hace con cada una no se parece:
--
-- * __OpenF1__ entrega series temporales por endpoint (@/position@, @/intervals@,
--   @/laps@), así que aquí se reducen a la última entrada por piloto y se ensambla
--   la tabla ('assembleRows'); y entrega en otros dos (@/sessions@, @/meetings@) de
--   qué sesión habla, que es un mapeo directo salvo el estado, que no publica y se
--   deduce de sus horas ('openf1Session', 'derivedState'). Los tipos crudos de esos
--   endpoints viven en este módulo.
-- * __El feed__ entrega la tabla ya armada por el microservicio, así que el mapeo es
--   el estado y el orden ('feedRows'). Su tipo crudo es de la fuente y vive en
--   'Handler.Feed.Helper'.
--
-- Sin efectos: todo es determinista y testeable.
module Handler.Live.Helper
  ( -- * Tipos crudos OpenF1 específicos de Live
    Of1Position (..)
  , Of1Interval (..)
  , Of1Lap (..)
  , Of1Result (..)
  , Of1Session (..)
  , Of1Meeting (..)
  , Of1Driver (..)
  , Of1Stint (..)
  , assembleStints
    -- * La decisión de la escalera sobre el feed
  , FeedVerdict (..)
  , feedVerdict
    -- * Cuándo merece la pena mirar el feed
  , feedWindowLead
  , feedWindowOpen
  , closesFeedWindow
  , endMargin
  , derivedState
  , meetingNames
  , FastF1CalendarSession (..)
  , schedule
  , upcomingSchedule
  , CalendarEntry (..)
  , calendarEntries
  , upNext
    -- * Lo que se deja dicho cuando un fetch no sale
  , fetchFailure
    -- * Transformaciones puras
  , assembleRows
  , feedRows
  , sectorsAddingUp
  , rememberSectors
  , withLapSectors
  , rememberEnd
  , withEndedAgo
  , sessionBestLap
  , feedStatus
  , feedSession
  , Notice (..)
  , Announced (..)
  , parseNotice
  , announcedAt
  , trackCondition
  , chequeredGrace
  , feedRaceControl
  , feedRadio
  , pastRadio
  , storedRadio
  , sessionFinalised
  , sessionStart
  , parseGmtOffset
  , rememberWeather
  , weatherFile
  , weatherLine
  , readWeatherLines
  , addedSamples
  , radioLine
  , readRadioLines
  , newRadio
  , radioFileOf
  , openf1Session
  , sessionClock
  , freezeClock
  , finaliseBox
  , Handover (..)
  , handover
  , handoverPhotoPeriod
  , handoverPhotoDue
  , relayServed
  , carryHeard
  , openf1MinGap
  , stillRecent
  , ClockVerdict (..)
  , openf1ClockPeriod
  , openf1ClockIdle
  , openf1BoxStale
  , clockVerdict
  , servedFromBox
  , advanceClock
  , lapProgress
  , parseRemaining
  , parseFeedInstant
  , statusOf
  , latestByDriver
  , formatLap
  , classificationTime
  , classificationGaps
    -- * Una sesión pasada
  , Of1Listed (..)
  , FastF1Stints (..)
  , FastF1RaceControl (..)
  , pastRaceControl
  , FastF1Weather (..)
  , FastF1WeatherSample (..)
  , pastWeather
  , pastStints
  , driverEntryOf
  , entryDriverOf1
  , FastF1Session (..)
  , fastf1Session
  , fastf1Table
  , sessionTypeOf
  , FastF1Lap (..)
  , fastf1Lap
  , rawDriverOf1
  , orderedPositions
  ) where

import           App                         (EndMemory (..),
                                              ScheduledSession (..),
                                              SectorMemory (..),
                                              WeatherHistory (..))
import           Common.Origin               (Origin (..), Source (..))
import           Common.RaceControl          (RaceControl (..), inSessionWindow,
                                              sessionMessages)
import           Common.Radio                (RadioMessage (..), sessionRadio)
import           Common.Session              (SeasonRace (..),
                                              SeasonSession (..),
                                              SessionCode (..), SessionKey (..),
                                              latestStartedKey,
                                              sessionStarted)
import           Common.Types                (Countdown (..), DriverEntry (..),
                                              DriverStatus (..),
                                              LapProgress (..), LiveTable (..),
                                              LiveTimingRow (..),
                                              SessionClock (..),
                                              SessionInfo (..),
                                              SessionState (..),
                                              StartNotice (..), StateBasis (..),
                                              StateReading (..),
                                              TrackCondition (..),
                                              TyreStint (..), UpNext (..),
                                              knockedOutIn, lapSeconds,
                                              partLabel,
                                              sessionIsLive, sessionRolling,
                                              sessionStateFrom)
import           Common.Weather              (Weather (..), WeatherReading (..))
import           Control.Applicative         ((<|>))
import           Control.Monad               (join, mfilter)
import           Data.Aeson                  (FromJSON (..), ToJSON, Value (..),
                                              decodeStrict, encode, withObject,
                                              (.!=), (.:), (.:?))
import           Data.Aeson.Types            (Parser)
import           Data.ByteString             (ByteString)
import qualified Data.ByteString.Char8       as BS8
import qualified Data.ByteString.Lazy        as BL
import           Data.Foldable               (toList)
import           Data.Function               (on)
import           Data.List                   (find, maximumBy, minimumBy,
                                              sortOn)
import           Data.List.NonEmpty          (nonEmpty)
import qualified Data.List.NonEmpty          as NE
import qualified Data.Map.Strict             as Map
import qualified Data.Set                    as Set
import           Data.Maybe                  (fromMaybe, isJust, listToMaybe,
                                              mapMaybe)
import           Data.Ord                    (Down (..), comparing)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Data.Text.Read              (decimal)
import           Data.Time.Calendar          (toGregorian)
import           Data.Time.Clock             (NominalDiffTime, UTCTime (..),
                                              addUTCTime, diffUTCTime)
import           Data.Time.Clock.POSIX       (utcTimeToPOSIXSeconds)
import           Data.Time.Format            (defaultTimeLocale, formatTime,
                                              parseTimeM)
import           GHC.Generics                (Generic)
import           Handler.Drivers.Helper      (RawDriver (..))
import           Handler.Feed.Helper         (FeedFlag (..), FeedLive (..),
                                              FeedNotice (..),
                                              FeedRaceControl (..), FeedRadio (..),
                                              FeedRow (..), FeedSession (..),
                                              FeedStatus (..), FeedTrack (..),
                                              FeedWeather (..))
import           Handler.Season.Helper       (JolpicaRace (..))
import           Provenance                  (isoInstant)
import           Text.Printf                 (printf)

-- | @/drivers@: identidad y equipo del piloto. El número y el acrónimo son
-- obligatorios: sin uno de ellos no decodifica la lista entera. El equipo, nulo o
-- ausente, sale @""@.
data Of1Driver = Of1Driver
  { odNumber  :: Int
  , odAcronym :: Text
  , odTeam    :: Text
  }
  deriving (Eq, Show)

instance FromJSON Of1Driver where
  parseJSON = withObject "Of1Driver" $ \o ->
    Of1Driver
      <$> o .: "driver_number"
      <*> o .: "name_acronym"
      <*> o .:? "team_name" .!= ""

-- | @/stints@: periodo con un mismo compuesto para un piloto.
--
-- __'osCompound' y 'osLapEnd' admiten ausencia, 'osNumber' y 'osLapStart' no__ ('osAge'
-- tampoco la exige: sin edad cuenta 0, la misma regla que el feed). Un @lap_end@ nulo no
-- se ha visto nunca; admitirlo es una precaución para que un stint no tumbe el arreglo.
-- En el compuesto es una observación: OpenF1 emite @compound: null@ en un stint
-- que __acaba de empezar__ —la vuelta ya está registrada y el compuesto todavía
-- no—, y con @o .: "compound"@ sobre 'Text' ese único objeto tumbaba el decode
-- del arreglo __completo__. Es el cuarto no-dato que entra por la misma clase de
-- puerta (el @NaN@ de 2026-07-31, el @'None'@ de 2026-08-13, el @tpBrake@ de
-- 2026-08-19).
--
-- El null __no está en el dato archivado__: medido el 2026-08-25 sobre 2268
-- stints de 44 sesiones, los cuatro campos llegan siempre y ninguno es nulo. Vive
-- solo en la sesión en curso, así que la rama de omisión solo la ejercita
-- @backend\/test\/Spec.hs@ (2026-08-25).
data Of1Stint = Of1Stint
  { osNumber   :: Int          -- ^ @driver_number@.
  , osCompound :: Maybe Text   -- ^ SOFT/MEDIUM/HARD/INTER/WET, o 'Nothing' en un
                               --   stint aún sin compuesto publicado.
  , osLapStart :: Int
  , osLapEnd   :: Maybe Int    -- ^ 'Nothing' si llega nulo o sin clave.
  , osAge      :: Int          -- ^ @tyre_age_at_start@; 0 si llega nulo o sin clave.
  }
  deriving (Eq, Show)

instance FromJSON Of1Stint where
  parseJSON = withObject "Of1Stint" $ \o ->
    Of1Stint
      <$> o .: "driver_number"
      <*> o .:? "compound"
      <*> o .: "lap_start"
      <*> o .:? "lap_end"
      <*> (o .:? "tyre_age_at_start" .!= 0)

-- | Ensambla los stints uniendo por @driver_number@ para resolver el acrónimo
-- del piloto. El resultado se ordena por acrónimo y luego por vuelta de inicio.
--
-- __Se omite el stint__ que no resuelve: ni el que trae un piloto ausente de
-- @/drivers@ (desde el 2026-08-11) ni el que llega sin compuesto (desde el
-- 2026-08-25) ni el que llega sin vuelta de fin (desde el 2026-11-20). Los tres
-- descartes comparten el 'Maybe' del bloque @do@, que es el mecanismo que el
-- 'mapMaybe' ya proporcionaba.
--
-- __Se omite en vez de degradar__, al revés que 'Common.Types.hsWins' —que admite
-- ausencia para no perder la entidad entera—, porque la unidad de la fila es otra:
-- allí es la entidad y aquí el stint, uno entre decenas, de modo que omitirlo
-- cuesta un tramo de una barra y no un piloto. Ni se inventa un @\"UNKNOWN\"@ que
-- OpenF1 no publicó. El contraste, en las decisiones del 2026-08-25 y 2026-08-24.
assembleStints :: [Of1Driver] -> [Of1Stint] -> [TyreStint]
assembleStints drivers stints =
  sortOn (\t -> (tsDriver t, tsStartLap t)) (mapMaybe toStint stints)
  where
    toStint s = do
      d        <- find ((== osNumber s) . odNumber) drivers
      compound <- osCompound s
      lapEnd   <- osLapEnd s
      pure
        TyreStint
          { tsDriver   = odAcronym d
          , tsCar      = T.pack (show (osNumber s))
          , tsCompound = compound
          , tsStartLap = osLapStart s
          , tsEndLap   = lapEnd
          , tsLaps     = lapEnd - osLapStart s + 1
          , tsAge      = osAge s
          , tsNew      = Nothing
          , tsSameSet  = Nothing
          }

-- | @/position@: posición del piloto en un instante (@date@).
data Of1Position = Of1Position
  { opNumber   :: Int
  , opPosition :: Int
  , opDate     :: Text  -- ^ ISO8601; orden lexicográfico = orden temporal.
  }
  deriving (Eq, Show)

instance FromJSON Of1Position where
  parseJSON = withObject "Of1Position" $ \o ->
    Of1Position
      <$> o .: "driver_number"
      <*> o .: "position"
      <*> o .: "date"

-- | @/intervals@: gap al líder e intervalo al de delante en un instante.
-- Ambos campos pueden ser número, cadena (p. ej. @"+1 LAP"@) o @null@; se
-- normalizan a 'Text' de presentación en el decode.
data Of1Interval = Of1Interval
  { oiNumber   :: Int
  , oiGap      :: Text
  , oiInterval :: Text
  , oiDate     :: Text
  }
  deriving (Eq, Show)

-- Los dos campos de gap van con @.:?@ y no con @.:@: el nulo ya lo absorbía
-- 'gapText', pero la __clave ausente__ tumbaba el decode del arreglo entero y con
-- él @\/api\/live@, que degradaba al dummy de tres filas con la red viva. Es el
-- mismo modo de fallo que @compound@ en 'Handler.OpenF1.Helper.Of1Stint'
-- (2026-08-25) y entra por la misma puerta: @.!= Null@ hace
-- que la clave ausente y el nulo compartan rama.
instance FromJSON Of1Interval where
  parseJSON = withObject "Of1Interval" $ \o ->
    Of1Interval
      <$> o .: "driver_number"
      <*> (o .:? "gap_to_leader" .!= Null >>= gapText)
      <*> (o .:? "interval" .!= Null >>= gapText)
      <*> o .: "date"

-- | Normaliza un valor de gap/intervalo (número | cadena | null) a 'Text'.
gapText :: Value -> Parser Text
gapText Null       = pure "-"
gapText (String s) = pure s
gapText (Number n) = pure (diffText (realToFrac n))
gapText _          = pure "-"

-- | Una diferencia en segundos, con signo y tres decimales (@0.166 → \"+0.166\"@).
--
-- La comparten el gap que publica OpenF1 y el que se deriva de la clasificación
-- ('classificationGaps'), para que las dos procedencias de la misma columna no se
-- distingan al leerlas.
diffText :: Double -> Text
diffText d = T.pack (printf "%+.3f" d)

-- | @/laps@: duración de una vuelta concreta (@null@ en out/in laps).
data Of1Lap = Of1Lap
  { olNumber   :: Int
  , olLapNum   :: Int
  , olDuration :: Maybe Double  -- ^ Segundos; 'Nothing' si no cronometrada.
  }
  deriving (Eq, Show)

instance FromJSON Of1Lap where
  parseJSON = withObject "Of1Lap" $ \o ->
    Of1Lap
      <$> o .: "driver_number"
      <*> o .: "lap_number"
      <*> o .:? "lap_duration"

-- | @/sessions@: de qué sesión habla OpenF1.
--
-- __Se modelan siete de los quince campos.__ País, año y si está cancelada no los
-- pide nadie todavía. @meeting_key@ entra porque es lo único que permite preguntar
-- por el nombre del gran premio, que esta respuesta __no trae__; las dos horas,
-- porque de ellas cuelgan la ventana del feed y el estado deducido; el circuito y su
-- desfase, para enseñarlos.
--
-- __Los cinco primeros van con @.:@__, al contrario que las banderas de 'Of1Result': allí el
-- default es semánticamente correcto —una bandera ausente es «no consta que
-- abandonara»— y aquí no hay ninguno que lo sea. Una sesión sin tipo no es una
-- sesión de tipo vacío. El fallo del decode degrada a «no se sabe» sin tocar la
-- tabla, así que puede permitirse ser estricto.
--
-- Vive aquí y no en 'Handler.OpenF1.Helper' por el mismo criterio que 'Of1Result':
-- hoy lo consume solo Live.
data Of1Session = Of1Session
  { osType    :: Text  -- ^ @\"Race\"@, @\"Qualifying\"@, @\"Practice\"@.
  , osName    :: Text  -- ^ @\"Race\"@, @\"Practice 1\"@.
  , osMeeting :: Int   -- ^ Clave del gran premio, para poder preguntar su nombre.
  , osStart   :: UTCTime
    -- ^ Hora de arranque __prevista__, que no es la real: medido sobre la carrera
    -- 11369, el feed dio la sesión por empezada cuatro minutos después de ésta. Es
    -- lo que 'feedWindowOpen' usa para saber cuándo empezar a mirar, y por eso le
    -- resta un margen en vez de creérsela.
  , osEnd     :: UTCTime
    -- ^ Hora de fin __prevista__, y tampoco es la real: la misma carrera acabó
    -- trece minutos antes. Es de lo que 'derivedState' deduce que una sesión ya
    -- terminó, y por eso le suma un margen ('endMargin') en vez de creérsela.
  , osCircuit :: Maybe Text
    -- ^ @circuit_short_name@ (@\"Madring\"@). Sin él la sesión entra igual.
  , osGmtOffset :: Maybe Int
    -- ^ @gmt_offset@, en segundos ('parseGmtOffset'). Uno que falte, que no sea
    -- texto o que no se lea no impide leer la sesión.
  }
  deriving (Eq, Show)

instance FromJSON Of1Session where
  parseJSON = withObject "Of1Session" $ \o ->
    Of1Session
      <$> o .: "session_type"
      <*> o .: "session_name"
      <*> o .: "meeting_key"
      <*> o .: "date_start"
      <*> o .: "date_end"
      <*> o .:? "circuit_short_name"
      <*> (seconds <$> (o .:? "gmt_offset" <|> pure Nothing))
    where
      seconds raw = (round :: NominalDiffTime -> Int) <$> (parseGmtOffset =<< raw)

-- | @/meetings@: el nombre del gran premio, que @\/sessions@ no publica.
--
-- __Lleva su clave desde que se piden todos los del año de una vez__: pedido por
-- clave, quien llamaba ya sabía de cuál era; pedida la lista entera, la clave es lo
-- único que permite juntar cada gran premio con sus sesiones.
data Of1Meeting = Of1Meeting
  { omKey  :: Int   -- ^ La misma clave que 'osMeeting', que es por donde se juntan.
  , omName :: Text  -- ^ @\"Spanish Grand Prix\"@.
  }
  deriving (Eq, Show)

instance FromJSON Of1Meeting where
  parseJSON = withObject "Of1Meeting" $ \o ->
    Of1Meeting
      <$> o .: "meeting_key"
      <*> o .: "meeting_name"

-- | @/session_result@: clasificación de la sesión, una fila por piloto.
--
-- __Se modelan cinco de los diez campos.__ @position@ y @gap_to_leader@ siguen
-- fuera: la posición de la tabla sale de @\/position@, y la diferencia se deriva de
-- 'orDuration' en vez de leerse, porque la que publica OpenF1 en una Qualy es
-- contra el líder de __cada segmento__ y no contra la pole.
--
-- Vive aquí y no en 'Handler.OpenF1.Helper' porque hoy lo consume solo Live; el
-- criterio de reparto está en la cabecera de ese módulo y asciende cuando lo
-- comparta una segunda área.
data Of1Result = Of1Result
  { orNumber   :: Int
  , orDnf      :: Bool
  , orDns      :: Bool
  , orDsq      :: Bool
  , orDuration :: Maybe Double
    -- ^ El tiempo que la clasificación ordena, en segundos; 'Nothing' si el piloto
    -- no tiene ninguno. Ver 'classificationTime': __no siempre es una vuelta__.
  , orParts    :: [Maybe Double]
    -- ^ En una clasificación, el tiempo de cada parte en segundos, en orden y con
    -- 'Nothing' en la que no tiene ninguno; vacía si @duration@ no es un arreglo.
  }
  deriving (Eq, Show)

-- Las tres banderas van con @.:? … .!= False@ aunque OpenF1 no emita un solo nulo
-- en ellas (22 de 22 en la 11353). No es defensa contra un dato visto sino contra
-- un cambio de contrato: con @.:@, una clave que desaparezca tumbaría el decode
-- del arreglo y con él @\/api\/live@ entera. Y el default es __semánticamente__
-- correcto, que es lo que lo hace aceptable: una bandera ausente significa «no
-- consta que abandonara», que es exactamente 'Running'.
--
-- @duration@ entra por la misma puerta y por el mismo motivo que los dos gaps de
-- 'Of1Interval': con @.:? … .!= Null@, la clave ausente y el nulo comparten rama.
instance FromJSON Of1Result where
  parseJSON = withObject "Of1Result" $ \o -> do
    duration <- o .:? "duration" .!= Null
    Of1Result
      <$> o .: "driver_number"
      <*> o .:? "dnf" .!= False
      <*> o .:? "dns" .!= False
      <*> o .:? "dsq" .!= False
      <*> pure (classificationTime duration)
      <*> pure (partTimes duration)

-- | El tiempo por el que la clasificación ordena, a partir del valor crudo de
-- @duration@.
--
-- __La misma clave llega con tres formas, y las tres son legítimas:__ un número en
-- prácticas (la mejor vuelta), un __arreglo de tres__ en Qualy (Q1, Q2 y Q3, con
-- nulos en los segmentos que el piloto no disputó) y un número en carrera (el
-- tiempo total, no una vuelta). De ahí que el consumidor no pueda pintar este valor
-- tal cual: 'classificationGaps' solo lo resta.
--
-- Del arreglo vale __el último no nulo__, que es el mejor tiempo de la última Q que
-- el piloto corrió y el que enseña la clasificación oficial. Cualquier otra forma
-- —cadena, booleano, nulo o clave ausente— da 'Nothing'.
classificationTime :: Value -> Maybe Double
classificationTime (Number n) = Just (realToFrac n)
classificationTime (Array xs) =
  NE.last <$> nonEmpty [ realToFrac n :: Double | Number n <- toList xs ]
classificationTime _ = Nothing

-- | El tiempo de cada parte de una clasificación a partir del valor crudo de
-- @duration@: uno por elemento del arreglo, 'Nothing' en el que no es un número.
-- Cualquier otra forma da la lista vacía.
partTimes :: Value -> [Maybe Double]
partTimes (Array xs) = [ case v of { Number n -> Just (realToFrac n); _ -> Nothing } | v <- toList xs ]
partTimes _          = []

-- | Estado de un piloto a partir de las tres banderas de @/session_result@.
--
-- __El orden es una decisión, no un detalle:__ las tres banderas son
-- independientes en el contrato y nada impide que lleguen dos a la vez, así que
-- hay que elegir cuál gana. Se ordena de más específico a menos: una
-- descalificación explica por sí sola el resultado y una no-salida hace del
-- abandono una consecuencia, no una causa. Decidido el 2026-08-27.
statusOf :: Of1Result -> DriverStatus
statusOf r
  | orDsq r   = Dsq
  | orDns r   = Dns
  | orDnf r   = Dnf
  | otherwise = Running

-- | La tabla del feed, ya armada por el microservicio, traducida a
-- 'LiveTimingRow'.
--
-- Es el mapeo de la otra fuente, y aquí no hay nada que ensamblar: las columnas
-- llegan resueltas porque el microservicio aplica las mismas reglas que
-- 'assembleRows'. Lo que queda es el estado, que viaja como texto, y el orden.
--
-- __Ordena por posición aunque el emisor ya ordene.__ La tabla es de esta función y
-- no del cable: hacerla depender de que la otra punta ordene convertiría un cambio
-- allí en una tabla desordenada aquí, sin error que lo delate.
feedRows :: [FeedRow] -> [LiveTimingRow]
feedRows = map toRow . sortOn frPosition
  where
    toRow r =
      LiveTimingRow
        { ltPosition = frPosition r
        , ltCar      = frCar r
        , ltDriver   = frDriver r
        , ltTeam     = frTeam r
        , ltGap      = frGap r
        , ltInterval = frInterval r
        , ltLastLap  = frLastLap r
        , ltStatus   = feedStatus (frStatus r)
        , ltBestLap  = sessionBestLap (frBestLap r) (frPartBests r)
        , ltPartBestLap = frPartBestLap r
        , ltPartBests   = frPartBests r
        , ltKnockedOut  = frKnockedOut r
        , ltCutoff      = frCutoff r
        , ltLastSectors = fromMaybe [] (sectorsAddingUp (frLastLap r) (frLastSectors r))
        , ltBestSectors = []
        , ltPartBestSectors = map (const []) (frPartBests r)
        , ltSectorMarks = frSectorMarks r
        , ltSectorBests = frSectorBests r
        }

-- | Los tres sectores de una vuelta, solo si suman su tiempo al milésimo (con uno de
-- redondeo). Un sector que falta, uno que no se lee o una vuelta sin tiempo dan
-- 'Nothing'.
sectorsAddingUp :: Text -> [Text] -> Maybe [Text]
sectorsAddingUp lap sectors = do
  total <- lapSeconds lap
  parts <- traverse lapSeconds sectors
  if length parts == 3 && abs (sum parts - total) < 0.0015 then Just sectors else Nothing

-- | Guarda los sectores de la última vuelta de cada coche de una foto, con su tiempo.
-- Una foto que nombra otra sesión empieza de cero; una sin sesión no la cambia. El
-- mismo tiempo visto otra vez se queda con los últimos sectores.
rememberSectors :: FeedLive -> SectorMemory -> SectorMemory
rememberSectors live memory = foldl' remember fresh (flRows live)
  where
    named = (\s -> (fsMeeting s, fsName s)) <$> flSession live
    fresh
      | isJust named && named /= smSession memory = SectorMemory named Map.empty
      | otherwise = memory
    remember m r = case sectorsAddingUp (frLastLap r) (frLastSectors r) of
      Nothing -> m
      Just ss ->
        m { smLaps = Map.insertWith Map.union (frDriver r)
                       (Map.singleton (frLastLap r) ss) (smLaps m) }

-- | Pone en cada fila los sectores de su mejor vuelta y de la mejor de cada parte,
-- buscados por su tiempo en lo guardado; y los de la última, también de lo guardado,
-- solo cuando la foto no los trae.
withLapSectors :: SectorMemory -> LiveTable -> LiveTable
withLapSectors memory table = table { liveRows = map fill (liveRows table) }
  where
    fill r =
      let laps = Map.findWithDefault Map.empty (ltDriver r) (smLaps memory)
          of_ lap = Map.findWithDefault [] lap laps
       in r { ltLastSectors     = if null (ltLastSectors r) then of_ (ltLastLap r) else ltLastSectors r
            , ltBestSectors     = of_ (ltBestLap r)
            , ltPartBestSectors = map of_ (ltPartBests r) }

-- | Apunta cuándo dejó de rodar la sesión de la tabla. Una tabla sin sesión no la
-- cambia; una que nombra otra sesión empieza de cero. La primera bandera a cuadros o
-- el primer @Finalised@ __oídos en el feed__ ('Common.Types.Heard') apuntan @now@ y los
-- siguientes no lo mueven; uno derivado no apunta. Un arranque o una bandera roja lo
-- borran, porque rueda otra parte.
rememberEnd :: UTCTime -> LiveTable -> EndMemory -> EndMemory
rememberEnd now table memory = case liveSession table of
  Nothing -> memory
  Just s  ->
    let named = Just (siMeeting s, siName s)
        fresh
          | named /= emSession memory = EndMemory named Nothing
          | otherwise = memory
     in case siState s of
          Just reading
            | st `elem` [SessionChequered, SessionFinalised]
            , srBasis reading == Heard ->
                fresh { emEndedAt = emEndedAt fresh <|> Just now }
            | st `elem` [SessionStarted, SessionRedFlag] ->
                fresh { emEndedAt = Nothing }
            where st = srState reading
          _ -> fresh

-- | Pone en la tabla los segundos desde que su sesión dejó de rodar, si es la
-- apuntada y hay instante; si no, 'Nothing'.
withEndedAgo :: UTCTime -> EndMemory -> LiveTable -> LiveTable
withEndedAgo now memory table = table { liveEndedAgo = ago }
  where
    named = (\s -> (siMeeting s, siName s)) <$> liveSession table
    ago
      | isJust named && named == emSession memory =
          (\at -> floor (diffUTCTime now at)) <$> emEndedAt memory
      | otherwise = Nothing

-- | La mejor vuelta de la sesión de una fila del feed: la menor entre la que trae y
-- la de cada parte. __En una clasificación el feed vacía la suya al empezar cada
-- parte__, y la de las anteriores solo sobrevive en la lista por partes. Sin ningún
-- tiempo que leer, la que trae, tal cual.
sessionBestLap :: Text -> [Text] -> Text
sessionBestLap best parts =
  case [(s, lap) | lap <- best : parts, Just s <- [lapSeconds lap]] of
    []    -> best
    timed -> snd (minimumBy (comparing fst) timed)

-- | El estado del feed, que viaja como el nombre del constructor.
--
-- __Lo que no se reconoce entra como 'Running'__, con el mismo significado que en
-- 'statusOf': «no consta que abandonara», no «se comprobó que sigue en pista».
-- Inventar un abandono haría creer en un incidente que nadie reportó, y tirar la
-- fila perdería un coche que sí está en pista.
feedStatus :: Text -> DriverStatus
feedStatus raw =
  case T.toLower (T.strip raw) of
    "dnf" -> Dnf
    "dns" -> Dns
    "dsq" -> Dsq
    _     -> Running

-- | La sesión que el feed anuncia, traducida a 'SessionInfo'.
--
-- __Recibe el instante por argumento__ y no lo pide al reloj: esta capa es pura, y
-- los dos campos que dependen de «ahora» son el restante ('sessionClock') y el
-- estado tras una bandera ('feedState'). Quien llama pasa el mismo instante que va
-- a servir, de modo que la sesión y las filas hablan del mismo momento.
--
-- __El estado sale siempre en 'Just'__, aunque 'Common.Types.siState' admita su
-- ausencia: el feed siempre dice algo, y lo que no se reconozca —la cadena vacía
-- incluida— entra como desconocido con su texto dentro. El hueco del tipo es para
-- quien no publica estado ninguno.
feedSession :: UTCTime -> FeedSession -> SessionInfo
feedSession now fs =
  info
    { siCountdown = restartCountdown now fs info (srState state)
    , siStart     = startNotice now fs info (srState state)
    }
  where
    state = feedState now fs
    info  =
      SessionInfo
        { siType      = fsType fs
        , siName      = fsName fs
        , siMeeting   = fsMeeting fs
        , siCircuit   = fsCircuit fs
        , siGmtOffset = (round :: NominalDiffTime -> Int) <$> gmtOffset fs
        , siState     = Just state
        , siLaps      = lapProgress fs
        , siClock     = sessionClock now fs
        , siPart      = mfilter (>= 1) (fsPart fs)
        , siTrack     = trackCondition =<< fsTrack fs
        , siCountdown = Nothing
        , siStart     = Nothing
        , siEntries   = fsEntries fs
        , siCutOffTime = fsCutOffTime fs
        }

-- | Lo que control de carrera anuncia con hora, por su texto. Las formas son las de
-- las grabaciones: @Q2 WILL START AT 16:29@, @FORMATION LAP WILL START AT 15:40@,
-- @RACE WILL START AT 16:33@, @SESSION WILL RESUME AT 12:59@; y sin hora,
-- @DELAYED START@, @START OF QUALIFYING WILL BE DELAYED@ o @START OF SQ2 WILL BE
-- DELAYED@. La hora es la local del circuito.
data Notice
  = NoticeDelay (Maybe Int)  -- ^ Sin hora; con la parte, si la nombra.
  | NoticeAt Announced (Int, Int)
  deriving (Eq, Show)

-- | Qué anuncia un aviso con hora.
data Announced
  = AnnouncedPart Int     -- ^ Una parte de la clasificación, por su número.
  | AnnouncedFormation    -- ^ La vuelta de formación.
  | AnnouncedStart        -- ^ La salida, y cualquier otra cosa que diga «WILL START AT».
  | AnnouncedResume       -- ^ La reanudación tras una roja.
  deriving (Eq, Show)

-- | El aviso, si es de los que cuentan.
parseNotice :: Text -> Maybe Notice
parseNotice raw
  | Just at <- after " WILL RESUME AT "            = NoticeAt AnnouncedResume <$> clock at
  | (what, rest) <- T.breakOn " WILL START AT " msg
  , not (T.null rest)                              =
      NoticeAt (startWhat what) <$> clock (T.drop (T.length " WILL START AT ") rest)
  | "DELAYED" `T.isInfixOf` msg                    =
      Just (NoticeDelay (listToMaybe (mapMaybe partNumber (T.words msg))))
  | otherwise                                      = Nothing
  where
    msg = T.toUpper (T.strip raw)

    after key =
      case T.breakOn key msg of
        (_, rest) | not (T.null rest) -> Just (T.drop (T.length key) rest)
        _                             -> Nothing

    startWhat what
      | what == "FORMATION LAP"                     = AnnouncedFormation
      | Just n <- partNumber what                   = AnnouncedPart n
      | otherwise                                   = AnnouncedStart

    partNumber what =
      case T.stripPrefix "SQ" what <|> T.stripPrefix "Q" what of
        Just digits | Right (n, "") <- decimal digits -> Just n
        _                                             -> Nothing

    clock t =
      case T.splitOn ":" (T.takeWhile (/= ' ') (T.strip t)) of
        [h, m] | Right (hh, "") <- decimal h, Right (mm, "") <- decimal m -> Just (hh, mm)
        _                                                                  -> Nothing

-- | El instante UTC de una hora local anunciada, tomando el día del propio aviso; si
-- con eso quedaría más de doce horas antes que el aviso, es la del día siguiente.
announcedAt :: NominalDiffTime -> UTCTime -> (Int, Int) -> UTCTime
announcedAt offset noticeAt (h, m)
  | candidate < addUTCTime (-12 * 3600) localNotice = toUtc (addUTCTime 86400 candidate)
  | otherwise                                       = toUtc candidate
  where
    localNotice = addUTCTime offset noticeAt
    candidate   = addUTCTime (fromIntegral (h * 3600 + m * 60))
                    (UTCTime (utctDay localNotice) 0)
    toUtc       = addUTCTime (negate offset)

-- | Los avisos con hora que cuentan desde un instante, con su hora en UTC, del más
-- reciente al más viejo.
noticesSince :: UTCTime -> FeedSession -> [(UTCTime, Notice, Maybe UTCTime)]
noticesSince from fs =
  sortOn (\(at, _, _) -> Down at)
    [ (at, notice, target notice at)
    | n <- fsNotices fs
    , at <- maybe [] pure (parseNaiveInstant (fnUtc n))
    , at >= from
    , notice <- maybe [] pure (parseNotice (fnMessage n))
    ]
  where
    target (NoticeAt _ hm) at = (\o -> announcedAt o at hm) <$> gmtOffset fs
    target (NoticeDelay _) _  = Nothing

-- | La etiqueta de una cuenta: la parte con su nombre ('Common.Types.partLabel'), y
-- las demás, por lo que anuncian.
announcedLabel :: SessionInfo -> Announced -> Text
announcedLabel info (AnnouncedPart n)  = partLabel info n
announcedLabel _    AnnouncedFormation = "Vuelta de formación"
announcedLabel _    AnnouncedStart     = "Salida"
announcedLabel _    AnnouncedResume    = "Reanuda"

-- | Una cuenta hasta un instante, si aún no ha pasado.
countdownTo :: UTCTime -> Text -> UTCTime -> Maybe Countdown
countdownTo now label at
  | at > now  = Just (Countdown label (floor (diffUTCTime at now)))
  | otherwise = Nothing

-- | Con bandera a cuadros entre partes, cuándo sale la siguiente; con la roja, cuándo
-- se reanuda o, si la parte no se reanuda, cuándo sale la siguiente. Solo cuentan los avisos posteriores al último aviso de pista que cuenta
-- ('lastTrackFlag') o, sin él, a la hora de inicio, porque la roja del topic llega sin
-- aviso de pista; y manda el último.
restartCountdown :: UTCTime -> FeedSession -> SessionInfo -> SessionState -> Maybe Countdown
restartCountdown now fs info state = do
  wanted <- case state of
    SessionChequered -> Just isPart
    SessionRedFlag   -> Just (\w -> w == AnnouncedResume || isPart w)
    _                -> Nothing
  since <- fmap fst (lastTrackFlag fs) <|> sessionStart fs
  (what, at) <- listToMaybe
    [ (what, at) | (_, NoticeAt what _, Just at) <- noticesSince since fs, wanted what ]
  countdownTo now (announcedLabel info what) at
  where
    isPart (AnnouncedPart _) = True
    isPart _                 = False

-- | Con la sesión por empezar, si sale tarde. Cuentan los avisos desde
-- 'startNoticeLead' antes de la hora prevista; manda el último aviso con hora, y si
-- esa hora ya pasó, o solo se dijo que se retrasa, o la hora prevista pasó sin
-- salir, «sale tarde» sin cuenta.
startNotice :: UTCTime -> FeedSession -> SessionInfo -> SessionState -> Maybe StartNotice
startNotice now fs info SessionInactive = do
  start <- sessionStart fs
  let notices   = noticesSince (addUTCTime (negate startNoticeLead) start) fs
      announced = listToMaybe
        [ (what, at) | (_, NoticeAt what _, Just at) <- notices, what /= AnnouncedResume ]
      delayed   = now >= start || not (null notices)
  case announced >>= \(what, at) -> countdownTo now (announcedLabel info what) at of
    Just c                -> Just (StartAnnounced c)
    Nothing | delayed     -> Just StartDelayed
            | otherwise   -> Nothing
startNotice _ _ _ _ = Nothing

-- | Desde cuánto antes de la hora prevista cuenta un aviso de salida. Medido: 18 min
-- antes en Malasia y 2½ en Bakú; la foto arrastra los de la sesión anterior.
startNoticeLead :: NominalDiffTime
startNoticeLead = 45 * 60

-- | Lo que pasa en la pista, por el código que publica el feed. La pista despejada
-- (@\"1\"@) y lo que no se conoce no dicen nada.
trackCondition :: FeedTrack -> Maybe TrackCondition
trackCondition track =
  case T.strip (ftStatus track) of
    "2" -> Just TrackYellow
    "4" -> Just TrackSafetyCar
    "5" -> Just TrackRed
    "6" -> Just TrackVsc
    "7" -> Just TrackVscEnding
    _   -> Nothing

-- | El estado de la sesión del feed, con las banderas que su campo no tiene.
--
-- Lo que diga el campo sale tal cual y como 'Common.Types.Heard', salvo mientras
-- diga «en marcha». Entonces, si el topic 'fsTopicStatus' dice @Aborted@,
-- 'SessionRedFlag', oída, diga lo que diga la pista (la roja de una carrera puede
-- llegar sin aviso de pista); ningún otro valor del topic cuenta. Si no, manda el
-- último aviso de pista entre la bandera a cuadros, la roja y la verde, __contando
-- solo los de desde la hora de inicio de la sesión__ (la foto arrastra los de la
-- anterior):
--
-- * la verde, o ninguno: «en marcha»;
-- * la roja: 'SessionRedFlag', oída, hasta la verde;
-- * la bandera: 'SessionChequered', oída;
-- * la bandera con 'chequeredGrace' sin otra salida: 'SessionFinalised', y como
--   nadie lo dijo, 'Common.Types.Derived';
-- * __en una clasificación__, la bandera seguida de un aviso que nombra una parte
--   (que se retrasa, o su hora): 'SessionChequered' sin plazo, hasta que el campo
--   diga @Finalised@.
--
-- Sin hora de inicio no cuenta ningún aviso.
feedState :: UTCTime -> FeedSession -> StateReading
feedState now fs =
  case (field, lastTrackFlag fs) of
    (SessionStarted, _)
      | topicAborted                         -> StateReading SessionRedFlag Heard
    (SessionStarted, Just (at, Chequered))
      | partAnnouncedSince at                -> StateReading SessionChequered Heard
      | diffUTCTime now at >= chequeredGrace -> StateReading SessionFinalised Derived
      | otherwise                           -> StateReading SessionChequered Heard
    (SessionStarted, Just (_, Red))         -> StateReading SessionRedFlag Heard
    _                                       -> StateReading field Heard
  where
    field = sessionStateFrom (fsState fs)

    topicAborted = fmap (T.toLower . T.strip) (fsTopicStatus fs) == Just "aborted"

    partAnnouncedSince at =
      T.strip (fsType fs) == "Qualifying"
        && any (\(_, notice, _) -> namesPart notice) (noticesSince at fs)

    namesPart (NoticeDelay part)             = isJust part
    namesPart (NoticeAt (AnnouncedPart _) _) = True
    namesPart _                              = False

-- | El último aviso de pista que cuenta para 'feedState', con su instante: de los de
-- desde la hora de inicio, y nada sin ella.
lastTrackFlag :: FeedSession -> Maybe (UTCTime, TrackFlag)
lastTrackFlag fs = listToMaybe (sortOn (Down . fst) counted)
  where
    counted =
      [ (at, kind)
      | start <- maybe [] pure (sessionStart fs)
      , flag <- fsFlags fs
      , T.toLower (T.strip (ffScope flag)) == "track"
      , kind <- maybe [] pure (flagKind (ffFlag flag))
      , at <- maybe [] pure (parseNaiveInstant (ffUtc flag))
      , at >= start
      ]

    flagKind raw =
      case T.toUpper (T.strip raw) of
        "CHEQUERED" -> Just Chequered
        "RED"       -> Just Red
        "GREEN"     -> Just Green
        _           -> Nothing

-- | Los avisos de pista que cuentan para 'feedState'.
data TrackFlag = Chequered | Red | Green

-- | Cuánto lleva una bandera a cuadros sin otra salida para dar la sesión por
-- finalizada aunque el feed no lo diga.
--
-- Más que un descanso entre partes de una clasificación (7:00 en los seis medidos)
-- y que el tramo más largo medido entre la bandera y el @Finalised@ (10:30): en lo
-- medido nunca se adelanta a la fuente (2026-10-03). En una clasificación no corre
-- si control de carrera anuncia una parte tras la bandera ('feedState').
chequeredGrace :: NominalDiffTime
chequeredGrace = 12 * 60

-- | Los avisos de control de carrera de la sesión del feed, con la ventana de
-- 'raceControlWithin' desde su inicio ('sessionStart').
feedRaceControl :: FeedSession -> [RaceControl]
feedRaceControl fs = raceControlWithin (sessionStart fs) (fsStatusSeries fs) (fsRaceControl fs)

-- | Las radios de equipo de la sesión del feed, con la misma ventana que
-- 'feedRaceControl' ('Common.Radio.sessionRadio'). Sin inicio no sale ninguna, y
-- tampoco una radio cuya hora no se lee.
feedRadio :: FeedSession -> [RadioMessage]
feedRadio fs =
  sessionRadio (posixSecond <$> sessionStart fs) (posixSecond <$> sessionFinalised fs)
    (pastRadio (fsRadio fs))

-- | Las radios tal como llegan, en su orden y sin ventana: las del microservicio de una
-- sesión pasada (@\/fastf1\/radio@) ya son solo de esa sesión. Una radio cuya hora no se
-- lee se descarta.
pastRadio :: [FeedRadio] -> [RadioMessage]
pastRadio = mapMaybe radioOf
  where
    radioOf r = do
      at <- parseNaiveInstant (frdUtc r)
      pure RadioMessage {rmAt = posixSecond at, rmCar = frdCar r, rmUrl = frdUrl r}

-- | Las radios de una sesión pasada que sirve el disco: 'Just' si guardó alguna, y
-- entonces no se pide el archivo; 'Nothing' si no hay ninguna, y entonces sí.
storedRadio :: [RadioMessage] -> Maybe [RadioMessage]
storedRadio []     = Nothing
storedRadio stored = Just stored

-- | Cuándo se dio por finalizada la sesión del feed ('finalisedSince' desde su
-- inicio). 'Nothing' sin hora de inicio o sin @Finalised@.
sessionFinalised :: FeedSession -> Maybe UTCTime
sessionFinalised fs = finalisedSince (fsStatusSeries fs) =<< sessionStart fs

-- | Los avisos de una sesión que empezó en @start@, por
-- 'Common.RaceControl.sessionMessages': desde 30 min antes y, si su serie de estados ya
-- la dio por finalizada ('finalisedSince'), hasta ese instante. Sin inicio no sale
-- ninguno, y tampoco un aviso cuya hora no se lee.
raceControlWithin :: Maybe UTCTime -> [FeedStatus] -> [FeedRaceControl] -> [RaceControl]
raceControlWithin start statuses messages =
  sessionMessages (posixSecond <$> start) (posixSecond <$> (finalisedSince statuses =<< start))
    (mapMaybe raceControlOf messages)
  where
    raceControlOf m = do
      at <- parseNaiveInstant (frcUtc m)
      pure RaceControl
        { rcAt = posixSecond at, rcCategory = frcCategory m, rcMessage = frcMessage m
        , rcFlag = frcFlag m, rcScope = frcScope m, rcSector = frcSector m, rcCar = frcCar m
        , rcLap = frcLap m, rcStatus = frcStatus m, rcMode = frcMode m }

-- | El primer @Finalised@ de una serie de estados desde @start@ (los de antes son de
-- la sesión anterior); 'Nothing' si no hay ninguno.
finalisedSince :: [FeedStatus] -> UTCTime -> Maybe UTCTime
finalisedSince statuses start =
  fmap minimum . nonEmpty $
    [ at
    | entry <- statuses
    , T.strip (fstStatus entry) == "Finalised"
    , at <- maybe [] pure (parseFeedInstant (fstUtc entry))
    , at >= start
    ]

-- | La historia del tiempo con la lectura de una foto del feed traída en @now@.
--
-- La historia es de una sesión, por su inicio ('sessionStart'): una foto de otra la
-- empieza de cero. La lectura entra con la hora @now@ si cae en la ventana de la
-- sesión ('Common.RaceControl.inSessionWindow': desde 30 min antes del inicio hasta el
-- @Finalised@, como los avisos) y __si no es igual a la última__: la foto no trae hora,
-- y la misma lectura en dos fotos seguidas es la misma medición. Una foto sin inicio no
-- cambia la historia, y una lectura sin ningún dato no entra.
--
-- Supone las fotos en orden: una foto vieja guardada después de una nueva entra como
-- lectura más reciente.
rememberWeather :: UTCTime -> FeedSession -> WeatherHistory -> WeatherHistory
rememberWeather now fs history =
  case (start, feedReading <$> fsWeather fs) of
    (Just s, Just reading)
      | reading /= noReading
      , inSessionWindow (posixSecond s) (posixSecond <$> sessionFinalised fs) at
      , (weReading <$> lastSample) /= Just reading ->
          current {whSamples = whSamples current ++ [Weather at reading]}
    _ -> current
  where
    start = sessionStart fs
    at = posixSecond now
    current = case start of
      Just s | whStart history /= Just s -> WeatherHistory start []
      _                                  -> history
    lastSample = listToMaybe (reverse (whSamples current))
    noReading = WeatherReading Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | El fichero de la historia del tiempo de la sesión que empieza en @start@ (UTC):
-- @2026-11-27T17-00-00.jsonl@.
weatherFile :: UTCTime -> FilePath
weatherFile = formatTime defaultTimeLocale "%Y-%m-%dT%H-%M-%S.jsonl"

-- | Una muestra como línea de su fichero: su JSON y el salto de línea.
weatherLine :: Weather -> ByteString
weatherLine w = BL.toStrict (encode w) <> "\n"

-- | Las muestras de un fichero de historia, en orden de hora y sin una lectura igual a la
-- anterior que se conserva, y cuántas líneas se saltaron. Una línea vacía no cuenta como
-- saltada; una que no se lee sí: la última puede quedar a medias si el backend murió
-- escribiéndola.
readWeatherLines :: ByteString -> (Int, [Weather])
readWeatherLines file = (length lined - length parsed, dropRepeated (sortOn weAt parsed))
  where
    lined = filter (not . BS8.null) (BS8.lines file)
    parsed = mapMaybe decodeStrict lined
    dropRepeated (a : b : rest)
      | weReading a == weReading b = dropRepeated (a : rest)
      | otherwise                  = a : dropRepeated (b : rest)
    dropRepeated ws = ws

-- | Las muestras que @next@ tiene y @base@ no, en orden: lo que hay que añadir al
-- fichero. Si @next@ es de otra sesión, todas las suyas.
addedSamples :: WeatherHistory -> WeatherHistory -> [Weather]
addedSamples base next
  | whStart base == whStart next = drop (length (whSamples base)) (whSamples next)
  | otherwise = whSamples next

-- | Una radio como línea de su fichero: su JSON y el salto de línea.
radioLine :: RadioMessage -> ByteString
radioLine m = BL.toStrict (encode m) <> "\n"

-- | El fichero de las radios de una sesión pasada ('weatherFile' de su hora de inicio en
-- Jolpica). 'Nothing' si el calendario no trae la ronda o la sesión.
radioFileOf :: SessionKey -> [JolpicaRace] -> Maybe FilePath
radioFileOf key races = do
  race <- find (\r -> jrYear r == skYear key && jrRound r == skRound key) races
  weatherFile <$> lookup (skCode key) (jrSessions race)

-- | Las radios de un fichero, en el orden en que están, y cuántas líneas se saltaron.
-- Una línea vacía no cuenta como saltada; una que no se lee sí: la última puede quedar a
-- medias si el backend murió escribiéndola.
readRadioLines :: ByteString -> (Int, [RadioMessage])
readRadioLines file = (length lined - length parsed, parsed)
  where
    lined = filter (not . BS8.null) (BS8.lines file)
    parsed = mapMaybe decodeStrict lined

-- | Las radios de @incoming@ que no están en @stored@ ni antes en @incoming@, en su orden:
-- lo que hay que añadir al fichero. Dos radios son la misma si coinciden en hora
-- ('rmAt') y en audio ('rmUrl').
newRadio :: [RadioMessage] -> [RadioMessage] -> [RadioMessage]
newRadio stored = go (Set.fromList (map radioId stored))
  where
    go _ [] = []
    go seen (m : ms)
      | radioId m `Set.member` seen = go seen ms
      | otherwise                   = m : go (Set.insert (radioId m) seen) ms
    radioId m = (rmAt m, rmUrl m)

-- | El segundo entero, desde 1970, de un instante; la fracción se descarta.
posixSecond :: UTCTime -> Int
posixSecond = floor . utcTimeToPOSIXSeconds

-- | El inicio previsto de la sesión del feed, en UTC: su hora local menos el
-- desfase del circuito. 'Nothing' si falta cualquiera de las dos o no se lee.
sessionStart :: FeedSession -> Maybe UTCTime
sessionStart fs = do
  local <- parseNaiveInstant =<< fsStartDate fs
  offset <- gmtOffset fs
  pure (addUTCTime (negate offset) local)

-- | El desfase del circuito respecto de UTC: @\"08:00:00\"@ son ocho horas.
-- 'Nothing' si falta o no se lee.
gmtOffset :: FeedSession -> Maybe NominalDiffTime
gmtOffset fs = parseGmtOffset =<< fsGmtOffset fs

-- | Un desfase como lo escriben el feed y OpenF1: @\"08:00:00\"@ son ocho horas,
-- @\"-04:00:00\"@ cuatro al oeste; acepta también un @+@ delante. 'Nothing' si no se lee.
parseGmtOffset :: Text -> Maybe NominalDiffTime
parseGmtOffset raw =
  case T.uncons (T.strip raw) of
    Just ('-', rest) -> negate <$> hms rest
    Just ('+', rest) -> hms rest
    Just _           -> hms (T.strip raw)
    Nothing          -> Nothing
  where
    hms t =
      case mapM readInt (T.splitOn ":" t) of
        Just [h, m, s] -> Just (fromIntegral (h * 3600 + m * 60 + s))
        _              -> Nothing

    readInt t =
      case decimal t of
        Right (n, "") -> Just (n :: Int)
        _             -> Nothing

-- | Un instante del feed escrito sin zona, que control de carrera publica en UTC y
-- la hora de inicio en hora local: @\"2026-10-03T09:00:00\"@. La zona la pone quien
-- llama.
parseNaiveInstant :: Text -> Maybe UTCTime
parseNaiveInstant =
  parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" . T.unpack . T.strip

-- | La sesión que OpenF1 describe, traducida a 'SessionInfo'.
--
-- __Las vueltas y el reloj siguen vacíos, y no es un fallo:__ OpenF1 no los publica.
--
-- __El estado ya no.__ OpenF1 tampoco lo publica, pero sus horas previstas dan para
-- afirmar una cosa sin cruzar ningún borde —que una sesión cuyo fin quedó
-- holgadamente atrás ya terminó—, y eso es lo que 'derivedState' decide. Sigue sin
-- deducirse nada en el borde, que es lo que la medición de la 11369 descartó: allí
-- el hueco se mantiene.
--
-- __Y sale marcado como 'Common.Types.Derived'__, que es lo único que lo distingue
-- del mismo estado oído del feed. Sin la marca, el día que se repitan sesiones
-- pasadas todas serían deducidas sin que nadie pudiera notarlo.
--
-- __Recibe el instante__, al contrario que antes: desde que deduce, «en qué punto
-- está» depende de cuándo se pregunte. Quien llama pasa el mismo que va a servir,
-- para que la sesión y las filas hablen del mismo momento.
--
-- __Sin gran premio la sesión se sirve igual, con el nombre en blanco__: el tipo y
-- el nombre siguen diciendo de qué se habla, y sale de otra petición.
--
-- __Recibe el nombre y no el 'Of1Meeting' del que salía__, porque desde el
-- 2026-09-18 quien lo trae puede ser la caja del 'App.Env' y no una respuesta: ahí
-- no hay ningún 'Of1Meeting' que enseñar, y fabricar uno para pasarlo sería inventar
-- una respuesta que nadie dio. La ausencia se dice con la cadena vacía, que es como
-- ya la dicen 'App.ScheduledSession' y 'Common.Types.siMeeting'.
openf1Session :: UTCTime -> Of1Session -> Text -> SessionInfo
openf1Session now os grandPrix =
  SessionInfo
    { siType    = osType os
    , siName    = osName os
    , siMeeting = grandPrix
    , siCircuit = osCircuit os
    , siGmtOffset = osGmtOffset os
    , siState   = flip StateReading Derived <$> derivedState now os
    , siLaps    = Nothing
    , siClock   = Nothing
    , siPart    = Nothing
    , siTrack   = Nothing
    , siCountdown = Nothing
    , siStart   = Nothing
    , siEntries = []
    , siCutOffTime = Nothing
    }

-- | Por qué vuelta va y de cuántas, si la sesión las cuenta.
--
-- __Hacen falta las dos.__ La vuelta sola no dice por dónde va la sesión, así que
-- una sin la otra es lo mismo que ninguna: el tema del feed que las publica manda
-- ambas en la foto, y sus deltas posteriores —que sí traen una sola— no llegan
-- hasta aquí.
lapProgress :: FeedSession -> Maybe LapProgress
lapProgress fs = LapProgress <$> fsCurrentLap fs <*> fsTotalLaps fs

-- | Lo que queda de sesión __en el instante dado__, no cuando el feed lo publicó.
--
-- __Corregirlo no es un adorno, y está medido:__ en una carrera entera el feed
-- publicó su reloj __dos veces__, la última a los seis minutos de empezar. Servido
-- crudo, el valor diría «quedan 1 h 59 min» durante las dos horas siguientes.
--
-- Con el reloj parado ('fsClockRunning' 'False') el valor no se toca: es lo que el
-- feed emite entre segmentos y al acabar, y descontarle nada sería inventar.
--
-- __Sin el instante de publicación no hay reloj__, aunque venga el restante y la
-- marca diga que corre: servir el número sin corregir afirmaría que quedan
-- exactamente esos segundos, y es la afirmación que no se puede sostener. 'Nothing'
-- dice lo único cierto, que es que no se sabe.
--
-- El restante __no baja de cero__: una foto tomada mucho después de acabar daría un
-- negativo, y un reloj en negativo no es un dato sino una resta que se fue.
--
-- Lo transcurrido se trunca, no se redondea, así que el instante del feed lleva su
-- fracción a la cuenta: entre @13:04:05.01@ y @13:34:05@ han pasado 1799 segundos
-- enteros y no 1800. El sesgo es de un segundo como mucho y va a favor del
-- restante, que es el lado que no adelanta un reloj de cuenta atrás.
sessionClock :: UTCTime -> FeedSession -> Maybe SessionClock
sessionClock now fs = do
  remaining <- parseRemaining =<< fsClockRemaining fs
  if fsClockRunning fs
    then do
      published <- parseFeedInstant =<< fsClockUtc fs
      let elapsed = floor (diffUTCTime now published) :: Int
      pure (SessionClock (max 0 (remaining - elapsed)) True)
    else pure (SessionClock remaining False)

-- | Cuánto antes de la hora prevista se empieza a mirar el feed.
--
-- __Es el momento desde el que se enseña la sesión nueva__ (2026-09-24 (d)), no una
-- cota de cuándo publica el feed: antes no se le pregunta aunque ya tenga algo, y
-- lo que publique por delante —la parrilla— se ve desde OpenF1 o su caché.
feedWindowLead :: NominalDiffTime
feedWindowLead = 15 * 60

-- | Si merece la pena pedirle la foto al feed en este instante.
--
-- Recibe las horas de arranque __previstas__ de las sesiones que el calendario
-- publica, y el instante en que se vio por última vez que el feed daba una sesión
-- por finalizada.
--
-- __Sin calendario se pregunta__ (la lista vacía): cada refresco paga la foto de
-- 16-23 s (2026-09-15 (d)).
--
-- __La ventana abre por reloj y cierra por señal__ (2026-09-15 (c)). Abre
-- 'feedWindowLead' antes de la hora prevista; no cierra a una hora sino cuando el feed
-- dice que la sesión acabó (la deducida no cuenta: 'closesFeedWindow'), así que __una
-- carrera alargada por bandera roja sigue cubierta__.
--
-- __La señal se compara contra la hora prevista de arranque de la sesión vigente__,
-- y no contra su apertura: ninguna sesión acaba antes de empezar, así que una
-- finalización vista antes de esa hora es de la sesión anterior, que el feed sigue
-- enseñando hasta anunciar la nueva, y no cierra nada.
--
-- __Y no se consume__, que es lo que hace que la repetición no muerda: el campo de
-- estado emite @Finalised@ más de una vez (2026-09-14 (k)), y aplicar esto dos veces
-- da lo mismo que aplicarlo una.
--
-- __Y se reabre sola:__ cuando la sesión siguiente cruza su apertura, su hora de
-- arranque es posterior a la finalización vista, así que vuelve a dar abierto sin
-- necesidad de olvidar nada.
feedWindowOpen :: UTCTime -> [UTCTime] -> Maybe UTCTime -> Bool
feedWindowOpen now starts finalisedAt
  | null starts = True
  | otherwise   = maybe False stillLive current
  where
    current =
      listToMaybe (sortOn Down (filter ((<= now) . opensAt) starts))
    opensAt = addUTCTime (negate feedWindowLead)
    stillLive start = maybe True (< start) finalisedAt

-- | Si una sesión finalizada cierra la ventana del feed: solo si lo dijo el feed
-- ('Common.Types.Heard'). La deducida tras la bandera la deja abierta, para que una
-- parte que salga tarde se vuelva a ver.
closesFeedWindow :: StateReading -> Bool
closesFeedWindow reading = srBasis reading == Heard

-- | Cuánto se espera __tras la hora de fin prevista__ antes de dar una sesión por
-- acabada.
--
-- __Es el margen de la hora de fin, el simétrico de 'feedWindowLead'__, que lo es
-- de la de arranque. Y hace falta por lo mismo: las horas del calendario son
-- previstas y la carrera 11369 acabó trece minutos antes de la suya. Esperar cubre
-- el otro lado —una sesión que se alarga— sin tener que adivinar cuánto.
--
-- __Sale de la duración prevista y no de una lista de constantes__, y eso es lo que
-- lo hace resistir un calendario que estrene formatos: multiplicando la duración,
-- los dos números que ya estaban decididos salen solos —una carrera de 120 min da
-- las 3 h, unas prácticas de 60 dan los 45—, así que no hay que escribirlos ni
-- mantenerlos sincronizados con nada.
--
-- __El factor lo elige el NOMBRE y no el tipo, y eso está medido:__ el Sprint tiene
-- @session_type@ @\"Race\"@ igual que la carrera larga, así que por tipo se llevaría
-- las 3 h siendo una sesión de 60 min — y en Singapur acaba a las 10:00 con la
-- clasificación siguiente a las 13:00, o sea que la banda se pasaría las tres horas
-- sin poder decir que acabó y al poder decirlo ya habría empezado otra.
--
-- __El suelo y el techo son cotas de cordura__, no reglas de dominio: acotan lo que
-- pasaría con una duración absurda o negativa en el calendario. Hoy no muerde
-- ninguno de los dos — las 45 sesiones publicadas van de 44 a 120 min—, y están
-- para afinarse conforme avance la temporada.
endMargin :: Text -> NominalDiffTime -> NominalDiffTime
endMargin name planned =
    min marginCeiling (max marginFloor (factor * planned))
  where
    factor
      | T.toLower (T.strip name) == "race" = 1.5
      | otherwise                          = 0.75

-- | Lo menos que se espera, pase lo que pase con la duración publicada.
marginFloor :: NominalDiffTime
marginFloor = 30 * 60

-- | Lo más que se espera. Por encima de esto, callar deja de informar.
marginCeiling :: NominalDiffTime
marginCeiling = 4 * 60 * 60

-- | El estado que el calendario permite deducir en ese instante, si permite alguno.
--
-- __Solo deduce que una sesión ACABÓ, nunca que empezó ni que está rodando.__ Las
-- horas previstas mienten justo en los dos bordes que harían falta para eso —la
-- carrera 11369 arrancó cuatro minutos tarde y acabó trece pronto—, así que ahí no
-- se dice nada. Lo que sí se puede afirmar sin cruzar ningún borde es que una sesión
-- cuyo fin previsto quedó holgadamente atrás ya no está en marcha.
--
-- El 'Nothing' es «el calendario no da para decirlo», y quien llama lo junta con el
-- «nadie lo publicó» en un solo hueco: los dos son «no se sabe».
--
-- Quien sirva esto tiene que marcarlo como 'Common.Types.Derived'; el tipo no lo
-- hace por su cuenta porque el mismo 'SessionState' llega también oído del feed.
derivedState :: UTCTime -> Of1Session -> Maybe SessionState
derivedState now os
  | now > addUTCTime margin (osEnd os) = Just SessionFinalised
  | otherwise                          = Nothing
  where
    margin = endMargin (osName os) (diffUTCTime (osEnd os) (osStart os))

-- | Una sesión de @GET \/fastf1\/calendar\/{año}@ del microservicio. Las horas son
-- las previstas; el fin es el inicio más la duración de su tipo.
data FastF1CalendarSession = FastF1CalendarSession
  { fcName      :: Text     -- ^ @\"Practice 1\"@, @\"Sprint\"@, @\"Race\"@…
  , fcRound     :: Int      -- ^ La ronda del gran premio en su año.
  , fcGrandPrix :: Text     -- ^ @\"Azerbaijan Grand Prix\"@.
  , fcStart     :: UTCTime
  , fcEnd       :: UTCTime
  }
  deriving (Eq, Show)

instance FromJSON FastF1CalendarSession where
  parseJSON = withObject "FastF1CalendarSession" $ \o ->
    FastF1CalendarSession
      <$> o .: "name"
      <*> o .: "round"
      <*> o .: "grand_prix"
      <*> o .: "start"
      <*> o .: "end"

-- | El calendario tal como el backend lo guarda: las sesiones que a esa hora aún no
-- han acabado (la que acaba justo entonces, todavía sí), con la ronda en 'ssMeeting'.
--
-- __El orden de entrada se conserva__: quien busque «la siguiente» ordena por hora.
schedule :: UTCTime -> [FastF1CalendarSession] -> [ScheduledSession]
schedule now = map toScheduled . filter ((>= now) . fcEnd)
  where
    toScheduled fc =
      ScheduledSession
        { ssName      = fcName fc
        , ssMeeting   = fcRound fc
        , ssGrandPrix = fcGrandPrix fc
        , ssStart     = fcStart fc
        , ssEnd       = fcEnd fc
        }

-- | 'schedule' sobre el calendario del año de esa hora y, si ése ya no trae ninguna
-- sesión sin acabar, sobre el del siguiente; nunca un tercero. Quien llama pone las dos
-- peticiones —la del año en curso primero, la del siguiente después— y con ellas el fallo.
upcomingSchedule
  :: Monad m
  => (Integer -> m [FastF1CalendarSession])
  -> (Integer -> m [FastF1CalendarSession])
  -> UTCTime
  -> m [ScheduledSession]
upcomingSchedule fetchThis fetchNext now = do
  this <- schedule now <$> fetchThis year
  if null this then schedule now <$> fetchNext (year + 1) else pure this
  where
    (year, _, _) = toGregorian (utctDay now)

-- | Una sesión del calendario tal como la sirve @GET \/api\/calendar@.
--
-- __Lo lee el comando del automatismo, no la página__, y por eso vive aquí y no en
-- @common@. Las horas son las previstas, con lo que eso implica ('ScheduledSession').
data CalendarEntry = CalendarEntry
  { ceName      :: Text
  , ceGrandPrix :: Text     -- ^ Vacío si no se supo.
  , ceStart     :: UTCTime
  , ceEnd       :: UTCTime
  }
  deriving (Eq, Show, Generic)

instance ToJSON CalendarEntry
instance FromJSON CalendarEntry

-- | El calendario guardado, para servirlo. Conserva el orden, como 'schedule'.
calendarEntries :: [ScheduledSession] -> [CalendarEntry]
calendarEntries = map toEntry
  where
    toEntry ss =
      CalendarEntry
        { ceName      = ssName ss
        , ceGrandPrix = ssGrandPrix ss
        , ceStart     = ssStart ss
        , ceEnd       = ssEnd ss
        }

-- | El nombre de cada gran premio indexado por su clave, que es como llega de
-- @\/meetings@ y como se busca en todas partes.
--
-- __Una clave repetida se queda con el último__, que es lo que hace 'Map.fromList'.
meetingNames :: [Of1Meeting] -> Map.Map Int Text
meetingNames meetings = Map.fromList [(omKey m, omName m) | m <- meetings]

-- | Qué viene después de la sesión que se está enseñando, en ese instante.
--
-- __Los seis casos salen de seis decisiones distintas y por eso no se
-- simplifican:__
--
-- * __Rodando, la derecha calla__ ('Common.Types.NextSilent'). Qué cuenta como
--   rodando lo decide 'Common.Types.sessionRolling': la sesión en marcha, el
--   criterio que enciende la etiqueta del directo en la página, y __también con
--   bandera a cuadros o roja__, aunque la etiqueta se apague: la derecha sigue con
--   el reloj, parado.
-- * __Salvo la última bandera a cuadros__, que cuenta ya a la siguiente sin esperar
--   al @Finalised@: la de una práctica o una carrera, y la de la última parte de una
--   clasificación. Una clasificación sin parte conocida no la tiene por última.
-- * __Sin calendario, no se sabe__ ('Common.Types.NextUnknown'): es el estado con el
--   que arranca el proceso, y dura lo que tarde la primera petición.
-- * __Sin empezar, se cuenta a ELLA__ ('Common.Types.NextStartsIn'): con la parrilla
--   ya publicada —el feed lo hace hasta cuarenta minutos antes—, lo que hace falta
--   saber es cuándo arranca lo que se está mirando, no lo de después.
-- * __Sin empezar y saliendo tarde, lo que dice control de carrera__
--   ('Common.Types.siStart'): la hora anunciada ('Common.Types.NextAnnounced') o,
--   sin ella, que sale tarde ('Common.Types.NextDelayed'). El calendario ya no dice
--   cuándo sale, y contar a la siguiente sesión la confundiría con ésta.
-- * __Acabada o sin estado, se cuenta a la siguiente__ ('Common.Types.NextAfter').
--
-- __La siguiente es la de arranque más próximo entre las que aún no han arrancado__,
-- y no la primera de la lista: el calendario llega ordenado, pero depender de ese
-- orden ataría esto a una promesa de OpenF1 que nadie ha comprobado.
--
-- __La etiqueta es el gran premio, salvo dentro de su propio fin de semana__, donde es
-- el nombre de la sesión (2026-09-17 (e)). Sin nombre de gran premio se cae al de la
-- sesión, que siempre hay.
upNext :: UTCTime -> Maybe SessionInfo -> [ScheduledSession] -> UpNext
upNext now shown sessions
  | null sessions                   = NextUnknown
  | sessionRolling state
  , not lastFlag                    = NextSilent
  | Just StartDelayed <- late       = NextDelayed
  | Just (StartAnnounced c) <- late = NextAnnounced c
  | otherwise                       = maybe NextUnknown answer soonest
  where
    -- La sesión de la izquierda sale tarde: eso manda sobre el calendario, que ya no
    -- dice cuándo sale.
    late
      | state == Just SessionInactive = siStart =<< shown
      | otherwise                     = Nothing

    state = srState <$> (siState =<< shown)

    lastFlag = state == Just SessionChequered && maybe False lastPart shown

    lastPart s = case siPart s of
      Nothing -> T.strip (siType s) /= "Qualifying"
      Just p  -> p >= partsOf s

    partsOf s
      | null (siEntries s) = 3
      | otherwise          = length (siEntries s)

    soonest =listToMaybe (sortOn ssStart (filter ((> now) . ssStart) sessions))

    answer next
      | state == Just SessionInactive = NextStartsIn (secondsTo next)
      | otherwise                     = NextAfter (label next) (secondsTo next)

    secondsTo next = max 0 (floor (diffUTCTime (ssStart next) now))

    label next
      | T.null (ssGrandPrix next)                = ssName next
      | Just (ssGrandPrix next) == shownMeeting  = ssName next
      | otherwise                                = ssGrandPrix next

    shownMeeting = siMeeting <$> shown

-- | Qué se puede hacer con lo que el feed acaba de entregar.
--
-- __Los dos motivos de no servirlo van separados y no fundidos en un 'Nothing'__,
-- aunque el llamador haga lo mismo con los dos. Fundirlos repetiría el defecto que
-- 2026-09-13 (f) dejó abierto en el otro extremo de esta escalera: caer a la cache
-- por cuatro causas distintas y no poder decir cuál fue. Aquí el «por qué» existe
-- desde el principio, y cuando alguien quiera exponerlo no habrá que reabrir esto.
data FeedVerdict
  = FeedServes LiveTable  -- ^ Sesión en marcha y con filas: esto es el directo.
  | FeedEmpty             -- ^ Contestó sin filas, o sea que no hay sesión rodando.
  | FeedFinalised StateReading LiveTable
    -- ^ Trae filas, pero de una sesión que ya terminó; con el estado que lo dice y la
    -- tabla tal como llegó, sin ese estado puesto.
  deriving (Eq, Show)

-- | La decisión de la escalera sobre el feed, sin efectos.
--
-- Vive aquí y no dentro de 'Handler.Live.Context' para que las tres ramas tengan
-- suite: el @Context@ solo sabe despachar sobre esto. Es el tercer modo de la
-- disciplina de código ciego —colocarlo donde nace con cobertura— y no una
-- verificación añadida después.
--
-- __El instante entra por argumento__ por lo mismo que en 'feedSession': lo que
-- depende de «ahora» es el restante del reloj y el estado tras una bandera, y quien
-- llama pasa el mismo instante que va a servir.
--
-- __Sin filas no hay tabla, se anuncie lo que se anuncie.__ La sesión que venga al
-- lado no cambia el desenlace, así que ese caso se mira primero.
--
-- __Lo que viene después sale en 'Common.Types.NextUnknown' y no es un degradado:__
-- depende del calendario, que este verdicto no tiene, y de «ahora», así que lo
-- resuelve 'Handler.Live.Context.getLiveTiming' justo antes de servir. Ponerlo aquí
-- lo dejaría envejecer dentro de la cache, que es el defecto que 'freezeClock'
-- existe para tapar en el otro campo que depende del instante.
feedVerdict :: UTCTime -> FeedLive -> FeedVerdict
feedVerdict now live
  | null (flRows live) = FeedEmpty
  | keepsGoing         = FeedServes table
  | otherwise          = FeedFinalised (fromMaybe finalisedHeard (siState =<< session)) table
  where
    session   = feedSession now <$> flSession live
    table     = LiveTable session (feedRows (flRows live)) (flStints live) NextUnknown Nothing
    -- Sin sesión que lo desmienta se sirve, y sin estado dentro de ella también: la
    -- ausencia de la señal no es la señal contraria, que es el mismo criterio que
    -- 'Common.Types.sessionIsLive' aplica al desconocido. Los dos huecos se aplanan
    -- en uno porque se resuelven igual.
    keepsGoing = maybe True (sessionIsLive . srState) (siState =<< session)

-- | La misma sesión con su reloj parado, para servirla desde la cache.
--
-- __Lo que caduca de una sesión guardada es lo que se resolvió contra el reloj__: el
-- restante, que 'sessionClock' resolvió al instante de guardarla, y las cuentas hasta
-- una hora anunciada. Seguir descontándolos afirmaría que el dato es de ahora; el
-- nombre, el tipo, el gran premio, el estado y la vuelta siguen siendo ciertos
-- mientras la sesión sea la misma. Parado es exactamente lo que
-- 'Common.Types.SessionClock' distingue con 'Common.Types.scRunning': un reloj frente
-- a la foto de un reloj.
--
-- No borra el reloj: el número que se guardó sigue diciendo algo —cuánto quedaba
-- cuando se tomó el dato—, y el instante de esa toma viaja en cabecera propia. __Las
-- cuentas sí se borran__: una cuenta parada diría una hora que ya no se sabe si
-- vale, y de una salida anunciada queda solo que sale tarde.
freezeClock :: SessionInfo -> SessionInfo
freezeClock info =
  info { siClock     = stop <$> siClock info
       , siCountdown = Nothing
       , siStart     = StartDelayed <$ siStart info
       }
  where
    stop clock = clock { scRunning = False }

-- | Lo guardado, con la sesión dada por finalizada con el estado que acaba de dar el
-- feed: oída si la dijo él, deducida si salió de 'chequeredGrace'.
--
-- __Solo toca lo que salió del feed__: es la sesión de la que el feed habla. El
-- instante y las filas no cambian, así que lo servido sigue diciendo de cuándo es
-- la tabla. Sin sesión no hay a quién ponérselo.
finaliseBox :: StateReading -> (UTCTime, Source, LiveTable) -> (UTCTime, Source, LiveTable)
finaliseBox reading (fetchedAt, Feed, table) =
  (fetchedAt, Feed, table { liveSession = finalised <$> liveSession table })
  where
    finalised s = s { siState = Just reading }
finaliseBox _ entry = entry

-- | Qué hacer entre sesiones ('handover') con lo guardado y la foto del feed.
data Handover
  = HandoverStore (UTCTime, Source, LiveTable)
    -- ^ Guardar esto en lugar de lo guardado: la tabla del feed.
  | HandoverFastF1 SessionKey
    -- ^ Pedir a FastF1 la tabla entera de esta sesión.
  | HandoverNothing
    -- ^ Dejar lo guardado como está.
  deriving (Eq, Show)

-- | Qué hacer entre sesiones, con la ventana del feed cerrada, a esa hora, con el
-- calendario, lo guardado y la foto del feed. En orden:
--
-- * __lo guardado es de FastF1__ → 'HandoverNothing', diga lo que diga la foto;
-- * __el feed trae filas__ → 'HandoverStore' con su tabla, sellada a esa hora y, si la
--   sesión terminó, finalizada con su estado ('finaliseBox');
-- * __el feed está vacío__ → 'HandoverFastF1' con la sesión de lo guardado
--   ('Common.Session.latestStartedKey' con su nombre) o, sin nada guardado, con la
--   última sesión del calendario que ya empezó; 'HandoverNothing' si no casan o no
--   hay ninguna.
handover :: UTCTime -> [SeasonRace] -> Maybe (UTCTime, Source, LiveTable) -> FeedVerdict -> Handover
handover now races box verdict = case verdict of
  _ | fmap source box == Just FastF1 -> HandoverNothing
  FeedServes table                   -> HandoverStore (now, Feed, table)
  FeedFinalised reading table        -> HandoverStore (finaliseBox reading (now, Feed, table))
  FeedEmpty                          -> maybe HandoverNothing HandoverFastF1 relayKey
  where
    source (_, s, _) = s
    seconds = floor (utcTimeToPOSIXSeconds now)
    relayKey = case box of
      Just (_, _, table) -> latestStartedKey seconds races (liveSession table)
      Nothing            ->
        ssnKey . maximumBy (comparing ssnStart)
          <$> nonEmpty (filter (sessionStarted seconds) (concatMap raceSessions races))

-- | Cada cuánto se pide la foto del feed entre sesiones ('handoverPhotoDue').
handoverPhotoPeriod :: NominalDiffTime
handoverPhotoPeriod = 5 * 60

-- | Si toca pedir la foto del feed entre sesiones, a esa hora, con la de la última foto
-- pedida (@Nothing@: ninguna) y la fuente de lo guardado (@Nothing@: nada guardado).
--
-- Nunca si lo guardado es de FastF1; si no, cada 'handoverPhotoPeriod'. Una última foto
-- del futuro (el reloj retrocedió) cuenta como vieja.
handoverPhotoDue :: UTCTime -> Maybe UTCTime -> Maybe Source -> Bool
handoverPhotoDue now lastPhoto source
  | source == Just FastF1 = False
  | otherwise             = maybe True stale lastPhoto
  where
    stale at = let elapsed = diffUTCTime now at in elapsed < 0 || elapsed >= handoverPhotoPeriod

-- | Lo guardado entre sesiones listo para servir, a esa hora y con la última vez que el
-- relevo lo confirmó ('App.envRelaySeen'):
--
-- * __de FastF1__ → 'Recent' siempre: el relevo solo lo guarda entero, y no cambia;
-- * __confirmado por el relevo después de guardarse__ y hace menos de
--   'handoverPhotoPeriod' más 'openf1BoxStale' → 'Recent', con el reloj al día;
-- * si no → lo que diga 'servedFromBox' por la edad de lo guardado.
relayServed :: UTCTime -> Maybe UTCTime -> (UTCTime, Source, LiveTable) -> (Origin, LiveTable)
relayServed now seen (fetchedAt, source, table)
  | source == FastF1     = (Recent, table)
  | maybe False kept seen =
      (Recent, table { liveSession = advanceClock (diffUTCTime now fetchedAt) <$> liveSession table })
  | otherwise            = servedFromBox now fetchedAt table
  where
    kept at =
      let age = diffUTCTime now at
       in at >= fetchedAt && age >= 0 && age < handoverPhotoPeriod + openf1BoxStale

-- | La tabla de FastF1 del relevo con el «finalizada» oído de lo guardado: si la sesión
-- guardada estaba finalizada de oídas ('finalisedHeard'), la de FastF1 —la misma, porque
-- 'handover' saca su clave de ella— lo lleva en vez del deducido. Sin nada guardado, o
-- sin ese estado, la tabla tal cual.
carryHeard :: Maybe (UTCTime, Source, LiveTable) -> LiveTable -> LiveTable
carryHeard box table
  | heard     = table { liveSession = (\s -> s { siState = Just finalisedHeard }) <$> liveSession table }
  | otherwise = table
  where
    heard = ((\(_, _, t) -> siState =<< liveSession t) <$> box) == Just (Just finalisedHeard)

-- | Finalizada, y dicho por la fuente.
finalisedHeard :: StateReading
finalisedHeard = StateReading SessionFinalised Heard

-- | Cuánto tiene que haber pasado desde el último __intento__ de llenar la caja
-- vacía para volver a intentarlo: cinco minutos. Lo miran 'Handler.Live.Context.warmUp'
-- y, con la caja vacía, 'Handler.Live.Context.relayTick'. Con la caja llena se sirve lo
-- guardado, y de refrescarla se encarga el reloj ('handoverPhotoDue').
openf1MinGap :: NominalDiffTime
openf1MinGap = 300

-- | Si un intento hecho en un instante es aún lo bastante reciente en otro como para
-- no repetirlo.
--
-- __Un instante del futuro no vale__, aunque la resta dé menos que el hueco: solo
-- puede salir de un reloj del sistema que ha retrocedido, y darlo por reciente dejaría
-- de intentarlo durante todo lo que retrocedió. Ante la duda se intenta, que es lo que
-- deja a la pantalla una oportunidad de tener dato.
stillRecent :: UTCTime -> UTCTime -> Bool
stillRecent now fetchedAt = elapsed >= 0 && elapsed < openf1MinGap
  where
    elapsed = diffUTCTime now fetchedAt

-- | Cada cuánto da un tic el reloj del directo ('Handler.Live.Context.liveClock'): con
-- sesión, la foto del feed si nadie la pidió en este periodo; entre sesiones, el relevo.
--
-- __No es 'openf1MinGap'__: aquél es el mínimo entre intentos de llenar la caja vacía;
-- éste, el ritmo al que el reloj mira si toca algo.
openf1ClockPeriod :: NominalDiffTime
openf1ClockPeriod = 20

-- | Cuánto aguanta el reloj sin que nadie pregunte antes de pararse.
--
-- __Son dos periodos y no un número propio__: significa «la página dejó de
-- preguntar», y la página pregunta más a menudo que el periodo, así que dos vueltas
-- enteras en blanco no se explican por el ritmo de nadie que siga mirando.
openf1ClockIdle :: NominalDiffTime
openf1ClockIdle = 2 * openf1ClockPeriod

-- | Qué hace el reloj en este tic, y si no hace nada, por qué.
--
-- __Los motivos van separados y no fundidos en un 'Bool'__, por lo mismo que
-- 'FeedVerdict': el hilo no hace nada en dos de ellos, pero el que calla por reposo
-- y el que calla porque la página ya pidió la foto son sucesos distintos, y un día
-- habrá que poder contarlos por separado sin reabrir esto.
data ClockVerdict
  = ClockAsks       -- ^ Toca bajar a OpenF1: hay quien mira y no hay sesión.
  | ClockFeedPhoto  -- ^ Hay sesión y nadie pidió la foto en este periodo: la pide el reloj.
  | ClockFeedAsked  -- ^ Hay sesión y la página ya la pidió en este periodo.
  | ClockIdle       -- ^ Sin sesión, nadie ha preguntado en 'openf1ClockIdle'.
  deriving (Eq, Show)

-- | Qué hace el reloj en este tic.
--
-- Recibe si la ventana del feed está abierta ('feedWindowOpen') y cuándo preguntó
-- alguien por última vez a @\/api\/live@; @Nothing@ es «nunca», que es el estado con
-- el que arranca el proceso.
--
-- __Con la ventana del feed abierta nunca baja a OpenF1__ (contestaría @401@) y
-- __el reposo no cuenta__: la foto se pide aunque nadie mire, que es lo que guarda
-- lo que pasa en pista antes de que se abra la página. Se la salta solo si la página
-- ya la pidió hace menos de 'openf1ClockPeriod'.
--
-- __Un instante del futuro cuenta como lector, pero no como foto ya pedida.__ Solo
-- puede salir de un reloj del sistema que ha retrocedido; ante la duda, lo que deja
-- dato de ahora: sin sesión, no parar el reloj con la página delante; con sesión,
-- pedir la foto. 'stillRecent' resuelve su duda al otro lado por el mismo criterio.
clockVerdict :: UTCTime -> Bool -> Maybe UTCTime -> ClockVerdict
clockVerdict now feedOpen lastAsked
  | feedOpen && maybe False askedThisPeriod lastAsked = ClockFeedAsked
  | feedOpen                                          = ClockFeedPhoto
  | maybe True idle lastAsked                         = ClockIdle
  | otherwise                                         = ClockAsks
  where
    askedThisPeriod at =
      let elapsed = diffUTCTime now at in elapsed >= 0 && elapsed < openf1ClockPeriod
    idle at = diffUTCTime now at >= openf1ClockIdle

-- | Cuánto puede tener lo guardado antes de que la respuesta deje de llamarlo
-- reciente.
--
-- __Son dos periodos por margen, no por significado__: con el reloj vivo la caja no
-- pasa de uno, así que un umbral de un periodo saltaría en el borde de lo normal y el
-- sello parpadearía sin que pasara nada malo. A los dos, lo que salta es que algo va
-- mal de verdad — el reloj parado por reposo, muerto, o bajando contra un rechazo.
--
-- Coincide en número con 'openf1ClockIdle' y no en sentido: aquél cuenta periodos sin
-- __lector__ y éste periodos sin __refresco__.
openf1BoxStale :: NominalDiffTime
openf1BoxStale = 2 * openf1ClockPeriod

-- | Lo guardado listo para servir: qué sello le toca por su edad, y la tabla con el
-- reloj de la sesión acorde con ese sello.
--
-- __El sello y el reloj son la misma decisión y por eso salen juntos.__ 'Recent'
-- significa que nadie ha tenido que preguntar, así que el restante se puede
-- __calcular__ ('advanceClock'); 'Cached' significa que la fuente no está
-- contestando, y entonces el número es de antes y el reloj se para ('freezeClock').
-- Separarlos dejaría escribir la combinación imposible: un sello que dice «de ahora»
-- sobre un reloj parado.
--
-- __Un instante del futuro cae en 'Cached'__. Solo sale de un reloj del sistema que
-- ha retrocedido, y ahí no se puede afirmar que el dato sea reciente: lo honesto es
-- el sello que dice que no se ha vuelto a saber.
--
-- __Nunca devuelve 'Fresh'__, y no es un olvido: 'Fresh' afirma una bajada hecha en
-- esta misma petición, y aquí no ha salido nadie a la red.
servedFromBox :: UTCTime -> UTCTime -> LiveTable -> (Origin, LiveTable)
servedFromBox now fetchedAt table
  | age >= 0 && age < openf1BoxStale = (Recent, withSession (advanceClock age))
  | otherwise                        = (Cached, withSession freezeClock)
  where
    age = diffUTCTime now fetchedAt
    withSession f = table { liveSession = f <$> liveSession table }

-- | La misma sesión con su reloj puesto al día, para servirla desde lo guardado
-- __cuando aún vale__.
--
-- __Es la simétrica de 'freezeClock'__ y la diferencia es el motivo: aquél sirve lo
-- guardado porque la fuente no contestó, y parar el reloj dice la verdad —ese número
-- es de antes—; éste lo sirve porque no hacía falta preguntar, y el número se puede
-- __calcular__: si quedaban 15:00 y han pasado 12 s, quedan 14:48.
--
-- __Solo descuenta si el reloj andaba.__ Con la sesión detenida —bandera roja— el
-- feed publica el reloj parado, y descontarle tiempo inventaría que corre. Y nunca
-- baja de cero, que no significa nada.
advanceClock :: NominalDiffTime -> SessionInfo -> SessionInfo
advanceClock elapsed info = info { siClock = advance <$> siClock info }
  where
    advance clock
      | scRunning clock =
          clock { scRemaining = max 0 (scRemaining clock - floor (max 0 elapsed)) }
      | otherwise = clock

-- | Segundos de un @\"HH:MM:SS\"@ del feed, o @\"MM:SS\"@.
--
-- Admite las dos longitudes porque lo que el feed publica es una duración y no una
-- hora; y 'Nothing' ante cualquier otra cosa, incluidas las partes no numéricas, en
-- vez de quedarse con lo que entienda. Un reloj a medio leer es peor que ninguno.
parseRemaining :: Text -> Maybe Int
parseRemaining raw =
  case traverse numeric (T.splitOn ":" (T.strip raw)) of
    Just [h, m, s] -> Just (h * 3600 + m * 60 + s)
    Just [m, s]    -> Just (m * 60 + s)
    _              -> Nothing
  where
    numeric part = case decimal part of
      Right (n, rest) | T.null rest -> Just n
      _                             -> Nothing

-- | El instante que el feed pone en su reloj, en ISO 8601 y con zona @Z@.
--
-- La fracción de segundo llega con un número de dígitos que varía —siete en la foto
-- inicial, dos en un delta—, así que se lee con @%Q@, que acepta cualquiera y
-- también su ausencia.
parseFeedInstant :: Text -> Maybe UTCTime
parseFeedInstant =
  parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" . T.unpack . T.strip

-- | Diferencia al mejor y al de delante por piloto, derivadas de la clasificación.
--
-- Es lo que alimenta las columnas @Gap@ e @Interval@ en las sesiones donde
-- @\/intervals@ no publica nada, que son todas menos la carrera. El piloto sin
-- tiempo no aparece en la lista, y el más rápido lleva las dos a @\"-\"@: no tiene
-- a nadie delante ni diferencia consigo mismo.
--
-- __Lo que devuelve es siempre una resta, nunca el tiempo crudo__, y por eso vale
-- igual para las cinco sesiones: en prácticas resta vueltas, en Qualy resta el
-- tiempo de cada uno contra la pole, y en carrera —donde solo se llega si
-- @\/intervals@ falló— resta tiempos totales, que da el mismo gap de carrera.
classificationGaps :: [Of1Result] -> [(Int, (Text, Text))]
classificationGaps results =
  case sortOn snd [ (orNumber r, t) | r <- results, Just t <- [orDuration r] ] of
    []                       -> []
    ordered@((n0, best) : _) ->
      (n0, ("-", "-"))
        : [ (n, (diffText (t - best), diffText (t - ahead)))
          | ((n, t), (_, ahead)) <- zip (drop 1 ordered) ordered
          ]

-- | Reduce una serie temporal a la última entrada por piloto: agrupa por
-- @driver_number@ y se queda con el máximo según la clave de orden dada.
latestByDriver :: Ord o => (a -> Int) -> (a -> o) -> [a] -> [a]
latestByDriver drv ordf xs =
  [ maximumBy (comparing ordf) grp
  | grp <- NE.groupBy ((==) `on` drv) (sortOn drv xs)
  ]

-- | La línea que deja un fetch que no salió: cuándo fue, qué se pedía y qué
-- contestó.
--
-- __El instante abre la línea y va en la forma de 'isoInstant'__, la misma que emite
-- la cabecera @X-Data-Fetched-At@: log y respuesta se cruzan sin convertir.
--
-- __Recibe el instante, el status ya pelado y el texto de la excepción, no la
-- excepción__, y eso es lo que la deja al alcance de la suite: fabricar un no-2xx
-- de @req@ exige armar una respuesta de @http-client@ entera. Pelarlo es de
-- 'Outcome.httpStatusOf', que es donde vive la medición de su forma.
--
-- __Sin status se sirve el texto de la excepción tal cual.__ Ahí caben la conexión
-- rechazada, el techo vencido y un @200@ con otra forma, y ninguna de las tres tiene
-- un número que las nombre; el texto de la excepción sí las distingue.
--
-- __El @429@ es el único que se nombra__, porque su número no dice qué hacer: no es
-- la red ni el servicio caído, es que se preguntó de más. Los demás se sirven a
-- secas, que para eso son códigos conocidos.
fetchFailure :: UTCTime -> Text -> Maybe Int -> Text -> Text
fetchFailure at what status detail =
  isoInstant at <> " [live] " <> what <> ": " <> maybe detail describe status
  where
    describe 429  = "HTTP 429, límite de peticiones de la fuente"
    describe code = "HTTP " <> T.pack (show code)

-- | Formatea segundos de vuelta a @"M:SS.mmm"@ (p. ej. @89.345 → "1:29.345"@).
formatLap :: Double -> Text
formatLap secs =
  let m = floor (secs / 60) :: Int
      s = secs - fromIntegral (m * 60)
   in T.pack (printf "%d:%06.3f" m s)

-- | Ensambla la tabla de live timing uniendo por @driver_number@ y ordenando
-- por posición. Un piloto sin posición conocida se omite. El líder muestra
-- @"LEADER"@ como gap y @"-"@ como intervalo.
--
-- Cruza __cinco__ respuestas, y es la función que más cruza del repo. La unidad
-- de la fila es el piloto de @\/drivers@: se itera sobre la parrilla y se busca
-- en las otras cuatro, así que una muestra de un coche que no está en la
-- parrilla no aparece.
--
-- __La omisión por falta de posición no la alcanza el dato de hoy.__ Medido el
-- 2026-08-27 sobre la sesión 11353: @\/position@ publica los 22 coches de la
-- parrilla, los 6 abandonos incluidos y con posición (el coche 3, con 0 vueltas,
-- sale en P22). O sea que esta rama solo la ejercita el fixture, igual que la del
-- @compound@ nulo de 'Handler.OpenF1.Helper.Of1Stint'. Vive para la sesión __en
-- curso__, donde un coche puede no tener posición publicada todavía.
--
-- @\/session_result@ es la única de las cinco cuya ausencia __no__ pierde filas:
-- un piloto que no aparezca en ella entra como 'Running'. Es degradado parcial a
-- propósito —la tabla sin marcas sigue siendo la tabla—, y no lo elige esta
-- función sino el default de 'Of1Result'.
--
-- __@\/intervals@ vacía no vacía las columnas:__ cuando no trae nada, el gap y el
-- intervalo salen de 'classificationGaps' en vez de perderse. La condición es la
-- lista y no el tipo de sesión, así que no hace falta averiguarlo.
assembleRows
  :: [Of1Driver]
  -> [Of1Position]
  -> [Of1Interval]
  -> [Of1Lap]
  -> [Of1Result]
  -> [LiveTimingRow]
assembleRows drivers positions intervals laps results =
  sortOn ltPosition (mapMaybe row drivers)
  where
    posByDrv = latestByDriver opNumber opDate positions
    intByDrv = latestByDriver oiNumber oiDate intervals
    timedLaps = filter (maybe False (> 0) . olDuration) laps
    lapByDrv  = latestByDriver olNumber olLapNum timedLaps

    derived = classificationGaps results

    -- El gap y el intervalo de un piloto, de la fuente que haya. Se elige una sola
    -- vez para toda la tabla, para que dos filas no puedan salir de fuentes
    -- distintas.
    gapsFor n
      | null intervals = lookup n derived
      | otherwise =
          (\i -> (oiGap i, oiInterval i)) <$> find ((== n) . oiNumber) intByDrv

    row d = do
      p <- find ((== odNumber d) . opNumber) posByDrv
      let mg  = gapsFor (odNumber d)
          ml  = find ((== odNumber d) . olNumber) lapByDrv
          mr  = find ((== odNumber d) . orNumber) results
          pos = opPosition p
          gap
            | pos == 1  = "LEADER"
            | otherwise = maybe "-" fst mg
          intv
            | pos == 1  = "-"
            | otherwise = maybe "-" snd mg
          lastLap = maybe "-" (formatLap . fromMaybe 0 . olDuration) ml
          bestLap = case mapMaybe olDuration (filter ((== odNumber d) . olNumber) timedLaps) of
            [] -> "-"
            ds -> formatLap (minimum ds)
      pure
        LiveTimingRow
          { ltPosition = pos
          , ltCar      = T.pack (show (odNumber d))
          , ltDriver   = odAcronym d
          , ltTeam     = odTeam d
          , ltGap      = gap
          , ltInterval = intv
          , ltLastLap  = lastLap
          , ltStatus   = maybe Running statusOf mr
          , ltBestLap  = bestLap
          , ltPartBestLap = ""
          , ltPartBests   = []
          , ltKnockedOut  = False
          , ltCutoff      = False
          , ltLastSectors = []
          , ltBestSectors = []
          , ltPartBestSectors = []
          , ltSectorMarks = []
          , ltSectorBests = []
          }

-- | Una sesión de la lista de un año de OpenF1 (@\/sessions?year=@): su clave, si se
-- canceló y la sesión misma.
data Of1Listed = Of1Listed
  { lsKey       :: Int   -- ^ @session_key@.
  , lsCancelled :: Bool  -- ^ @is_cancelled@; ausente, no cancelada.
  , lsSession   :: Of1Session
  }
  deriving (Eq, Show)

instance FromJSON Of1Listed where
  parseJSON v = withObject "Of1Listed" listed v
    where
      listed o =
        Of1Listed
          <$> o .: "session_key"
          <*> o .:? "is_cancelled" .!= False
          <*> parseJSON v

-- | Lo que da @\/fastf1\/stints@: si la sesión llegó entera y sus stints, con la forma
-- de OpenF1 @\/stints@.
data FastF1Stints = FastF1Stints
  { fsComplete :: Bool
  , fsStints   :: [Of1Stint]
  }
  deriving (Eq, Show)

instance FromJSON FastF1Stints where
  parseJSON = withObject "FastF1Stints" $ \o ->
    FastF1Stints <$> o .: "complete" <*> o .: "stints"

-- | Lo que da @\/fastf1\/race-control@: el inicio de la sesión en UTC sin zona, su
-- serie de estados y todos sus avisos, sin filtrar.
data FastF1RaceControl = FastF1RaceControl
  { prcStart    :: Text
  , prcStatuses :: [FeedStatus]
  , prcMessages :: [FeedRaceControl]
  }
  deriving (Eq, Show)

instance FromJSON FastF1RaceControl where
  parseJSON = withObject "FastF1RaceControl" $ \o ->
    FastF1RaceControl <$> o .: "start" <*> o .: "statuses" <*> o .: "messages"

-- | Los avisos de una sesión pasada, con la misma ventana que los del directo
-- ('raceControlWithin'). Un inicio que no se lee no deja pasar ninguno.
pastRaceControl :: FastF1RaceControl -> [RaceControl]
pastRaceControl p =
  raceControlWithin (parseNaiveInstant (prcStart p)) (prcStatuses p) (prcMessages p)

-- | Lo que da @\/fastf1\/weather@: una muestra por minuto, cada una con su hora en UTC
-- sin zona.
newtype FastF1Weather = FastF1Weather {fwtSamples :: [FastF1WeatherSample]}
  deriving (Eq, Show)

instance FromJSON FastF1Weather where
  parseJSON = withObject "FastF1Weather" $ \o -> FastF1Weather <$> o .: "samples"

data FastF1WeatherSample = FastF1WeatherSample
  { fwsUtc     :: Text  -- ^ @\"2026-11-27T16:45:28\"@.
  , fwsReading :: WeatherReading
  }
  deriving (Eq, Show)

instance FromJSON FastF1WeatherSample where
  parseJSON v = withObject "FastF1WeatherSample" (\o ->
    FastF1WeatherSample <$> o .: "utc" <*> (feedReading <$> parseJSON v)) v

-- | El tiempo de una sesión pasada, en el orden en que llega. Una muestra cuya hora no
-- se lee no sale.
pastWeather :: FastF1Weather -> [Weather]
pastWeather = mapMaybe sampleOf . fwtSamples
  where
    sampleOf s = (\at -> Weather (posixSecond at) (fwsReading s)) <$> parseNaiveInstant (fwsUtc s)

-- | Los stints de una sesión pasada (2026-11-14 (a)) a partir de lo que contestó
-- FastF1 ('Nothing', no contestó), y si valen para guardarse: solo los de una sesión
-- entera. Cortada, salen los que hay; sin respuesta, ninguno.
pastStints :: Maybe FastF1Stints -> ([Of1Stint], Bool)
pastStints fast = (maybe [] fsStints fast, maybe False fsComplete fast)

-- | Un piloto de OpenF1 @\/drivers@ con el tipo de @common@; 'entryDriverOf1' lo devuelve.
driverEntryOf :: Of1Driver -> DriverEntry
driverEntryOf d =
  MkDriverEntry {deNumber = T.pack (show (odNumber d)), deCode = odAcronym d, deTeam = odTeam d}

entryDriverOf1 :: DriverEntry -> Maybe Of1Driver
entryDriverOf1 d = (\n -> Of1Driver n (deCode d) (deTeam d)) <$> carNumber (deNumber d)

-- | Lo que da @\/fastf1\/session@: el nombre del gran premio y el de la sesión, y si su
-- estado llegó al final del archivo («Finalised» o «Ends»).
data FastF1Session = FastF1Session
  { fiMeeting  :: Text
  , fiName     :: Text
  , fiFinished :: Bool
  }
  deriving (Eq, Show)

instance FromJSON FastF1Session where
  parseJSON = withObject "FastF1Session" $ \o ->
    FastF1Session <$> o .: "meeting" <*> o .: "name" <*> o .: "finished"

-- | La sesión que nombra una clave con lo que dijo FastF1 (2026-11-14 (g) y (h)): el tipo
-- por el código de la clave ('sessionTypeOf'), el nombre y el gran premio del
-- microservicio, y «Finalizada» deducida de 'fiFinished'; sin eso, sin estado.
fastf1Session :: SessionKey -> FastF1Session -> SessionInfo
fastf1Session key info =
  SessionInfo
    { siType    = sessionTypeOf (skCode key)
    , siName    = fiName info
    , siMeeting = fiMeeting info
    , siCircuit = Nothing
    , siGmtOffset = Nothing
    , siState   = if fiFinished info then Just (StateReading SessionFinalised Derived) else Nothing
    , siLaps    = Nothing
    , siClock   = Nothing
    , siPart    = Nothing
    , siTrack   = Nothing
    , siCountdown = Nothing
    , siStart   = Nothing
    , siEntries = []
    , siCutOffTime = Nothing
    }

-- | La sesión y las filas de la tabla de FastF1 de una sesión pasada: la sesión de
-- 'fastf1Session' y las filas de 'assembleRows' con la posición por el orden de la
-- clasificación ('orderedPositions') y sin intervalos. En una clasificación, además,
-- sus partes ('withParts').
fastf1Table :: SessionKey -> FastF1Session -> [Of1Driver] -> [Of1Result] -> [Of1Lap]
            -> (SessionInfo, [LiveTimingRow])
fastf1Table key info drivers results laps =
  withParts results (fastf1Session key info)
    (assembleRows drivers (orderedPositions results) [] laps results)

-- | Lo que la tabla final del feed da de una clasificación, sacado de 'orParts': la
-- última parte en 'siPart'; en 'siEntries', los @n@ coches de la clasificación, los
-- 10 de la última parte y entre medias @n - (n - 10) \`div\` 2@ (@[22, 16, 10]@,
-- @[20, 15, 10]@); y en 'siCutOffTime', el 107 % de la mejor de la primera parte,
-- truncado al milésimo. Por fila, la mejor de cada parte ('ltPartBests', @"-"@ sin
-- tiempo), la de la última ('ltPartBestLap'), si cayó antes
-- ('Common.Types.knockedOutIn' por su posición) y si no tiene vuelta de la primera
-- parte dentro del 107 % ('ltCutoff').
--
-- Sin partes en ningún resultado, o con menos de tres, o con 10 coches o menos, la
-- sesión y las filas salen como entran.
withParts :: [Of1Result] -> SessionInfo -> [LiveTimingRow] -> (SessionInfo, [LiveTimingRow])
withParts results s rows
  | parts /= 3 || cars <= 10 = (s, rows)
  | otherwise                = (session, map row rows)
  where
    parts = maximum (0 : map (length . orParts) results)
    cars = length results
    session = s { siPart       = Just parts
                , siEntries    = [cars, cars - (cars - 10) `div` 2, 10]
                , siCutOffTime = formatLap <$> cutoff }
    firstOf = join . listToMaybe
    cutoff = (\best -> fromIntegral (floor (best * 1.07 * 1000 + 1e-6) :: Int) / 1000)
               . minimum <$> nonEmpty (mapMaybe (firstOf . orParts) results)
    row r =
      let times = take parts (maybe [] orParts (find ((== ltCar r) . T.pack . show . orNumber) results)
                              <> repeat Nothing)
          shown = map (maybe "-" formatLap) times
      in r { ltPartBests   = shown
           , ltPartBestLap = last ("-" : shown)
           , ltKnockedOut  = isJust (knockedOutIn session (ltPosition r))
           , ltCutoff      = case (firstOf times, cutoff) of
               (Just lap, Just limit) -> lap > limit
               _                      -> True }

-- | El tipo de sesión tal como lo nombra el feed, por el código de la clave.
sessionTypeOf :: SessionCode -> Text
sessionTypeOf code = case code of
  Race             -> "Race"
  Sprint           -> "Race"
  Qualifying       -> "Qualifying"
  SprintQualifying -> "Qualifying"
  _                -> "Practice"

-- | Una vuelta de @\/fastf1\/laps@: el número de coche (texto), la vuelta y el tiempo
-- (@M:SS.mmm@, o vacío si no está cronometrada).
data FastF1Lap = FastF1Lap
  { flNumber :: Text
  , flLap    :: Int
  , flTime   :: Text
  }
  deriving (Eq, Show)

instance FromJSON FastF1Lap where
  parseJSON = withObject "FastF1Lap" $ \o ->
    FastF1Lap <$> o .: "leNumber" <*> o .: "leLap" <*> o .:? "leTime" .!= ""

-- | La vuelta de FastF1 con la forma de OpenF1 @\/laps@; 'Nothing' si el coche no es un
-- número. Sin tiempo, 'olDuration' en 'Nothing', como una vuelta de boxes de OpenF1.
fastf1Lap :: FastF1Lap -> Maybe Of1Lap
fastf1Lap l = do
  n <- carNumber (flNumber l)
  pure (Of1Lap n (flLap l) (lapSeconds (flTime l)))

-- | Un coche de @\/fastf1\/drivers@ con la forma de OpenF1 @\/drivers@; 'Nothing' si el
-- número no es un número.
rawDriverOf1 :: RawDriver -> Maybe Of1Driver
rawDriverOf1 d = (\n -> Of1Driver n (rdCode d) (rdTeam d)) <$> carNumber (rdNumber d)

carNumber :: Text -> Maybe Int
carNumber t = case decimal (T.strip t) of
  Right (n, rest) | T.null rest -> Just n
  _                             -> Nothing

-- | Las posiciones que 'assembleRows' necesita, por el orden de la clasificación de
-- @\/fastf1\/results@ (que ya viene ordenada): el primero de la lista es el 1.
orderedPositions :: [Of1Result] -> [Of1Position]
orderedPositions results =
  [Of1Position (orNumber r) p "" | (p, r) <- zip [1 ..] results]
