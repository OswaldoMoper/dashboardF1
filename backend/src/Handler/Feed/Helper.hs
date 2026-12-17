-- | Cliente del feed oficial — forma del dato en el cable (lógica pura).
--
-- El feed publica deltas por topic y acumularlos es trabajo del microservicio, que
-- entrega la tabla ya armada: el mapeo de negocio —el líder con @\"LEADER\"@, el
-- abandono, el coche sin posición que se omite— vive allí y es el mismo que hace
-- 'Handler.Live.Helper.assembleRows', para que la tabla no diga dos cosas distintas
-- según de dónde venga.
--
-- __Por eso este tipo se parece a 'Common.Types.LiveTimingRow' y aun así no es
-- él.__ Decodificar directamente al DTO lo convertiría en contrato de cable: darle
-- un campo nuevo rompería el decode entero mientras el otro extremo no lo emitiera,
-- y un decode roto es un fallo del feed — o sea, la tabla servida desde la cache
-- justo cuando hay sesión en marcha. Con un tipo propio, quién puede faltar lo
-- decide esta instancia.
module Handler.Feed.Helper
  ( FeedLive (..)
  , FeedRow (..)
  , FeedSession (..)
  , FeedFlag (..)
  , FeedNotice (..)
  , FeedTrack (..)
  , FeedRaceControl (..)
  , FeedStatus (..)
  , FeedWeather (..)
  , FeedRadio (..)
  ) where

import           Common.Types   (SectorMark, TyreStint)
import           Common.Weather (WeatherReading (..))
import           Data.Aeson     (FromJSON (..), withObject, (.!=), (.:),
                                 (.:?))
import           Data.Text      (Text)

-- | Lo que @GET \/fastf1\/live@ entrega: la tabla y de qué sesión es.
--
-- __Las filas son obligatorias y la sesión no__, y la asimetría no es un descuido.
-- Una respuesta sin filas es una respuesta legítima —significa que no hay sesión
-- rodando, y es lo que manda a 'Handler.Live.Context' a servir lo guardado—, mientras
-- que una respuesta sin el campo entero es un contrato roto, y un contrato roto
-- tiene que llegar como fallo para que la escalera sirva desde la cache en vez de
-- confundirlo con «no hay sesión».
--
-- __'flSession' 'Nothing' es «el feed no anunció sesión»__, que no es lo mismo que
-- anunciarla con los campos vacíos: aquello lo representa un 'FeedSession' con sus
-- defaults. Las dos mitades salen de la misma foto del feed, así que hablan del
-- mismo instante.
data FeedLive = FeedLive
  { flSession :: Maybe FeedSession
  , flRows    :: [FeedRow]
  , flStints  :: [TyreStint]
    -- ^ Los de la misma foto, ya con la forma del DTO: sin la clave, ninguno; un
    -- stint que no decodifique hace fallar la respuesta entera.
  }
  deriving (Eq, Show)

instance FromJSON FeedLive where
  parseJSON = withObject "FeedLive" $ \o ->
    FeedLive
      <$> o .:? "session"
      <*> o .:  "rows"
      <*> o .:? "stints" .!= []

-- | Una fila de la tabla que sirve el microservicio.
--
-- __Solo la posición y el piloto son obligatorios.__ Sin posición no hay fila que
-- ordenar, que es el criterio que ya aplican 'Handler.Live.Helper.assembleRows' y el
-- propio microservicio; sin piloto la fila no identifica a nadie. Lo demás degrada a
-- vacío y el estado a @\"Running\"@, con el mismo argumento que el default de
-- 'Handler.Live.Helper.Of1Result': una tabla sin marcas sigue siendo la tabla, y
-- perderla entera por una celda es peor que enseñarla incompleta.
--
-- 'frStatus' viaja como texto y no como 'Common.Types.DriverStatus' por lo mismo: un
-- valor que no se reconozca tiene que poder degradar, y eso lo decide el mapeo
-- ('Handler.Live.Helper.feedRows'), no el decode.
data FeedRow = FeedRow
  { frPosition    :: Int
  , frCar         :: Text  -- ^ Número de coche; vacío si el microservicio no lo trae.
  , frDriver      :: Text
  , frTeam        :: Text
  , frGap         :: Text
  , frInterval    :: Text
  , frLastLap     :: Text
  , frStatus      :: Text
  , frBestLap     :: Text
  , frPartBestLap :: Text
  , frPartBests   :: [Text]
    -- ^ La mejor de cada parte de una clasificación, en orden, @\"-\"@ en la que no
    -- tiene vuelta. Vacía fuera de clasificación.
  , frKnockedOut  :: Bool  -- ^ Eliminado en una parte anterior de la clasificación.
  , frCutoff      :: Bool
    -- ^ Sin tiempo dentro del 107 %. __No es la zona de eliminación__ (medido el
    -- 2026-10-03): al empezar la Q1 lo llevan los veintidós.
  , frLastSectors :: [Text]
    -- ^ Los tres sectores de 'frLastLap' tal como llegan, @\"-\"@ en el hueco y vacía
    -- si el feed no los trae. __Sin comprobar que sumen la vuelta.__
  , frSectorMarks :: [SectorMark]  -- ^ Los tres sectores con sus marcas; vacía si el feed no los trae.
  , frSectorBests :: [Text]        -- ^ El mejor de cada sector del piloto; vacía si el feed no los trae.
  }
  deriving (Eq, Show)

instance FromJSON FeedRow where
  parseJSON = withObject "FeedRow" $ \o ->
    FeedRow
      <$> o .:  "ltPosition"
      <*> o .:? "ltCar"      .!= ""
      <*> o .:  "ltDriver"
      <*> o .:? "ltTeam"     .!= ""
      <*> o .:? "ltGap"      .!= ""
      <*> o .:? "ltInterval" .!= ""
      <*> o .:? "ltLastLap"  .!= ""
      <*> o .:? "ltStatus"   .!= "Running"
      <*> o .:? "ltBestLap"  .!= ""
      <*> o .:? "ltPartBestLap" .!= ""
      <*> o .:? "ltPartBests"   .!= []
      <*> o .:? "ltKnockedOut"  .!= False
      <*> o .:? "ltCutoff"      .!= False
      <*> o .:? "ltLastSectors" .!= []
      <*> o .:? "ltSectorMarks" .!= []
      <*> o .:? "ltSectorBests" .!= []

-- | Qué sesión anuncia el feed, tal como el microservicio la entrega.
--
-- __Nada es obligatorio__, al contrario que en 'FeedRow'. Allí la posición y el
-- piloto lo son porque sin ellos la fila no ordena ni identifica; aquí no hay un
-- campo del que dependan los demás, y una sesión a medias sigue diciendo algo. El
-- criterio es el mismo de siempre: perder la tabla entera por una celda es peor que
-- enseñarla incompleta.
--
-- __El reloj viaja crudo y en tres campos, no resuelto__, porque quien lo resuelve
-- necesita saber cuándo se está sirviendo, y eso no lo sabe el microservicio ni el
-- decode: lo hace 'Handler.Live.Helper.sessionClock' con el instante en la mano.
--
-- __'fsClockRunning' ausente es 'False'__, o sea «no corre» (decidido el
-- 2026-09-14). Es el valor que el feed emitió en los dos únicos mensajes medidos
-- que llegaron sin él, los dos al arrancar un segmento con el reloj todavía parado;
-- y su modo de fallo —un reloj que no se mueve— se ve antes que el contrario, que
-- sería un número descontando de un valor congelado.
data FeedSession = FeedSession
  { fsType           :: Text
  , fsName           :: Text
  , fsMeeting        :: Text
  , fsCircuit        :: Maybe Text
  , fsState          :: Text
  , fsCurrentLap     :: Maybe Int
  , fsTotalLaps      :: Maybe Int
  , fsClockUtc       :: Maybe Text  -- ^ Instante en que el feed publicó el reloj, ISO 8601.
  , fsClockRemaining :: Maybe Text  -- ^ Lo que quedaba entonces, @\"HH:MM:SS\"@.
  , fsClockRunning   :: Bool        -- ^ Si descontaba desde ese instante.
  , fsStartDate      :: Maybe Text  -- ^ Inicio previsto, en hora local del circuito y sin zona.
  , fsGmtOffset      :: Maybe Text  -- ^ Desfase del circuito: @\"08:00:00\"@, @\"-04:00:00\"@.
  , fsFlags          :: [FeedFlag]  -- ^ Los avisos de bandera de control de carrera.
  , fsNotices        :: [FeedNotice]  -- ^ Los demás avisos de control de carrera.
  , fsPart           :: Maybe Int
    -- ^ La parte de una clasificación: @0@ antes de empezar, después @1@ a @3@.
    -- 'Nothing' fuera de clasificación.
  , fsEntries        :: [Int]
    -- ^ Cuántos entran en cada parte, en orden (@[22, 16, 10]@). Vacía fuera de
    -- clasificación.
  , fsCutOffTime     :: Maybe Text
    -- ^ El tiempo del 107 % (@\"1:45.800\"@), desde que alguien marca vuelta en la
    -- primera parte. __En las siguientes sigue llegando el último__ (medido en
    -- Malasia): quien lo enseñe mira 'fsPart'.
  , fsTrack          :: Maybe FeedTrack  -- ^ El estado de la pista; 'Nothing' sin el tema.
  , fsTopicStatus    :: Maybe Text
    -- ^ El topic @SessionStatus@ tal como llega (@\"Aborted\"@, @\"Inactive\"@…), que no
    -- es 'fsState': cicla por parte. Su valor de ese momento, __sin hora__; 'Nothing'
    -- sin el tema.
  , fsRaceControl    :: [FeedRaceControl]
    -- ^ Todos los avisos de control de carrera, en el orden en que llegan. Trae los de
    -- 'fsFlags' y los de 'fsNotices', y como ellos, también los de la sesión anterior.
  , fsStatusSeries   :: [FeedStatus]
    -- ^ Cada cambio de estado con su hora, en el orden en que llegan; trae los de la
    -- sesión anterior hasta que el feed vacía la serie al empezar la nueva.
  , fsWeather        :: Maybe FeedWeather
    -- ^ El último tiempo que publicó el feed, __sin hora__; 'Nothing' sin el tema.
  , fsRadio          :: [FeedRadio]
    -- ^ Todas las radios de equipo, en el orden en que llegan; como 'fsRaceControl',
    -- también las de la sesión anterior.
  }
  deriving (Eq, Show)

instance FromJSON FeedSession where
  parseJSON = withObject "FeedSession" $ \o ->
    FeedSession
      <$> o .:? "siType"           .!= ""
      <*> o .:? "siName"           .!= ""
      <*> o .:? "siMeeting"        .!= ""
      <*> o .:? "siCircuit"
      <*> o .:? "siState"          .!= ""
      <*> o .:? "siCurrentLap"
      <*> o .:? "siTotalLaps"
      <*> o .:? "siClockUtc"
      <*> o .:? "siClockRemaining"
      <*> o .:? "siClockRunning"   .!= False
      <*> o .:? "siStartDate"
      <*> o .:? "siGmtOffset"
      <*> o .:? "siFlags"          .!= []
      <*> o .:? "siNotices"        .!= []
      <*> o .:? "siPart"
      <*> o .:? "siEntries"        .!= []
      <*> o .:? "siCutOffTime"
      <*> o .:? "siTrack"
      <*> o .:? "siTopicStatus"
      <*> o .:? "siRaceControl"    .!= []
      <*> o .:? "siStatusSeries"   .!= []
      <*> o .:? "siWeather"
      <*> o .:? "siRadio"          .!= []

-- | Un aviso de bandera de control de carrera, tal como llega.
--
-- __Trae los de toda la foto, también los de la sesión anterior__: el feed no vacía
-- la lista hasta el primer aviso de la sesión nueva. Quién cuenta lo decide
-- 'Handler.Live.Helper.feedSession'.
data FeedFlag = FeedFlag
  { ffUtc   :: Text  -- ^ En UTC y sin zona: @\"2026-10-03T09:00:00\"@.
  , ffFlag  :: Text  -- ^ @\"CHEQUERED\"@, @\"GREEN\"@, @\"RED\"@, @\"YELLOW\"@…
  , ffScope :: Text  -- ^ @\"Track\"@ para toda la pista; @\"Sector\"@ para uno.
  }
  deriving (Eq, Show)

instance FromJSON FeedFlag where
  parseJSON = withObject "FeedFlag" $ \o ->
    FeedFlag
      <$> o .:? "utc"   .!= ""
      <*> o .:? "flag"  .!= ""
      <*> o .:? "scope" .!= ""

-- | Un aviso de control de carrera que no es de bandera, tal como llega.
--
-- __Trae también los de la sesión anterior__, como 'FeedFlag'. Los que anuncian una
-- hora la escriben en hora local del circuito: @\"RACE WILL START AT 16:33\"@.
data FeedNotice = FeedNotice
  { fnUtc      :: Text  -- ^ En UTC y sin zona, como 'ffUtc'.
  , fnCategory :: Text  -- ^ @\"Other\"@ o @\"SafetyCar\"@ en lo grabado.
  , fnMessage  :: Text
  }
  deriving (Eq, Show)

instance FromJSON FeedNotice where
  parseJSON = withObject "FeedNotice" $ \o ->
    FeedNotice
      <$> o .:? "utc"      .!= ""
      <*> o .:? "category" .!= ""
      <*> o .:? "message"  .!= ""

-- | El estado de la pista, tal como llega. __Puede volver a @AllClear@ con la sesión
-- todavía parada por una roja__ (medido en la P3 de Malasia).
data FeedTrack = FeedTrack
  { ftStatus  :: Text  -- ^ El código: @\"1\"@ a @\"7\"@.
  , ftMessage :: Text  -- ^ @\"AllClear\"@, @\"Yellow\"@, @\"SCDeployed\"@, @\"Red\"@…
  }
  deriving (Eq, Show)

instance FromJSON FeedTrack where
  parseJSON = withObject "FeedTrack" $ \o ->
    FeedTrack
      <$> o .:? "status"  .!= ""
      <*> o .:? "message" .!= ""

-- | Un aviso de control de carrera con todos sus campos, tal como llega. Lo que no
-- trae, vacío o 'Nothing'.
data FeedRaceControl = FeedRaceControl
  { frcUtc      :: Text  -- ^ En UTC y sin zona, como 'ffUtc'.
  , frcCategory :: Text
  , frcMessage  :: Text
  , frcFlag     :: Text
  , frcScope    :: Text
  , frcSector   :: Maybe Int
  , frcCar      :: Text
  , frcLap      :: Maybe Int
  , frcStatus   :: Text
  , frcMode     :: Text
  }
  deriving (Eq, Show)

instance FromJSON FeedRaceControl where
  parseJSON = withObject "FeedRaceControl" $ \o ->
    FeedRaceControl
      <$> o .:? "utc"      .!= ""
      <*> o .:? "category" .!= ""
      <*> o .:? "message"  .!= ""
      <*> o .:? "flag"     .!= ""
      <*> o .:? "scope"    .!= ""
      <*> o .:? "sector"
      <*> o .:? "car"      .!= ""
      <*> o .:? "lap"
      <*> o .:? "status"   .!= ""
      <*> o .:? "mode"     .!= ""

-- | Un cambio de estado de la sesión con su hora, tal como llega.
data FeedStatus = FeedStatus
  { fstUtc    :: Text  -- ^ En UTC, __con__ zona: @\"2026-11-27T18:21:51.878Z\"@.
  , fstStatus :: Text  -- ^ @\"Started\"@, @\"Finished\"@, @\"Finalised\"@, @\"Ends\"@…
  }
  deriving (Eq, Show)

instance FromJSON FeedStatus where
  parseJSON = withObject "FeedStatus" $ \o ->
    FeedStatus
      <$> o .:? "utc"    .!= ""
      <*> o .:? "status" .!= ""

-- | Una radio de equipo, tal como llega. Lo que no trae, vacío.
data FeedRadio = FeedRadio
  { frdUtc :: Text  -- ^ En UTC y sin zona, como 'ffUtc'.
  , frdCar :: Text  -- ^ El número de coche.
  , frdUrl :: Text  -- ^ La dirección del audio; vacía si el feed no dio con qué formarla.
  }
  deriving (Eq, Show)

instance FromJSON FeedRadio where
  parseJSON = withObject "FeedRadio" $ \o ->
    FeedRadio
      <$> o .:? "utc" .!= ""
      <*> o .:? "car" .!= ""
      <*> o .:? "url" .!= ""

-- | Una lectura del tiempo con las claves del microservicio (@air_temp@, @track_temp@,
-- @humidity@, @pressure@, @wind_speed@, @wind_direction@, @rainfall@), las mismas en el
-- directo y en una sesión pasada. Lo que falta o es @null@, 'Nothing'.
newtype FeedWeather = FeedWeather {feedReading :: WeatherReading}
  deriving (Eq, Show)

instance FromJSON FeedWeather where
  parseJSON = withObject "FeedWeather" $ \o ->
    fmap FeedWeather $
      WeatherReading
        <$> o .:? "air_temp"
        <*> o .:? "track_temp"
        <*> o .:? "humidity"
        <*> o .:? "pressure"
        <*> o .:? "wind_speed"
        <*> o .:? "wind_direction"
        <*> o .:? "rainfall"
