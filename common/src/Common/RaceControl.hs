-- | Los avisos de control de carrera de una sesión, como los sirve el backend al
-- widget, y qué avisos son de la sesión.
--
-- __Ni el feed ni FastF1 dan solo los de la sesión__: la foto del feed arrastra los de
-- la anterior y, entre sesiones, los de otras categorías, y FastF1 trae también los de
-- después del final. 'sessionMessages' es la única regla que decide cuáles cuentan, la
-- misma para una sesión en directo y para una pasada.
module Common.RaceControl
  ( RaceControl (..)
  , raceControlLead
  , inSessionWindow
  , sessionMessages
  ) where

import           Data.Aeson   (FromJSON, ToJSON)
import           Data.Text    (Text)
import           GHC.Generics (Generic)

-- | Un aviso de control de carrera, con todos sus campos. Lo que el aviso no trae va
-- vacío, o 'Nothing' en 'rcSector' y 'rcLap'.
data RaceControl = RaceControl
  { rcAt       :: Int
    -- ^ Cuándo lo publicó control de carrera, en segundos desde 1970 (UTC).
  , rcCategory :: Text   -- ^ @\"Flag\"@, @\"Other\"@, @\"SafetyCar\"@, @\"Drs\"@…
  , rcMessage  :: Text   -- ^ El texto, en inglés, tal como lo manda la F1.
  , rcFlag     :: Text   -- ^ @\"YELLOW\"@, @\"BLUE\"@, @\"CHEQUERED\"@…; vacío si no es de bandera.
  , rcScope    :: Text   -- ^ @\"Track\"@, @\"Sector\"@ o @\"Driver\"@.
  , rcSector   :: Maybe Int
  , rcCar      :: Text   -- ^ El número de coche al que se refiere, como texto.
  , rcLap      :: Maybe Int
  , rcStatus   :: Text   -- ^ @\"DEPLOYED\"@, @\"ENDING\"@, @\"ENABLED\"@…
  , rcMode     :: Text   -- ^ @\"SAFETY CAR\"@ o @\"VIRTUAL SAFETY CAR\"@.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RaceControl
instance FromJSON RaceControl

-- | Cuánto antes de la hora de inicio entran los avisos de una sesión: 30 min.
raceControlLead :: Int
raceControlLead = 30 * 60

-- | Si un instante cae en la ventana de una sesión que empieza en @start@ y, si ya
-- acabó, se dio por finalizada en @end@ (segundos desde 1970, UTC): desde
-- 'raceControlLead' antes del inicio hasta el final, __los dos bordes incluidos__.
-- Sin final, la ventana no se cierra.
inSessionWindow :: Int -> Maybe Int -> Int -> Bool
inSessionWindow start end at =
  at >= start - raceControlLead && maybe True (at <=) end

-- | Los avisos de la sesión ('inSessionWindow'), en el orden en que llegan. __Sin
-- hora de inicio, ninguno__: no hay forma de separar los de la sesión de los de la
-- anterior.
sessionMessages :: Maybe Int -> Maybe Int -> [RaceControl] -> [RaceControl]
sessionMessages Nothing      _   = const []
sessionMessages (Just start) end = filter (inSessionWindow start end . rcAt)
