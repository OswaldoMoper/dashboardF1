-- | Los avisos de control de carrera de una sesión, como los sirve el backend al
-- widget, qué avisos son de la sesión y cómo los ordena y filtra el widget.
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
    -- * El widget «Control de carrera»
  , MessageKind (..)
  , messageKinds
  , kindLabel
  , messageKind
  , defaultKinds
  , kindsKey
  , storedKinds
  , kindsFromStored
  , kindCounts
  , shownMessages
  , messageDriver
  , clockAt
  , circuitClock
  ) where

import           Common.Format   (ClockForm (..), formatClock)
import           Data.Aeson      (FromJSON, ToJSON)
import           Data.List       (sortOn)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Maybe      (isJust, mapMaybe)
import           Data.Ord        (Down (..))
import           Data.Set        (Set)
import qualified Data.Set        as Set
import           Data.Text       (Text)
import qualified Data.Text       as T
import           GHC.Generics    (Generic)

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

-- | El tipo con que el widget agrupa los avisos en «Tipos ▾» (2026-11-25 (f)).
data MessageKind
  = KindRace        -- ^ Salida, SC, VSC, roja, reanudación y todo lo que no es de otro tipo.
  | KindStewards    -- ^ Comisarios, incidentes, investigaciones, sanciones y bandera blanca y negra.
  | KindDeleted     -- ^ Vueltas borradas y devueltas.
  | KindBlue        -- ^ Banderas azules.
  | KindSectorFlag  -- ^ Banderas de un sector.
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Los tipos en el orden del menú.
messageKinds :: [MessageKind]
messageKinds = [minBound .. maxBound]

-- | El nombre del tipo, en la columna «Tipo» y en el menú.
kindLabel :: MessageKind -> Text
kindLabel = \case
  KindRace       -> "Carrera"
  KindStewards   -> "Comisarios"
  KindDeleted    -> "Vueltas borradas"
  KindBlue       -> "Azules"
  KindSectorFlag -> "Banderas de sector"

-- | El tipo de un aviso. Cada regla gana a las de debajo: una vuelta borrada por los
-- comisarios es 'KindDeleted', y una azul en un sector es 'KindBlue'. Una vuelta
-- devuelta (@REINSTATED@) es 'KindDeleted'; la bandera blanca y negra, 'KindStewards',
-- venga en el campo de bandera o solo como texto que empieza por @BLACK AND WHITE FLAG@.
messageKind :: RaceControl -> MessageKind
messageKind m
  | any (`T.isInfixOf` rcMessage m) ["DELETED", "REINSTATED"] = KindDeleted
  | rcFlag m == "BLUE"                                       = KindBlue
  | rcCategory m == "Flag" && isJust (rcSector m)            = KindSectorFlag
  | rcFlag m == "BLACK AND WHITE"
      || "BLACK AND WHITE FLAG" `T.isPrefixOf` rcMessage m   = KindStewards
  | any (`T.isInfixOf` rcMessage m) stewardsWords            = KindStewards
  | otherwise                                                = KindRace
  where
    stewardsWords = ["STEWARDS", "INCIDENT", "PENALTY", "INVESTIGAT"]

-- | Los tipos que se ven sin nada guardado: todos menos las banderas de sector.
defaultKinds :: Set MessageKind
defaultKinds = Set.fromList (filter (/= KindSectorFlag) messageKinds)

-- | La clave con que el navegador recuerda los tipos que se ven.
kindsKey :: Text
kindsKey = "dashboardF1.avisos.tipos"

-- | Los tipos que se ven, como se guardan: sus nombres cortos separados por comas, en
-- el orden del menú; sin ninguno, el texto vacío.
storedKinds :: Set MessageKind -> Text
storedKinds = T.intercalate "," . map shortName . Set.toAscList

-- | Lo guardado con 'storedKinds'. Sin nada guardado, 'defaultKinds'; un nombre que no
-- se conoce se ignora.
kindsFromStored :: Maybe Text -> Set MessageKind
kindsFromStored Nothing  = defaultKinds
kindsFromStored (Just t) =
  Set.fromList (mapMaybe (`lookup` byName) (filter (not . T.null) (T.splitOn "," t)))
  where
    byName = [(shortName k, k) | k <- messageKinds]

shortName :: MessageKind -> Text
shortName = \case
  KindRace       -> "carrera"
  KindStewards   -> "comisarios"
  KindDeleted    -> "borradas"
  KindBlue       -> "azules"
  KindSectorFlag -> "sector"

-- | Cuántos avisos hay de cada tipo; un tipo sin ninguno no está.
kindCounts :: [RaceControl] -> Map MessageKind Int
kindCounts = Map.fromListWith (+) . map (\m -> (messageKind m, 1))

-- | Los avisos que enseña el widget: los de esos tipos publicados hasta @cutoff@
-- (incluido; 'Nothing' es sin límite), lo más nuevo arriba. Entre dos de la misma
-- hora, arriba el que llegó después.
shownMessages :: Set MessageKind -> Maybe Int -> [RaceControl] -> [RaceControl]
shownMessages kinds cutoff =
  sortOn (Down . rcAt) . reverse . filter keep
  where
    keep m = messageKind m `Set.member` kinds && maybe True (rcAt m <=) cutoff

-- | El primero de esos pilotos (siglas, en su orden) que el texto del aviso nombra
-- entre paréntesis, como @CAR 44 (HAM) TIME 1:31.204 DELETED@.
messageDriver :: [Text] -> RaceControl -> Maybe Text
messageDriver codes m =
  case filter (\c -> ("(" <> c <> ")") `T.isInfixOf` rcMessage m) codes of
    c : _ -> Just c
    []    -> Nothing

-- | La hora del día, @HH:MM:SS@, de un instante (segundos desde 1970, UTC) visto con
-- ese desfase respecto de UTC, en segundos.
clockAt :: Int -> Int -> Text
clockAt offset at = formatClock ClockPadded ((at + offset) `mod` 86400)

-- | La hora del circuito de un aviso, o @—@ si no se sabe su desfase.
circuitClock :: Maybe Int -> Int -> Text
circuitClock offset at = maybe "—" (`clockAt` at) offset
