-- | Lo puro de 'Widgets.Radio': qué enseña la tarjeta de lo que le llega y quién es cada
-- coche.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo, y un import de Reflex aquí lo deja sin compilar.
module Widgets.Radio.Helper
  ( RadioView (..)
  , RadioRow (..)
  , CarDrivers
  , carDrivers
  , radioViewOf
  ) where

import           Common.Radio           (RadioMessage (..), shownRadio)
import           Common.Shown           (radioHeldLabel)
import           Common.Types           (LiveTimingRow (..))
import           Data.Map.Strict        (Map)
import qualified Data.Map.Strict        as Map
import           Data.Text              (Text)
import           Widgets.Fetched.Helper (Fetched (..), heldFor)

-- | Las siglas y el equipo de cada número de coche.
type CarDrivers = Map Text (Text, Text)

-- | Una fila de la tarjeta.
data RadioRow = RadioRow
  { rrAt     :: Int   -- ^ Segundos desde 1970 (UTC).
  , rrDriver :: Text  -- ^ Las siglas; el número de coche si la tabla no lo trae.
  , rrTeam   :: Text  -- ^ Vacío si la tabla no trae el coche.
  , rrUrl    :: Text  -- ^ Vacía si no hay audio que oír.
  }
  deriving (Eq, Show)

-- | Qué enseña la tarjeta.
data RadioView
  = Loading
  | Broken
  | NoMessages            -- ^ La sesión no tiene ninguno hasta el corte.
  | Waiting Text          -- ^ Con diferido, mientras la página no tiene historia ni nada hasta el corte.
  | Messages [RadioRow]   -- ^ Lo más nuevo arriba ('Common.Radio.shownRadio').
  deriving (Eq, Show)

-- | Las siglas y el equipo por número de coche, de las filas de Live Timing. Las filas
-- sin número no cuentan.
carDrivers :: [LiveTimingRow] -> CarDrivers
carDrivers rows = Map.fromList [ (ltCar r, (ltDriver r, ltTeam r)) | r <- rows, ltCar r /= "" ]

-- | Lo que se enseña con ese corte ('Widgets.Fetched.Helper.delayCutoff') de lo que llegó
-- de @GET \/api\/radio@ (en el orden del backend), con los pilotos de @cars@. @wait@ es el
-- aviso de la espera del diferido: con él, lo que sería 'NoMessages' es 'Waiting'; sin él,
-- si hay radios que el corte aún no alcanza, es 'Waiting' con lo que faltan.
radioViewOf :: CarDrivers -> Maybe Int -> Maybe Text -> Fetched [RadioMessage] -> RadioView
radioViewOf _ _ _ Pending = Loading
radioViewOf _ _ _ Failed  = Broken
radioViewOf cars cutoff wait (Got xs) = case shownRadio cutoff xs of
  [] -> case wait of
    Just w  -> Waiting w
    Nothing -> maybe NoMessages (Waiting . radioHeldLabel) (heldFor cutoff (map rmAt xs))
  ms -> Messages (map row ms)
  where
    row m =
      let (driver, team) = Map.findWithDefault (rmCar m, "") (rmCar m) cars
      in RadioRow (rmAt m) driver team (rmUrl m)
