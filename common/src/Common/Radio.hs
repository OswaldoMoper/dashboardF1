-- | Las radios de equipo de una sesión, como las sirve el backend, y cuáles son de la
-- sesión.
module Common.Radio
  ( RadioMessage (..)
  , sessionRadio
  , shownRadio
  ) where

import           Common.RaceControl (inSessionWindow)
import           Data.Aeson         (FromJSON, ToJSON)
import           Data.List          (sortOn)
import           Data.Ord           (Down (..))
import           Data.Text          (Text)
import           GHC.Generics       (Generic)

-- | Una radio de equipo.
data RadioMessage = RadioMessage
  { rmAt  :: Int   -- ^ Cuándo se emitió, en segundos desde 1970 (UTC).
  , rmCar :: Text  -- ^ El número de coche, como texto.
  , rmUrl :: Text  -- ^ La dirección del audio; vacía si el feed no dio con qué formarla.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RadioMessage
instance FromJSON RadioMessage

-- | Las radios de la sesión ('inSessionWindow', la misma ventana que los avisos de
-- control de carrera), en el orden en que llegan. __Sin hora de inicio, ninguna.__
sessionRadio :: Maybe Int -> Maybe Int -> [RadioMessage] -> [RadioMessage]
sessionRadio Nothing      _   = const []
sessionRadio (Just start) end = filter (inSessionWindow start end . rmAt)

-- | Las radios que enseña el widget: las publicadas hasta @cutoff@ (incluido;
-- 'Nothing' es sin límite), lo más nuevo arriba. Entre dos de la misma hora, arriba la
-- que llegó después.
shownRadio :: Maybe Int -> [RadioMessage] -> [RadioMessage]
shownRadio cutoff =
  sortOn (Down . rmAt) . reverse . filter (\m -> maybe True (rmAt m <=) cutoff)
