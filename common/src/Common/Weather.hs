-- | El tiempo de la pista de una sesión, como lo sirve el backend al widget: una muestra
-- por minuto, cada una con su hora.
module Common.Weather
  ( Weather (..)
  , WeatherReading (..)
  ) where

import           Data.Aeson   (FromJSON, ToJSON)
import           GHC.Generics (Generic)

-- | Lo que mide la estación del circuito. Lo que la fuente no trae, o no es un número,
-- va 'Nothing'.
data WeatherReading = WeatherReading
  { wrAirTemp       :: Maybe Double -- ^ °C.
  , wrTrackTemp     :: Maybe Double -- ^ °C.
  , wrHumidity      :: Maybe Double -- ^ %.
  , wrPressure      :: Maybe Double -- ^ mbar.
  , wrWindSpeed     :: Maybe Double -- ^ m/s.
  , wrWindDirection :: Maybe Int    -- ^ Grados, de 0 a 359.
  , wrRainfall      :: Maybe Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON WeatherReading
instance FromJSON WeatherReading

-- | Una muestra: la lectura y su hora.
data Weather = Weather
  { weAt      :: Int
    -- ^ En segundos desde 1970 (UTC). En una sesión pasada, cuándo se midió; en el
    -- directo, cuándo la trajo la foto del feed: va por detrás de la medición lo que
    -- tarda en bajarse una foto nueva (el reloj del backend baja una cada ~20 s) más lo
    -- que tarda la foto (hasta 30 s).
  , weReading :: WeatherReading
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Weather
instance FromJSON Weather
