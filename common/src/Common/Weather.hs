-- | El tiempo de la pista de una sesión, como lo sirve el backend al widget: una muestra
-- por minuto, cada una con su hora; y qué enseña de él el widget «Tiempo» y la banda.
module Common.Weather
  ( Weather (..)
  , WeatherReading (..)
    -- * El widget «Tiempo» y la banda
  , Gauge (..)
  , gauges
  , plottedGauges
  , gaugeLabel
  , gaugeValue
  , gaugeText
  , compassPoint
  , shownGaugesKey
  , plottedGaugesKey
  , bandGaugesKey
  , carouselKey
  , pickedIndex
  , stepIndex
  , storedGauges
  , gaugesFromStored
  , jumpLimit
  , steadyReadings
  , shownReadings
  , Plot (..)
  , plots
  , plotLines
  , gaugeSeries
  , stepPoints
  , plotRange
  ) where

import           Common.Format    (formatFixed, noData)
import           Data.Aeson       (FromJSON, ToJSON)
import           Data.List        (mapAccumL, sortOn)
import           Data.Maybe       (mapMaybe)
import           Data.Set         (Set)
import qualified Data.Set         as Set
import           Data.Text        (Text)
import qualified Data.Text        as T
import           GHC.Generics     (Generic)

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

-- | Cada dato que enseña el widget (2026-11-25 (e)), en el orden de sus cifras y de
-- «Ver ▾».
data Gauge
  = GaugeAir
  | GaugeTrack
  | GaugeHumidity
  | GaugePressure
  | GaugeWind
  | GaugeRain
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Los seis, en el orden de «Ver ▾».
gauges :: [Gauge]
gauges = [minBound .. maxBound]

-- | Los que se grafican, en el orden de «Graficar ▾»: todos menos la lluvia.
plottedGauges :: [Gauge]
plottedGauges = filter (/= GaugeRain) gauges

-- | El nombre del dato, en su cifra, en los menús y junto a su línea.
gaugeLabel :: Gauge -> Text
gaugeLabel = \case
  GaugeAir      -> "Aire"
  GaugeTrack    -> "Pista"
  GaugeHumidity -> "Humedad"
  GaugePressure -> "Presión"
  GaugeWind     -> "Viento"
  GaugeRain     -> "Lluvia"

-- | El número que se grafica de una lectura (°C, %, hPa o m/s); 'Nothing' en la lluvia.
gaugeValue :: Gauge -> WeatherReading -> Maybe Double
gaugeValue = \case
  GaugeAir      -> wrAirTemp
  GaugeTrack    -> wrTrackTemp
  GaugeHumidity -> wrHumidity
  GaugePressure -> wrPressure
  GaugeWind     -> wrWindSpeed
  GaugeRain     -> const Nothing

-- | La cifra del dato con su unidad en la última de esas lecturas que lo trae:
-- @23.8 °C@, @40 %@, @783 hPa@, @1.5 m/s OSO@ (la dirección, de la misma lectura),
-- @sí@; 'noData' si ninguna lo trae.
gaugeText :: Gauge -> [Weather] -> Text
gaugeText g ws = case g of
  GaugeAir      -> number 1 " °C"
  GaugeTrack    -> number 1 " °C"
  GaugeHumidity -> number 0 " %"
  GaugePressure -> number 0 " hPa"
  GaugeWind     -> maybe noData wind (lastJust (\r -> (,) <$> wrWindSpeed r <*> pure (wrWindDirection r)))
  GaugeRain     -> maybe noData (\b -> if b then "sí" else "no") (lastJust wrRainfall)
  where
    lastJust f = case mapMaybe (f . weReading) ws of
      [] -> Nothing
      xs -> Just (last xs)
    number d unit = maybe noData (\x -> formatFixed d x <> unit) (lastJust (gaugeValue g))
    wind (speed, dir) = formatFixed 1 speed <> " m/s" <> maybe "" ((" " <>) . compassPoint) dir

-- | El punto de la rosa de 16 de esos grados, en español: @N@, @NNE@ … @NNO@.
compassPoint :: Int -> Text
compassPoint deg = points !! (((deg `mod` 360) * 2 + 22) `div` 45 `mod` 16)
  where
    points = ["N", "NNE", "NE", "ENE", "E", "ESE", "SE", "SSE", "S", "SSO", "SO", "OSO", "O", "ONO", "NO", "NNO"]

-- | Las claves con que el navegador recuerda qué datos se ven y cuáles se grafican en el
-- widget, y cuáles se ven en la banda: cada sitio, los suyos (2026-11-25 (e)).
shownGaugesKey, plottedGaugesKey, bandGaugesKey :: Text
shownGaugesKey   = "dashboardF1.tiempo.ver"
plottedGaugesKey = "dashboardF1.tiempo.graficar"
bandGaugesKey    = "dashboardF1.banda.tiempo"

-- | La clave con que el navegador recuerda la gráfica elegida cuando se ve una a la vez;
-- guarda el título de la gráfica ('plotTitle'), no su posición.
carouselKey :: Text
carouselKey = "dashboardF1.tiempo.una"

-- | El índice de la gráfica cuyo título es el guardado. Sin dato, con un texto que no es
-- título de ninguna o sin gráficas, 0.
pickedIndex :: Maybe Text -> [Plot] -> Int
pickedIndex saved ps = case saved of
  Nothing -> 0
  Just t  -> case [i | (i, p) <- zip [0 ..] ps, plotTitle p == t] of
    (i : _) -> i
    []      -> 0

-- | @stepIndex n i d@: el índice @i@ movido @d@ entre @n@ gráficas, dando la vuelta por
-- los dos extremos. Con @n <= 0@, 0.
stepIndex :: Int -> Int -> Int -> Int
stepIndex n i d
  | n <= 0    = 0
  | otherwise = (i + d) `mod` n

-- | Los datos elegidos, como se guardan: sus nombres cortos separados por comas, en el
-- orden de 'gauges'; sin ninguno, el texto vacío.
storedGauges :: Set Gauge -> Text
storedGauges = T.intercalate "," . map shortName . Set.toAscList

-- | Lo guardado con 'storedGauges', dentro de los que ofrece el menú. Sin nada guardado,
-- todos los del menú; un nombre que no se conoce, o que el menú no ofrece, se ignora.
gaugesFromStored :: [Gauge] -> Maybe Text -> Set Gauge
gaugesFromStored offered Nothing  = Set.fromList offered
gaugesFromStored offered (Just t) =
  Set.fromList [g | g <- offered, shortName g `elem` T.splitOn "," t]

shortName :: Gauge -> Text
shortName = \case
  GaugeAir      -> "aire"
  GaugeTrack    -> "pista"
  GaugeHumidity -> "humedad"
  GaugePressure -> "presion"
  GaugeWind     -> "viento"
  GaugeRain     -> "lluvia"

-- | Cuántos °C puede cambiar una temperatura de una lectura a la siguiente antes de
-- tomarse por falsa (2026-11-26 (p)).
jumpLimit :: Double
jumpLimit = 15

-- | Esas lecturas, en su orden, sin las temperaturas falsas (2026-12-02 (a)). Cada clase
-- (aire, pista) se compara con la última suya que se quedó: si se aleja más de
-- 'jumpLimit', pasa a 'Nothing', __salvo__ que la anterior de su clase se quitara y esta
-- esté a 'jumpLimit' o menos de ella; entonces se queda y es la nueva referencia. La
-- primera de cada clase siempre se queda, y una sin cifra no cambia nada. Así la gráfica
-- va de la anterior a la siguiente y la cifra se queda en la anterior.
steadyReadings :: [Weather] -> [Weather]
steadyReadings = snd . mapAccumL step ((Nothing, Nothing), (Nothing, Nothing))
  where
    step (air, track) w =
      let r                = weReading w
          (air', airX)     = settle air (wrAirTemp r)
          (track', trackX) = settle track (wrTrackTemp r)
      in ((air', track'), w {weReading = r {wrAirTemp = airX, wrTrackTemp = trackX}})
    -- El estado de cada clase: la última que se quedó y, si la anterior se quitó, esa.
    settle st Nothing = (st, Nothing)
    settle (kept, dropped) (Just x)
      | maybe True (near x) kept || maybe False (near x) dropped = ((Just x, Nothing), Just x)
      | otherwise = ((kept, Just x), Nothing)
    near a b = abs (a - b) <= jumpLimit

-- | Las lecturas que enseña el widget: las medidas hasta @cutoff@ (incluido; 'Nothing'
-- es sin límite), de la más vieja a la más nueva, pasadas por 'steadyReadings'.
shownReadings :: Maybe Int -> [Weather] -> [Weather]
shownReadings cutoff =
  steadyReadings . sortOn weAt . filter (\w -> maybe True (weAt w <=) cutoff)

-- | Una gráfica del widget: los datos de una misma unidad, con el eje del tiempo
-- compartido con las demás (2026-11-26 (p)).
data Plot = Plot
  { plotTitle  :: Text
  , plotUnit   :: Text
  , plotGauges :: [Gauge]
  }
  deriving stock (Eq, Show)

-- | Las cuatro, en su orden: Temperatura (aire y pista), Humedad, Presión y Viento.
plots :: [Plot]
plots =
  [ Plot "Temperatura" "°C"  [GaugeAir, GaugeTrack]
  , Plot "Humedad"     "%"   [GaugeHumidity]
  , Plot "Presión"     "hPa" [GaugePressure]
  , Plot "Viento"      "m/s" [GaugeWind]
  ]

-- | Las líneas de esa gráfica que se pintan con esos datos elegidos y esas lecturas: las
-- elegidas que traen al menos una cifra. Una gráfica sin ninguna no se pinta.
plotLines :: Set Gauge -> [Weather] -> Plot -> [Gauge]
plotLines chosen ws p =
  [g | g <- plotGauges p, g `Set.member` chosen, not (null (gaugeSeries g ws))]

-- | Los puntos de un dato: la hora de cada lectura que lo trae y su cifra.
gaugeSeries :: Gauge -> [Weather] -> [(Int, Double)]
gaugeSeries g = mapMaybe (\w -> (,) (weAt w) <$> gaugeValue g (weReading w))

-- | Los puntos en escalón: cada cifra, plana hasta la hora de la siguiente, y allí sube
-- o baja (2026-11-30 (f)).
stepPoints :: [(Int, Double)] -> [(Int, Double)]
stepPoints ((t0, v0) : rest@((t1, _) : _)) = (t0, v0) : (t1, v0) : stepPoints rest
stepPoints ps = ps

-- | El rango vertical de esas cifras; si mide menos de 1, ensanchado a 1 alrededor de
-- su centro. 'Nothing' sin cifras.
plotRange :: [Double] -> Maybe (Double, Double)
plotRange [] = Nothing
plotRange xs
  | hi - lo < 1 = Just (mid - 0.5, mid + 0.5)
  | otherwise   = Just (lo, hi)
  where
    lo  = minimum xs
    hi  = maximum xs
    mid = (lo + hi) / 2
