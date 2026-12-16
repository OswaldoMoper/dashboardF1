{-# LANGUAGE LambdaCase #-}

-- | Lo puro de 'Widgets.Weather': qué enseña la tarjeta de lo que le llega y las cuentas
-- en px de sus gráficas.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo, y un import de Reflex aquí lo deja sin compilar.
module Widgets.Weather.Helper
  ( WeatherView (..)
  , weatherViewOf
  , readingsOf
  , newestAt
  , timeSpan
  , plotHeight
  , padLeft
  , padRight
  , xAt
  , yAt
  , linePoints
  , lineLabel
  , rangeLabel
  , axisTicks
  , tickAnchor
  , tickLabel
  , gaugeClass
  ) where

import           Common.Format          (formatFixed)
import           Common.RaceControl     (clockAt)
import           Common.Weather         (Gauge (..), Plot (..), Weather (..),
                                         gaugeLabel, shownReadings, stepPoints)
import           Common.Shown           (readingsHeldLabel)
import           Data.List              (nub)
import           Data.Text              (Text)
import qualified Data.Text              as T
import           Widgets.Fetched.Helper (Fetched (..), heldFor)

-- | Qué enseña la tarjeta.
data WeatherView
  = Loading
  | Broken
  | NoReadings               -- ^ La sesión no tiene ninguna hasta el corte.
  | Waiting Text             -- ^ Con diferido, mientras la página no tiene historia ni nada hasta el corte.
  | Readings [Weather]       -- ^ Las que se enseñan ('Common.Weather.shownReadings'); nunca vacía.
  deriving (Eq, Show)

-- | Lo que se enseña con ese corte ('Widgets.Fetched.Helper.delayCutoff') de lo que llegó
-- de @GET \/api\/weather@. @wait@ es el aviso de la espera del diferido: con él, lo que
-- sería 'NoReadings' es 'Waiting'; sin él, si hay lecturas que el corte aún no alcanza, es
-- 'Waiting' con lo que faltan.
weatherViewOf :: Maybe Int -> Maybe Text -> Fetched [Weather] -> WeatherView
weatherViewOf _ _ Pending = Loading
weatherViewOf _ _ Failed  = Broken
weatherViewOf cutoff wait (Got xs) = case shownReadings cutoff xs of
  [] -> case wait of
    Just w  -> Waiting w
    Nothing -> maybe NoReadings (Waiting . readingsHeldLabel)
                 (heldFor cutoff (map weAt (shownReadings Nothing xs)))
  ws -> Readings ws

-- | Las lecturas que se enseñan; ninguna mientras carga, si falló o si no hay.
readingsOf :: WeatherView -> [Weather]
readingsOf (Readings ws) = ws
readingsOf _             = []

-- | La hora de la lectura más nueva que llegó; 'Nothing' si no llegó ninguna.
newestAt :: Fetched [Weather] -> Maybe Int
newestAt (Got xs@(_ : _)) = Just (maximum (map weAt xs))
newestAt _                = Nothing

-- | La primera y la última hora de esas lecturas: el eje del tiempo que comparten las
-- gráficas. @(0, 0)@ sin lecturas.
timeSpan :: [Weather] -> (Int, Int)
timeSpan [] = (0, 0)
timeSpan ws = (minimum ts, maximum ts)
  where
    ts = map weAt ws

-- | El alto de una gráfica, en px: 120 la de dos líneas (temperatura), 64 las de una.
plotHeight :: Plot -> Double
plotHeight p
  | length (plotGauges p) > 1 = 120
  | otherwise                 = 64

-- | Lo que el eje del tiempo deja libre a la izquierda (para el rango) y a la derecha, en px.
padLeft, padRight :: Double
padLeft  = 54
padRight = 10

-- | Dónde cae ese instante en una gráfica de ese ancho con ese eje ('timeSpan'). Con una
-- sola hora, en el borde izquierdo.
xAt :: Double -> (Int, Int) -> Int -> Double
xAt width (t0, t1) t
  | t1 <= t0  = padLeft
  | otherwise = padLeft + fromIntegral (t - t0) / fromIntegral (t1 - t0) * (width - padLeft - padRight)

-- | Dónde cae esa cifra en una gráfica de ese alto con ese rango
-- ('Common.Weather.plotRange'), con 8 px libres arriba y abajo.
yAt :: Double -> (Double, Double) -> Double -> Double
yAt height (lo, hi) v
  | hi <= lo  = height / 2
  | otherwise = 8 + (hi - v) / (hi - lo) * (height - 16)

-- | Los puntos de una línea en escalón ('Common.Weather.stepPoints'), como los lee el
-- @points@ de un @\<polyline\>@, en una caja de ese ancho y alto, con ese eje y ese rango.
linePoints :: (Double, Double) -> (Int, Int) -> (Double, Double) -> [(Int, Double)] -> Text
linePoints (w, h) axis range series =
  T.unwords [formatFixed 1 (xAt w axis t) <> "," <> formatFixed 1 (yAt h range v) | (t, v) <- stepPoints series]

-- | Lo que se lee junto al final de la línea de ese dato con su última cifra: el nombre
-- del dato en una gráfica de varias líneas, y su unidad en una de una sola.
lineLabel :: Plot -> Gauge -> Double -> Text
lineLabel p g v = name <> " " <> formatFixed 1 v
  where
    name
      | length (plotGauges p) > 1 = gaugeLabel g
      | otherwise                 = plotUnit p

-- | Un extremo del rango, con su unidad: @51 °C@.
rangeLabel :: Text -> Double -> Text
rangeLabel unit v = formatFixed 0 v <> " " <> unit

-- | Las horas del eje del tiempo: cinco, repartidas de la primera a la última; sin
-- repetidas.
axisTicks :: (Int, Int) -> [Int]
axisTicks (t0, t1) = nub [t0 + (t1 - t0) * k `div` 4 | k <- [0 .. 4]]

-- | El anclaje del texto de una hora del eje: @end@ para la última (que no se salga del
-- borde), @middle@ para las demás.
tickAnchor :: (Int, Int) -> Int -> Text
tickAnchor (t0, t1) t
  | t1 > t0 && t == t1 = "end"
  | otherwise          = "middle"

-- | Una hora del eje, @HH:MM@, vista con ese desfase respecto de UTC (segundos).
tickLabel :: Int -> Int -> Text
tickLabel zone = T.take 5 . clockAt zone

-- | El nombre con que la hoja de estilos pinta la línea de ese dato.
gaugeClass :: Gauge -> Text
gaugeClass = \case
  GaugeAir      -> "air"
  GaugeTrack    -> "track"
  GaugeHumidity -> "humidity"
  GaugePressure -> "pressure"
  GaugeWind     -> "wind"
  GaugeRain     -> "rain"
