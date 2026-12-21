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
  , WeatherMode (..)
  , figuresLineHeight
  , columnWidth
  , columnBlockHeight
  , columnPlotHeight
  , noticeHeight
  , carouselBarHeight
  , carouselHoursHeight
  , carouselMinPlot
  , carouselMaxPlot
  , tileRows
  , stackedHeight
  , weatherMode
  , hiddenPlots
  , notFitNotice
  , plotCaption
  , spanLabels
  ) where

import           Common.Format          (formatFixed)
import           Common.RaceControl     (clockAt)
import           Common.Shown           (readingsHeldLabel)
import           Common.Weather         (Gauge (..), Plot (..), Weather (..),
                                         gaugeLabel, shownReadings, stepPoints)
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

-- | Cómo se reparte el cuerpo de la tarjeta.
data WeatherMode
  = Stacked               -- ^ Cifras en rejilla y todas las gráficas, una bajo otra.
  | Columns Int Int       -- ^ Cifras en una línea; @Columns columnas cuántasGráficas@.
  | OneAtATime Double     -- ^ Cifras en una línea y una gráfica a la vez, de ese alto en px.
  | FiguresOnly           -- ^ Sólo la línea de cifras.
  deriving (Eq, Show)

-- | Medidas en px del modo por columnas y del carrusel.
figuresLineHeight, columnWidth, columnBlockHeight, columnPlotHeight, noticeHeight,
  carouselBarHeight, carouselHoursHeight, carouselMinPlot, carouselMaxPlot :: Double
figuresLineHeight   = 30
columnWidth         = 220
columnBlockHeight   = 120
columnPlotHeight    = 80
noticeHeight        = 18
carouselBarHeight   = 24
carouselHoursHeight = 16
carouselMinPlot     = 48
carouselMaxPlot     = 120

-- | Las filas de cifras en rejilla para ese ancho de cuerpo y ese número de cifras.
tileRows :: Double -> Int -> Int
tileRows w n = ceiling (fromIntegral n / fromIntegral (max 1 (floor ((w - 8) / 144) :: Int)) :: Double)

-- | El alto en px del modo 'Stacked' con esas gráficas.
stackedHeight :: Double -> Int -> [Plot] -> Double
stackedHeight w nf ps =
  16 + 54 * fromIntegral (tileRows w nf) + sum [plotHeight p + 22 | p <- ps] + 22

-- | El modo que cabe en un cuerpo de ese (ancho, alto) con esas cifras y esas gráficas
-- (ya filtradas con 'Common.Weather.plotLines'); el primero que quepa, de más a menos.
weatherMode :: (Double, Double) -> Int -> [Plot] -> WeatherMode
weatherMode (w, h) nf ps
  | h >= stackedHeight w nf ps = Stacked
  | n == 0                     = FiguresOnly
  | rows <= fit 0              = Columns c n
  | fit noticeHeight >= 1      = Columns c (min n (c * fit noticeHeight))
  | avail >= carouselBarHeight + carouselMinPlot + carouselHoursHeight
                               = OneAtATime (min carouselMaxPlot (avail - carouselBarHeight - carouselHoursHeight))
  | otherwise                  = FiguresOnly
  where
    n     = length ps
    avail = h - figuresLineHeight
    c     = max 1 (min n (floor (w / columnWidth)))
    rows  = ceiling (fromIntegral n / fromIntegral c :: Double) :: Int
    fit r = floor ((avail - r) / columnBlockHeight) :: Int

-- | Las gráficas que ese modo no enseña, en su orden.
hiddenPlots :: WeatherMode -> [a] -> [a]
hiddenPlots (Columns _ k) xs = drop k xs
hiddenPlots FiguresOnly xs   = xs
hiddenPlots _ _              = []

-- | El aviso de las gráficas que no caben; 'Nothing' sin ninguna.
notFitNotice :: [Plot] -> Maybe Text
notFitNotice [] = Nothing
notFitNotice ps = Just (names <> verb <> ": agranda la tarjeta")
  where
    ts    = map plotTitle ps
    names = case ts of
      [t] -> t
      _   -> T.intercalate ", " (take (length ts - 1) ts) <> " y " <> T.concat (drop (length ts - 1) ts)
    verb  = if length ts == 1 then " no cabe" else " no caben"

-- | El título de una gráfica con la última cifra de cada línea: @Temperatura Aire 24.6 · Pista 28.0@.
plotCaption :: Plot -> [(Gauge, Double)] -> Text
plotCaption p gvs = T.intercalate " " (plotTitle p : [T.intercalate " · " [lineLabel p g v | (g, v) <- gvs] | not (null gvs)])

-- | La hora de inicio y la de fin del eje, @HH:MM@, con ese desfase.
spanLabels :: Int -> (Int, Int) -> (Text, Text)
spanLabels zone (t0, t1) = (tickLabel zone t0, tickLabel zone t1)
