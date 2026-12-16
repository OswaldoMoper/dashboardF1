{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | El tiempo de la pista de la sesión que se ve, en el widget «Tiempo» (2026-11-25 (e),
-- 2026-11-26 (p), 2026-12-01 (b)) y en la banda (2026-12-01 (c)). En el widget, arriba,
-- las cifras de la última lectura de los datos de «Ver ▾»; debajo, una gráfica por unidad
-- ('Common.Weather.plots') con las líneas de «Graficar ▾» en escalón y el eje de horas,
-- del navegador, compartido abajo. Cada menú se recuerda en el navegador en su clave.
--
-- __Cada uno pide sus lecturas él__ (@GET \/api\/weather@), como dice
-- 'Widgets.Fetched.sessionPoll'. Lo que enseñan son las de
-- 'Common.Weather.shownReadings': hasta el corte del diferido
-- ('Widgets.Fetched.Helper.delayCutoff') y sin las temperaturas falsas.
module Widgets.Weather
  ( weatherWidget
  , weatherBand
  ) where

import           Common.Format               (formatFixed)
import           Common.Route                (weatherPathFor)
import           Common.Session              (SessionKey)
import           Common.Shown                (delayWaitLabel)
import           Common.Weather              (Gauge, Plot (..), Weather,
                                              bandGaugesKey, gaugeLabel,
                                              gaugeSeries, gaugeText, gauges,
                                              gaugesFromStored, plotLines,
                                              plotRange, plots, plottedGauges,
                                              plottedGaugesKey, shownGaugesKey,
                                              storedGauges)
import           Control.Monad               (forM_, unless)
import qualified Data.Map                    as Map
import           Data.Maybe                  (isJust)
import           Data.Set                    (Set)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import           Language.Javascript.JSaddle (liftJSM)
import           Reflex.Dom
import           Stored                      (readStored, writeStored)
import           Widgets.Card                (closeButton)
import           Widgets.Checks              (checksMenu)
import           Widgets.Comparison          (pxSvg, svgEl)
import           Widgets.Fetched             (browserNow, sessionPoll, zoneOf)
import           Widgets.Fetched.Helper      (Fetched, delayCutoff,
                                              sessionLabel)
import           Widgets.Live                (LiveView (..), liveBadge)
import           Widgets.Live.Helper         (indicatorOf, sessionOf)
import           Widgets.Weather.Helper      (WeatherView (..), axisTicks,
                                              gaugeClass, lineLabel,
                                              linePoints, newestAt,
                                              plotHeight, padRight,
                                              rangeLabel, readingsOf,
                                              tickAnchor, tickLabel,
                                              timeSpan,
                                              weatherViewOf, xAt, yAt)

-- | Las lecturas de esa sesión ('sessionPoll') y lo que se enseña de ellas hasta el corte
-- del diferido de @live@ ('weatherViewOf').
weatherReadings
  :: MonadWidget t m
  => Dynamic t (Maybe SessionKey) -> LiveView t -> m (Dynamic t (Fetched [Weather]), Dynamic t WeatherView)
weatherReadings session live = do
  fetched <- sessionPoll weatherPathFor session
  clock   <- browserNow
  cutoff  <- holdUniqDyn (delayCutoff <$> lvDelay live <*> clock)
  wait    <- holdUniqDyn (fmap . delayWaitLabel <$> lvDelay live <*> lvWait live)
  view    <- holdUniqDyn (weatherViewOf <$> cutoff <*> wait <*> fetched)
  pure (fetched, view)

-- | La tarjeta de la sesión que se ve, con el directo para su etiqueta, su diferido y su
-- «● Live».
weatherWidget :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> LiveView t -> m ()
weatherWidget session live = divClass "widget widget--weather" $ do
  savedShown   <- liftJSM (readStored shownGaugesKey)
  savedPlotted <- liftJSM (readStored plottedGaugesKey)
  (fetched, view) <- weatherReadings session live
  zone <- zoneOf (newestAt <$> fetched)
  (shown, plotted) <- divClass "widget__head" $ do
    el "h2" $ text "Tiempo"
    elClass "span" "weather__session" $ dynText (sessionLabel . sessionOf <$> lvPoll live)
    s <- checksMenu "Ver ▾" gauges gaugeLabel Nothing (gaugesFromStored gauges savedShown)
    p <- checksMenu "Graficar ▾" plottedGauges gaugeLabel Nothing (gaugesFromStored plottedGauges savedPlotted)
    liveBadge (lvDelay live) (indicatorOf <$> (isJust <$> session) <*> lvPoll live)
    closeButton
    pure (s, p)
  performEvent_ (liftJSM . writeStored shownGaugesKey . storedGauges <$> updated shown)
  performEvent_ (liftJSM . writeStored plottedGaugesKey . storedGauges <$> updated plotted)
  dyn_ (renderView <$> zone <*> shown <*> plotted <*> view)

-- | En la banda, en una línea, los datos de la última lectura de la sesión que se ve
-- elegidos en el «▾» que los sigue, de fábrica los seis, recordados en
-- 'Common.Weather.bandGaugesKey', aparte de los del widget. Sin lecturas que enseñar
-- (cargando, con fallo o ninguna hasta el corte), nada, ni el «▾»: el sitio queda con
-- @hidden@, montado, para que el menú no se cierre ni pierda lo marcado con cada lectura.
weatherBand :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> LiveView t -> m ()
weatherBand session live = do
  saved     <- liftJSM (readStored bandGaugesKey)
  (_, view) <- weatherReadings session live
  ws        <- holdUniqDyn (readingsOf <$> view)
  let initial = gaugesFromStored gauges saved
  shown <- elDynAttr "span" (bandAttrs . null <$> ws) $ mdo
    chosen <- holdDyn initial (updated picked)
    forM_ gauges $ \g ->
      elDynAttr "span" (itemAttrs . Set.member g <$> chosen) $ do
        text (gaugeLabel g <> " ")
        el "b" $ dynText (gaugeText g <$> ws)
    picked <- checksMenu "▾" gauges gaugeLabel Nothing initial
    pure chosen
  performEvent_ (liftJSM . writeStored bandGaugesKey . storedGauges <$> updated shown)
  where
    bandAttrs none =
      "class" =: "session-band__weather" <> "title" =: "Tiempo de la pista"
        <> (if none then "hidden" =: "" else mempty)
    itemAttrs on =
      "class" =: "session-band__weather-item" <> (if on then mempty else "hidden" =: "")

-- | El cuerpo de la tarjeta, con la zona del navegador (segundos al este de UTC), los
-- datos de «Ver ▾» y los de «Graficar ▾».
renderView :: MonadWidget t m => Int -> Set Gauge -> Set Gauge -> WeatherView -> m ()
renderView _ _ _ Loading =
  elClass "p" "status status--loading" $ text "Cargando…"
renderView _ _ _ Broken =
  elClass "p" "status status--error" $ text "Error al cargar /api/weather"
renderView _ _ _ (Waiting l) =
  elClass "p" "status status--loading" $ text l
renderView _ _ _ NoReadings =
  elClass "p" "status status--empty" $ text "Sin datos del tiempo en esta sesión."
renderView zone shown plotted (Readings ws) = do
  divClass "weather__tiles" $
    forM_ (filter (`Set.member` shown) gauges) $ \g ->
      divClass "weather__tile" $ do
        divClass "weather__tile-label" $ text (gaugeLabel g)
        divClass "weather__tile-value" $ text (gaugeText g ws)
  let drawn = [(p, ls) | p <- plots, let ls = plotLines plotted ws p, not (null ls)]
      axis  = timeSpan ws
  forM_ drawn $ \(p, ls) -> plotStrip axis ws p ls
  unless (null drawn) $
    divClass "weather__block" $
      pxSvg ("class" =: "weather__axis") $ \(w, _) ->
        forM_ (axisTicks axis) $ \t ->
          svgEl "text" (Map.fromList [("x", formatFixed 1 (xAt w axis t)), ("y", "12"), ("text-anchor", tickAnchor axis t)]) $
            text (tickLabel zone t)

-- | Una gráfica con su título: esas líneas en escalón, su rango a la izquierda y, al final
-- de cada una, su nombre y su última cifra.
plotStrip :: MonadWidget t m => (Int, Int) -> [Weather] -> Plot -> [Gauge] -> m ()
plotStrip axis ws p ls = divClass "weather__block" $ do
  divClass "weather__plot-title" $ text (plotTitle p)
  forM_ (plotRange (concatMap (map snd . (`gaugeSeries` ws)) ls)) $ \range ->
    pxSvg (Map.fromList [("class", "weather__plot"), ("style", "height: " <> formatFixed 0 (plotHeight p) <> "px")]) $ \box@(w, h) -> do
      svgEl "text" (place 6 14 "start" <> "class" =: "weather__range") $ text (rangeLabel (plotUnit p) (snd range))
      svgEl "text" (place 6 (h - 4) "start" <> "class" =: "weather__range") $ text (rangeLabel (plotUnit p) (fst range))
      forM_ ls $ \g -> do
        let series = gaugeSeries g ws
        svgEl "g" ("class" =: ("weather__series weather__series--" <> gaugeClass g)) $ do
          svgEl "polyline" (Map.fromList [("points", linePoints box axis range series), ("fill", "none"), ("stroke", "currentColor"), ("stroke-width", "2")]) blank
          forM_ (lastOf series) $ \v ->
            svgEl "text" (place (w - padRight) (yAt h range v - 5) "end" <> "fill" =: "currentColor") $
              text (lineLabel p g v)
  where
    place :: Double -> Double -> Text -> Map.Map Text Text
    place x y anchor = Map.fromList [("x", formatFixed 1 x), ("y", formatFixed 1 y), ("text-anchor", anchor)]
    lastOf [] = Nothing
    lastOf xs = Just (snd (last xs))
