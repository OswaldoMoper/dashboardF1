{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | El tiempo de la pista de la sesión que se ve, en el widget «Tiempo» (2026-11-25 (e),
-- 2026-11-26 (p), 2026-12-01 (b)) y en la banda (2026-12-01 (c)). En el widget, arriba,
-- las cifras de la última lectura de los datos de «Ver ▾»; debajo, una gráfica por unidad
-- ('Common.Weather.plots') con las líneas de «Graficar ▾» en escalón y el eje de horas,
-- del navegador, compartido abajo. Si eso no cabe en la tarjeta, las cifras van en una línea
-- y las gráficas en columnas según 'Widgets.Weather.Helper.weatherMode', con una línea gris
-- que nombra las que no caben, o una a la vez con «‹ Nombre i/N ›». Cada menú y la gráfica
-- elegida se recuerdan en el navegador en su clave.
--
-- __Cada uno pide sus lecturas él__ (@GET \/api\/weather@), como dice
-- 'Widgets.Fetched.sessionPoll'. Lo que enseñan son las de
-- 'Common.Weather.shownReadings': hasta el corte del diferido
-- ('Widgets.Fetched.Helper.delayCutoff') y sin las temperaturas falsas.
module Widgets.Weather
  ( weatherWidget
  , weatherBand
  ) where

import           Common.Format                 (formatFixed)
import           Common.Route                  (weatherPathFor)
import           Common.Session                (SessionKey)
import           Common.Shown                  (delayWaitLabel)
import           Common.Weather                (Gauge, Plot (..), Weather,
                                                bandGaugesKey, carouselKey,
                                                gaugeLabel, gaugeSeries,
                                                gaugeText, gauges,
                                                gaugesFromStored, pickedIndex,
                                                plotLines, plotRange, plots,
                                                plottedGauges, plottedGaugesKey,
                                                shownGaugesKey, stepIndex,
                                                storedGauges)
import           Control.Monad                 (forM_, unless, when)
import qualified Data.Map                      as Map
import           Data.Maybe                    (isJust, listToMaybe)
import           Data.Set                      (Set)
import qualified Data.Set                      as Set
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import qualified GHCJS.DOM.DOMRectReadOnly     as DOM (getHeight, getWidth)
import qualified GHCJS.DOM.Element             as DOM (getBoundingClientRect,
                                                       matches)
import qualified GHCJS.DOM.EventM              as DOM (event, on,
                                                       preventDefault, target)
import qualified GHCJS.DOM.GlobalEventHandlers as DOM (keyDown)
import qualified GHCJS.DOM.KeyboardEvent       as Key (getKey)
import qualified GHCJS.DOM.ParentNode          as DOM (querySelector)
import qualified GHCJS.DOM.Types               as DOM (Element (..),
                                                       HTMLElement (..),
                                                       uncheckedCastTo)
import           Language.Javascript.JSaddle   (JSM, liftJSM)
import           Reflex.Dom
import           Stored                        (readStored, writeStored)
import           Widgets.Card                  (closeButton)
import           Widgets.Checks                (checksMenu)
import           Widgets.Comparison            (boxChanges, pxSvg, svgEl)
import           Widgets.Fetched               (browserNow, sessionPoll, zoneOf)
import           Widgets.Fetched.Helper        (Fetched, delayCutoff,
                                                sessionLabel)
import           Widgets.Live                  (LiveView (..), liveBadge)
import           Widgets.Live.Helper           (indicatorOf, sessionOf)
import           Widgets.Weather.Helper        (WeatherMode (..),
                                                WeatherView (..), axisTicks,
                                                columnPlotHeight, gaugeClass,
                                                hiddenPlots, lineLabel,
                                                linePoints, newestAt,
                                                notFitNotice, padRight,
                                                plotCaption, plotHeight,
                                                rangeLabel, readingsOf,
                                                spanLabels, tickAnchor,
                                                tickLabel, timeSpan,
                                                weatherMode, weatherViewOf, xAt,
                                                yAt)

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
-- «● Live». Se enfoca (@tabindex@); con una gráfica a la vez, ←/→ con el foco en ella o en
-- sus ‹ › cambian de gráfica, y la elegida se recuerda en 'Common.Weather.carouselKey'.
weatherWidget :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> LiveView t -> m ()
weatherWidget session live = do
  savedShown   <- liftJSM (readStored shownGaugesKey)
  savedPlotted <- liftJSM (readStored plottedGaugesKey)
  savedPick    <- liftJSM (readStored carouselKey)
  rec (card, (drawn, clicks)) <- elAttr' "div" ("class" =: "widget widget--weather" <> "tabindex" =: "0") $ do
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
        rec (body, steps) <- elAttr' "div" ("class" =: "weather__body") $
              switchHold never =<< dyn ((\z s p v m -> renderView z s p v m pick) <$> zone <*> shown <*> plotted <*> view <*> mode)
            changes  <- boxChanges (_element_raw body)
            measured <- performEvent (measure body <$ changes)
            box      <- holdUniqDyn =<< holdDyn Nothing (Just <$> ffilter (\(w, h) -> w > 0 && h > 0) measured)
            mode     <- holdUniqDyn (modeOf <$> box <*> shown <*> plotted <*> view)
        ps <- holdUniqDyn (map fst <$> (drawnOf <$> plotted <*> (readingsOf <$> view)))
        pure (ps, steps)
      keys <- cardKeys (DOM.uncheckedCastTo DOM.HTMLElement (_element_raw card))
      remembered <- hold savedPick (Just <$> fmapMaybe id (updated chosen))
      pick <- foldDyn movePick 0 $ leftmost
        [ attachWith (\(old, t) new -> Redrawn old new t) ((,) <$> current drawn <*> remembered)
            (updated drawn)
        , attachWith (Step . length) (current drawn) (leftmost [clicks, keys])
        ]
      chosen <- holdUniqDyn (titleAt <$> drawn <*> pick)
  performEvent_ (liftJSM . writeStored carouselKey <$> fmapMaybe id (updated chosen))
  where
    measure e = liftJSM $ do
      r <- DOM.getBoundingClientRect (_element_raw e)
      (,) <$> DOM.getWidth r <*> DOM.getHeight r
    titleAt ps i = plotTitle <$> listToMaybe (drop i ps)

-- | Lo que mueve la gráfica elegida: @Step n d@, @d@ pasos entre @n@ gráficas; @Redrawn
-- antes después recordada@, las gráficas que se pintan cambian.
data CarouselMove = Step Int Int | Redrawn [Plot] [Plot] (Maybe Text)

-- | El índice tras ese movimiento. Al cambiar las gráficas, si antes no había ninguna o el
-- índice se sale, el de la recordada ('pickedIndex'; sin ella, 0); si no, el mismo.
movePick :: CarouselMove -> Int -> Int
movePick (Step n d) i = stepIndex n i d
movePick (Redrawn old new t) i
  | null old || i >= length new = pickedIndex t new
  | otherwise                   = i

-- | ←/→ en la tarjeta: −1 y +1, con @preventDefault@, sólo si el foco está en la tarjeta o
-- en sus ‹ › y la tarjeta enseña una gráfica a la vez.
cardKeys :: MonadWidget t m => DOM.HTMLElement -> m (Event t Int)
cardKeys card = fmapMaybe id <$> wrapDomEvent card (`DOM.on` DOM.keyDown) arrow
  where
    arrow = do
      k  <- Key.getKey =<< DOM.event
      ok <- maybe (pure False) (liftJSM . steers) =<< DOM.target
      case (k :: Text) of
        "ArrowLeft"  | ok -> Just (-1) <$ DOM.preventDefault
        "ArrowRight" | ok -> Just 1 <$ DOM.preventDefault
        _                 -> pure Nothing
    steers :: DOM.HTMLElement -> JSM Bool
    steers t = do
      own <- DOM.matches t (".widget--weather, .weather__step" :: Text)
      bar <- DOM.querySelector card (".weather__carousel-bar" :: Text)
      pure (own && isJust bar)

-- | El modo del cuerpo de ese (ancho, alto) en px con esos datos de «Ver ▾» y «Graficar ▾»;
-- 'Stacked' mientras no se ha medido.
modeOf :: Maybe (Double, Double) -> Set Gauge -> Set Gauge -> WeatherView -> WeatherMode
modeOf Nothing _ _ _ = Stacked
modeOf (Just box) shown plotted v =
  weatherMode box (length (shownOf shown)) (map fst (drawnOf plotted (readingsOf v)))

-- | Los datos de «Ver ▾», en el orden de 'Common.Weather.gauges'.
shownOf :: Set Gauge -> [Gauge]
shownOf shown = filter (`Set.member` shown) gauges

-- | Las gráficas que se pintan, cada una con sus líneas de «Graficar ▾»; sin las que no
-- tienen ninguna.
drawnOf :: Set Gauge -> [Weather] -> [(Plot, [Gauge])]
drawnOf plotted ws = [(p, ls) | p <- plots, let ls = plotLines plotted ws p, not (null ls)]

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
-- datos de «Ver ▾», los de «Graficar ▾», el modo que cabe ('modeOf') y el índice de la
-- gráfica elegida. Da los pasos de ‹ › (−1 y +1); nunca fuera de 'OneAtATime'.
renderView
  :: MonadWidget t m
  => Int -> Set Gauge -> Set Gauge -> WeatherView -> WeatherMode -> Dynamic t Int -> m (Event t Int)
renderView _ _ _ Loading _ _ =
  never <$ elClass "p" "status status--loading" (text "Cargando…")
renderView _ _ _ Broken _ _ =
  never <$ elClass "p" "status status--error" (text "Error al cargar /api/weather")
renderView _ _ _ (Waiting l) _ _ =
  never <$ elClass "p" "status status--loading" (text l)
renderView _ _ _ NoReadings _ _ =
  never <$ elClass "p" "status status--empty" (text "Sin datos del tiempo en esta sesión.")
renderView zone shown plotted (Readings ws) Stacked _ = do
  divClass "weather__tiles" $
    forM_ (shownOf shown) $ \g ->
      divClass "weather__tile" $ do
        divClass "weather__tile-label" $ text (gaugeLabel g)
        divClass "weather__tile-value" $ text (gaugeText g ws)
  let drawn = drawnOf plotted ws
      axis  = timeSpan ws
  forM_ drawn $ \(p, ls) -> plotStrip axis ws p ls
  unless (null drawn) $
    divClass "weather__block" $
      pxSvg ("class" =: "weather__axis") $ \(w, _) ->
        forM_ (axisTicks axis) $ \t ->
          svgEl "text" (Map.fromList [("x", formatFixed 1 (xAt w axis t)), ("y", "12"), ("text-anchor", tickAnchor axis t)]) $
            text (tickLabel zone t)
  pure never
renderView zone shown plotted (Readings ws) mode pick = do
  divClass "weather__figures" $
    forM_ (shownOf shown) $ \g ->
      elClass "span" "weather__figure" $ do
        text (gaugeLabel g <> " ")
        el "b" $ text (gaugeText g ws)
  let drawn = drawnOf plotted ws
      axis  = timeSpan ws
  steps <- case mode of
    Columns c k -> do
      elAttr "div" ("class" =: "weather__columns" <> "style" =: ("grid-template-columns: repeat(" <> T.pack (show c) <> ", minmax(0, 1fr))")) $
        forM_ (take k drawn) $ \(p, ls) -> plotColumn zone axis ws p ls
      pure never
    OneAtATime h | not (null drawn) -> carousel zone axis ws h drawn pick
    _ -> pure never
  forM_ (notFitNotice (map fst (hiddenPlots mode drawn))) $
    elClass "p" "weather__notice" . text
  pure steps

-- | Una gráfica a la vez, de ese alto en px, de esas (no vacías): la barra «‹ Nombre i/N ›»,
-- la gráfica elegida con su última cifra al final de cada línea y debajo la primera y la
-- última hora del eje. Un índice fuera de rango enseña la primera. Da −1 por ‹ y +1 por ›.
carousel
  :: MonadWidget t m
  => Int -> (Int, Int) -> [Weather] -> Double -> [(Plot, [Gauge])] -> Dynamic t Int -> m (Event t Int)
carousel zone axis ws h drawn pick = divClass "weather__carousel" $ do
  let n       = length drawn
      inRange i = if i >= 0 && i < n then i else 0
  at <- holdUniqDyn (inRange <$> pick)
  steps <- divClass "weather__carousel-bar" $ do
    back <- stepButton "‹" "Gráfica anterior"
    elClass "span" "weather__carousel-name" $ do
      dynText ((\i -> plotTitle (fst (drawn !! i)) <> " ") <$> at)
      elClass "span" "weather__carousel-count" $
        dynText ((\i -> T.pack (show (i + 1)) <> "/" <> T.pack (show n)) <$> at)
    next <- stepButton "›" "Gráfica siguiente"
    pure (leftmost [(-1) <$ back, 1 <$ next])
  dyn_ ((\i -> let (p, ls) = drawn !! i in plotSvg h True axis ws p ls) <$> at)
  let (from, to) = spanLabels zone axis
  divClass "weather__hours" $ do
    el "span" $ text from
    el "span" $ text to
  pure steps
  where
    stepButton label name = do
      (b, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "weather__step" <> "aria-label" =: name) $ text label
      pure (domEvent Click b)

-- | Una gráfica con su título: esas líneas en escalón, su rango a la izquierda y, al final
-- de cada una, su nombre y su última cifra.
plotStrip :: MonadWidget t m => (Int, Int) -> [Weather] -> Plot -> [Gauge] -> m ()
plotStrip axis ws p ls = divClass "weather__block" $ do
  divClass "weather__plot-title" $ text (plotTitle p)
  plotSvg (plotHeight p) True axis ws p ls

-- | Una columna: arriba el título con la última cifra de cada línea ('plotCaption'), la
-- gráfica sin cifras al final de las líneas y debajo la primera y la última hora del eje.
plotColumn :: MonadWidget t m => Int -> (Int, Int) -> [Weather] -> Plot -> [Gauge] -> m ()
plotColumn zone axis ws p ls = divClass "weather__column" $ do
  let caption = plotCaption p [(g, v) | g <- ls, Just v <- [lastOf (gaugeSeries g ws)]]
  divClass "weather__plot-title" $ do
    text (plotTitle p)
    forM_ (T.stripPrefix (plotTitle p <> " ") caption) $ \figures -> do
      text " "
      el "b" $ text figures
  plotSvg columnPlotHeight False axis ws p ls
  let (from, to) = spanLabels zone axis
  divClass "weather__hours" $ do
    el "span" $ text from
    el "span" $ text to

-- | Las líneas en escalón de esa gráfica, de ese alto en px, con su rango a la izquierda y,
-- con @ends@, el nombre y la última cifra al final de cada una. Nada sin rango.
plotSvg :: MonadWidget t m => Double -> Bool -> (Int, Int) -> [Weather] -> Plot -> [Gauge] -> m ()
plotSvg height ends axis ws p ls =
  forM_ (plotRange (concatMap (map snd . (`gaugeSeries` ws)) ls)) $ \range ->
    pxSvg (Map.fromList [("class", "weather__plot"), ("style", "height: " <> formatFixed 0 height <> "px")]) $ \box@(w, h) -> do
      svgEl "text" (place 6 14 "start" <> "class" =: "weather__range") $ text (rangeLabel (plotUnit p) (snd range))
      svgEl "text" (place 6 (h - 4) "start" <> "class" =: "weather__range") $ text (rangeLabel (plotUnit p) (fst range))
      forM_ ls $ \g -> do
        let series = gaugeSeries g ws
        svgEl "g" ("class" =: ("weather__series weather__series--" <> gaugeClass g)) $ do
          svgEl "polyline" (Map.fromList [("points", linePoints box axis range series), ("fill", "none"), ("stroke", "currentColor"), ("stroke-width", "2")]) blank
          when ends $ forM_ (lastOf series) $ \v ->
            svgEl "text" (place (w - padRight) (yAt h range v - 5) "end" <> "fill" =: "currentColor") $
              text (lineLabel p g v)
  where
    place :: Double -> Double -> Text -> Map.Map Text Text
    place x y anchor = Map.fromList [("x", formatFixed 1 x), ("y", formatFixed 1 y), ("text-anchor", anchor)]

-- | El último valor de una serie; 'Nothing' si está vacía.
lastOf :: [(Int, Double)] -> Maybe Double
lastOf [] = Nothing
lastOf xs = Just (snd (last xs))
