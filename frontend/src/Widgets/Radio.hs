{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | Widget «Radio» (2026-11-24 (q), 2026-11-26 (o)): las radios de equipo de la sesión que
-- se ve, lo más nuevo arriba, con la hora del navegador, un ▶ que las hace sonar, el piloto
-- con sus dos tintas y su equipo, y las filas de los destacados resaltadas. Quién es cada
-- coche sale de las filas de Live Timing de esa sesión ('Widgets.Radio.Helper.carDrivers').
--
-- __Pide sus radios ella__ (@GET \/api\/radio@), como dice 'Widgets.Fetched.sessionPoll'.
--
-- __El diferido corta por el reloj del navegador__: con retraso, solo las publicadas hasta
-- hace ese retraso ('Widgets.Fetched.Helper.delayCutoff').
--
-- __Una radio que suena no se corta cuando llega otra__: cada fila se pinta una vez y solo
-- se añaden las nuevas.
module Widgets.Radio
  ( radioWidget
  ) where

import           Common.Origin                 (Sourced (..))
import           Common.Pilots                 (highlightEdge, highlightFill)
import           Common.Radio                  (RadioMessage (..))
import           Common.RaceControl            (clockAt)
import           Common.Route                  (radioPathFor)
import           Common.Session                (SessionKey)
import           Common.Shown                  (Poll (..), delayWaitLabel)
import           Common.Types                  (LiveTable (..))
import           Control.Monad                 (void)
import qualified Data.Map                      as Map
import           Data.Maybe                    (isJust)
import           Data.Ord                      (Down (..))
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import qualified GHCJS.DOM.EventM              as DOM (on)
import qualified GHCJS.DOM.GlobalEventHandlers as DOM (ended)
import qualified GHCJS.DOM.Types               as DOM (Element (..),
                                                       HTMLElement (..),
                                                       uncheckedCastTo)
import           Reflex.Dom
import           Widgets.Card                  (CardExtras (..), closeButton)
import           Widgets.Fetched               (browserNow, sessionPoll,
                                                zoneOf)
import           Widgets.Fetched.Helper        (Fetched (..), delayCutoff,
                                                sessionLabel)
import           Widgets.Groups                (pill)
import           Widgets.Live                  (LiveView (..), liveBadge)
import           Widgets.Live.Helper           (indicatorOf, sessionOf)
import           Widgets.Radio.Helper          (CarDrivers, RadioRow (..),
                                                RadioView (..), carDrivers,
                                                radioViewOf)

-- | La tarjeta, con lo que quien la monta le pone dentro ('Widgets.Card.CardExtras'):
-- junto al título, bajo la cabecera (lo que devuelve es lo que devuelve la tarjeta) y los
-- pilotos cuyas radios se resaltan.
radioWidget :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> LiveView t -> CardExtras t m a -> m a
radioWidget session live extras = divClass "widget widget--radio" $ do
  radios <- sessionPoll radioPathFor session
  zone   <- zoneOf (newestAt <$> radios)
  clock  <- browserNow
  cutoff <- holdUniqDyn (delayCutoff <$> lvDelay live <*> clock)
  cars   <- knownCars live
  divClass "widget__head" $ do
    el "h2" $ text "Radio"
    elClass "span" "radio__session" $ dynText (sessionLabel . sessionOf <$> lvPoll live)
    cardBeside extras
    liveBadge (lvDelay live) (indicatorOf <$> (isJust <$> session) <*> lvPoll live)
    closeButton
  out    <- cardUnder extras
  marked <- holdUniqDyn (cardHighlight extras)
  wait   <- holdUniqDyn (fmap . delayWaitLabel <$> lvDelay live <*> lvWait live)
  shown  <- holdUniqDyn (radioViewOf <$> cars <*> cutoff <*> wait <*> radios)
  stage  <- holdUniqDyn (stageOf <$> shown)
  dyn_ (renderStage zone marked (rowsOf <$> shown) <$> stage)
  pure out
  where
    -- La zona del navegador se toma en la hora de la radio más nueva que llegó.
    newestAt (Got xs@(_ : _)) = Just (maximum (map rmAt xs))
    newestAt _                = Nothing

-- | Quién es cada coche, de las filas de Live Timing que se enseñan; mientras no llegan
-- filas (la espera del diferido las vacía), las últimas que llegaron.
knownCars :: MonadWidget t m => LiveView t -> m (Dynamic t CarDrivers)
knownCars live = do
  let fresh = carDrivers . maybe [] (liveRows . srcValue) . pollShown <$> lvPoll live
  start <- sample (current fresh)
  kept  <- foldDyn (\new old -> if Map.null new then old else new) start (updated fresh)
  holdUniqDyn kept

-- | Qué parte de la tarjeta se pinta; las filas cambian sin repintarla.
data Stage = StageLoading | StageBroken | StageEmpty | StageWaiting Text | StageRows
  deriving (Eq)

stageOf :: RadioView -> Stage
stageOf Loading      = StageLoading
stageOf Broken       = StageBroken
stageOf NoMessages   = StageEmpty
stageOf (Waiting l)  = StageWaiting l
stageOf (Messages _) = StageRows

-- | Las filas por su puesto contando desde la más vieja, para que una que llega no cambie
-- la clave de las que ya estaban; 'Down' deja la más nueva arriba.
rowsOf :: RadioView -> Map.Map (Down Int) RadioRow
rowsOf (Messages rs) = Map.fromList (zip (map Down [length rs - 1, length rs - 2 ..]) rs)
rowsOf _             = Map.empty

-- | El cuerpo de la tarjeta, con la zona del navegador (segundos al este de UTC) y los
-- pilotos destacados.
renderStage :: MonadWidget t m
            => Dynamic t Int -> Dynamic t [Text] -> Dynamic t (Map.Map (Down Int) RadioRow) -> Stage -> m ()
renderStage _ _ _ StageLoading =
  elClass "p" "status status--loading" $ text "Cargando…"
renderStage _ _ _ StageBroken =
  elClass "p" "status status--error" $ text "Error al cargar /api/radio"
renderStage _ _ _ StageEmpty = do
  table (pure ())
  elClass "p" "status status--empty" $ text "Sin mensajes de radio en esta sesión."
renderStage _ _ _ (StageWaiting l) =
  elClass "p" "status status--loading" $ text l
renderStage zone marked rows StageRows =
  table (void (listWithKey rows (\_ r -> radioRow zone marked r)))

-- | Una radio: la hora, el ▶, el piloto con sus dos tintas y su equipo.
radioRow :: MonadWidget t m => Dynamic t Int -> Dynamic t [Text] -> Dynamic t RadioRow -> m ()
radioRow zone marked r = do
  driver <- holdUniqDyn (rrDriver <$> r)
  url    <- holdUniqDyn (rrUrl <$> r)
  elDynAttr "tr" (paint highlightFill <$> marked <*> driver) $ do
    elDynAttr "td" ((("class" =: "radio__clock") <>) <$> (paint highlightEdge <$> marked <*> driver)) $
      dynText (clockAt <$> zone <*> (rrAt <$> r))
    elClass "td" "radio__play" $ dyn_ (playButton <$> url)
    el "td" $ do
      dyn_ (pill <$> driver)
      dynText driver
    elClass "td" "radio__team" $ dynText (rrTeam <$> r)
  where
    paint style ms d
      | d `elem` ms = "style" =: style d
      | otherwise   = mempty

-- | El ▶ que hace sonar la radio; mientras suena es ■ y lo para. Sin audio, nada.
playButton :: MonadWidget t m => Text -> m ()
playButton url
  | T.null url = blank
  | otherwise  = mdo
      (b, _) <- elDynAttr' "button" (attrs <$> playing) $ dynText (glyph <$> playing)
      ends    <- switchHold never =<< dyn (sound <$> playing)
      playing <- holdDyn False $ leftmost [False <$ ends, not <$> tag (current playing) (domEvent Click b)]
      pure ()
  where
    glyph on = if on then "■" else "▶"
    attrs on = "class" =: "switcher__btn radio__btn" <> "type" =: "button"
               <> "title" =: (if on then "Parar" else "Oír")
    sound False = pure never
    sound True  = do
      (a, _) <- elAttr' "audio" ("src" =: url <> "autoplay" =: "autoplay") blank
      let raw = DOM.uncheckedCastTo DOM.HTMLElement (_element_raw a)
      wrapDomEvent raw (`DOM.on` DOM.ended) (pure ())

-- | La tabla con su cabecera y esas filas.
table :: DomBuilder t m => m () -> m ()
table rows = elClass "table" "radio" $ do
  el "thead" $ el "tr" $ mapM_ (el "th" . text) ["Hora", "", "Driver", "Team"]
  el "tbody" rows
