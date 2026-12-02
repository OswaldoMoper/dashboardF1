{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | Widget «Control de carrera» (2026-11-25 (f), 2026-11-26 (p)): los avisos de la sesión
-- que se ve, lo más nuevo arriba, con la hora del navegador y la del circuito, filtrados
-- por tipo («Tipos ▾», recordado en el navegador) y con las filas de los destacados
-- resaltadas. Qué tipo es cada aviso, cuáles se enseñan y las horas: 'Common.RaceControl'.
--
-- __Pide sus avisos ella__ (@GET \/api\/race-control@): al montarse, al cambiar la sesión
-- que se ve y, en el directo, cada 'liveRefreshSeconds' si no hay otra petición en vuelo.
-- Una respuesta de una sesión que ya no se ve no cuenta.
--
-- __El diferido corta por el reloj del navegador__: con retraso, solo los publicados hasta
-- hace ese retraso ('Widgets.RaceControl.Helper.delayCutoff'). La hora del circuito sale
-- del desfase de la sesión que enseña el directo ('Common.Types.siGmtOffset').
module Widgets.RaceControl
  ( raceControlWidget
  ) where

import           Client                     (fetchJsonWith, stillFor)
import           Common.Pilots              (highlightEdge, highlightFill)
import           Common.RaceControl         (MessageKind, RaceControl (..),
                                             circuitClock, clockAt, kindCounts,
                                             kindLabel, kindsFromStored,
                                             kindsKey, messageDriver,
                                             messageKind, messageKinds,
                                             shownMessages, storedKinds)
import           Common.Route               (raceControlPathFor)
import           Common.Session             (SessionKey, sessionQuery)
import           Common.Shown               (liveRefreshSeconds,
                                             liveRequestTimeoutSeconds)
import           Common.Types               (SessionInfo (..))
import           Control.Monad              (forM_)
import           Control.Monad.IO.Class     (liftIO)
import           Data.Map                   (Map)
import qualified Data.Map                   as Map
import           Data.Maybe                 (isJust, isNothing)
import           Data.Set                   (Set)
import qualified Data.Set                   as Set
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import           Data.Time.Clock            (UTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX      (utcTimeToPOSIXSeconds)
import           Language.Javascript.JSaddle (JSM, eval, liftJSM, valToNumber)
import           Reflex.Dom
import           Stored                     (readStored, writeStored)
import           Widgets.Card               (CardExtras (..))
import           Widgets.Live               (LiveView (..), liveBadge)
import           Widgets.Live.Helper        (indicatorOf, sessionOf)
import           Widgets.RaceControl.Helper (Avisos (..), AvisosEvent (..),
                                             RaceControlView (..), avisosStep,
                                             delayCutoff, raceControlViewOf,
                                             sessionLabel)

-- | La tarjeta, con lo que quien la monta le pone dentro ('Widgets.Card.CardExtras'):
-- junto al título, bajo la cabecera (lo que devuelve es lo que devuelve la tarjeta) y los
-- pilotos cuyos avisos se resaltan.
raceControlWidget :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> LiveView t -> CardExtras t m a -> m a
raceControlWidget session live extras = divClass "widget widget--race-control" $ do
  saved   <- liftJSM (readStored kindsKey)
  avisos  <- raceControlPoll session
  zone    <- zoneOf avisos
  clock   <- browserNow
  cutoff  <- holdUniqDyn (delayCutoff <$> lvDelay live <*> clock)
  counts  <- holdUniqDyn (countsOf <$> cutoff <*> avisos)
  kinds   <- divClass "widget__head" $ do
    el "h2" $ text "Control de carrera"
    elClass "span" "race-control__session" $ dynText (sessionLabel . sessionOf <$> lvPoll live)
    cardBeside extras
    k <- kindsMenu (kindsFromStored saved) counts
    liveBadge (lvDelay live) (indicatorOf <$> (isJust <$> session) <*> lvPoll live)
    pure k
  performEvent_ (liftJSM . writeStored kindsKey . storedKinds <$> updated kinds)
  out     <- cardUnder extras
  marked  <- holdUniqDyn (cardHighlight extras)
  offset  <- holdUniqDyn ((siGmtOffset =<<) . sessionOf <$> lvPoll live)
  shown   <- holdUniqDyn (raceControlViewOf <$> kinds <*> cutoff <*> avisos)
  dyn_ (renderView <$> zone <*> marked <*> offset <*> shown)
  pure out
  where
    countsOf cutoff (Got xs) = kindCounts (shownMessages (Set.fromList messageKinds) cutoff xs)
    countsOf _      _        = Map.empty

-- | Los avisos de la sesión que se ve ('Avisos'), pedidos como dice el módulo.
raceControlPoll :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> m (Dynamic t Avisos)
raceControlPoll session = mdo
  pb   <- getPostBuild
  tick <- tickLossyFromPostBuildTime (fromIntegral liveRefreshSeconds)
  let idle = (\s b -> isNothing s && not b) <$> current session <*> current busy
      asks = leftmost [updated session, tag (current session) pb, tag (current session) (gate idle tick)]
  resp <- fetchJsonWith ((\k -> (k, raceControlPathFor (sessionQuery k))) <$> asks)
  lost <- delay (fromIntegral liveRequestTimeoutSeconds) asks
  let mine = stillFor (current session) resp
      gone = stillFor (current session) ((\k -> (k, ())) <$> lost)
  busy <- holdDyn False (leftmost [True <$ asks, False <$ mine, False <$ gone])
  foldDyn avisosStep Pending $
    leftmost [Restart <$ updated session, Arrived <$> mine]

-- | La zona del navegador, en segundos al este de UTC, en la hora del aviso más nuevo que
-- llegó, o en la de ahora si no llegó ninguno: la de una sesión pasada puede no ser la
-- de hoy, por el horario de verano.
zoneOf :: MonadWidget t m => Dynamic t Avisos -> m (Dynamic t Int)
zoneOf avisos = do
  now0  <- liftJSM (zoneAt Nothing)
  at    <- holdUniqDyn (newestAt <$> avisos)
  zones <- performEvent (liftJSM . zoneAt <$> updated at)
  holdDyn now0 zones
  where
    newestAt (Got xs@(_ : _)) = Just (maximum (map rcAt xs))
    newestAt _                = Nothing

-- | La zona del navegador en ese instante (segundos desde 1970), o ahora.
zoneAt :: Maybe Int -> JSM Int
zoneAt at = negate . (* 60) . round <$> (valToNumber =<< eval script)
  where
    script = "new Date(" <> maybe "" (\s -> T.pack (show s) <> "000") at <> ").getTimezoneOffset()"

-- | La hora del navegador en segundos desde 1970, puesta al día cada segundo.
browserNow :: MonadWidget t m => m (Dynamic t Int)
browserNow = do
  start <- liftIO getCurrentTime
  tick  <- tickLossyFromPostBuildTime 1
  holdDyn (posix start) (posix . _tickInfo_lastUTC <$> tick)
  where
    posix :: UTCTime -> Int
    posix = floor . utcTimeToPOSIXSeconds

-- | «Tipos ▾»: un botón que abre, flotando encima de la tabla, una casilla por tipo con
-- cuántos avisos hay de él; se cierra con el botón o pulsando fuera, como
-- 'Widgets.LiveTiming.columnsMenu'. Devuelve los tipos que se ven.
kindsMenu :: MonadWidget t m => Set MessageKind -> Dynamic t (Map MessageKind Int) -> m (Dynamic t (Set MessageKind))
kindsMenu initial counts = elClass "div" "race-control__kinds" $ mdo
  (btn, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "race-control__kinds-btn") $
    text "Tipos ▾"
  backdrop <- dyn (layer <$> open)
  outside  <- switchHold never backdrop
  open     <- foldDyn ($) False $
    leftmost [not <$ domEvent Click btn, const False <$ outside]
  toggles  <- elDynAttr "div" (panelAttrs <$> open) $
    leftmost <$> mapM box messageKinds
  foldDyn (\(k, on) -> if on then Set.insert k else Set.delete k) initial toggles
  where
    layer True = do
      (e, _) <- elClass' "div" "race-control__backdrop" blank
      pure (domEvent Click e)
    layer False = pure never
    panelAttrs True  = "class" =: "race-control__kinds-panel"
    panelAttrs False = "class" =: "race-control__kinds-panel" <> "hidden" =: ""
    box k = elClass "label" "race-control__kind" $ do
      input <- inputElement $
        def
          & inputElementConfig_initialChecked .~ Set.member k initial
          & initialAttributes .~ ("type" =: "checkbox")
      text (kindLabel k)
      elClass "span" "race-control__count" $
        dynText (T.pack . show . Map.findWithDefault 0 k <$> counts)
      pure ((,) k <$> _inputElement_checkedChange input)

-- | El cuerpo de la tarjeta, con la zona del navegador (segundos al este de UTC), los
-- pilotos destacados y el desfase del circuito.
renderView :: DomBuilder t m => Int -> [Text] -> Maybe Int -> RaceControlView -> m ()
renderView _ _ _ Loading =
  elClass "p" "status status--loading" $ text "Cargando…"
renderView _ _ _ Broken =
  elClass "p" "status status--error" $ text "Error al cargar /api/race-control"
renderView _ _ _ NoMessages = do
  table (pure ())
  elClass "p" "status status--empty" $ text "Sin avisos en esta sesión."
renderView _ _ _ AllHidden = do
  table (pure ())
  elClass "p" "status status--empty" $ text "Ningún aviso de los tipos elegidos."
renderView zone marked offset (Messages ms) =
  table (forM_ ms row)
  where
    row m = elAttr "tr" (paint highlightFill) $ do
      elAttr "td" ("class" =: "race-control__clock" <> paint highlightEdge) $
        text (clockAt zone (rcAt m))
      elClass "td" "race-control__clock race-control__circuit" $
        text (circuitClock offset (rcAt m))
      elClass "td" "race-control__type" $ text (kindLabel (messageKind m))
      elClass "td" "race-control__message" $ text (rcMessage m)
      where
        paint style = maybe mempty (("style" =:) . style) (messageDriver marked m)

-- | La tabla con su cabecera y esas filas.
table :: DomBuilder t m => m () -> m ()
table rows = elClass "table" "race-control" $ do
  el "thead" $ el "tr" $ mapM_ (el "th" . text) ["Tu hora", "Circuito", "Tipo", "Aviso"]
  el "tbody" rows
