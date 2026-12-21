{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Widget «Control de carrera» (2026-11-25 (f), 2026-11-26 (p)): los avisos de la sesión
-- que se ve, lo más nuevo arriba, con la hora del navegador y la del circuito, filtrados
-- por tipo («Tipos ▾», recordado en el navegador) y con las filas de los destacados
-- resaltadas. Qué tipo es cada aviso, cuáles se enseñan y las horas: 'Common.RaceControl'.
--
-- __Pide sus avisos ella__ (@GET \/api\/race-control@), como dice
-- 'Widgets.Fetched.sessionPoll'.
--
-- __El diferido corta por el reloj del navegador__: con retraso, solo los publicados hasta
-- hace ese retraso ('Widgets.Fetched.Helper.delayCutoff'). La hora del circuito sale
-- del desfase de la sesión que enseña el directo ('Common.Types.siGmtOffset').
module Widgets.RaceControl
  ( raceControlWidget
  ) where

import           Common.Pilots               (highlightEdge, highlightFill)
import           Common.RaceControl          (RaceControl (..), circuitClock,
                                              clockAt, kindCounts, kindLabel,
                                              kindsFromStored, kindsKey,
                                              messageDriver, messageKind,
                                              messageKinds, shownMessages,
                                              storedKinds)
import           Common.Route                (raceControlPathFor)
import           Common.Session              (SessionKey)
import           Common.Shown                (delayWaitLabel)
import           Common.Types                (SessionInfo (..))
import           Control.Monad               (forM_)
import qualified Data.Map                    as Map
import           Data.Maybe                  (isJust)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import           Language.Javascript.JSaddle (liftJSM)
import           Reflex.Dom
import           Stored                      (readStored, writeStored)
import           Widgets.Card                (CardExtras (..), closeButton)
import           Widgets.Checks              (checksMenu)
import           Widgets.Fetched             (browserNow, sessionPoll, zoneOf)
import           Widgets.Fetched.Helper      (Fetched (..), delayCutoff,
                                              sessionLabel)
import           Widgets.Live                (LiveView (..), liveBadge)
import           Widgets.Live.Helper         (indicatorOf, sessionOf)
import           Widgets.RaceControl.Helper  (RaceControlView (..),
                                              raceControlViewOf)

-- | La tarjeta, con lo que quien la monta le pone dentro ('Widgets.Card.CardExtras'):
-- junto al título, bajo la cabecera (lo que devuelve es lo que devuelve la tarjeta) y los
-- pilotos cuyos avisos se resaltan.
raceControlWidget :: MonadWidget t m => Dynamic t (Maybe SessionKey) -> LiveView t -> CardExtras t m a -> m a
raceControlWidget session live extras = divClass "widget widget--race-control" $ do
  saved   <- liftJSM (readStored kindsKey)
  avisos  <- sessionPoll raceControlPathFor session
  zone    <- zoneOf (newestAt <$> avisos)
  clock   <- browserNow
  cutoff  <- holdUniqDyn (delayCutoff <$> lvDelay live <*> clock)
  counts  <- holdUniqDyn (countsOf <$> cutoff <*> avisos)
  kinds   <- divClass "widget__head" $ do
    el "h2" $ text "Control de carrera"
    elClass "span" "race-control__session" $ dynText (sessionLabel . sessionOf <$> lvPoll live)
    cardBeside extras
    k <- checksMenu "Tipos ▾" messageKinds kindLabel (Just counts) (kindsFromStored saved)
    liveBadge (lvDelay live) (indicatorOf <$> (isJust <$> session) <*> lvPoll live)
    closeButton
    pure k
  performEvent_ (liftJSM . writeStored kindsKey . storedKinds <$> updated kinds)
  out     <- cardUnder extras
  marked  <- holdUniqDyn (cardHighlight extras)
  offset  <- holdUniqDyn ((siGmtOffset =<<) . sessionOf <$> lvPoll live)
  wait    <- holdUniqDyn (fmap . delayWaitLabel <$> lvDelay live <*> lvWait live)
  shown   <- holdUniqDyn (raceControlViewOf <$> kinds <*> cutoff <*> wait <*> avisos)
  dyn_ (renderView <$> zone <*> marked <*> offset <*> shown)
  pure out
  where
    countsOf cutoff (Got xs) = kindCounts (shownMessages (Set.fromList messageKinds) cutoff xs)
    countsOf _      _        = Map.empty
    -- La zona del navegador se toma en la hora del aviso más nuevo que llegó.
    newestAt (Got xs@(_ : _)) = Just (maximum (map rcAt xs))
    newestAt _                = Nothing

-- | El cuerpo de la tarjeta, con la zona del navegador (segundos al este de UTC), los
-- pilotos destacados y el desfase del circuito.
renderView :: DomBuilder t m => Int -> [Text] -> Maybe Int -> RaceControlView -> m ()
renderView _ _ _ Loading =
  elClass "p" "status status--loading" $ text "Cargando…"
renderView _ _ _ Broken =
  elClass "p" "status status--error" $ text "Error al cargar /api/race-control"
renderView _ _ _ (Waiting l) =
  elClass "p" "status status--loading" $ text l
renderView _ _ _ NoMessages = do
  table (pure ())
  elClass "p" "status status--empty" $ text "Sin avisos en esta sesión."
renderView _ _ _ AllHidden =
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
