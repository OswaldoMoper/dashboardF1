{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | Widget de Live timing (categoría Timing).
--
-- Renderiza una tabla con las filas de 'LiveTimingRow' del dominio compartido
-- ('Common.Types'). Modela los tres estados del fetch
-- ('Loading' \/ 'Failed' \/ 'Loaded'); ya no hay datos dummy locales.
--
-- __La tarjeta no pide: recibe__ el directo que monta la página ('Widgets.Live').
--
-- __Lo que se enseña y de dónde salió son dos cosas, y las pintan dos sitios.__ La
-- tabla sale de 'Widgets.LiveTiming.Helper.liveStateOf', que mira solo si hay filas; el indicador @● Live@
-- de la cabecera sale de 'Widgets.Live.Helper.indicatorOf'. Por eso un fallo puntual no
-- borra la tabla —la conserva desde el 2026-09-11 (c)— y aun así se ve: lo dice el
-- indicador, no el cuerpo.
--
-- __Cada celda lleva la clase de su columna__ ('Common.Columns.liveColumnClass'):
-- las columnas se pueden cerrar desde «Columnas ▾», y una regla por posición
-- (@nth-child@) cambiaría de columna al cerrar otra.
module Widgets.LiveTiming where

import           Client                      (decodeXhr, getReq)
import           Common.Columns              (LiveColumn (..), SectorColour,
                                              liveColumnClass, liveColumnLabel,
                                              sectorCell, sectorClass,
                                              shownColumns)
import           Common.Group                (bestPerSession, fromTag)
import           Common.Highlight            (shortcutClickable)
import           Common.Pilots               (highlightEdge, highlightFill)
import           Common.Route                (livePathFor)
import           Common.Session              (SessionKey, notFoundNotice,
                                              notRunNotice, sessionQuery)
import           Common.Types                (DriverStatus (..), LiveTable (..),
                                              LiveTimingRow (..), RowBreak (..),
                                              bestLapMarks, cutOffLabel,
                                              lapSeconds, statusLabel)
import           Control.Monad               (forM, forM_, when)
import           Control.Monad.IO.Class      (liftIO)
import           Data.List                   (zip4)
import           Data.Map                    (Map)
import qualified Data.Map                    as Map
import           Data.Maybe                  (fromMaybe, isJust, listToMaybe)
import           Data.Set                    (Set)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import qualified GHCJS.DOM.Types             as DOM (Element (..), liftJSM)
import qualified Language.Javascript.JSaddle as JS
import           Reflex.Dom
import           Widgets.Card                (CardExtras (..), closeButton,
                                              tableRowsStyle)
import           Widgets.Columns             (tableColumns)
import           Widgets.Live                (LiveView (..), liveBadge)
import           Widgets.Live.Helper         (indicatorOf, sessionOf)
import           Widgets.LiveTiming.Helper   (LiveState (..), hasTable,
                                              liveViewOf)

-- | Tabla de live timing, alimentada por el directo que le pasa quien la monta, con lo que
-- quien la monta le pone dentro ('Widgets.Card.CardExtras'): junto al título, bajo la
-- cabecera (lo que devuelve es lo que devuelve la tarjeta), las filas que destaca
-- ('Common.Pilots.highlightFill') y las sesiones que suma: con alguna, la Best Lap lleva una
-- cifra por sesión ('bestCell'), lado a lado si la tabla cabe así en su ancho ('sideFits') y si
-- no una debajo de otra. Devuelve también la sigla de cada pulsación en la celda del piloto
-- (2026-11-24 (l)); la celda lleva cursor de mano solo si pulsarla cambia algo
-- ('Common.Highlight.shortcutClickable').
--
-- Las columnas de «Columnas ▾» empiezan en @start@ y cada @put@ las sustituye, las dos en la
-- forma de 'Common.Columns.liveColumnsToSaved' ('Nothing', las de fábrica); devuelve cada
-- cambio en esa misma forma, también los que llegan por @put@ ('Widgets.Columns.tableColumns').
liveTimingWidget :: MonadWidget t m
                 => Dynamic t (Maybe SessionKey) -> LiveView t -> CardExtras t m a
                 -> Maybe ([Text], [Text]) -> Event t (Maybe ([Text], [Text]))
                 -> m (a, Event t Text, Event t (Maybe ([Text], [Text])))
liveTimingWidget session live extras start put = divClass "widget widget--live-timing" $ do
  cutOff <- holdUniqDyn ((cutOffLabel =<<) . sessionOf <$> lvPoll live)
  state <- holdUniqDyn (liveViewOf <$> (isJust <$> session) <*> lvDelay live <*> lvWait live <*> lvPoll live)
  (chosen, changes) <- divClass "widget__head" $ do
    el "h2" $ do
      text "Live Timing"
      elClass "span" "live-timing__cutoff" $ dynText (fromMaybe "" <$> cutOff)
    cardBeside extras
    c <- tableColumns (hasTable <$> state) start put
    liveBadge (lvDelay live) (indicatorOf <$> (isJust <$> session) <*> lvPoll live)
    closeButton
    pure c
  out <- cardUnder extras
  marked <- holdUniqDyn (cardHighlight extras)
  grouped <- holdUniqDyn (cardGrouped extras)
  sessions <- holdUniqDyn (cardSessions extras)
  added <- addedTables (snd <$> sessions)
  let from = fromSessions <$> sessions <*> added
  rec (box, taps) <- elDynAttr' "div" (boxAttrs <$> state) $
        switchHold never =<< dyn (renderState <$> chosen <*> marked <*> grouped <*> from <*> side <*> state)
      changed <- watchBox (_element_raw box)
      fits    <- performEvent (DOM.liftJSM (sideFits (_element_raw box)) <$ changed)
      side    <- holdUniqDyn =<< holdDyn False fits
  pure (out, taps, changes)
  where
    -- Las filas de la tabla: la cabecera, las de los pilotos y las rayas con texto.
    boxAttrs (Loaded rows breaks _) =
      "class" =: "live-timing__box"
        <> tableRowsStyle (1 + length rows + length [() | Just (BreakKnockedOut _) <- breaks])
    boxAttrs _ = "class" =: "live-timing__box"

    fromSessions (Just viewed, ks@(_ : _)) tables =
      Just (viewed, [(k, rows) | k <- ks, Just rows <- [Map.lookup k tables]])
    fromSessions _ _ = Nothing

    renderState :: DomBuilder t m
                => ([LiveColumn], Set LiveColumn) -> [Text] -> [Text] -> Maybe (SessionKey, [(SessionKey, [LiveTimingRow])]) -> Bool
                -> LiveState -> m (Event t Text)
    renderState _ _ _ _ _ Loading =
      never <$ elClass "p" "status status--loading" (text "Cargando…")
    renderState _ _ _ _ _ Failed =
      never <$ elClass "p" "status status--error" (text "Error al cargar /api/live")
    renderState _ _ _ _ _ (Waiting label) =
      never <$ elClass "p" "status status--loading" (text label)
    renderState _ _ _ _ _ NotRun =
      never <$ elClass "p" "status status--empty" (text notRunNotice)
    renderState _ _ _ _ _ NotFound =
      never <$ elClass "p" "status status--empty" (text notFoundNotice)
    renderState chosen marked grouped from side (Loaded rows breaks overs) =
      elClass "table" ("live-timing" <> if side then " live-timing--side" else "") $ do
        el "thead" $ el "tr" $
          forM_ cols $ \c -> elClass "th" (liveColumnClass c) $ do
            text (liveColumnLabel c)
            case (c, from) of
              (ColBestLap, Just (viewed, tables)) -> bestHeads viewed (map fst tables)
              _                                   -> blank
        el "tbody" $
          leftmost <$> mapM (row cols marked grouped from) (zip4 rows (bestLapMarks rows) breaks overs)
      where
        cols = uncurry shownColumns chosen

    -- Las etiquetas de las sesiones de la Best Lap, una sobre cada cifra; solo se ven lado a
    -- lado, cuando las filas no las llevan (2026-11-21 (ag)).
    bestHeads :: DomBuilder t m => SessionKey -> [SessionKey] -> m ()
    bestHeads viewed ks =
      elClass "span" "live-timing__heads" $
        forM_ (viewed : ks) $ \k ->
          elClass "span" "live-timing__head" $ fromLabel viewed k

    row :: DomBuilder t m
        => [LiveColumn] -> [Text] -> [Text] -> Maybe (SessionKey, [(SessionKey, [LiveTimingRow])])
        -> (LiveTimingRow, (Bool, Bool), Maybe RowBreak, Bool) -> m (Event t Text)
    row cols marked grouped from (r, marks, brk, over) = do
      case brk of
        Just (BreakKnockedOut label) ->
          elClass "tr" "live-timing__break" $
            elAttr "td" ("colspan" =: T.pack (show (length cols))) $ text label
        _ -> blank
      elAttr "tr" ("class" =: rowClass r brk <> lit highlightFill) $
        fmap leftmost $ forM (zip [0 :: Int ..] cols) $ \(i, c) -> do
          (cell, _) <- elAttr' "td" ("class" =: tapClass c (cellClass c (if isJust from then (False, False) else marks) r)
                                      <> sectorTitle c r
                                      <> (if i == 0 then lit highlightEdge else mempty)) $
            case (c, from) of
              (ColBestLap, Just (viewed, tables)) -> bestCell viewed tables marks r
              _                                   -> text (cellText c over r)
          pure (if c == ColDriver then ltDriver r <$ domEvent Click cell else never)
      where
        tapClass ColDriver cls
          | shortcutClickable grouped (ltDriver r) = cls <> " shortcut-tap"
        tapClass _ cls = cls
        lit f
          | ltDriver r `elem` marked = "style" =: f (ltDriver r)
          | otherwise                = mempty

    -- La Best Lap con las sesiones que suma la tarjeta (2026-11-21 (z), (aa)): la de la sesión que
    -- se ve, con su negrita y su morado, y detrás una por sesión sumada, en su orden; la más rápida
    -- de cada una, en morado tenue. Cada cifra lleva la etiqueta de su sesión (2026-11-20 (n)); donde
    -- una sesión no trae al piloto, un hueco, para que lado a lado cada sesión quede en su columna.
    bestCell :: DomBuilder t m
             => SessionKey -> [(SessionKey, [LiveTimingRow])] -> (Bool, Bool) -> LiveTimingRow -> m ()
    bestCell viewed tables (sessionBest, partBest) r = do
      figure (["live-timing__best--session" | sessionBest] <> ["live-timing__best--part" | partBest]) viewed (ltBestLap r)
      forM_ (bestPerSession tables r) $ \(k, fig) -> case fig of
        Just (lap, fastest) -> figure ["live-timing__fig--other-fastest" | fastest] k lap
        Nothing             -> elClass "span" "live-timing__fig live-timing__fig--none" blank
      where
        figure extra k lap =
          elClass "span" (T.unwords ("live-timing__fig" : extra)) $ do
            text lap
            when (isJust (lapSeconds lap)) $ fromLabel viewed k

    -- La etiqueta de la sesión de una cifra, vista desde @viewed@: la que se ve, tenue; otra, con
    -- contorno (2026-11-20 (n)).
    fromLabel :: DomBuilder t m => SessionKey -> SessionKey -> m ()
    fromLabel viewed k =
      elClass "span" ("live-timing__from " <> if k == viewed then "live-timing__from--here" else "live-timing__from--other") $
        text (fromTag viewed k)

    -- Un abandono gana a «>107 %»: dice más de por qué la fila no cuenta.
    cellText :: LiveColumn -> Bool -> LiveTimingRow -> Text
    cellText ColPos _      = T.pack . show . ltPosition
    cellText ColDriver _   = ltDriver
    cellText ColTeam _     = ltTeam
    cellText ColGap _      = ltGap
    cellText ColInterval _ = ltInterval
    cellText ColLastLap _  = ltLastLap
    cellText ColBestLap _  = ltBestLap
    cellText ColS1 _       = fst . sectorAt 0
    cellText ColS2 _       = fst . sectorAt 1
    cellText ColS3 _       = fst . sectorAt 2
    cellText ColState over = \r ->
      if over && ltStatus r == Running then ">107 %" else statusLabel (ltStatus r)

    -- La más rápida de la sesión, en negrita; la de la parte en curso, en morado
    -- ('Common.Types.bestLapMarks'); un sector, con el modificador de su color
    -- ('Common.Columns.sectorClass').
    cellClass :: LiveColumn -> (Bool, Bool) -> LiveTimingRow -> Text
    cellClass ColBestLap (session, part) _ =
      T.unwords $
        [liveColumnClass ColBestLap]
          <> ["live-timing__best--session" | session]
          <> ["live-timing__best--part" | part]
    cellClass c _ r = case sectorIndex c of
      Just n  -> T.unwords (filter (not . T.null) [liveColumnClass c, sectorClass (snd (sectorAt n r))])
      Nothing -> liveColumnClass c

    -- La mejor marca del piloto en el sector, como @title@; nada si no la hay.
    sectorTitle :: LiveColumn -> LiveTimingRow -> Map Text Text
    sectorTitle c r = case sectorIndex c >>= \n -> listToMaybe (drop n (ltSectorBests r)) of
      Just best | not (T.null best) -> "title" =: ("Mejor: " <> best)
      _                             -> mempty

    -- El sector @n@ (desde 0) de la fila; sin marca, «-» sin color.
    sectorAt :: Int -> LiveTimingRow -> (Text, Maybe SectorColour)
    sectorAt n = maybe ("-", Nothing) sectorCell . listToMaybe . drop n . ltSectorMarks

    sectorIndex :: LiveColumn -> Maybe Int
    sectorIndex ColS1 = Just 0
    sectorIndex ColS2 = Just 1
    sectorIndex ColS3 = Just 2
    sectorIndex _     = Nothing

    -- Modificador solo cuando hay algo que señalar: 16 de las 22 filas de una
    -- carrera son 'Running', y emitir un modificador que no modifica nada
    -- convierte la clase en ruido.
    --
    -- __Las tres marcas comparten modificador y no llevan uno cada una.__ La
    -- distinción la hace la sigla de la celda, que es texto y se lee; el
    -- modificador solo dice «esta fila no cuenta para la carrera», que es lo
    -- mismo en los tres casos. Tres reglas de color para tres estados que el
    -- usuario ya distingue leyendo serían tres cosas que mantener sincronizadas
    -- con el tipo de 'common'.
    --
    -- El eliminado y la raya roja van aparte: un eliminado no ha dejado de correr
    -- por avería, y la raya marca dónde empieza la zona, no una fila distinta.
    rowClass :: LiveTimingRow -> Maybe RowBreak -> Text
    rowClass r brk =
      T.unwords $
        ["live-timing__row"]
          <> ["live-timing__row--out" | ltStatus r /= Running]
          <> ["live-timing__row--knocked" | ltKnockedOut r]
          <> ["live-timing__row--cut" | brk == Just BreakCut]

-- | Las filas de cada sesión de @keys@, pedidas a @/api/live@ cada vez que cambian; hasta que
-- llegan, las de antes. Una sesión cuya petición falla no está.
addedTables :: MonadWidget t m => Dynamic t [SessionKey] -> m (Dynamic t (Map SessionKey [LiveTimingRow]))
addedTables keys = do
  pb <- getPostBuild
  let asked = Map.fromList . map (\k -> (k, getReq (livePathFor (sessionQuery (Just k))))) <$> leftmost [updated keys, tag (current keys) pb]
  resp <- performRequestsAsync (ffilter (not . Map.null) asked)
  holdDyn Map.empty (Map.mapMaybe (fmap liveRows . decodeXhr) <$> resp)

-- | Si la tabla de @box@ cabe en su ancho con las cifras de la Best Lap lado a lado (2026-11-21
-- (z), la regla del «VS»: cabe o no cabe): una copia de la tabla en esa forma, invisible y a su
-- ancho natural, se mide contra el de @box@ y se quita en el mismo paso. Sin tabla, no.
sideFits :: DOM.Element -> JS.JSM Bool
sideFits box = do
  f <- JS.eval probe
  JS.valToBool =<< JS.call f f [JS.toJSVal box]
  where
    probe :: Text
    probe =
      "(function (b) { var t = b.querySelector('table.live-timing'); if (!t) return false;\
      \ var c = t.cloneNode(true); c.classList.add('live-timing--side', 'live-timing--probe');\
      \ b.appendChild(c); var w = c.offsetWidth; b.removeChild(c); return w <= b.clientWidth; })"

-- | Un evento cada vez que cambia el tamaño de @box@ o lo que tiene dentro (la copia de
-- 'sideFits' no cuenta). Observa desde que se monta, esté ya o no en la página, y no deja de
-- observar: los observadores se van con la caja.
watchBox :: MonadWidget t m => DOM.Element -> m (Event t ())
watchBox box = do
  (changes, fire) <- newTriggerEvent
  DOM.liftJSM $ do
    cb <- JS.function $ \_ _ _ -> liftIO (fire ())
    f  <- JS.eval watch
    () <$ JS.call f f [JS.toJSVal box, JS.toJSVal cb]
  pure changes
  where
    watch :: Text
    watch =
      "(function (b, cb) { function real(n) { return !(n.classList && n.classList.contains('live-timing--probe')); }\
      \ new ResizeObserver(function () { cb(); }).observe(b);\
      \ new MutationObserver(function (ms) { if (ms.some(function (m) { return [].some.call(m.addedNodes, real)\
      \ || [].some.call(m.removedNodes, real); })) cb(); }).observe(b, { childList: true }); })"
