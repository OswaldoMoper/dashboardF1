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

import           Client                    (decodeXhr, getReq)
import           Common.Columns            (LiveColumn (..), canClose,
                                            liveColumnClass, liveColumnLabel,
                                            liveColumnsFromSaved,
                                            liveColumnsToSaved,
                                            menuColumns, moveTo,
                                            shownColumns, stepDown, stepUp,
                                            toggleColumn)
import           Common.Group              (bestPerSession, fromTag)
import           Common.Highlight          (shortcutClickable)
import           Common.Pilots             (highlightEdge, highlightFill)
import           Common.Route              (livePathFor)
import           Common.Session            (SessionKey, notFoundNotice,
                                            notRunNotice, sessionQuery)
import           Common.Types              (DriverStatus (..), LiveTable (..),
                                            LiveTimingRow (..), RowBreak (..),
                                            bestLapMarks, cutOffLabel,
                                            lapSeconds, statusLabel)
import           Control.Monad             (forM, forM_, when)
import           Control.Monad.IO.Class    (liftIO)
import           Data.List                 (elemIndex, zip4)
import           Data.Map                  (Map)
import qualified Data.Map                  as Map
import           Data.Maybe                (fromMaybe, isJust, isNothing)
import           Data.Set                  (Set)
import qualified Data.Set                  as Set
import           Data.Text                 (Text)
import qualified Data.Text                 as T
import qualified GHCJS.DOM                 as DOM (currentWindowUnchecked)
import qualified GHCJS.DOM.DOMRectReadOnly as DOM (getBottom, getLeft, getTop,
                                                   getWidth)
import qualified GHCJS.DOM.Element         as DOM (getBoundingClientRect)
import qualified GHCJS.DOM.EventM          as DOM (event, mouseClientXY, on,
                                                   preventDefault)
import qualified GHCJS.DOM.GlobalEventHandlers as DOM (keyDown, mouseDown,
                                                       mouseMove, mouseUp)
import qualified GHCJS.DOM.KeyboardEvent   as Key (getKey)
import qualified GHCJS.DOM.MouseEvent      as Mouse (getButton)
import qualified GHCJS.DOM.Types           as DOM (Element (..),
                                                   HTMLElement (..),
                                                   MouseEvent (..), liftJSM,
                                                   uncheckedCastTo)
import qualified Language.Javascript.JSaddle as JS
import           Reflex.Dom
import           Widgets.Card              (CardExtras (..), closeButton,
                                            tableRowsStyle)
import           Widgets.Live              (LiveView (..), liveBadge)
import           Widgets.Live.Helper       (indicatorOf, sessionOf)
import           Widgets.LiveTiming.Helper (LiveState (..), hasTable,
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
-- cambio en esa misma forma, también los que llegan por @put@.
liveTimingWidget :: MonadWidget t m
                 => Dynamic t (Maybe SessionKey) -> LiveView t -> CardExtras t m a
                 -> Maybe ([Text], [Text]) -> Event t (Maybe ([Text], [Text]))
                 -> m (a, Event t Text, Event t (Maybe ([Text], [Text])))
liveTimingWidget session live extras start put = divClass "widget widget--live-timing" $ do
  cutOff <- holdUniqDyn ((cutOffLabel =<<) . sessionOf <$> lvPoll live)
  state <- holdUniqDyn (liveViewOf <$> (isJust <$> session) <*> lvDelay live <*> lvWait live <*> lvPoll live)
  chosen <- divClass "widget__head" $ do
    el "h2" $ do
      text "Live Timing"
      elClass "span" "live-timing__cutoff" $ dynText (fromMaybe "" <$> cutOff)
    cardBeside extras
    c <- columnsMenu (hasTable <$> state) (liveColumnsFromSaved start) (liveColumnsFromSaved <$> put)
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
  pure (out, taps, liveColumnsToSaved <$> updated chosen)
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
          (cell, _) <- elAttr' "td" ("class" =: tapClass c (cellClass c (if isJust from then (False, False) else marks))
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
    cellText ColState over = \r ->
      if over && ltStatus r == Running then ">107 %" else statusLabel (ltStatus r)

    -- La más rápida de la sesión, en negrita; la de la parte en curso, en morado
    -- ('Common.Types.bestLapMarks').
    cellClass :: LiveColumn -> (Bool, Bool) -> Text
    cellClass ColBestLap (session, part) =
      T.unwords $
        [liveColumnClass ColBestLap]
          <> ["live-timing__best--session" | session]
          <> ["live-timing__best--part" | part]
    cellClass c _ = liveColumnClass c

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

-- | «Columnas ▾»: un botón en el título que abre, flotando encima de la tabla, una
-- línea por columna que se puede cerrar ('Common.Columns.menuColumns'), y devuelve el
-- orden de esas columnas y las cerradas. Se cierra con el botón o pulsando fuera:
-- mientras está abierto, una capa transparente fija cubre la página y pulsarla lo
-- cierra (2026-10-02).
--
-- Cada línea lleva ⠿ delante de la casilla (2026-11-25 (m)). Arrastrar desde ⠿ la
-- lleva levantada con el puntero, deja su sitio tenue y una raya donde caerá; al soltar
-- va ahí ('Common.Columns.moveTo'). Con el foco en ⠿, ↑ y ↓ la mueven
-- ('Common.Columns.stepUp', 'Common.Columns.stepDown'). Las líneas no se vuelven a crear
-- al moverse (las coloca @order@ de CSS): el foco y las casillas siguen en la suya.
--
-- Una casilla se apaga cuando cerrarla dejaría sin ninguna de las que cuentan
-- ('Common.Columns.canClose'). Empieza con el orden y las cerradas de @start@, y cada
-- @put@ los sustituye.
--
-- Con @shown@ falso ocupa su sitio sin verse, para que la cabecera no salte, y se cierra
-- si estaba abierto.
columnsMenu :: MonadWidget t m
            => Dynamic t Bool -> ([LiveColumn], Set LiveColumn) -> Event t ([LiveColumn], Set LiveColumn)
            -> m (Dynamic t ([LiveColumn], Set LiveColumn))
columnsMenu shown start put = elDynClass "div" (wrapClass <$> shown) $ mdo
  (btn, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "live-timing__columns-btn") $
    text "Columnas ▾"
  backdrop <- dyn (layer <$> open)
  outside  <- switchHold never backdrop
  open     <- foldDyn ($) False $
    leftmost [not <$ domEvent Click btn, const False <$ outside, const False <$ ffilter not (updated shown)]
  (panel, ls) <- elDynAttr' "div" (panelAttrs <$> open) $ do
    ls' <- mapM (columnLine order held closed (snd start) (snd <$> put)) menuColumns
    elDynAttr "div" (markAttrs <$> held) blank
    lifted <- holdUniqDyn ((,) <$> (fmap heldCol <$> held) <*> closed)
    elDynAttr "div" (liftedAttrs <$> held) $ dyn_ (liftedBody <$> lifted)
    pure ls'
  let rows = Map.fromList (zip menuColumns [e | (e, _, _, _) <- ls])
  closed  <- foldDyn ($) (snd start) $ leftmost
    [ const . snd <$> put
    , leftmost [uncurry toggleColumn <$> t | (_, t, _, _) <- ls]
    ]
  starts  <- performEvent $
    attachWith (\o p -> DOM.liftJSM (measureHeld (_element_raw panel) rows o p)) (current order)
      (leftmost [p | (_, _, p, _) <- ls])
  holding <- holdUniqDyn (isJust <$> held)
  hand    <- switchHold never =<< dyn (windowHand <$> holding)
  let dropped = ffilter isNothing hand
  held    <- foldDyn ($) Nothing $ leftmost
    [ const . Just <$> starts
    , (\y -> fmap (\h -> h { heldY = y })) <$> fmapMaybe id hand
    , const Nothing <$ dropped
    ]
  order   <- foldDyn ($) (fst start) $ leftmost
    [ const . fst <$> put
    , attachWithMaybe (\h _ -> (\x -> moveTo (heldCol x) (dropIndex x)) <$> h) (current held) dropped
    , leftmost [s | (_, _, _, s) <- ls]
    ]
  pure ((,) <$> order <*> closed)
  where
    wrapClass True  = "live-timing__columns"
    wrapClass False = "live-timing__columns live-timing__columns--hidden"
    layer True = do
      (e, _) <- elClass' "div" "live-timing__backdrop" blank
      pure (domEvent Click e)
    layer False = pure never
    panelAttrs True  = "class" =: "live-timing__columns-panel"
    panelAttrs False = "class" =: "live-timing__columns-panel" <> "hidden" =: ""
    markAttrs Nothing  = "class" =: "live-timing__drop" <> "hidden" =: ""
    markAttrs (Just h) = "class" =: "live-timing__drop"
      <> "style" =: ("top: " <> px (markAt h - fst (heldPanel h) - 1))
    liftedAttrs Nothing  = "class" =: "live-timing__lifted" <> "hidden" =: ""
    liftedAttrs (Just h) =
      let (pTop, pLeft) = heldPanel h
          (l, w)        = heldLine h
       in "class" =: "live-timing__lifted"
            <> "style" =: ("top: " <> px (heldY h - heldGrab h - pTop) <> "; left: " <> px (l - pLeft + 8)
                           <> "; width: " <> px w)
    liftedBody (Just c, closedNow) = do
      elClass "span" "live-timing__grip" (text "⠿")
      elClass "span" "live-timing__column-label" $ do
        elAttr "input" ("type" =: "checkbox" <> "tabindex" =: "-1"
                        <> if Set.member c closedNow then mempty else "checked" =: "") blank
        text (liveColumnLabel c)
    liftedBody (Nothing, _) = blank
    px v = T.pack (show (round v :: Int)) <> "px"

-- | Una línea de «Columnas ▾»: ⠿ y la casilla, colocada según @order@. Devuelve la línea,
-- cada cambio de su casilla, cada vez que se coge su ⠿ con el botón izquierdo (con la
-- altura del puntero en px de la ventana) y cada movimiento con ↑ o ↓ desde ⠿. La casilla
-- empieza según @startClosed@ y cada @putClosed@ la pone como diga.
columnLine :: MonadWidget t m
           => Dynamic t [LiveColumn] -> Dynamic t (Maybe Held) -> Dynamic t (Set LiveColumn)
           -> Set LiveColumn -> Event t (Set LiveColumn) -> LiveColumn
           -> m (DOM.Element, Event t (LiveColumn, Bool), Event t (LiveColumn, Double), Event t ([LiveColumn] -> [LiveColumn]))
columnLine order held closed startClosed putClosed c = do
  (e, (grip, ticks)) <- elDynAttr' "div" (attrs <$> order <*> held) $ do
    (g, _) <- elAttr' "span" ("class" =: "live-timing__grip" <> "tabindex" =: "0") $ text "⠿"
    t <- elClass "label" "live-timing__column-label" $ do
      input <- inputElement $
        def
          & inputElementConfig_initialChecked .~ Set.notMember c startClosed
          & inputElementConfig_setChecked .~ (Set.notMember c <$> putClosed)
          & initialAttributes .~ ("type" =: "checkbox" <> if stuck startClosed then "disabled" =: "disabled" else mempty)
          & inputElementConfig_elementConfig . elementConfig_modifyAttributes
              .~ (disabledFor <$> updated closed)
      text (liveColumnLabel c)
      pure ((,) c <$> _inputElement_checkedChange input)
    pure (g, t)
  let gripEl = DOM.uncheckedCastTo DOM.HTMLElement (_element_raw grip)
  press <- fmapMaybe id <$> wrapDomEvent gripEl (`DOM.on` DOM.mouseDown) grab
  step  <- fmapMaybe id <$> wrapDomEvent gripEl (`DOM.on` DOM.keyDown) arrow
  pure (_element_raw e, ticks, (,) c <$> press, step)
  where
    attrs o h =
      "class" =: ("live-timing__column" <> if (heldCol <$> h) == Just c then " live-timing__column--held" else "")
        <> "style" =: ("order: " <> T.pack (show (fromMaybe 0 (elemIndex c o))))
    stuck closedNow = Set.notMember c closedNow && not (canClose closedNow c)
    disabledFor closedNow =
      "disabled" =: if stuck closedNow then Just "disabled" else Nothing
    grab = do
      which <- Mouse.getButton =<< DOM.event
      if which /= 0
        then pure Nothing
        else do
          DOM.preventDefault
          (_, y) <- DOM.mouseClientXY
          pure (Just (fromIntegral y))
    arrow = do
      k <- Key.getKey =<< DOM.event
      case (k :: Text) of
        "ArrowUp"   -> Just (stepUp c) <$ DOM.preventDefault
        "ArrowDown" -> Just (stepDown c) <$ DOM.preventDefault
        _           -> pure Nothing

-- | La línea de «Columnas ▾» que se lleva, en px de la ventana.
data Held = Held
  { heldCol    :: LiveColumn
  , heldGrab   :: Double             -- ^ del borde de arriba de la línea al puntero, al cogerla
  , heldPanel  :: (Double, Double)   -- ^ arriba e izquierda del panel
  , heldLine   :: (Double, Double)   -- ^ izquierda y ancho de la línea
  , heldOthers :: [(Double, Double)] -- ^ arriba y abajo de las demás líneas, en el orden del menú
  , heldY      :: Double             -- ^ el puntero
  }

-- | Mide el panel y sus líneas al coger la de @c@ con el puntero a la altura @y@.
measureHeld :: DOM.Element -> Map LiveColumn DOM.Element -> [LiveColumn] -> (LiveColumn, Double) -> JS.JSM Held
measureHeld panel rows order (c, y) = do
  p     <- DOM.getBoundingClientRect panel
  pTop  <- DOM.getTop p
  pLeft <- DOM.getLeft p
  spans <- forM [(o, e) | o <- order, Just e <- [Map.lookup o rows]] $ \(o, e) -> do
    r <- DOM.getBoundingClientRect e
    t <- DOM.getTop r
    b <- DOM.getBottom r
    l <- DOM.getLeft r
    w <- DOM.getWidth r
    pure (o, (t, b), (l, w))
  let (top, line) = case [(t, lw) | (o, (t, _), lw) <- spans, o == c] of
        hit : _ -> hit
        []      -> (y, (pLeft, 0))
  pure Held { heldCol = c, heldGrab = y - top, heldPanel = (pTop, pLeft), heldLine = line
            , heldOthers = [tb | (o, tb, _) <- spans, o /= c], heldY = y }

-- | Dónde cae la línea que se lleva: cuántas de las demás tienen su mitad por encima
-- del puntero (la posición de 'Common.Columns.moveTo').
dropIndex :: Held -> Int
dropIndex h = length (filter (\(t, b) -> (t + b) / 2 < heldY h) (heldOthers h))

-- | La altura de la raya de 'dropIndex': en mitad del hueco entre dos líneas, o junto a
-- la primera o la última.
markAt :: Held -> Double
markAt h = case splitAt (dropIndex h) (heldOthers h) of
  ([], (t, _) : _)          -> t - 2
  (as@(_ : _), [])          -> snd (last as) + 2
  (as@(_ : _), (t, _) : _)  -> (snd (last as) + t) / 2
  ([], [])                  -> heldY h

-- | Con @True@, la altura del puntero en px de la ventana cada vez que se mueve y
-- 'Nothing' al soltar el botón, también fuera de la página; con @False@, nada.
windowHand :: MonadWidget t m => Bool -> m (Event t (Maybe Double))
windowHand False = pure never
windowHand True = do
  win   <- DOM.liftJSM DOM.currentWindowUnchecked
  moves <- wrapDomEvent win (`DOM.on` DOM.mouseMove) (Just . fromIntegral . snd <$> DOM.mouseClientXY)
  ups   <- wrapDomEvent win (`DOM.on` DOM.mouseUp) (pure Nothing)
  pure (leftmost [moves, ups])
