{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | «Columnas ▾» de las tablas que lo tienen (Live Timing, Pilotos y Constructores): el
-- botón de la cabecera y su panel, para cualquier 'Common.Columns.TableColumn'.
module Widgets.Columns
  ( tableColumns
  ) where

import           Common.Columns            (TableColumn (..), canClose,
                                            menuColumns, menuFromSaved,
                                            menuToSaved, moveTo, stepDown,
                                            stepUp, toggleColumn)
import           Control.Monad             (forM)
import           Data.List                 (elemIndex)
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

-- | 'columnsMenu' con las columnas en la forma en que se guardan
-- ('Common.Columns.menuToSaved'; 'Nothing', las de fábrica): empiezan en @start@ y cada
-- @put@ las sustituye. Devuelve las que se pintan y cada cambio en esa misma forma, también
-- los que llegan por @put@.
tableColumns :: (MonadWidget t m, TableColumn c)
             => Dynamic t Bool -> Maybe ([Text], [Text]) -> Event t (Maybe ([Text], [Text]))
             -> m (Dynamic t ([c], Set c), Event t (Maybe ([Text], [Text])))
tableColumns shown start put = do
  chosen <- columnsMenu shown (menuFromSaved start) (menuFromSaved <$> put)
  pure (chosen, menuToSaved <$> updated chosen)

-- | «Columnas ▾»: un botón en el título que abre, flotando encima de la tabla, una
-- línea por columna que no es fija ('Common.Columns.menuColumns'), y devuelve el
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
columnsMenu :: (MonadWidget t m, TableColumn c)
            => Dynamic t Bool -> ([c], Set c) -> Event t ([c], Set c)
            -> m (Dynamic t ([c], Set c))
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
        text (columnLabel c)
    liftedBody (Nothing, _) = blank
    px v = T.pack (show (round v :: Int)) <> "px"

-- | Una línea de «Columnas ▾»: ⠿ y la casilla, colocada según @order@. Devuelve la línea,
-- cada cambio de su casilla, cada vez que se coge su ⠿ con el botón izquierdo (con la
-- altura del puntero en px de la ventana) y cada movimiento con ↑ o ↓ desde ⠿. La casilla
-- empieza según @startClosed@ y cada @putClosed@ la pone como diga.
columnLine :: (MonadWidget t m, TableColumn c)
           => Dynamic t [c] -> Dynamic t (Maybe (Held c)) -> Dynamic t (Set c)
           -> Set c -> Event t (Set c) -> c
           -> m (DOM.Element, Event t (c, Bool), Event t (c, Double), Event t ([c] -> [c]))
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
      text (columnLabel c)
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
data Held c = Held
  { heldCol    :: c
  , heldGrab   :: Double             -- ^ del borde de arriba de la línea al puntero, al cogerla
  , heldPanel  :: (Double, Double)   -- ^ arriba e izquierda del panel
  , heldLine   :: (Double, Double)   -- ^ izquierda y ancho de la línea
  , heldOthers :: [(Double, Double)] -- ^ arriba y abajo de las demás líneas, en el orden del menú
  , heldY      :: Double             -- ^ el puntero
  }

-- | Mide el panel y sus líneas al coger la de @c@ con el puntero a la altura @y@.
measureHeld :: Ord c => DOM.Element -> Map c DOM.Element -> [c] -> (c, Double) -> JS.JSM (Held c)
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
dropIndex :: Held c -> Int
dropIndex h = length (filter (\(t, b) -> (t + b) / 2 < heldY h) (heldOthers h))

-- | La altura de la raya de 'dropIndex': en mitad del hueco entre dos líneas, o junto a
-- la primera o la última.
markAt :: Held c -> Double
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
