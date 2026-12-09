-- | Lo puro de 'Pages.Dashboard': la clase y el estilo de cada slot, meter y sacar
-- tarjetas del tablero, y dónde van el eslabón de cada junta y el contorno de cada
-- bloque emparejado.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo.
module Pages.Dashboard.Helper
  ( CardKey
  , addCard
  , blockStyle
  , cardChanges
  , cardKeys
  , dropCard
  , junctionSpots
  , pairBlocks
  , slotAttrs
  , slotClass
  , spotStyle
  ) where

import           Common.Carry  (Held (..), Scene (..), heldStyle)
import           Common.Layout (canvasSpan, firstHole, freshWidgetId,
                                minHeightFor, minWidthFor, slotStyle, spanCss,
                                touchesTopRight)
import           Common.Pair   (CardPair (..), Junction (..), junctionOf)
import           Common.Types  (WidgetConfig (..), WidgetId, WidgetType,
                                noParams)
import           Data.List     (elemIndex, find, nub, partition, tails)
import           Data.Map      (Map)
import qualified Data.Map      as Map
import           Data.Maybe    (fromMaybe, mapMaybe)
import           Data.Text     (Text)
import qualified Data.Text     as T

-- | Clase y estilo del slot según lo que se pinta: la que se lleva sigue al puntero
-- ('heldStyle') y se marca si ahí no se deja; las demás, en su rectángulo.
slotAttrs :: WidgetConfig -> Scene -> Map Text Text
slotAttrs wc s = case sceneHeld s of
  Just h | heldId h == widgetId wc -> Map.fromList [("class", heldClass h), ("style", heldStyle h)]
  _ -> Map.fromList [("class", slotClass r), ("style", slotStyle r)]
  where
    r = fromMaybe wc (find ((== widgetId wc) . widgetId) (sceneCards s))
    heldClass h
      | heldFits h = "widget-slot widget-slot--held"
      | otherwise  = "widget-slot widget-slot--held widget-slot--blocked"

-- | Clase del slot: el bloque, y el modificador solo cuando hay algo que
-- modificar — mismo criterio que el @rowClass@ de 'Widgets.LiveTiming'
-- (2026-08-27). De los diez slots de los layouts fijos lo llevan cuatro.
--
-- __El modificador no pinta nada hoy:__ la hoja dejó de dibujar la muesca cuando
-- la banda de sesión bajó las tarjetas fuera del alcance del botón. Se emite igual,
-- porque la esquina vuelve a estar en disputa en cuanto la banda pueda anclarse
-- abajo.
slotClass :: WidgetConfig -> Text
slotClass wc
  | touchesTopRight wc = "widget-slot widget-slot--top-right"
  | otherwise          = "widget-slot"

-- | Con qué se monta una tarjeta en su capa: su id, detrás de su puesto. El puesto de una
-- de fábrica es el suyo en el de fábrica, y el de cualquier otra, uno solo tras todas
-- ellas; así las de fábrica se montan en su orden, las otras detrás y por id, y la clave
-- de una tarjeta depende solo de su id.
type CardKey = (Int, WidgetId)

-- | Las tarjetas del tablero por su 'CardKey', dado el orden de los ids de fábrica. Supone
-- que los ids del tablero no se repiten.
cardKeys :: [WidgetId] -> [WidgetConfig] -> Map CardKey WidgetConfig
cardKeys factory ws = Map.fromList
  [ ((fromMaybe (length factory) (elemIndex (widgetId w) factory), widgetId w), w)
  | w <- ws ]

-- | Qué tarjetas aparecen (@Just@) y cuáles desaparecen (@Nothing@) entre dos tableros; una
-- que sigue, aunque cambie, no está. Vacío si no aparece ni desaparece ninguna.
cardChanges :: Map CardKey WidgetConfig -> Map CardKey WidgetConfig -> Map CardKey (Maybe WidgetConfig)
cardChanges olds news =
  Map.union (Nothing <$ Map.difference olds news) (Just <$> Map.difference news olds)

-- | El tablero con una tarjeta más del tipo dado, al final: en el primer hueco
-- (Common.Layout.firstHole), con su ancho y alto mínimos, un id que no usa ninguna
-- (Common.Layout.freshWidgetId), sin grupos y con los parámetros neutros. Sin hueco, el
-- mismo tablero.
addCard :: WidgetType -> [WidgetConfig] -> [WidgetConfig]
addCard t ws = case firstHole ws t of
  Nothing     -> ws
  Just (x, y) -> ws <> [ WidgetConfig
    { widgetId      = freshWidgetId t ws
    , widgetType    = t
    , params        = noParams
    , widgetVisible = True
    , widgetGroups  = []
    , wcX           = x
    , wcY           = y
    , wcW           = minWidthFor t
    , wcH           = minHeightFor t
    } ]

-- | El tablero sin la tarjeta de ese id.
dropCard :: WidgetId -> [WidgetConfig] -> [WidgetConfig]
dropCard i = filter ((/= i) . widgetId)

-- | Cada junta de dos tarjetas que se tocan ('Common.Pair.junctionOf'): el emparejado que
-- formarían, por dónde se tocan y el centro del tramo que comparten, en unidades del
-- lienzo. Una vez por pareja, en el orden del tablero.
junctionSpots :: [WidgetConfig] -> [(CardPair, Junction, (Double, Double))]
junctionSpots ws =
  [ (CardPair (widgetId a) (widgetId b), j, centre j a b)
  | a : rest <- tails ws, b <- rest, Just j <- [junctionOf a b] ]
  where
    centre Beside a b = (edge (wcX a) (wcW a) (wcX b), middle (wcY a) (wcH a) (wcY b) (wcH b))
    centre Above  a b = (middle (wcX a) (wcW a) (wcX b) (wcW b), edge (wcY a) (wcH a) (wcY b))
    edge p s q
      | p + s == q = fromIntegral q
      | otherwise  = fromIntegral p
    middle p s q t = fromIntegral (max p q + min (p + s) (q + t)) / 2

-- | El rectángulo (x, y, ancho, alto) que abarca cada bloque de tarjetas emparejadas: las
-- que un emparejado une, directa o indirectamente, van en el mismo. Las tarjetas que no
-- están en el tablero no cuentan, y un bloque sin ninguna no sale.
pairBlocks :: [WidgetConfig] -> [CardPair] -> [(Int, Int, Int, Int)]
pairBlocks ws = mapMaybe box . foldr join [] . map (\(CardPair a b) -> [a, b])
  where
    join s acc = let (near, far) = partition (any (`elem` s)) acc
                 in nub (s <> concat near) : far
    box ids = case filter ((`elem` ids) . widgetId) ws of
      [] -> Nothing
      cs -> let x = minimum (map wcX cs)
                y = minimum (map wcY cs)
            in Just (x, y, maximum [wcX c + wcW c | c <- cs] - x, maximum [wcY c + wcH c | c <- cs] - y)

-- | El estilo de lo que se centra en un punto del lienzo (en unidades): @left@ y @top@.
spotStyle :: (Double, Double) -> Text
spotStyle (x, y) = "left: " <> at x <> "; top: " <> at y
  where at v = "calc(" <> T.pack (show v) <> " * 100% / " <> T.pack (show canvasSpan) <> ")"

-- | El estilo de un rectángulo del lienzo (x, y, ancho, alto), como 'slotStyle'.
blockStyle :: (Int, Int, Int, Int) -> Text
blockStyle (x, y, w, h) = T.intercalate "; "
  ["left: " <> spanCss x, "top: " <> spanCss y, "width: " <> spanCss w, "height: " <> spanCss h]
