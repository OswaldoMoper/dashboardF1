-- | Lo puro de 'Pages.Dashboard': la clase y el estilo de cada slot, meter y sacar
-- tarjetas del tablero, dónde van el eslabón de cada junta, el separador de cada
-- emparejado, su tirador y el contorno de cada bloque, y el arrastre del separador.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo.
module Pages.Dashboard.Helper
  ( CardKey
  , JunctionHold (..)
  , addCard
  , blockStyle
  , cardChanges
  , cardKeys
  , cardStart
  , dropCard
  , droppable
  , forgetCard
  , grabJunction
  , junctionLayout
  , junctionSpots
  , junctionStrips
  , pairBlocks
  , pairHandles
  , slotAttrs
  , slotClass
  , spotStyle
  , stepJunction
  , stripStyle
  , unpairCard
  ) where

import           Common.Carry          (Hand (..), Held (..), Scene (..),
                                        heldStyle, magnetDivisions)
import           Common.ComparisonCard (CardControl, defaultControl)
import           Common.Layout         (canvasSpan, firstHole, freshWidgetId,
                                        minHeightFor, minWidthFor, slotStyle,
                                        snapTo, spanCss, touchesTopRight)
import           Common.Pair           (CardPair (..), Junction (..),
                                        junctionOf, moveJunction)
import           Common.Types          (WidgetConfig (..), WidgetId, WidgetType,
                                        noParams)
import           Control.Monad         (guard)
import           Data.List             (elemIndex, find, nub, partition, tails)
import           Data.Map              (Map)
import qualified Data.Map              as Map
import           Data.Maybe            (catMaybes, fromMaybe, listToMaybe,
                                        mapMaybe)
import           Data.Text             (Text)
import qualified Data.Text             as T

-- | Clase y estilo del slot según lo que se pinta: la que se lleva sigue al puntero
-- ('heldStyle') y se marca si ahí no se deja, y la compañera que se lleva con ella
-- ('sceneMate'), igual; las demás, en su rectángulo.
slotAttrs :: WidgetConfig -> Scene -> Map Text Text
slotAttrs wc s = case find ((== widgetId wc) . heldId) (catMaybes [sceneHeld s, sceneMate s]) of
  Just h -> Map.fromList [("class", heldClass h), ("style", heldStyle h)]
  _      -> Map.fromList [("class", slotClass r), ("style", slotStyle r)]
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

-- | El id que la ✕ saca del tablero: el suyo, si está en él y no es la última tarjeta. Con
-- una sola, 'Nothing': el tablero nunca queda vacío.
droppable :: [WidgetConfig] -> WidgetId -> Maybe WidgetId
droppable ws i = i <$ guard (any ((== i) . widgetId) ws && length ws > 1)

-- | Olvida lo de una tarjeta sacada (lo de su Lap Comparison, sus columnas): una nueva que
-- reutilice su id nace de fábrica ('cardStart').
forgetCard :: WidgetId -> Map WidgetId a -> Map WidgetId a
forgetCard = Map.delete

-- | Con qué se monta una tarjeta: lo de su Lap Comparison y sus columnas tal como están en
-- los mapas que se le dan; sin nada suyo, lo de fábrica ('defaultControl' y 'Nothing').
cardStart :: Map WidgetId CardControl -> Map WidgetId c -> WidgetId -> (CardControl, Maybe c)
cardStart controls columns i = (Map.findWithDefault defaultControl i controls, Map.lookup i columns)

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

-- | El tirador de cada emparejado que se toca: el emparejado y su punto de anclaje, en
-- unidades del lienzo. Arriba, el borde superior de las dos; en horizontal, la junta si
-- están lado a lado ('Beside') y el centro del rectángulo que las envuelve si una está
-- sobre la otra ('Above'). En el orden de la lista; los que no se tocan, no están en el
-- tablero o emparejan una tarjeta consigo misma no salen.
pairHandles :: [WidgetConfig] -> [CardPair] -> [(CardPair, (Double, Double))]
pairHandles ws = mapMaybe handle
  where
    handle p@(CardPair i k) = do
      guard (i /= k)
      a <- find ((== i) . widgetId) ws
      b <- find ((== k) . widgetId) ws
      j <- junctionOf a b
      let top = fromIntegral (min (wcY a) (wcY b))
      pure (p, (across j a b, top))
    across Beside a b
      | wcX a + wcW a == wcX b = fromIntegral (wcX b)
      | otherwise              = fromIntegral (wcX a)
    across Above a b =
      let x0 = min (wcX a) (wcX b)
          x1 = max (wcX a + wcW a) (wcX b + wcW b)
      in fromIntegral (x0 + x1) / 2

-- | El estilo de lo que se centra en un punto del lienzo (en unidades): @left@ y @top@.
spotStyle :: (Double, Double) -> Text
spotStyle (x, y) = "left: " <> at x <> "; top: " <> at y
  where at v = "calc(" <> T.pack (show v) <> " * 100% / " <> T.pack (show canvasSpan) <> ")"

-- | El estilo de un rectángulo del lienzo (x, y, ancho, alto), como 'slotStyle'.
blockStyle :: (Int, Int, Int, Int) -> Text
blockStyle (x, y, w, h) = T.intercalate "; "
  ["left: " <> spanCss x, "top: " <> spanCss y, "width: " <> spanCss w, "height: " <> spanCss h]

-- | El tramo que comparte cada emparejado que se toca, para su separador: el emparejado, por
-- dónde se tocan, la junta (x de la vertical o y de la horizontal), dónde empieza el tramo a
-- lo largo de ella y cuánto mide, en unidades del lienzo. En el orden de la lista; los que
-- no se tocan o no están en el tablero no salen.
junctionStrips :: [WidgetConfig] -> [CardPair] -> [(CardPair, Junction, (Int, Int, Int))]
junctionStrips ws = mapMaybe strip
  where
    strip p@(CardPair i k) = do
      a <- find ((== i) . widgetId) ws
      b <- find ((== k) . widgetId) ws
      j <- junctionOf a b
      let (e, (s, l)) = span' j a b
      pure (p, j, (e, s, l))
    span' Beside a b = (edge (wcX a) (wcW a) (wcX b), shared (wcY a) (wcH a) (wcY b) (wcH b))
    span' Above  a b = (edge (wcY a) (wcH a) (wcY b), shared (wcX a) (wcW a) (wcX b) (wcW b))
    edge p s q
      | p + s == q = q
      | otherwise  = p
    shared p s q t = (max p q, min (p + s) (q + t) - max p q)

-- | El estilo del separador de un tramo de 'junctionStrips': la junta y el tramo a lo
-- largo; el grosor lo pone la hoja.
stripStyle :: Junction -> (Int, Int, Int) -> Text
stripStyle Beside (e, s, l) = T.intercalate "; " ["left: " <> spanCss e, "top: " <> spanCss s, "height: " <> spanCss l]
stripStyle Above  (e, s, l) = T.intercalate "; " ["top: " <> spanCss e, "left: " <> spanCss s, "width: " <> spanCss l]

-- | El separador de un emparejado mientras se lleva: cuál, por dónde se tocan, el tablero y
-- los emparejados de cuando se cogió, dónde estaba el puntero al cogerlo y dónde está (en px
-- de la ventana), cuántos px mide una unidad en cada eje, y si Alt está pulsado.
data JunctionHold = JunctionHold
  { holdPair  :: CardPair
  , holdAxis  :: Junction
  , holdPhoto :: [WidgetConfig]
  , holdPairs :: [CardPair]
  , holdFrom  :: (Double, Double)
  , holdAt    :: (Double, Double)
  , holdUnit  :: (Double, Double)
  , holdAlt   :: Bool
  } deriving (Eq, Show)

-- | Coger el separador de ese emparejado con el puntero ahí, dado el ancho y el alto del
-- lienzo en px. 'Nothing' si no está entre los emparejados, si sus tarjetas no se tocan o
-- si el lienzo no tiene tamaño.
grabJunction :: [WidgetConfig] -> [CardPair] -> CardPair -> (Double, Double) -> (Double, Double) -> Maybe JunctionHold
grabJunction ws ps p@(CardPair i k) at (w, h) = do
  guard (p `elem` ps && w > 0 && h > 0)
  a <- find ((== i) . widgetId) ws
  b <- find ((== k) . widgetId) ws
  j <- junctionOf a b
  pure (JunctionHold p j ws ps at at (w / units, h / units) False)
  where units = fromIntegral canvasSpan

-- | El tablero con la junta donde está el puntero ('Common.Pair.moveJunction' sobre el
-- tablero de cuando se cogió), con el imán encendido o no: la junta cae en la rejilla
-- ('Common.Carry.magnetDivisions'). Si ahí no cabe, la posición que cabe más cercana al
-- puntero entre ella y la de partida; nunca otra fuera de la rejilla salvo la de partida.
junctionLayout :: Bool -> JunctionHold -> [WidgetConfig]
junctionLayout magnet h = fromMaybe photo (listToMaybe (mapMaybe try candidates))
  where
    photo = holdPhoto h
    divs  = magnetDivisions magnet (holdAlt h)
    pick  = case holdAxis h of
      Beside -> fst
      Above  -> snd
    raw   = (pick (holdAt h) - pick (holdFrom h)) / pick (holdUnit h)
    start = junctionEdge
    d     = snapTo divs (round (fromIntegral start + raw)) - start
    candidates
      | d == 0    = [0]
      | otherwise = filter onGrid [d, d - signum d .. 0]
    onGrid c = c == 0 || snapTo divs (start + c) == start + c
    try c = moveJunction photo (holdPairs h) (holdPair h) c
    junctionEdge = case [ e | (p, _, (e, _, _)) <- junctionStrips photo [holdPair h], p == holdPair h ] of
      e : _ -> e
      []    -> 0

-- | Lo que hace una mano con el separador que se lleva: si se sigue llevando y el tablero
-- ('junctionLayout'). Soltar deja el tablero donde está; Esc, el de cuando se cogió.
stepJunction :: Bool -> Hand -> JunctionHold -> (Maybe JunctionHold, [WidgetConfig])
stepJunction magnet hand h = case hand of
  Point p alt -> follow h { holdAt = p, holdAlt = alt }
  AltKey alt  -> follow h { holdAlt = alt }
  Release     -> (Nothing, junctionLayout magnet h)
  Cancel      -> (Nothing, holdPhoto h)
  Press {}    -> follow h
  where follow h' = (Just h', junctionLayout magnet h')

-- | Los emparejados sin los de esa tarjeta: coger una emparejada por su cabecera la despega.
unpairCard :: WidgetId -> [CardPair] -> [CardPair]
unpairCard i = filter (\(CardPair a b) -> a /= i && b /= i)
