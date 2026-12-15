-- | El __emparejado__ de tarjetas: cuándo dos se tocan, cuándo un emparejado
-- sigue en pie y cómo se mueve la junta que comparten.
--
-- Puro y sin estado: entra el layout y la lista de emparejados, y sale el layout
-- o la lista nuevos. En unidades de 'Common.Layout.canvasSpan'.
--
-- * Cada junta comparte una sola medida: lado a lado, el ancho (una crece lo que
--   la otra encoge) y cada una conserva su alto; una sobre otra, el alto, y cada
--   una conserva su ancho.
-- * La única excepción es la __columna de dos__ emparejada por todo su costado
--   con otra tarjeta: su costado se mueve entero, y la otra tarjeta se alinea
--   arriba y abajo con ella ('alignColumns'). La junta interna de la columna se
--   mueve sola.
-- * Un movimiento que encima una tarjeta de fuera o despega una que tocaba se
--   rechaza, igual que uno que encoge una tarjeta por debajo de su mínimo
--   ('Common.Layout.minWidthFor', 'minHeightFor'); crecer vale siempre.
module Common.Pair
  ( Junction (..)
  , CardPair (..)
  , junctionOf
  , keepPaired
  , moveJunction
  , alignColumns
  ) where

import           Common.Layout (minHeightFor, minWidthFor, overlaps)
import           Common.Types  (WidgetConfig (..), WidgetId)
import           Control.Monad (foldM, guard)
import           Data.Aeson    (FromJSON, ToJSON)
import           Data.List     (find, nub)
import           Data.Maybe    (isJust, isNothing)
import           GHC.Generics  (Generic)

-- | Por dónde se tocan dos tarjetas.
data Junction
  = Beside
    -- ^ Por un costado: la junta es vertical y comparten el ancho.
  | Above
    -- ^ Por arriba o por abajo: la junta es horizontal y comparten el alto.
  deriving stock (Eq, Show)

-- | Dos tarjetas emparejadas. El orden de los dos ids no importa:
-- @CardPair a b == CardPair b a@. En JSON, la lista de los dos ids.
data CardPair = CardPair WidgetId WidgetId
  deriving stock (Show, Generic)

instance ToJSON CardPair
instance FromJSON CardPair

instance Eq CardPair where
  CardPair a b == CardPair c e = (a, b) == (c, e) || (a, b) == (e, c)

-- | Una columna de dos tarjetas emparejadas una sobre otra, emparejadas las dos
-- con la tarjeta de al lado, cuyo borde toca el costado entero de la columna.
data Column = Column
  { colTop    :: WidgetId
  , colBottom :: WidgetId
  , colSide   :: WidgetId
  }

-- | Si dos tarjetas se tocan, y por dónde. 'Beside' si el borde derecho de una
-- es el izquierdo de la otra y se solapan en vertical más de 0; 'Above' si el
-- borde de abajo de una es el de arriba de la otra y se solapan en horizontal
-- más de 0. Tocarse solo por una esquina, o estar separadas, es 'Nothing'.
junctionOf :: WidgetConfig -> WidgetConfig -> Maybe Junction
junctionOf a b
  | sharedX && overlap (wcY a) (wcH a) (wcY b) (wcH b) = Just Beside
  | sharedY && overlap (wcX a) (wcW a) (wcX b) (wcW b) = Just Above
  | otherwise                                          = Nothing
  where
    sharedX = wcX a + wcW a == wcX b || wcX b + wcW b == wcX a
    sharedY = wcY a + wcH a == wcY b || wcY b + wcH b == wcY a
    overlap p s q t = min (p + s) (q + t) - max p q > 0

-- | Los emparejados que siguen en pie: los dos ids están en el layout y sus
-- tarjetas se tocan. El que deja de tocarse, o pierde una tarjeta, se deshace.
-- Conserva el orden de la lista.
keepPaired :: [WidgetConfig] -> [CardPair] -> [CardPair]
keepPaired ws = filter (isJust . pairJunction ws)

-- | Mueve la junta del emparejado dado @d@ unidades (a la derecha o hacia abajo
-- si es positivo). Las tarjetas de antes de la junta crecen @d@ y las de después
-- empiezan @d@ más allá y encogen @d@; la otra medida no cambia. Se mueven solo
-- las dos del emparejado, salvo que sea el costado de una columna de dos: entonces
-- se mueven las tres.
--
-- 'Nothing' si el emparejado no se toca o no está en el layout, si una tarjeta
-- que encoge bajaría de su mínimo, o si el movimiento encima una tarjeta de
-- fuera o despega una que tocaba a las que se mueven.
moveJunction :: [WidgetConfig] -> [CardPair] -> CardPair -> Int -> Maybe [WidgetConfig]
moveJunction ws ps p d = do
  j <- pairJunction ws p
  let moving            = case filter ((p `elem`) . sidePairs) (columns ws ps) of
                            c : _ -> sidePairs c
                            []    -> [p]
      sides             = concatMap (pairSides j) moving
      (befores, afters) = (nub (map fst sides), nub (map snd sides))
      moved w
        | widgetId w `elem` befores = before j w
        | widgetId w `elem` afters  = after j w
        | otherwise                 = w
  settle ws (map moved ws)
  where
    pairSides j q = case pairWidgets ws q of
      Just (a, b) -> [sideIds j a b]
      Nothing     -> []

    before Beside w = w { wcW = wcW w + d }
    before Above  w = w { wcH = wcH w + d }
    after Beside w  = w { wcX = wcX w + d, wcW = wcW w - d }
    after Above  w  = w { wcY = wcY w + d, wcH = wcH w - d }

-- | Alinea arriba y abajo con su columna cada tarjeta emparejada por todo su
-- costado con una columna de dos: la tarjeta toma el borde de arriba de la de
-- arriba y el de abajo de la de abajo; la columna no se mueve. Sin columnas,
-- devuelve el layout tal cual. 'Nothing' en los mismos casos que
-- 'moveJunction': la tarjeta encogería bajo su mínimo, o encimaría o despegaría
-- otra.
alignColumns :: [WidgetConfig] -> [CardPair] -> Maybe [WidgetConfig]
alignColumns ws ps = foldM align ws (columns ws ps)
  where
    align cur c = do
      top  <- byId cur (colTop c)
      bot  <- byId cur (colBottom c)
      side <- byId cur (colSide c)
      let side' = side { wcY = wcY top, wcH = farEdge Above bot - wcY top }
      settle cur [ if widgetId w == colSide c then side' else w | w <- cur ]

-- | Acepta el layout nuevo si cada tarjeta que cambió cumple su mínimo (o no
-- encogió en esa medida) y ninguna de las que no cambiaron queda encimada por
-- una que cambió ni despegada de una que tocaba.
settle :: [WidgetConfig] -> [WidgetConfig] -> Maybe [WidgetConfig]
settle old new = do
  guard (all (uncurry fits) changed)
  guard (all keeps still)
  pure new
  where
    changed = [ (o, n) | (o, n) <- zip old new, o /= n ]
    still   = [ o | (o, n) <- zip old new, o == n ]

    keeps s = and
      [ not (overlaps n s) && (isJust (junctionOf n s) || isNothing (junctionOf o s))
      | (o, n) <- changed ]

    fits o n = dim (wcW n) (wcW o) (minWidthFor (widgetType n))
            && dim (wcH n) (wcH o) (minHeightFor (widgetType n))
    dim n o m = n >= m || n >= o

-- | Las columnas de dos del layout: un emparejado una sobre otra cuyas dos
-- tarjetas están emparejadas con una tercera, y el borde de esa tercera es el
-- costado de las dos.
columns :: [WidgetConfig] -> [CardPair] -> [Column]
columns ws ps =
  [ Column (widgetId t) (widgetId b) (widgetId s)
  | inner <- ps
  , pairJunction ws inner == Just Above
  , Just (u, v) <- [pairWidgets ws inner]
  , let (t, b) = if fst (sideIds Above u v) == widgetId u then (u, v) else (v, u)
  , s <- ws
  , widgetId s `notElem` [widgetId t, widgetId b]
  , all (\c -> CardPair (widgetId s) (widgetId c) `elem` ps) [t, b]
  , let r = farEdge Beside s
  , (r == wcX t && r == wcX b)
      || (wcX s == farEdge Beside t && wcX s == farEdge Beside b)
  , all ((== Just Beside) . junctionOf s) [t, b]
  ]

-- | Los dos emparejados del costado de una columna.
sidePairs :: Column -> [CardPair]
sidePairs c = [CardPair (colSide c) (colTop c), CardPair (colSide c) (colBottom c)]

byId :: [WidgetConfig] -> WidgetId -> Maybe WidgetConfig
byId ws i = find ((== i) . widgetId) ws

-- | Las dos tarjetas de un emparejado, si están las dos en el layout.
pairWidgets :: [WidgetConfig] -> CardPair -> Maybe (WidgetConfig, WidgetConfig)
pairWidgets ws (CardPair a b) = (,) <$> byId ws a <*> byId ws b

-- | Por dónde se toca un emparejado, si se toca.
pairJunction :: [WidgetConfig] -> CardPair -> Maybe Junction
pairJunction ws p = pairWidgets ws p >>= uncurry junctionOf

-- | Los ids de un emparejado ordenados: primero el de antes de la junta (a la
-- izquierda o arriba), después el otro.
sideIds :: Junction -> WidgetConfig -> WidgetConfig -> (WidgetId, WidgetId)
sideIds j a b
  | farEdge j a == start j b = (widgetId a, widgetId b)
  | otherwise                = (widgetId b, widgetId a)

-- | El borde derecho ('Beside') o el de abajo ('Above').
farEdge :: Junction -> WidgetConfig -> Int
farEdge Beside w = wcX w + wcW w
farEdge Above  w = wcY w + wcH w

-- | El borde izquierdo ('Beside') o el de arriba ('Above').
start :: Junction -> WidgetConfig -> Int
start Beside = wcX
start Above  = wcY
