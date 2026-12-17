-- | El __arrastre__ de una tarjeta en el modo edición, sin DOM: qué se lleva, dónde
-- se pinta mientras se lleva, dónde caerá y qué queda al soltar.
--
-- La página traduce el ratón y el teclado a 'Hand' y pinta la 'Scene'. Mientras se
-- lleva una tarjeta, 'boardLayout' es la __foto__ —el layout de antes de cogerla— y
-- no cambia hasta soltar; el empuje de cada instante lo calcula
-- 'Common.Push.applyDrag' sobre ella.
module Common.Carry
  ( Board (..)
  , Carry (..)
  , Grip (..)
  , Hand (..)
  , Held (..)
  , Scene (..)
  , blockRect
  , boardOf
  , heldStyle
  , magnetDivisions
  , scene
  , stepBoard
  ) where

import           Common.Layout (canvasSpan, gridDivisions, minHeightFor,
                                minWidthFor, snapTo)
import           Common.Push   (Drag (..), applyDrag)
import           Common.Types  (WidgetConfig (..), WidgetId)
import           Data.List     (find)
import           Data.Maybe    (fromMaybe, isJust)
import           Data.Text     (Text)
import qualified Data.Text     as T
import           Numeric       (showFFloat)

-- | El layout de una capa y, si se está llevando una tarjeta, el gesto.
data Board = Board
  { boardLayout :: [WidgetConfig]
  , boardCarry  :: Maybe Carry
  } deriving stock (Eq, Show)

-- | Por dónde se coge la tarjeta: por el título se mueve; por la esquina ◢ se estira;
-- por el tirador del bloque emparejado se mueve junto con la compañera que nombra,
-- las dos como un bloque rígido.
data Grip = ByTitle | ByCorner | ByBlock WidgetId
  deriving stock (Eq, Show)

-- | Una tarjeta cogida: cuál y por dónde, dónde estaba el puntero al cogerla y dónde
-- está ahora (en px de la ventana), cuántos px mide una unidad del lienzo en cada
-- eje, y si Alt está pulsado.
data Carry = Carry
  { carryId   :: WidgetId
  , carryGrip :: Grip
  , carryFrom :: (Double, Double)
  , carryAt   :: (Double, Double)
  , carryUnit :: (Double, Double)
  , carryAlt  :: Bool
  } deriving stock (Eq, Show)

-- | Lo que llega del ratón y del teclado.
data Hand
  = Press WidgetId Grip (Double, Double) (Double, Double)
    -- ^ Coger esa tarjeta por ahí, con el puntero ahí; el ancho y el alto del
    -- lienzo, en px.
  | Point (Double, Double) Bool
    -- ^ El puntero se mueve, con Alt pulsado o no.
  | AltKey Bool
  | Release
  | Cancel
  deriving stock (Eq, Show)

-- | La tarjeta que se lleva, como se pinta: su rectángulo en unidades del lienzo,
-- sin pegar a la rejilla, y si donde está se deja soltar.
data Held = Held
  { heldId   :: WidgetId
  , heldX    :: Double
  , heldY    :: Double
  , heldW    :: Double
  , heldH    :: Double
  , heldFits :: Bool
  } deriving stock (Eq, Show)

-- | Lo que se pinta: cada tarjeta en su sitio (el del empuje, o la foto si no se deja),
-- la que se lleva, el contorno de donde caerá ('Nothing' si no se deja) y, si se lleva
-- por el tirador del bloque ('ByBlock'), la compañera con el mismo desplazamiento
-- ('Nothing' con los demás agarres). El contorno es solo el de la cogida; el sitio de
-- caída de la compañera está en 'sceneCards'.
data Scene = Scene
  { sceneCards  :: [WidgetConfig]
  , sceneHeld   :: Maybe Held
  , sceneTarget :: Maybe WidgetConfig
  , sceneMate   :: Maybe Held
  } deriving stock (Eq, Show)

-- | Un layout sin nada cogido.
boardOf :: [WidgetConfig] -> Board
boardOf l = Board l Nothing

-- | Las divisiones del imán para 'applyDrag': la rejilla si está encendido y sin
-- Alt, o apagado y con Alt; si no, 0 (de 1 en 1).
magnetDivisions :: Bool -> Bool -> Int
magnetDivisions on alt
  | on /= alt = gridDivisions
  | otherwise = 0

-- | El rectángulo (x, y, ancho, alto) que envuelve a dos tarjetas.
blockRect :: WidgetConfig -> WidgetConfig -> (Int, Int, Int, Int)
blockRect a b = (x0, y0, x1 - x0, y1 - y0)
  where
    x0 = min (wcX a) (wcX b)
    y0 = min (wcY a) (wcY b)
    x1 = max (wcX a + wcW a) (wcX b + wcW b)
    y1 = max (wcY a + wcH a) (wcY b + wcH b)

-- | El tablero tras lo que llega, con el imán encendido o no. Coger mientras ya se
-- lleva otra, una tarjeta que no está (o, por el tirador del bloque, una compañera
-- que no está) o con un lienzo sin tamaño no hace nada, y moverse o soltar sin
-- llevar nada tampoco. Soltar donde no se deja y Esc dejan la foto.
stepBoard :: Bool -> Hand -> Board -> Board
stepBoard magnet hand b = case (hand, boardCarry b) of
  (Press wid grip p (w, h), Nothing)
    | w > 0, h > 0, present wid, mateOk grip ->
        b { boardCarry = Just (Carry wid grip p p (w / units, h / units) False) }
  (Point p alt, Just c) -> b { boardCarry = Just c { carryAt = p, carryAlt = alt } }
  (AltKey alt, Just c)  -> b { boardCarry = Just c { carryAlt = alt } }
  (Release, Just c)     -> Board (fromMaybe photo (pushed magnet photo c)) Nothing
  (Cancel, Just _)      -> Board photo Nothing
  _                     -> b
  where
    photo = boardLayout b
    units = fromIntegral canvasSpan
    present i = any ((== i) . widgetId) photo
    mateOk (ByBlock mate) = present mate
    mateOk _              = True

-- | Lo que se pinta con el imán encendido o no.
scene :: Bool -> Board -> Scene
scene magnet b = case boardCarry b of
  Nothing -> Scene photo Nothing Nothing Nothing
  Just c  -> case find ((== carryId c) . widgetId) photo of
    Nothing -> Scene photo Nothing Nothing Nothing
    Just w  ->
      let (x, y, wd, ht) = floating photo w c
          after          = pushed magnet photo c
          fits           = isJust after
          cards          = fromMaybe photo after
          target         = after >>= find ((== carryId c) . widgetId)
      in case mateOf photo c of
           Just m ->
             let (bx, by, _, _) = blockRect w m
                 shifted k = Held (widgetId k)
                                  (fromIntegral (wcX k) + x - fromIntegral bx)
                                  (fromIntegral (wcY k) + y - fromIntegral by)
                                  (fromIntegral (wcW k)) (fromIntegral (wcH k)) fits
             in Scene cards (Just (shifted w)) target (Just (shifted m))
           Nothing -> Scene cards (Just (Held (carryId c) x y wd ht fits)) target Nothing
  where photo = boardLayout b

-- | La compañera, si se lleva por el tirador del bloque y está en la foto.
mateOf :: [WidgetConfig] -> Carry -> Maybe WidgetConfig
mateOf photo c = case carryGrip c of
  ByBlock mate -> find ((== mate) . widgetId) photo
  _            -> Nothing

-- | El estilo del slot de la que se lleva: como 'Common.Layout.slotStyle', sin
-- pegar a la rejilla (dos decimales).
heldStyle :: Held -> Text
heldStyle h = T.intercalate "; "
  [ "left: "   <> fraction (heldX h)
  , "top: "    <> fraction (heldY h)
  , "width: "  <> fraction (heldW h)
  , "height: " <> fraction (heldH h)
  ]
  where
    fraction v =
      "calc(" <> T.pack (showFFloat (Just 2) v "") <> " * 100% / " <> T.pack (show canvasSpan) <> ")"

-- | El rectángulo de la que se lleva: el de la foto más lo que se ha movido el
-- puntero, en la esquina (por el título) o en el tamaño (por la ◢). Por el tirador
-- del bloque, el rectángulo que envuelve a las dos ('blockRect'), movido. Sin salirse
-- del lienzo y, al estirar, sin bajar de los mínimos. La foto solo se lee para buscar
-- la compañera.
floating :: [WidgetConfig] -> WidgetConfig -> Carry -> (Double, Double, Double, Double)
floating photo w c = case carryGrip c of
  ByTitle   -> moveBy (x, y, wd, ht)
  ByCorner  -> ( x, y
               , within (fromIntegral (minWidthFor (widgetType w))) (span' - x) (wd + dx)
               , within (fromIntegral (minHeightFor (widgetType w))) (span' - y) (ht + dy) )
  ByBlock _ -> case mateOf photo c of
    Just m  -> let (bx, by, bw, bh) = blockRect w m
               in moveBy (fromIntegral bx, fromIntegral by, fromIntegral bw, fromIntegral bh)
    Nothing -> moveBy (x, y, wd, ht)
  where
    moveBy (rx, ry, rw, rh) =
      (within 0 (span' - rw) (rx + dx), within 0 (span' - rh) (ry + dy), rw, rh)
    span'  = fromIntegral canvasSpan
    x      = fromIntegral (wcX w)
    y      = fromIntegral (wcY w)
    wd     = fromIntegral (wcW w)
    ht     = fromIntegral (wcH w)
    dx     = moved fst
    dy     = moved snd
    moved pick = (pick (carryAt c) - pick (carryFrom c)) / pick (carryUnit c)
    within lo hi = max lo . min hi

-- | El layout si se soltara ahora: la esquina o el tamaño, redondeados y pegados al
-- imán, y el empuje sobre la foto. 'Nothing' si no se deja.
--
-- Por el tirador del bloque, el empuje se calcula sobre la foto con las dos
-- sustituidas por una tarjeta virtual (la cogida, con el rectángulo de 'blockRect'),
-- y el desplazamiento de la virtual se aplica a las dos, que conservan su ancho y su
-- alto. Las demás quedan donde las deja el empuje, en el orden de la foto.
pushed :: Bool -> [WidgetConfig] -> Carry -> Maybe [WidgetConfig]
pushed magnet photo c = do
  w <- find ((== carryId c) . widgetId) photo
  let (x, y, wd, ht) = floating photo w c
      d              = magnetDivisions magnet (carryAlt c)
      snapped        = snapTo d . round
  case (carryGrip c, mateOf photo c) of
    (ByTitle, _)           -> applyDrag d photo (MoveTo (carryId c) (snapped x) (snapped y))
    (ByCorner, _)          -> applyDrag d photo (ResizeTo (carryId c) (snapped wd) (snapped ht))
    (ByBlock _, Nothing)   -> Nothing
    (ByBlock mate, Just m) -> do
      let (bx, by, bw, bh) = blockRect w m
          virtual          = w { wcX = bx, wcY = by, wcW = bw, wcH = bh }
          asBlock k
            | widgetId k == carryId c = [virtual]
            | widgetId k == mate      = []
            | otherwise               = [k]
      after <- applyDrag d (concatMap asBlock photo) (MoveTo (carryId c) (snapped x) (snapped y))
      v     <- find ((== carryId c) . widgetId) after
      let shift k = k { wcX = wcX k + wcX v - bx, wcY = wcY k + wcY v - by }
          settled k
            | widgetId k == carryId c || widgetId k == mate = Just (shift k)
            | otherwise = find ((== widgetId k) . widgetId) after
      traverse settled photo
