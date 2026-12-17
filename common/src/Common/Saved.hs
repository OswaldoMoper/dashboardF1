-- | Lo que se guarda de un layout en el navegador, cómo se vuelve a leer y el aviso
-- cuando lo guardado no encaja. Se guarda el rectángulo de cada tarjeta, por su id, y
-- de cada Lap Comparison y Telemetría comparativa el lado de su tabla de mando, la banda,
-- el modo, la vuelta y las gráficas ('Common.ComparisonCard.CardControl'); de cada Live Timing, Pilotos y
-- Constructores el orden y las cerradas de sus columnas; los grupos del layout y en cuáles
-- está cada tarjeta, y los emparejados ('Common.Pair.CardPair').
--
-- Los parámetros y la visibilidad de cada tarjeta de fábrica salen siempre del layout
-- de fábrica; el tipo guardado de cada tarjeta decide cuáles se sacaron y cuáles se
-- añadieron ('restoreLayout').
module Common.Saved
  ( Restored (..)
  , SavedCard (..)
  , SavedLayout (..)
  , Shown (..)
  , atFactory
  , factoryControls
  , factoryShown
  , resetQuestion
  , restoreLayout
  , sameShown
  , saveLayout
  , savedKey
  , unfitNote
  ) where

import           Common.Columns        (ConstructorColumn, DriverColumn,
                                        LiveColumn, TableColumn, columnsInOrder,
                                        menuFromSaved, menuToSaved)
import           Common.Comparison     (LapChoice)
import           Common.ComparisonCard (CardControl (..), ChartMode, Side,
                                        defaultControl)
import           Common.FixedLayouts   (cfg, lateFactoryCards)
import           Common.Layout         (fitsAt, overlaps)
import           Common.Pair           (CardPair, keepPaired)
import           Common.Traces         (Channel)
import           Common.Types          (CardGroup, GroupId, Layout (..),
                                        LayoutId (..), WidgetConfig (..),
                                        WidgetId, WidgetType (..))
import           Control.Applicative   ((<|>))
import           Control.Monad         (guard)
import           Data.Aeson            (FromJSON, Options (..), ToJSON (..),
                                        decodeStrictText, defaultOptions,
                                        genericToEncoding, genericToJSON)
import           Data.Aeson.Text       (encodeToLazyText)
import           Data.Bifunctor        (first)
import           Data.List             (find, tails)
import           Data.Map.Strict       (Map)
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (fromMaybe, isJust)
import qualified Data.Set              as Set
import           Data.Text             (Text)
import qualified Data.Text             as T
import qualified Data.Text.Lazy        as LT
import           GHC.Generics          (Generic)

-- | El rectángulo de una tarjeta, como se guarda, y si es una Lap Comparison, el
-- lado de su tabla de mando, la banda, el modo, la vuelta y las gráficas; los grupos en
-- los que está y su tipo. Lo que no tiene no se escribe; ausente, se lee como 'Nothing'.
data SavedCard = SavedCard
  { savedId      :: WidgetId
  , savedX       :: Int
  , savedY       :: Int
  , savedW       :: Int
  , savedH       :: Int
  , savedSide    :: Maybe Side
  , savedBand    :: Maybe Bool
  , savedMode    :: Maybe ChartMode
  , savedLap     :: Maybe LapChoice
  , savedGroups  :: Maybe [GroupId]
  , savedCharts  :: Maybe [Channel]
  , savedType    :: Maybe WidgetType
  , savedColumns :: Maybe ([Text], [Text])
    -- ^ De un Live Timing, Pilotos o Constructores, el orden y las cerradas de
    -- «Columnas ▾», por nombre ('Common.Columns.menuToSaved'); ausente, las de fábrica.
  } deriving stock (Eq, Show, Generic)

instance ToJSON SavedCard where
  toJSON     = genericToJSON savedOptions
  toEncoding = genericToEncoding savedOptions

instance FromJSON SavedCard

savedOptions :: Options
savedOptions = defaultOptions { omitNothingFields = True }

-- | Lo que se guarda de un layout con grupos o emparejados. Uno sin ninguno se guarda
-- como la lista de sus tarjetas sola.
data SavedLayout = SavedLayout
  { savedCards        :: [SavedCard]
  , savedLayoutGroups :: [CardGroup]
  , savedPairs        :: Maybe [CardPair]
    -- ^ Ausente, ninguno.
  } deriving stock (Eq, Show, Generic)

instance ToJSON SavedLayout where
  toJSON     = genericToJSON savedOptions
  toEncoding = genericToEncoding savedOptions

instance FromJSON SavedLayout

-- | Lo que se ve de un layout y se guarda: lo de cada Lap Comparison, sus grupos, sus
-- tarjetas, las columnas de cada Live Timing, Pilotos o Constructores que no tiene las de
-- fábrica (en la forma de 'Common.Columns.menuToSaved'; las de fábrica no tienen entrada) y
-- sus emparejados.
data Shown = Shown
  { shownControls     :: Map WidgetId CardControl
  , shownGroups       :: [CardGroup]
  , shownCards        :: [WidgetConfig]
  , shownTableColumns :: Map WidgetId ([Text], [Text])
  , shownPairs        :: [CardPair]
  } deriving stock (Eq, Show)

-- | De dónde sale un layout al abrir la página.
data Restored
  = FromFactory
    -- ^ No había nada guardado.
  | FromSaved Shown
    -- ^ Lo guardado encaja: sin tipos guardados, las tarjetas de fábrica en su orden; con ellos,
    -- las de fábrica que siguen guardadas en su orden y las añadidas detrás, en el orden guardado.
    -- Cada una con su rectángulo y sus grupos guardados, lo de cada Lap Comparison y los grupos.
  | Unfit
    -- ^ Había algo guardado y no encaja: va el de fábrica, y se avisa.
  deriving stock (Eq, Show)

-- | La clave del navegador para un layout.
savedKey :: LayoutId -> Text
savedKey (LayoutId l) = "dashboardF1.layout." <> l

-- | Lo de fábrica de cada Lap Comparison o Telemetría comparativa de un layout
-- ('defaultControl'); las demás tarjetas no tienen.
factoryControls :: [WidgetConfig] -> Map WidgetId CardControl
factoryControls ws =
  Map.fromList [(widgetId w, defaultControl) | w <- ws, hasControl (widgetType w)]

-- | Si las tarjetas del tipo llevan 'CardControl': Lap Comparison y Telemetría comparativa.
hasControl :: WidgetType -> Bool
hasControl t = t == LapComparison || t == TelemetryComparison

-- | Lo que se ve de un layout de fábrica.
factoryShown :: Layout -> Shown
factoryShown l = Shown (factoryControls (widgets l)) (layoutGroups l) (widgets l) Map.empty []

-- | Si lo que se ve ya es el de fábrica del layout ('sameShown').
atFactory :: Layout -> Shown -> Bool
atFactory = sameShown . factoryShown

-- | Si dos estados de un layout se ven igual: cada tarjeta en el mismo rectángulo y en
-- los mismos grupos, sin importar el orden de las tarjetas; cada Lap Comparison con el
-- mismo lado, banda, modo, vuelta y gráficas; cada tabla con las mismas columnas en
-- el mismo orden, los mismos grupos y los mismos emparejados, en cualquier orden. El imán no
-- cuenta.
sameShown :: Shown -> Shown -> Bool
sameShown a b =
  shownControls a == shownControls b && shownGroups a == shownGroups b && cards a == cards b
    && columns a == columns b && within a b && within b a
  where
    within s t = all (`elem` shownPairs t) (shownPairs s)
    columns s = Map.restrictKeys (shownTableColumns s) (Set.fromList (map widgetId (shownCards s)))
    cards s = Map.fromList
      [(widgetId w, (wcX w, wcY w, wcW w, wcH w, widgetGroups w)) | w <- shownCards s]

-- | Lo que se escribe para un layout: el rectángulo de cada tarjeta y, si la tiene en
-- el mapa, lo de su Lap Comparison, siempre entero, y sus columnas. Si ni el layout ni sus
-- tarjetas tienen grupos y no hay emparejados, la lista de tarjetas sola; si no, las
-- tarjetas, con sus grupos, los grupos y los emparejados, si hay ('SavedLayout').
saveLayout :: Shown -> Text
saveLayout (Shown controls groups ws columns pairs)
  | null groups && all (null . widgetGroups) ws && null pairs = encode cards
  | otherwise = encode (SavedLayout cards groups (if null pairs then Nothing else Just pairs))
  where
    encode :: ToJSON a => a -> Text
    encode = LT.toStrict . encodeToLazyText
    cards = map card ws
    card w = SavedCard (widgetId w) (wcX w) (wcY w) (wcW w) (wcH w)
               (ccSide <$> c) (ccBand <$> c) (ccMode <$> c) (ccLap <$> c)
               (if null (widgetGroups w) then Nothing else Just (widgetGroups w))
               (ccCharts <$> c) (Just (widgetType w)) (Map.lookup (widgetId w) columns)
      where
        c = Map.lookup (widgetId w) controls

-- | El layout de fábrica con lo guardado encima. Lo guardado encaja si se lee y
-- ninguna tarjeta queda bajo su mínimo, se sale del lienzo ('fitsAt') o se encima con
-- otra ('overlaps').
--
-- Si ninguna tarjeta guardada lleva tipo, trae las mismas tarjetas que el de fábrica
-- (cada id una vez) y cada una toma su rectángulo y sus grupos; o todas menos las de
-- 'Common.FixedLayouts.lateFactoryCards', y cada una de esas se monta en su rectángulo
-- de fábrica, sin grupos, si no se encima con ninguna guardada, y si no, queda sacada.
-- Si todas llevan tipo, la lista guardada es el layout entero: una de fábrica que falte está sacada, y una
-- con un id que no es de fábrica se monta sin parámetros y visible, con su tipo,
-- rectángulo y grupos, tras las de fábrica y en el orden guardado; los ids no se
-- repiten. Unas con tipo y otras sin él no encajan.
--
-- Cada Lap Comparison lleva lo guardado; lo que no trae (guardado antes de que
-- existiera), el de fábrica, y unas gráficas guardadas sin ninguna, también. Un lado,
-- una banda, un modo, una vuelta o una gráfica ilegibles hacen que lo guardado no se
-- lea, y lo que no encaja no conserva nada. Los grupos y los de
-- cada tarjeta son los guardados; lo guardado sin grupos no tiene ninguno. Cada Live
-- Timing, Pilotos o Constructores lleva sus columnas guardadas leídas con
-- 'Common.Columns.menuFromSaved' contra las de su tipo (los nombres que no conoce no
-- cuentan); sin ellas, o si quedan las de fábrica, sin entrada. Los emparejados son los
-- guardados cuyas tarjetas se siguen tocando ('Common.Pair.keepPaired'); lo guardado sin
-- ellos no tiene ninguno.
--
-- Supone que los ids del de fábrica no se repiten.
restoreLayout :: [WidgetConfig] -> Maybe Text -> Restored
restoreLayout _ Nothing = FromFactory
restoreLayout factory (Just t) = maybe Unfit FromSaved $ do
  (cards, groups, pairs) <- readCards
  let isTyped = all (isJust . savedType) cards && not (null cards)
  placed <-
    if isTyped then typed cards
    else do
      guard (not (any (isJust . savedType) cards))
      untyped cards
  guard (all fitsAt placed)
  guard (not (or [overlaps a b | a : rest <- tails placed, b <- rest]))
  pure (Shown (controlsFor isTyped placed cards) groups placed (columnsFor placed cards)
              (keepPaired placed pairs))
  where
    columnsFor placed cards = Map.fromList
      [ (widgetId w, cols)
      | w <- placed
      , c <- take 1 (filter ((== widgetId w) . savedId) cards)
      , Just cols <- [savedColumns c >>= reread (widgetType w)] ]
    reread LiveTiming       = again (columnsInOrder :: [LiveColumn])
    reread HistoricalStats  = again (columnsInOrder :: [DriverColumn])
    reread ConstructorStats = again (columnsInOrder :: [ConstructorColumn])
    reread _                = const Nothing
    readCards     = (\cs -> (cs, [], [])) <$> decodeStrictText t
                      <|> (\s -> (savedCards s, savedLayoutGroups s, fromMaybe [] (savedPairs s)))
                            <$> decodeStrictText t
    typed cards   = do
      guard (Map.size (Map.fromList [(savedId c, ()) | c <- cards]) == length cards)
      let kept  = [ place w c | w <- factory, c <- take 1 (filter ((== widgetId w) . savedId) cards) ]
          added = [ place (cfg (savedId c) wt (savedX c, savedY c, savedW c, savedH c)) c
                  | c <- cards, Just wt <- [savedType c]
                  , savedId c `notElem` map widgetId factory ]
      pure (kept <> added)
    fromSaved cards w = place w <$> find ((== widgetId w) . savedId) cards
    untyped cards
      | length cards == length factory = traverse (fromSaved cards) factory
      | otherwise = do
          let late = filter ((`elem` lateFactoryCards) . widgetId) factory
              earlier = filter (`notElem` late) factory
          guard (not (null late) && length cards == length earlier)
          kept <- traverse (fromSaved cards) earlier
          let free w = fitsAt w && not (any (overlaps w) kept)
              added = [ w { widgetGroups = [] } | w <- late, free w ]
          pure [ v | w <- factory, v <- take 1 (filter ((== widgetId w) . widgetId) (kept <> added)) ]
    controlsFor isTyped placed cards
      | isTyped   = Map.fromList
                      [ (widgetId w, Map.findWithDefault defaultControl (widgetId w) (controlsOf cards))
                      | w <- placed, hasControl (widgetType w) ]
      | otherwise = Map.intersection (controlsOf cards) controls <> controls
    place w c     = w { wcX = savedX c, wcY = savedY c, wcW = savedW c, wcH = savedH c
                      , widgetGroups = fromMaybe [] (savedGroups c) }
    controls      = factoryControls factory
    controlsOf cs = Map.fromList [(savedId c, control c) | c <- cs]
    control c     = CardControl
      { ccSide = fromMaybe (ccSide defaultControl) (savedSide c)
      , ccBand = fromMaybe (ccBand defaultControl) (savedBand c)
      , ccMode = fromMaybe (ccMode defaultControl) (savedMode c)
      , ccLap  = fromMaybe (ccLap defaultControl) (savedLap c)
      , ccCharts = case savedCharts c of
          Just cs@(_ : _) -> cs
          _               -> ccCharts defaultControl
      }

-- | La pregunta de «Restablecer», dados los grupos y los emparejados del layout: dice
-- cuántos grupos se quitan y, en otra frase, cuántos emparejados se deshacen; sin
-- ninguno de los dos, solo la pregunta.
resetQuestion :: Int -> Int -> Text
resetQuestion groups pairs = "¿Volver a la configuración predeterminada?" <> groupPart <> pairPart
  where
    groupPart = case groups of
      _ | groups <= 0 -> ""
      1               -> " Se quita 1 grupo."
      _               -> " Se quitan " <> T.pack (show groups) <> " grupos."
    pairPart = case pairs of
      _ | pairs <= 0 -> ""
      1              -> " Se deshace 1 emparejado."
      _              -> " Se deshacen " <> T.pack (show pairs) <> " emparejados."

-- | La nota de los layouts que volvieron al de fábrica, con sus nombres. Con uno solo
-- no lo nombra, porque la nota va bajo su botón; sin ninguno, vacía.
unfitNote :: [Text] -> Text
unfitNote names = case reverse names of
  []          -> ""
  [_]         -> "Volvió a la configuración predeterminada" <> because
                   <> " (Pulsa para cerrar; el asterisco se queda" <> until'
  lastOne : r -> T.intercalate ", " (reverse r) <> " y " <> lastOne
                   <> " volvieron a la configuración predeterminada" <> because
                   <> " (Pulsa para cerrar; los asteriscos se quedan" <> until'
  where
    because = ": lo guardado ya no encaja con el diseño de hoy."
    until'  = " hasta pulsar «✎ Editar layout».)"

-- | Unas columnas guardadas tal como quedan al leerlas contra las de fábrica de una tabla
-- ('Common.Columns.menuFromSaved' y 'Common.Columns.menuToSaved'): 'Nothing' si quedan las
-- de fábrica.
again :: TableColumn c => [c] -> ([Text], [Text]) -> Maybe ([Text], [Text])
again factory saved = menuToSaved (first (`asTypeOf` factory) (menuFromSaved (Just saved)))
