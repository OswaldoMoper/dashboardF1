-- | La lista de layouts con nombre que se ven como pestañas, cada uno con su plantilla de
-- origen, y cómo se lee de lo guardado; el contenido de cada uno se guarda aparte, en su
-- 'Common.Saved.savedKey'.
module Common.OwnLayouts
  ( OwnLayout (..)
  , Template (..)
  , addCopy
  , addFromTemplate
  , copyName
  , deleteOwn
  , freshLayoutId
  , layoutsKey
  , ownLayout
  , readOwnLayouts
  , renameOwn
  , saveOwnLayouts
  , startingLayouts
  , templateCards
  , templateFor
  , templates
  ) where

import           Common.FixedLayouts (qualy, race, raceOverview, strategy)
import           Common.Layout       (widgetTypeLabel)
import           Common.Types        (Layout (..), LayoutId (..),
                                      WidgetConfig (..))
import           Data.Aeson          (FromJSON, ToJSON, decodeStrictText)
import           Data.Aeson.Text     (encodeToLazyText)
import           Data.List           (find)
import qualified Data.Set            as Set
import           Data.Text           (Text)
import qualified Data.Text           as T
import qualified Data.Text.Lazy      as LT
import           GHC.Generics        (Generic)

-- | Un layout de fábrica con el nombre con que se ofrece.
data Template = Template
  { templateName   :: Text
  , templateLayout :: Layout
  }
  deriving stock (Eq, Show)

-- | Las plantillas, en el orden en que se ofrecen.
templates :: [Template]
templates =
  [ Template "Race Overview" raceOverview
  , Template "Qualy" qualy
  , Template "Strategy" strategy
  , Template "Carrera" race
  ]

-- | La plantilla cuyo layout tiene ese id.
templateFor :: LayoutId -> Maybe Template
templateFor i = find ((== i) . layoutId . templateLayout) templates

-- | Una pestaña: su id, su nombre y el id de la plantilla de la que salió.
data OwnLayout = OwnLayout
  { ownId       :: LayoutId
  , ownName     :: Text
  , ownTemplate :: LayoutId
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON OwnLayout
instance FromJSON OwnLayout

-- | La clave del navegador de la lista.
layoutsKey :: Text
layoutsKey = "dashboardF1.layouts"

-- | Las pestañas de cuando no hay lista guardada: una por plantilla, con su id y ella
-- misma de origen.
startingLayouts :: [OwnLayout]
startingLayouts =
  [ OwnLayout (layoutId l) name (layoutId l) | Template name l <- templates ]

-- | La lista guardada. Sin nada o ilegible, 'startingLayouts'; @"[]"@ es la lista vacía.
-- Se descartan las entradas de plantilla desconocida y, de un id repetido, las posteriores
-- a la primera.
readOwnLayouts :: Maybe Text -> [OwnLayout]
readOwnLayouts saved =
  maybe startingLayouts (dedupe Set.empty . filter known) (saved >>= decodeStrictText)
  where
    known o = maybe False (const True) (templateFor (ownTemplate o))
    dedupe _ [] = []
    dedupe seen (o : os)
      | ownId o `Set.member` seen = dedupe seen os
      | otherwise                 = o : dedupe (Set.insert (ownId o) seen) os

-- | Lo que se guarda en 'layoutsKey'.
saveOwnLayouts :: [OwnLayout] -> Text
saveOwnLayouts = LT.toStrict . encodeToLazyText

-- | El layout de fábrica de la pestaña: el de su plantilla con el id de la pestaña.
-- 'Nothing' si la plantilla no existe.
ownLayout :: OwnLayout -> Maybe Layout
ownLayout o = (\t -> (templateLayout t) { layoutId = ownId o }) <$> templateFor (ownTemplate o)

-- | @layout-N@ con la menor @N >= 1@ que no está en la lista.
freshLayoutId :: [LayoutId] -> LayoutId
freshLayoutId used = go (1 :: Int)
  where
    go n
      | i `notElem` used = i
      | otherwise        = go (n + 1)
      where i = LayoutId ("layout-" <> T.pack (show n))

-- | El nombre de la copia de un layout.
copyName :: Text -> Text
copyName n = "Copia de «" <> n <> "»"

-- | Añade al final una copia de la pestaña vista, con su misma plantilla. El primer
-- argumento son todos los ids que no se pueden usar.
addCopy :: [LayoutId] -> OwnLayout -> [OwnLayout] -> (OwnLayout, [OwnLayout])
addCopy used seen os = (new, os ++ [new])
  where new = OwnLayout (freshLayoutId used) (copyName (ownName seen)) (ownTemplate seen)

-- | Añade al final una pestaña de la plantilla, con el nombre de la plantilla. El primer
-- argumento son todos los ids que no se pueden usar.
addFromTemplate :: [LayoutId] -> Template -> [OwnLayout] -> (OwnLayout, [OwnLayout])
addFromTemplate used t os = (new, os ++ [new])
  where new = OwnLayout (freshLayoutId used) (templateName t) (layoutId (templateLayout t))

-- | Pone el nombre tal cual a la pestaña de ese id.
renameOwn :: LayoutId -> Text -> [OwnLayout] -> [OwnLayout]
renameOwn i n = map (\o -> if ownId o == i then o { ownName = n } else o)

-- | Quita la pestaña de ese id.
deleteOwn :: LayoutId -> [OwnLayout] -> [OwnLayout]
deleteOwn i = filter ((/= i) . ownId)

-- | Los nombres de las tarjetas de la plantilla, en su orden: «a, b y c».
templateCards :: Layout -> Text
templateCards l = case map (widgetTypeLabel . widgetType) (widgets l) of
  []  -> ""
  [a] -> a
  xs  -> T.intercalate ", " (init xs) <> " y " <> last xs
