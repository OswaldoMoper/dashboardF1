{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | Un menú de casillas de cabecera de tarjeta («Tipos ▾», «Ver ▾», «Graficar ▾»).
module Widgets.Checks
  ( checksMenu
  ) where

import           Data.Map   (Map)
import qualified Data.Map   as Map
import           Data.Set   (Set)
import qualified Data.Set   as Set
import           Data.Text  (Text)
import qualified Data.Text  as T
import           Reflex.Dom

-- | Un botón con esa etiqueta que abre, flotando encima de lo de debajo, una casilla por
-- opción, en su orden, con su nombre y, si se da la cuenta, cuántos hay de ella; se
-- cierra con el botón o pulsando fuera, como 'Widgets.LiveTiming.columnsMenu'. Empieza
-- con las de @initial@ marcadas y devuelve las marcadas.
checksMenu
  :: (MonadWidget t m, Ord k)
  => Text -> [k] -> (k -> Text) -> Maybe (Dynamic t (Map k Int)) -> Set k -> m (Dynamic t (Set k))
checksMenu label options name counts initial = elClass "div" "checks" $ mdo
  (btn, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "checks__btn") $
    text label
  backdrop <- dyn (layer <$> open)
  outside  <- switchHold never backdrop
  open     <- foldDyn ($) False $
    leftmost [not <$ domEvent Click btn, const False <$ outside]
  toggles  <- elDynAttr "div" (panelAttrs <$> open) $
    leftmost <$> mapM box options
  foldDyn (\(k, on) -> if on then Set.insert k else Set.delete k) initial toggles
  where
    layer True = do
      (e, _) <- elClass' "div" "checks__backdrop" blank
      pure (domEvent Click e)
    layer False = pure never
    panelAttrs True  = "class" =: "checks__panel"
    panelAttrs False = "class" =: "checks__panel" <> "hidden" =: ""
    box k = elClass "label" "checks__item" $ do
      input <- inputElement $
        def
          & inputElementConfig_initialChecked .~ Set.member k initial
          & initialAttributes .~ ("type" =: "checkbox")
      text (name k)
      mapM_ (\cs -> elClass "span" "checks__count" $
                      dynText (T.pack . show . Map.findWithDefault 0 k <$> cs)) counts
      pure ((,) k <$> _inputElement_checkedChange input)
