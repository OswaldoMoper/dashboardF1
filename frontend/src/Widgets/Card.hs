{-# LANGUAGE OverloadedStrings #-}
-- | Lo que quien monta una tarjeta le pone dentro, sin que la tarjeta sepa qué es: lo que
-- va junto a su título, lo que va bajo su cabecera, los pilotos que destacan sus filas y
-- las sesiones que se suman a la que se ve. Lo usan los grupos ('Widgets.Groups').
module Widgets.Card
  ( CardExtras (..)
  , tableRowsStyle
  , closeButton
  ) where

import           Common.Comparison (GroupPick)
import           Common.Session    (SessionKey)
import           Data.Map          (Map)
import           Data.Text         (Text)
import qualified Data.Text         as T
import           Reflex.Dom        (DomBuilder, Dynamic, elAttr, text, (=:))

-- | El @style@ con @--filas@, las filas de la tabla contando la cabecera, que el CSS
-- necesita para repartir el alto que sobra en la tarjeta (2026-11-24 (n)).
tableRowsStyle :: Int -> Map Text Text
tableRowsStyle n = "style" =: ("--filas: " <> T.pack (show n))

-- | La ✕ que saca la tarjeta del tablero, al final de su cabecera. Solo se ve en edición, y
-- el clic lo recoge quien monta la tarjeta ('Pages.Dashboard.slot'), no la tarjeta.
closeButton :: DomBuilder t m => m ()
closeButton = elAttr "button" ("class" =: "switcher__btn widget__close" <> "type" =: "button" <> "title" =: "Sacar la tarjeta") $
  text "✕"

data CardExtras t m a = CardExtras
  { cardBeside    :: m ()
    -- ^ Junto al título, en la cabecera.
  , cardUnder     :: m a
    -- ^ Bajo la cabecera; lo que devuelve es lo que devuelve la tarjeta.
  , cardHighlight :: Dynamic t [Text]
    -- ^ Las siglas de los pilotos cuyas filas se destacan: las de sus grupos y después las
    -- del atajo ('Common.Highlight.withShortcut').
  , cardGrouped   :: Dynamic t [Text]
    -- ^ Las que destacan sus grupos, sin el atajo: pulsarlas no cambia nada
    -- ('Common.Highlight.shortcutClickable').
  , cardSessions  :: Dynamic t (Maybe SessionKey, [SessionKey])
    -- ^ La sesión que se ve ('Nothing' si no se sabe) y las que se le suman, en su orden.
  , cardPicks     :: Dynamic t [GroupPick]
    -- ^ Lo que cada grupo suma a Lap Comparison, en el orden de los grupos.
  }
