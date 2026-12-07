-- | El atajo para destacar pilotos: las siglas que el usuario destaca pulsándolas, aparte
-- de las que ya destaca un grupo de la tarjeta.
module Common.Highlight
  ( shortcutKey
  , toggleShortcut
  , shortcutClickable
  , withShortcut
  , storedShortcut
  , shortcutFromStored
  ) where

import           Data.Char (isAsciiUpper)
import           Data.List (nub)
import           Data.Text (Text)
import qualified Data.Text as T

-- | La clave con que se guarda el atajo.
shortcutKey :: Text
shortcutKey = "dashboardF1.destacados"

-- | El atajo tras pulsar una sigla, dadas las siglas de los grupos de la tarjeta. Si un
-- grupo ya la destaca, el atajo no cambia; si está en el atajo, se quita; si no, se añade
-- al final.
toggleShortcut :: [Text] -> Text -> [Text] -> [Text]
toggleShortcut groups sigla shortcut
  | sigla `elem` groups   = shortcut
  | sigla `elem` shortcut = filter (/= sigla) shortcut
  | otherwise             = shortcut ++ [sigla]

-- | Si pulsar la sigla surte efecto: falso cuando un grupo ya la destaca.
shortcutClickable :: [Text] -> Text -> Bool
shortcutClickable groups sigla = sigla `notElem` groups

-- | Las siglas de los grupos y después las del atajo, sin repetir.
withShortcut :: [Text] -> [Text] -> [Text]
withShortcut groups shortcut = nub (groups ++ shortcut)

-- | El atajo como se guarda: las siglas separadas por comas.
storedShortcut :: [Text] -> Text
storedShortcut = T.intercalate ","

-- | Lo guardado con 'storedShortcut'. Sin nada guardado, ninguna; un trozo que no sea de
-- tres letras A–Z se ignora y las repetidas cuentan una vez.
shortcutFromStored :: Maybe Text -> [Text]
shortcutFromStored Nothing  = []
shortcutFromStored (Just t) = nub (filter valid (T.splitOn "," t))
  where valid s = T.length s == 3 && T.all isAsciiUpper s
