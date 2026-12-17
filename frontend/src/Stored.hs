-- | Lo que la página recuerda en el navegador (@localStorage@), con claves @dashboardF1.*@.
-- Un navegador que no deja leer ni escribir no rompe nada: es como si no hubiera nada.
module Stored
  ( readStored
  , writeStored
  , removeStored
  ) where

import           Control.Exception           (SomeException, try)
import           Data.Text                   (Text)
import qualified GHCJS.DOM                   as DOM (currentWindowUnchecked)
import qualified GHCJS.DOM.Storage           as Storage (getItem, removeItem,
                                                         setItem)
import qualified GHCJS.DOM.Window            as Window (getLocalStorage)
import           Language.Javascript.JSaddle (JSM)

-- | Lo guardado en el navegador con esa clave. Si no deja leer, como si no hubiera nada.
readStored :: Text -> JSM (Maybe Text)
readStored key = either unreadable id <$> try (do
  storage <- Window.getLocalStorage =<< DOM.currentWindowUnchecked
  Storage.getItem storage key)
  where
    unreadable :: SomeException -> Maybe Text
    unreadable _ = Nothing

-- | Guarda en el navegador ese valor con esa clave. Si no deja escribir, no pasa nada.
writeStored :: Text -> Text -> JSM ()
writeStored key content = either unwritable pure =<< try (do
  storage <- Window.getLocalStorage =<< DOM.currentWindowUnchecked
  Storage.setItem storage key content)
  where
    unwritable :: SomeException -> JSM ()
    unwritable _ = pure ()

-- | Quita del navegador lo guardado con esa clave. Si no deja, no pasa nada.
removeStored :: Text -> JSM ()
removeStored key = either unremovable pure =<< try (do
  storage <- Window.getLocalStorage =<< DOM.currentWindowUnchecked
  Storage.removeItem storage key)
  where
    unremovable :: SomeException -> JSM ()
    unremovable _ = pure ()
