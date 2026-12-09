-- | Lo puro de 'Widgets.Fetched': qué guarda una tarjeta de lo que pide por sesión, hasta
-- dónde enseña con el diferido y su etiqueta.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo, y un import de Reflex aquí lo deja sin compilar.
module Widgets.Fetched.Helper
  ( Fetched (..)
  , FetchEvent (..)
  , fetchStep
  , delayCutoff
  , heldFor
  , sessionLabel
  ) where

import           Common.Types (SessionInfo (..))
import           Data.Text    (Text)

-- | Lo que la tarjeta tiene de lo que pidió para la sesión que se ve.
data Fetched a
  = Pending    -- ^ Aún nada de la sesión que se ve.
  | Failed     -- ^ Falló y no había nada.
  | Got a      -- ^ Lo último que llegó.
  deriving (Eq, Show)

-- | Lo que le pasa a 'Fetched'.
data FetchEvent a
  = Restart             -- ^ Se ve otra sesión: lo anterior ya no vale.
  | Arrived (Maybe a)   -- ^ Una respuesta de la sesión que se ve; 'Nothing' si falló.
  deriving (Eq, Show)

-- | Un fallo no borra lo que ya llegó.
fetchStep :: FetchEvent a -> Fetched a -> Fetched a
fetchStep Restart              _       = Pending
fetchStep (Arrived (Just x))   _       = Got x
fetchStep (Arrived Nothing)    (Got x) = Got x
fetchStep (Arrived Nothing)    _       = Failed

-- | Hasta qué instante (segundos desde 1970, UTC) se enseña con ese retraso, a esa hora
-- del navegador. Sin retraso, sin corte: el reloj del navegador puede ir por detrás y
-- esconder lo último.
delayCutoff :: Int -> Int -> Maybe Int
delayCutoff delay now
  | delay > 0 = Just (now - delay)
  | otherwise = Nothing

-- | Cuántos segundos faltan para que el corte del diferido alcance el primero de esos
-- instantes; 'Nothing' sin corte o si ninguno pasa del corte.
heldFor :: Maybe Int -> [Int] -> Maybe Int
heldFor Nothing  _  = Nothing
heldFor (Just c) ts = case filter (> c) ts of
  []    -> Nothing
  later -> Just (minimum later - c)

-- | El gran premio y la sesión, junto al título: @Abu Dhabi Grand Prix · Race@; nada si
-- no se sabe la sesión.
sessionLabel :: Maybe SessionInfo -> Text
sessionLabel = maybe "" (\s -> siMeeting s <> " · " <> siName s)
