-- | Lo puro de 'Widgets.RaceControl': qué guarda la tarjeta de lo que le llega y qué
-- enseña.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo, y un import de Reflex aquí lo deja sin compilar.
module Widgets.RaceControl.Helper
  ( Avisos (..)
  , AvisosEvent (..)
  , avisosStep
  , RaceControlView (..)
  , raceControlViewOf
  , delayCutoff
  , sessionLabel
  ) where

import           Common.RaceControl (MessageKind, RaceControl, messageKinds,
                                     shownMessages)
import           Common.Types       (SessionInfo (..))
import           Data.Set           (Set)
import qualified Data.Set           as Set
import           Data.Text          (Text)

-- | Lo que la tarjeta tiene de @GET \/api\/race-control@.
data Avisos
  = Pending              -- ^ Aún nada de la sesión que se ve.
  | Failed               -- ^ Falló y no había nada.
  | Got [RaceControl]    -- ^ Lo último que llegó, en el orden del backend.
  deriving (Eq, Show)

-- | Lo que le pasa a 'Avisos'.
data AvisosEvent
  = Restart                            -- ^ Se ve otra sesión: lo anterior ya no vale.
  | Arrived (Maybe [RaceControl])      -- ^ Una respuesta de la sesión que se ve; 'Nothing' si falló.
  deriving (Eq, Show)

-- | Un fallo no borra lo que ya llegó.
avisosStep :: AvisosEvent -> Avisos -> Avisos
avisosStep Restart              _          = Pending
avisosStep (Arrived (Just xs))  _          = Got xs
avisosStep (Arrived Nothing)    (Got xs)   = Got xs
avisosStep (Arrived Nothing)    _          = Failed

-- | Qué enseña la tarjeta.
data RaceControlView
  = Loading
  | Broken
  | NoMessages                -- ^ La sesión no tiene ninguno hasta el corte.
  | AllHidden                 -- ^ Los hay, pero ninguno de los tipos elegidos.
  | Messages [RaceControl]    -- ^ Los que se enseñan ('Common.RaceControl.shownMessages').
  deriving (Eq, Show)

-- | Lo que se enseña con esos tipos y ese corte ('delayCutoff').
raceControlViewOf :: Set MessageKind -> Maybe Int -> Avisos -> RaceControlView
raceControlViewOf _ _ Pending = Loading
raceControlViewOf _ _ Failed  = Broken
raceControlViewOf kinds cutoff (Got xs)
  | null (shownMessages (Set.fromList messageKinds) cutoff xs) = NoMessages
  | otherwise = case shownMessages kinds cutoff xs of
      [] -> AllHidden
      ms -> Messages ms

-- | Hasta qué instante (segundos desde 1970, UTC) se enseñan avisos con ese retraso, a
-- esa hora del navegador. Sin retraso, sin corte: el reloj del navegador puede ir por
-- detrás y esconder los últimos.
delayCutoff :: Int -> Int -> Maybe Int
delayCutoff delay now
  | delay > 0 = Just (now - delay)
  | otherwise = Nothing

-- | El gran premio y la sesión, junto al título: @Abu Dhabi Grand Prix · Race@; nada si
-- no se sabe la sesión.
sessionLabel :: Maybe SessionInfo -> Text
sessionLabel = maybe "" (\s -> siMeeting s <> " · " <> siName s)
