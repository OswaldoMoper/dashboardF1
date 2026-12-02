-- | Lo puro de 'Widgets.RaceControl': qué enseña la tarjeta de lo que le llega.
--
-- __No importa Reflex ni nada del navegador__: @frontend-test@ lo compila con GHC
-- nativo, y un import de Reflex aquí lo deja sin compilar.
module Widgets.RaceControl.Helper
  ( RaceControlView (..)
  , raceControlViewOf
  ) where

import           Common.RaceControl     (MessageKind, RaceControl, messageKinds,
                                         shownMessages)
import           Data.Set               (Set)
import qualified Data.Set               as Set
import           Widgets.Fetched.Helper (Fetched (..))

-- | Qué enseña la tarjeta.
data RaceControlView
  = Loading
  | Broken
  | NoMessages                -- ^ La sesión no tiene ninguno hasta el corte.
  | AllHidden                 -- ^ Los hay, pero ninguno de los tipos elegidos.
  | Messages [RaceControl]    -- ^ Los que se enseñan ('Common.RaceControl.shownMessages').
  deriving (Eq, Show)

-- | Lo que se enseña con esos tipos y ese corte ('Widgets.Fetched.Helper.delayCutoff'),
-- de lo que llegó de @GET \/api\/race-control@ (en el orden del backend).
raceControlViewOf :: Set MessageKind -> Maybe Int -> Fetched [RaceControl] -> RaceControlView
raceControlViewOf _ _ Pending = Loading
raceControlViewOf _ _ Failed  = Broken
raceControlViewOf kinds cutoff (Got xs)
  | null (shownMessages (Set.fromList messageKinds) cutoff xs) = NoMessages
  | otherwise = case shownMessages kinds cutoff xs of
      [] -> AllHidden
      ms -> Messages ms
