-- | Cliente OpenF1 — tipos crudos compartidos y la línea del registro de peticiones
-- (lógica pura). 'Answer' y 'answerOf' son los de 'Handler.PublicApi.Helper'.
--
-- Modela los campos de OpenF1 que consume más de un módulo de 'Handler.Live':
-- 'Of1Driver' (@/drivers@, identidad y equipo del piloto) y 'Of1Stint' (@/stints@),
-- y su cruce 'assembleStints' en 'Common.Types.TyreStint'.
--
-- Y lo que 'Handler.OpenF1.Manager.fetchListWith' escribe de cada petición: cómo
-- acabó ('Answer'), si se escribe sin @OPENF1_LOG@ ('alwaysWritten') y la línea
-- ('requestLine'); y cuánto espera antes de salir ('brakeWait').
module Handler.OpenF1.Helper
  ( Answer (..)
  , answerOf
  , alwaysWritten
  , requestLine
  , brakeBurst
  , brakeWindow
  , brakeWait
  ) where

import           Data.Text                (Text)
import           Data.Time.Clock          (NominalDiffTime, UTCTime (..),
                                           diffUTCTime)
import           Handler.PublicApi.Helper (Answer (..), answerOf)
import qualified Handler.PublicApi.Helper as PublicApi

-- | Si la línea sale aunque @OPENF1_LOG@ no esté puesta: todo fallo menos el @404@,
-- que es como OpenF1 dice «aún no hay datos» (@\/intervals@ fuera de carrera, en cada
-- tic). Con la variable puesta sale todo.
alwaysWritten :: Answer -> Bool
alwaysWritten (Answered code _) = not (code >= 200 && code < 300) && code /= 404
alwaysWritten (Unanswered _)    = True

-- | La línea de una petición a OpenF1: 'Handler.PublicApi.Helper.requestLine' con la
-- etiqueta @[openf1]@.
requestLine
  :: UTCTime -> Text -> [(Text, Maybe Text)] -> NominalDiffTime -> Answer -> Text
requestLine = PublicApi.requestLine "openf1"

-- | Cuántas salidas deja pasar el freno dentro de cada 'brakeWindow'.
brakeBurst :: Int
brakeBurst = 3

-- | La ventana del freno: el segundo del límite de OpenF1 («Max 3 requests/second»,
-- en su propio rechazo) más 0,2 s de margen, porque OpenF1 cuenta con su reloj y a
-- la llegada, no a la salida.
brakeWindow :: NominalDiffTime
brakeWindow = 1.2

-- | Cuánto tiene que esperar una salida, dadas las horas de las últimas, __la más
-- reciente primero__: nada si en la ventana caben más, y si no, lo que falta para que
-- la más vieja de las 'brakeBurst' salga de ella.
--
-- __Nunca más que la ventana__: una hora del futuro solo sale de un reloj que ha
-- retrocedido, y esperar todo lo retrocedido dejaría a OpenF1 sin preguntas.
brakeWait :: UTCTime -> [UTCTime] -> NominalDiffTime
brakeWait now recent = case drop (brakeBurst - 1) recent of
  oldest : _ -> max 0 (min brakeWindow (brakeWindow - diffUTCTime now oldest))
  []         -> 0
