-- | Área comparación de vueltas — orquestación del caso de uso.
--
-- Quinta y última área de la Fase 4, y la primera cuya respuesta es __un
-- objeto__ y no una colección. La escalera es la misma de las otras cuatro
-- (@try@ → cache → nada) pero el criterio de
-- fallo no puede ser el habitual: no hay lista vacía que mirar.
--
-- El criterio es el de 'Handler.Comparison.Helper.comparisonStep': lo que contesta el
-- microservicio con coches se sirve, tengan vuelta o no, y la página dice «sin vuelta»
-- de los que no la tienen; solo lo que no llega cae a lo guardado o a la comparación vacía.
module Handler.Comparison.Context where

import           App                        (Env (..))
import           Common.Origin              (Origin (..))
import           Common.Types               (LapComparison (..))
import           Config                     (Config)
import           Control.Concurrent.STM     (atomically, readTVar, writeTVar)
import           Control.Exception          (SomeException, try)
import           Data.Maybe                 (fromMaybe)
import           Data.Text                  (Text)
import           Data.Time.Clock            (getCurrentTime)
import           Handler.Comparison.Helper  (assembleComparison, comparisonStep,
                                             resolveParams, withNotice)
import qualified Handler.Comparison.Manager as Manager
import           Outcome                    (Outcome (..), classify)
import           Provenance                 (Provenanced (..))

-- | La comparación de una vuelta de 1 a 5 coches, la más rápida o la última lanzada, con su procedencia, por tres
-- ramas y en este orden:
--
-- * el fetch trae algún coche con vuelta ('comparable') → se guarda en la cache con
--   la hora y se sirve ('Fresh');
-- * el fetch trae coches y ninguno con vuelta → se sirve ('Fresh') sin guardarlo;
-- * la excepción es culpa del cliente ('Outcome.classify') → se rechaza sin tocar
--   la cache (2026-08-14);
-- * cualquier otra cosa —servicio apagado, techo vencido, @5xx@, JSON con otra
--   forma, o ningún coche— → la última respuesta buena __de esa misma
--   clave__ ('Cached', con su hora) y, sin ninguna, 'noComparison' ('Empty').
--
-- Las tres ramas que sirven llevan el aviso de lo que se ajustó de @samples@. La
-- cache va sin él y por clave resuelta: sin clave, quien pide unos coches
-- recibiría la comparación de otros (2026-08-01).
--
-- Un parámetro escrito pero vacío se rechaza antes de salir a la red y sin tocar
-- la cache.
getComparison
  :: Env -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int
  -> IO (Outcome (Provenanced LapComparison))
getComparison env session drivers laps samples =
  case resolveParams session drivers laps samples of
    Left rejection -> pure (Refused rejection)
    Right (key@(sessionKey, driversKey, lapsKey, n), notice) -> do
      result <-
        try (fetchLapComparison (envConfig env) sessionKey driversKey lapsKey n)
          :: IO (Either SomeException LapComparison)
      case result of
        Left e | Just rejection <- classify e -> pure (Refused rejection)
        _ -> do
          now <- getCurrentTime
          served <- atomically $ do
            cached <- readTVar (envComparisonCache env)
            let (shown, kept) = comparisonStep now key (either (const Nothing) Just result) cached
            writeTVar (envComparisonCache env) kept
            pure shown
          let shownWith p = p {pvBody = withNotice notice (pvBody p)}
          pure (Served (shownWith (fromMaybe (Provenanced Empty Nothing Nothing noComparison) served)))

-- | El GET al microservicio y el mapeo puro, encadenados. Vive fuera del @try@
-- del llamador solo por legibilidad: cualquier excepción que lance —servicio
-- apagado, timeout, JSON con otra forma, o un @400@ porque @drivers@ no son de 1
-- a 5 números de coche— la atrapa 'getComparison'.
fetchLapComparison :: Config -> Text -> Text -> Text -> Int -> IO LapComparison
fetchLapComparison cfg sessionKey driversKey lapsKey n =
  assembleComparison <$> Manager.fetchComparison cfg sessionKey driversKey lapsKey n

-- | La respuesta sin datos de la sesión: ningún coche y sin trazas, se pidan o no.
noComparison :: LapComparison
noComparison =
  MkLapComparison
    { lcEntries   = []
    , lcSamples   = 0
    , lcNotice    = ""
    , lcTelemetry = Nothing
    , lcCut       = Nothing
    , lcSession   = Nothing
    }
