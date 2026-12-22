-- | Cliente del microservicio FastF1 — plumbing HTTP de comparación.
--
-- Consumidor del microservicio Python local. Comparte con los demás clientes del
-- servicio el esquema (@'Http'@, no HTTPS como los clientes públicos), el host y el
-- puerto de la 'Config', y la política de fallo: la misma 'HttpConfig' sin
-- reintentos y el mismo techo de duración, que no pueden divergir entre áreas. Todo
-- eso vive en 'Handler.FastF1.Manager'.
--
-- Lo que sigue siendo propio de este cliente, y por eso los dos módulos existen:
-- la base de URL (difiere en el último segmento), la forma de la respuesta (un
-- objeto, no una lista) y que los coches viajan en el __query string__.
module Handler.Comparison.Manager
  ( comparisonBase
  , fetchComparison
  ) where

import           Config                    (Config (..))
import           Data.Text                 (Text)
import           Handler.Comparison.Helper (RawComparison)
import           Handler.FastF1.Manager    (fastf1Options, runFastF1)
import           Network.HTTP.Req

-- | Base del endpoint de comparación: @http:\/\/\<host\>\/fastf1\/comparison@.
-- El host es parámetro y no literal porque lo decide la 'Config'.
comparisonBase :: Text -> Url 'Http
comparisonBase host = http host /: "fastf1" /: "comparison"

-- | @GET \/fastf1\/comparison\/{session_key}?drivers=…&laps=…&samples=…@, decodificado al tipo
-- crudo 'RawComparison'. Sin lógica de negocio: el mapeo a
-- 'Common.Types.LapComparison' es de 'Handler.Comparison.Helper' y la
-- orquestación (cache, degradado) del 'Handler.Comparison.Context'.
--
-- Los coches van en el __query string__ y no en el path
-- (@\"drivers\" =: drivers@), porque así lo expone el servicio — la comparación
-- es de varios coches y una lista en el path se confundiría con la jerarquía de
-- recursos. Por eso la 'Option' lleva el puerto __y__ los parámetros.
--
-- @samples@ llega ya ajustado ('Handler.Comparison.Helper.adjustSamples').
--
-- Lanza si el servicio está apagado, si @drivers@ no son de 1 a 5 números de
-- coche, @laps@ no nombra sus vueltas o @samples@ está fuera de rango (400 del servicio) o si la respuesta trae
-- otra forma; es el @try@ del 'Context' quien decide qué hacer con eso.
fetchComparison :: Config -> Text -> Text -> Text -> Int -> IO RawComparison
fetchComparison cfg sessionKey drivers laps samples = runFastF1 cfg $ do
  res <-
    req
      GET
      (comparisonBase (cfgTelemetryHost cfg) /: sessionKey)
      NoReqBody
      jsonResponse
      (fastf1Options cfg sessionKey <> "drivers" =: drivers <> "laps" =: laps <> "samples" =: samples)
  pure (responseBody res)
