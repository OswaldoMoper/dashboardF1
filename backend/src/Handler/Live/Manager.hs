-- | Área Live timing — capa de efectos.
--
-- GET específicos de Live al microservicio de FastF1 (@\/fastf1\/{endpoint}\/{sesión}@),
-- decodificados a los tipos crudos de 'Handler.Live.Helper'. Sin lógica de negocio: la
-- orquestación vive en 'Handler.Live.Context' y el mapeo puro en 'Handler.Live.Helper'.
module Handler.Live.Manager where

import           Config                      (Config (..))
import           Data.Aeson                  (FromJSON)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Handler.FastF1.Helper       (sessionTimeout)
import           Handler.FastF1.Manager      (fastf1OptionsWithin, runFastF1)
import           Handler.Feed.Helper         (FeedRadio)
import           Handler.Live.Helper         (FastF1CalendarSession, FastF1Lap,
                                              FastF1RaceControl,
                                              FastF1Session, FastF1Stints,
                                              FastF1Weather, Of1Result)
import           Network.HTTP.Req

-- | @/fastf1/stints/{sesión}@ del microservicio, con la clave @AÑO-RONDA-SESIÓN@.
fetchFastF1Stints :: Config -> Text -> IO FastF1Stints
fetchFastF1Stints cfg = fetchFastF1 cfg "stints"

-- | @/fastf1/session/{sesión}@: de qué sesión habla el microservicio.
fetchFastF1Session :: Config -> Text -> IO FastF1Session
fetchFastF1Session cfg = fetchFastF1 cfg "session"

-- | @/fastf1/results/{sesión}@: la clasificación como 'Of1Result', ya ordenada.
fetchFastF1Results :: Config -> Text -> IO [Of1Result]
fetchFastF1Results cfg = fetchFastF1 cfg "results"

-- | @/fastf1/laps/{sesión}@, todas las vueltas de la sesión.
fetchFastF1Laps :: Config -> Text -> IO [FastF1Lap]
fetchFastF1Laps cfg = fetchFastF1 cfg "laps"

-- | @/fastf1/race-control/{sesión}@: el inicio, la serie de estados y los avisos.
fetchFastF1RaceControl :: Config -> Text -> IO FastF1RaceControl
fetchFastF1RaceControl cfg = fetchFastF1 cfg "race-control"

-- | @/fastf1/radio/{sesión}@: las radios de equipo del archivo de la F1, sin filtrar.
fetchFastF1Radio :: Config -> Text -> IO [FeedRadio]
fetchFastF1Radio cfg = fetchFastF1 cfg "radio"

-- | @/fastf1/weather/{sesión}@: el tiempo de la sesión, una muestra por minuto.
fetchFastF1Weather :: Config -> Text -> IO FastF1Weather
fetchFastF1Weather cfg = fetchFastF1 cfg "weather"

-- | @GET \/fastf1\/{endpoint}\/{sesión}@ del microservicio, decodificado. Lanza si el
-- servicio no contesta, si la sesión no resuelve (@404@) o si la respuesta trae otra
-- forma; qué hacer con eso lo decide quien llama.
fetchFastF1 :: FromJSON a => Config -> Text -> Text -> IO a
fetchFastF1 cfg endpoint key =
  fetchFastF1Within cfg (sessionTimeout (cfgTelemetryTimeout cfg) key) endpoint key

-- | 'fetchFastF1' con el techo dado, en segundos, en vez del de la sesión.
fetchFastF1Within :: FromJSON a => Config -> Int -> Text -> Text -> IO a
fetchFastF1Within cfg seconds endpoint key = runFastF1 cfg $ do
  res <-
    req
      GET
      (http (cfgTelemetryHost cfg) /: "fastf1" /: endpoint /: key)
      NoReqBody
      jsonResponse
      (fastf1OptionsWithin cfg seconds)
  pure (responseBody res)

-- | @GET \/fastf1\/calendar\/{año}@ del microservicio: las sesiones de ese año, acabadas
-- o no. El año entra por argumento: la URL es función de sus argumentos y nada más.
fetchCalendar :: Config -> Integer -> IO [FastF1CalendarSession]
fetchCalendar cfg year =
  fetchFastF1Within cfg (cfgTelemetryTimeout cfg) "calendar" (T.pack (show year))
