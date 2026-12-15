-- | Área Live timing — capa de interfaz (BUSINESS).
--
-- Expone @GET \/api\/live@, @GET \/api\/calendar@, @GET \/api\/race-control@,
-- @GET \/api\/radio@ y @GET \/api\/weather@ (los de sesión, con @?session=@ opcional), y delega en
-- 'Handler.Live.Context', que orquesta las dos fuentes (vía 'Handler.Feed.Manager' y
-- 'Handler.Live.Manager'), el mapeo puro ('Handler.Live.Helper') y la cache STM del
-- 'Env'.
--
-- __Responde con cabeceras propias__: de dónde salió el
-- dato ('Provenance'), que son dos preguntas —qué peldaño de la escalera y qué
-- fuente— y que el @Context@ conoce en cada una.
--
-- __Las cabeceras siguen siendo metadato y el cuerpo sigue siendo contenido__, y
-- por eso el dato de sesión no entró en ellas: viaja dentro de
-- 'Common.Types.LiveTable', envolviendo las filas (2026-09-13).
module Handler.Live where

import           App                    (Env)
import           Common.RaceControl     (RaceControl)
import           Common.Radio           (RadioMessage)
import           Common.Types           (LiveTable)
import           Common.Weather         (Weather)
import           Control.Monad.IO.Class (liftIO)
import           Data.Text              (Text)
import qualified Handler.Live.Context   as Context
import           Handler.Live.Helper    (CalendarEntry)
import           Outcome                (serve)
import           Provenance             (WithProvenance, withProvenance)
import           Servant                (Handler)

-- | La respuesta de @\/api\/live@: la tabla con su sesión, más las tres cabeceras.
type LiveResponse = WithProvenance LiveTable

liveHandler :: Env -> Maybe Text -> Handler LiveResponse
liveHandler env session = withProvenance <$> (liftIO (Context.getLive env session) >>= serve)

calendarHandler :: Env -> Handler [CalendarEntry]
calendarHandler env = liftIO (Context.getCalendar env)

raceControlHandler :: Env -> Maybe Text -> Handler [RaceControl]
raceControlHandler env session = liftIO (Context.getRaceControl env session) >>= serve

radioHandler :: Env -> Maybe Text -> Handler [RadioMessage]
radioHandler env session = liftIO (Context.getRadio env session) >>= serve

weatherHandler :: Env -> Maybe Text -> Handler [Weather]
weatherHandler env session = liftIO (Context.getWeather env session) >>= serve
