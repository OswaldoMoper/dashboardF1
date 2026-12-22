-- | Aplicación WAI de nivel superior (INFRA).
--
-- Define el tipo de la API Servant y ensambla el 'server': @GET \/home@ (JSON
-- de bienvenida) y los @GET \/api\/*@ de negocio (delegados en los
-- @Handler.<Área>@) se resuelven aquí; cualquier otra ruta cae en 'spaApp',
-- que sirve el bundle del frontend (SPA) desde 'cfgStaticDir'. Así el frontend
-- y la API comparten proceso y puerto (misma-origen; el widget hace fetch
-- relativo a @\/api\/*@).
module Server where

import           App                            (Env (..))
import           Common.RaceControl             (RaceControl)
import           Common.Radio                   (RadioMessage)
import           Common.Session                 (CircuitRound, SeasonRace)
import           Common.Types                   (F1TVAccount, HistoricalStat)
import           Common.Weather                 (Weather)
import           Config                         (cfgStaticDir)
import           Data.Aeson                     (ToJSON)
import           Data.Text                      (Text)
import           GHC.Generics                   (Generic)
import qualified Handler.Comparison             as Comparison
import qualified Handler.Drivers                as Drivers
import qualified Handler.F1TV                   as F1TV
import qualified Handler.Historical             as Historical
import qualified Handler.Live                   as Live
import           Handler.Live.Helper            (CalendarEntry)
import qualified Handler.Season                 as Season
import           Network.HTTP.Types             (hContentType, status200)
-- 'Application' no se importa aquí: lo reexporta 'Servant', y pedirlo también a
-- 'Network.Wai' era el warning de @-Wall@ que este archivo arrastraba desde la
-- Fase 2.
import           Network.Wai                    (responseFile)
import           Network.Wai.Application.Static (defaultWebAppSettings,
                                                 staticApp)
import           Servant
import           System.FilePath                ((</>))
import           WaiAppStatic.Types             (MaxAge (..),
                                                 StaticSettings (..))

-- | Respuesta del endpoint de bienvenida.
newtype Home = Home {message :: Text}
  deriving (Eq, Show, Generic)

instance ToJSON Home

-- | API completa del backend. El @Raw@ final atrapa @/@ y toda ruta no-API,
-- delegando en 'spaApp' (bundle del frontend). Va al final: Servant prueba en
-- orden, así que @/home@ y @/api/*@ ganan y el resto cae en el SPA.
--
-- Los 'QueryParam' de @/api/live@, @/api/race-control@, @/api/weather@, @/api/comparison@,
-- @/api/drivers@ y @/api/historical@ son
-- __opcionales__ (sin @Required@, así que el handler recibe 'Maybe'): sin parámetros
-- cada endpoint sirve su default, y es el @Helper@ de cada área quien lo aplica. Los
-- espejos del lado frontend son 'Common.Route.comparisonPathFor',
-- 'Common.Route.driversPathFor' y 'Common.Route.historicalPathFor'.
-- El de @/api/circuit-seasons@ también, y sin sesión da la lista vacía; su espejo es
-- 'Common.Route.circuitSeasonsPathFor'.
--
-- El parámetro de comparación es @drivers@: la comparación es de __1 a 5__ coches
-- y el microservicio responde 400 a cualquier otra cantidad. @laps@ es la vuelta de cada uno, @fastest@ o @last@. @samples@ es un 'Int': lo que no es número lo rechaza Servant con 400, y lo que está
-- fuera de rango lo ajusta 'Handler.Comparison.Helper.adjustSamples'.
--
-- @/api/live@, @/api/comparison@ y @/api/drivers@
-- responden con cabeceras propias: la
-- procedencia del dato ('Provenance'). Cada tipo vive en su 'Handler' y no aquí
-- porque este módulo importa aquéllos; el cuerpo JSON es el mismo de siempre.
type Api =
       "home" :> Get '[JSON] Home
  :<|> "api" :> "live"
         :> QueryParam "session" Text
         :> Get '[JSON] Live.LiveResponse
  :<|> "api" :> "calendar" :> Get '[JSON] [CalendarEntry]
  :<|> "api" :> "race-control"
         :> QueryParam "session" Text
         :> Get '[JSON] [RaceControl]
  :<|> "api" :> "radio"
         :> QueryParam "session" Text
         :> Get '[JSON] [RadioMessage]
  :<|> "api" :> "weather"
         :> QueryParam "session" Text
         :> Get '[JSON] [Weather]
  :<|> "api" :> "historical"
         :> QueryParam "session" Text
         :> Get '[JSON] [HistoricalStat]
  :<|> "api" :> "comparison"
         :> QueryParam "session" Text
         :> QueryParam "drivers" Text
         :> QueryParam "laps" Text
         :> QueryParam "samples" Int
         :> Get '[JSON] Comparison.ComparisonResponse
  :<|> "api" :> "drivers"
         :> QueryParam "session" Text
         :> Get '[JSON] Drivers.DriversResponse
  :<|> "api" :> "f1tv" :> Get '[JSON] F1TVAccount
  :<|> "api" :> "season" :> Get '[JSON] [SeasonRace]
  :<|> "api" :> "circuit-seasons"
         :> QueryParam "session" Text
         :> Get '[JSON] [CircuitRound]
  :<|> Raw

api :: Proxy Api
api = Proxy

-- | 'Application' WAI del backend.
app :: Env -> Application
app env = serve api (server env)

-- | Cableado: @/home@ + delegación a los handlers de negocio + fallback SPA.
server :: Env -> Server Api
server env =
  homeH
    :<|> Live.liveHandler env
    :<|> Live.calendarHandler env
    :<|> Live.raceControlHandler env
    :<|> Live.radioHandler env
    :<|> Live.weatherHandler env
    :<|> Historical.historicalHandler env
    :<|> Comparison.comparisonHandler env
    :<|> Drivers.driversHandler env
    :<|> F1TV.f1tvHandler
    :<|> Season.seasonHandler env
    :<|> Season.circuitSeasonsHandler env
    :<|> Tagged (spaApp env)
  where
    homeH :: Handler Home
    homeH = pure (Home "F1 Functional Dashboard")

-- | Sirve el bundle estático del frontend desde 'cfgStaticDir'. Un archivo
-- concreto gana; cualquier otra ruta cae en @index.html@ (fallback SPA), para
-- que los deep-links del enrutado client-side resuelvan en vez de dar 404.
--
-- El navegador guarda cada fichero 15 s y después revalida por @ETag@: los
-- nombres del bundle son fijos, así que un rebuild no cambia la URL.
spaApp :: Env -> Application
spaApp env = staticApp settings
  where
    dir = cfgStaticDir (envConfig env)
    settings =
      (defaultWebAppSettings dir)
        { ss404Handler = Just serveIndex
        , ssMaxAge = MaxAgeSeconds 15
        }
    serveIndex _req send =
      send $
        responseFile
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (dir </> "index.html")
          Nothing
