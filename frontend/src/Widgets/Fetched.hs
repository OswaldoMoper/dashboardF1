{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | Lo que comparten las tarjetas que piden ellas lo suyo de la sesión que se ve
-- («Control de carrera», «Tiempo»): el sondeo, la hora del navegador y su zona.
module Widgets.Fetched
  ( sessionPoll
  , browserNow
  , zoneOf
  ) where

import           Client                      (fetchJsonWith, stillFor)
import           Common.Session              (SessionKey, sessionQuery)
import           Common.Shown                (liveRefreshSeconds,
                                              liveRequestTimeoutSeconds)
import           Control.Monad.IO.Class      (liftIO)
import           Data.Aeson                  (FromJSON)
import           Data.Maybe                  (isNothing)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Data.Time.Clock             (UTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX       (utcTimeToPOSIXSeconds)
import           Language.Javascript.JSaddle (JSM, eval, liftJSM, valToNumber)
import           Reflex.Dom
import           Widgets.Fetched.Helper      (FetchEvent (..), Fetched (..),
                                              fetchStep)

-- | Lo que da la ruta de esa sesión (@path@ recibe su @session=@), pedido al montarse, al
-- cambiar la sesión que se ve y, en el directo, cada 'liveRefreshSeconds' si no hay otra
-- petición suya en vuelo. Una respuesta de una sesión que ya no se ve no cuenta.
sessionPoll
  :: (MonadWidget t m, FromJSON a)
  => (Maybe Text -> Text) -> Dynamic t (Maybe SessionKey) -> m (Dynamic t (Fetched a))
sessionPoll path session = mdo
  pb   <- getPostBuild
  tick <- tickLossyFromPostBuildTime (fromIntegral liveRefreshSeconds)
  let idle = (\s b -> isNothing s && not b) <$> current session <*> current busy
      asks = leftmost [updated session, tag (current session) pb, tag (current session) (gate idle tick)]
  resp <- fetchJsonWith ((\k -> (k, path (sessionQuery k))) <$> asks)
  lost <- delay (fromIntegral liveRequestTimeoutSeconds) asks
  let mine = stillFor (current session) resp
      gone = stillFor (current session) ((\k -> (k, ())) <$> lost)
  busy <- holdDyn False (leftmost [True <$ asks, False <$ mine, False <$ gone])
  foldDyn fetchStep Pending $
    leftmost [Restart <$ updated session, Arrived <$> mine]

-- | La hora del navegador en segundos desde 1970, puesta al día cada segundo.
browserNow :: MonadWidget t m => m (Dynamic t Int)
browserNow = do
  start <- liftIO getCurrentTime
  tick  <- tickLossyFromPostBuildTime 1
  holdDyn (posix start) (posix . _tickInfo_lastUTC <$> tick)
  where
    posix :: UTCTime -> Int
    posix = floor . utcTimeToPOSIXSeconds

-- | La zona del navegador, en segundos al este de UTC, en ese instante (segundos desde
-- 1970), o en el de ahora mientras es 'Nothing': la de una sesión pasada puede no ser la
-- de hoy, por el horario de verano.
zoneOf :: MonadWidget t m => Dynamic t (Maybe Int) -> m (Dynamic t Int)
zoneOf instant = do
  at    <- holdUniqDyn instant
  now0  <- liftJSM . zoneAt =<< sample (current at)
  zones <- performEvent (liftJSM . zoneAt <$> updated at)
  holdDyn now0 zones

zoneAt :: Maybe Int -> JSM Int
zoneAt at = negate . (* 60) . round <$> (valToNumber =<< eval script)
  where
    script = "new Date(" <> maybe "" (\s -> T.pack (show s) <> "000") at <> ").getTimezoneOffset()" :: Text
