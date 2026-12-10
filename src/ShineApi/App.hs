module ShineApi.App
  ( app
  , responseTimeMiddleware
  ) where

import Ask
import Data.ByteString.Char8 qualified as BS8
import Data.Time (diffUTCTime, getCurrentTime)
import Numeric (showFFloat)
import ShineApi.Infra.Postgres (postgresFromEnv)
import ShineApi.Providers.AppServiceProvider (appProviders)
import ShineApi.Routes.Api (apiRoutes)

responseTimeMiddleware :: AppMiddleware
responseTimeMiddleware next req = do
  start <- liftIO getCurrentTime
  res <- next req
  end <- liftIO getCurrentTime
  let elapsedMs :: Double
      elapsedMs = realToFrac (diffUTCTime end start) * 1000
      headerVal = BS8.pack (showFFloat (Just 2) elapsedMs "ms")
  pure
    ( withHeader "Access-Control-Expose-Headers" "X-Response-Time"
        (withHeader "X-Response-Time" headerVal res)
    )

app :: AskApp
app = configureApp $ do
  useAppName "Tontineo"
  useDatabase postgresFromEnv
  useMiddlewares (responseTimeMiddleware : defaultMiddlewares)
  register appProviders
  useRoutes apiRoutes
