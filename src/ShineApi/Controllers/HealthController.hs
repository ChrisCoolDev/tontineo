module ShineApi.Controllers.HealthController (index) where

import Ask (AppHandler, askVersion, ok)
import Data.Aeson (object, (.=))
import Data.Text (Text)

index :: AppHandler
index _ =
  ok (object ["status" .= ("ok" :: Text), "version" .= askVersion])
