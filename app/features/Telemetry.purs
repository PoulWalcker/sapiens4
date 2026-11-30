module Sapiens.Telemetry where

import Prelude
import Data.Argonaut.Core (Json)
import Data.Maybe (maybe)
import Effect (Effect)
import Sapiens.Data as D
import Sapiens.Environment (Environment, clientDetails)
import Sapiens.Domain as X
import Data.String as S
import Data.Number as N
import Sapiens.BrowserFFI as B

browserConsentKey :: String
browserConsentKey = "s4.telemetry.browser.enabled"

statusPollMillis :: Number
statusPollMillis = 60000.0

heartbeatDue :: Boolean -> Boolean -> Number -> Number -> Number -> Environment -> Boolean
heartbeatDue hostConsent sourceConsent interval previous now env = consented && visible && elapsed
  where
  consented = hostConsent && sourceConsent
  visible = not env.hidden && interval > 0.0
  elapsed = previous == 0.0 || now-previous >= interval

deviceConsent :: Boolean -> Environment -> Effect Boolean
deviceConsent browserConsent env = if env.native then pure true else map (\saved -> browserConsent && consentGiven saved) (B.storageRead browserConsentKey)

consentGiven :: String -> Boolean
consentGiven saved = case saved of
  "true" -> true
  _ -> false

requestMetadata :: Environment -> Json
requestMetadata env =
  let info = clientDetails env
  in D.json
    { client_kind:if env.native then "native" else if env.installed then "installed_webapp" else "browser"
    , client_device_family:info.family,client_os:maybe "unknown" S.toLower info.os }

metadata :: Boolean -> X.Corpora -> Number -> Environment -> Json
metadata remote corpora now env = D.merge (requestMetadata env) $ D.json
  { corpora_id:corpora.id
  , ui_mode:if remote then "remote_control" else "local",ui_visible:not env.hidden
  , target_location:case corpora.location of
      X.Local -> "local"
      X.Remote -> "remote"
      _ -> "unknown"
  , timestamp:N.floor (now / 1000.0) }
