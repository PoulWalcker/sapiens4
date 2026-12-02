module Sapiens.HostCrypto where

import Prelude
import Effect (Effect)
import Sapiens.BrowserCrypto as Crypto
import Sapiens.BrowserNative as N
import Sapiens.Data as D
import Web.HTML (window)
import Web.HTML.Window as Window

main :: Effect Unit
main = do
  environment <- N.environment
  w <- window
  let alive = N.SocketUrl $ D.replace "^http" "ws" (D.s "origin" environment) <> "/api/host/alive"
  void $ N.openSocket alive (pure unit) (const $ pure unit) (const $ Window.close w)
  startHost <- Crypto.createHost
  void startHost
