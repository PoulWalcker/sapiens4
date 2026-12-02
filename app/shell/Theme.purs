module Sapiens.Theme where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Sapiens.BrowserNative as N
import Sapiens.Data as D

main :: Effect Unit
main = do
  environment <- N.environment
  setup <- N.rootAttribute "data-setup"
  saved <- if setup == Just (show true) then pure Nothing else N.storageRead "sapi-color-theme"
  let preferred = if D.b "dark" environment then "dark" else "light"
      theme = fromMaybe preferred $ A.find (\known -> Just known == saved) ["dark", "light"]
  N.setAttribute (N.Selector "html") (N.Attribute "data-theme") theme
