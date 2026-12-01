module Endpoints (Endpoints(..), BuiltinRelay(..), readEndpoints, readEndpointsAt) where

import Data.Aeson
import Data.Text (Text)
import System.Directory (getCurrentDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

data BuiltinRelay = BuiltinRelay
 { builtinId :: Text
 , builtinName :: Text
 , builtinOrigin :: Text
 , builtinAvailable :: Bool
 }

data Endpoints = Endpoints
 { telemetryOrigin :: String
 , releaseFeed :: String
 , releaseDownloads :: String
 , webView2Installer :: String
 , whisperOrigin :: String
 , relayGuide :: Text
 , builtinRelays :: [BuiltinRelay]
 }

instance FromJSON BuiltinRelay where
 parseJSON = withObject "BuiltinRelay" $ \o ->
  BuiltinRelay <$> o .: "id" <*> o .: "name" <*> o .: "origin" <*> o .: "available"

instance FromJSON Endpoints where
 parseJSON = withObject "Endpoints" $ \o -> do
  releases <- o .: "releases"
  guides <- o .: "guides"
  Endpoints <$> o .: "telemetry" <*> releases .: "latest" <*> releases .: "downloads" <*> o .: "webview2"
   <*> o .: "whisper" <*> guides .: "relay" <*> o .: "relays"

readEndpoints :: IO Endpoints
readEndpoints = lookupEnv "SAPIENS_REPOSITORY" >>= maybe getCurrentDirectory pure >>= readEndpointsAt

readEndpointsAt :: FilePath -> IO Endpoints
readEndpointsAt runtime = eitherDecodeFileStrict (runtime </> "corpora/endpoints.json") >>= either (ioError . userError) pure
