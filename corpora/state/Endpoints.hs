module Endpoints (Endpoints(..), BuiltinRelay(..), readEndpoints) where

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
 , builtinRelays :: [BuiltinRelay]
 }

instance FromJSON BuiltinRelay where
 parseJSON = withObject "BuiltinRelay" $ \o ->
  BuiltinRelay <$> o .: "id" <*> o .: "name" <*> o .: "origin" <*> o .: "available"

instance FromJSON Endpoints where
 parseJSON = withObject "Endpoints" $ \o -> Endpoints <$> o .: "telemetry" <*> o .: "relays"

readEndpoints :: IO Endpoints
readEndpoints = do
 root <- lookupEnv "SAPIENS_REPOSITORY" >>= maybe getCurrentDirectory pure
 eitherDecodeFileStrict (root </> "corpora/endpoints.json") >>= either (ioError . userError) pure
