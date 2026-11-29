module Main where

import Collector
import qualified Clock
import Control.Concurrent.Async (cancel)
import Control.Exception (bracket, finally)
import Control.Monad (void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Aeson (eitherDecodeFileStrict)
import Data.String (fromString)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.Wai.Handler.Warp
import System.Environment (getArgs, getEnv)
import System.Posix.Signals (installHandler, sigTERM, sigINT, Handler(Catch))

main :: IO ()
main = do
 args <- getArgs
 path <- case args of [file] -> pure file; _ -> fail "Usage: sapiens-telemetry CONFIG.json (secret in SAPIENS_TELEMETRY_SECRET)"
 config <- either fail pure =<< eitherDecodeFileStrict path
 secret <- BC.pack <$> getEnv "SAPIENS_TELEMETRY_SECRET"
 if B.length secret < 32 then fail "SAPIENS_TELEMETRY_SECRET must contain at least 32 bytes" else pure ()
 collector <- newCollector config secret
 let settings = setInstallShutdownHandler installShutdown $ setGracefulShutdownTimeout (Just 5) $ setHost (fromString (bindAddress config)) $ setPort (listenPort config) defaultSettings
     flushExpired pulse = when (pulse `mod` flushPulses == 0) $ do
      now <- getPOSIXTime
      flushCollector collector (due config now)
 (bracket Clock.start Clock.stop $ \clock ->
   bracket (Clock.subscribe clock flushExpired) cancel $ \_ -> runSettings settings (collectorApplication collector))
  `finally` flushCollector collector (const True)

flushPulses :: Integer
flushPulses = 2

installShutdown :: IO () -> IO ()
installShutdown action = do
 void (installHandler sigTERM (Catch action) Nothing)
 void (installHandler sigINT (Catch action) Nothing)
