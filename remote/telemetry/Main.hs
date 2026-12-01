module Main where

import Collector
import qualified Clock
import Control.Concurrent.Async (cancel)
import Control.Exception (bracket, finally)
import Control.Monad (void, when)
import Data.Aeson (eitherDecodeFileStrict)
import Data.String (fromString)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.Wai.Handler.Warp
import System.Environment (getArgs)
import System.Posix.Signals (installHandler, sigTERM, sigINT, Handler(Catch))

main :: IO ()
main = do
 args <- getArgs
 path <- case args of [file] -> pure file; _ -> fail "Usage: sapiens-telemetry CONFIG.json"
 config <- either fail pure =<< eitherDecodeFileStrict path
 collector <- newCollector config
 let listening = setHost (fromString (bindAddress config)) (setPort (listenPort config) defaultSettings)
     settings = setInstallShutdownHandler installShutdown $ setGracefulShutdownTimeout (Just 5) listening
     flushExpired pulse = when (Clock.every flushInterval pulse) $ do
      now <- getPOSIXTime
      flushCollector collector (due config now)
 (bracket Clock.start Clock.stop $ \clock ->
   bracket (Clock.subscribe clock flushExpired) cancel $ \_ -> runSettings settings (collectorApplication collector))
  `finally` flushCollector collector (const True)

flushInterval :: Clock.Duration
flushInterval = Clock.seconds 1

installShutdown :: IO () -> IO ()
installShutdown action = do
 void (installHandler sigTERM (Catch action) Nothing)
 void (installHandler sigINT (Catch action) Nothing)
