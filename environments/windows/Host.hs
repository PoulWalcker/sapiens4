{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Host (Host(..), prepareHost, startHost, closeHost, watchHost, desktopArgs, updateCommand, stopQuietHost, HostStopUnconfirmed(..)) where

import DesktopStorage (storageMode, awaitServerAddress, startupTelemetryArguments)
import Control.Concurrent
import qualified Clock
import Control.Concurrent.Async
import Control.Exception
import Control.Monad
import Data.Aeson
import Data.Char (toUpper)
import Data.IORef
import Data.List (stripPrefix)
import Data.Maybe
import DataRoot (configDirectory, defaultDataDirectory, externalStoragePath, StorageChoice(..), containedPath)
import Network.HTTP.Client
import Network.URI
import Native (processId)
import System.Process.Internals (ProcessHandle__(..), withProcessHandle)
import qualified Data.ByteString as BS
import System.Directory
import System.Environment
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.Process
import qualified Update
import UpdateNative (ProcessObservation(..), pollProcess)
import UpdatePlatform (waitForJobExit)
import HostUpdateProtocol (HostCommand, HostReply, hostStopLine)
import qualified Data.Aeson.KeyMap as K

data Host = Host
  { dataDirectory :: FilePath
  , runtimeDirectory :: FilePath
  , serverProcess :: IORef (Maybe ServerProcess)
  , origin :: IORef (Maybe URI)
  , hostPulse :: Clock.Clock
  }

data ServerProcess = ServerProcess
  { processHandle :: ProcessHandle
  , processInput :: Handle
  , processOutput :: Handle
  , processErrors :: Handle
  , outputReader :: Maybe (Async ())
  , exitWatcher :: Maybe (Async ())
  , updateReply :: Chan String
  , updateGuard :: MVar ()
  , errorReader :: Maybe (Async ())
  , serverPulse :: Clock.Clock
  }

data HostPaths = HostPaths { dataPath :: FilePath, runtimePath :: FilePath }

errorDrainTimeout, gracefulStopTimeout, forcedStopTimeout :: Clock.Duration
errorDrainTimeout = Clock.milliseconds 500
gracefulStopTimeout = Clock.seconds 10
forcedStopTimeout = Clock.seconds 5

desktopArgs :: [String] -> [String]
desktopArgs = concatMap split
 where split arg = case break (=='=') arg of
        (key,'=':value) | key `elem` ["--data-dir","--runtime-dir"] -> [key,value]
        _ -> [arg]

hostPaths :: [String] -> FilePath -> FilePath -> Maybe FilePath -> Maybe FilePath -> HostPaths
hostPaths args executable fallback dataEnv runtimeEnv = HostPaths
  (fromMaybe fallback (option "--data-dir" `mplus` dataEnv))
  (fromMaybe (takeDirectory executable </> "runtime") (option "--runtime-dir" `mplus` runtimeEnv))
  where option name = listToMaybe [value | (key,value) <- zip args (drop 1 args), key == name]

hostEnvironment :: [(String,String)] -> [(String,String)] -> [(String,String)]
hostEnvironment overrides inherited = overrides ++ filter keep inherited
  where
    owned = map (map toUpper . fst) overrides
    keep (key,_) = map toUpper key `notElem` owned

prepareHost :: [String] -> IO Host
prepareHost args = do
  executable <- getExecutablePath
  dataEnv <- lookupEnv "SAPIENS_DATA_DIR"
  runtimeEnv <- lookupEnv "SAPIENS_RUNTIME_DIR"
  let explicit = lookup "--data-dir" (zip args (drop 1 args)) `mplus` dataEnv
  fallback <- maybe defaultDataDirectory pure explicit
  let paths = hostPaths args executable fallback dataEnv runtimeEnv
  when (null (dataPath paths)) $ fail "Data directory must not be empty"
  when (null (runtimePath paths)) $ fail "Runtime directory must not be empty"
  directory <- externalStoragePath (dataPath paths)
  runtime <- makeAbsolute (runtimePath paths)
  Host directory runtime <$> newIORef Nothing <*> newIORef Nothing <*> Clock.start

startHost :: StorageChoice -> Host -> IO String
startHost choice host = do
  telemetryArguments <- startupTelemetryArguments
  let binary = runtimeDirectory host </> ".build/bin/sapiens4.exe"
  available <- doesFileExist binary
  unless available $ ioError $ userError $ "Haskell runtime is missing. Extract the complete Sapiens4 package: " ++ binary
  environment <- getEnvironment
  configRoot <- configDirectory
  createDirectoryIfMissing True configRoot
  pid <- processId
  let overrides =
       [ ("SAPIENS_STORAGE_MODE",storageMode choice),("SAPIENS_DESKTOP_PID", show pid),("SAPIENS_REPOSITORY",runtimeDirectory host)
       , ("SAPIENS_CONFIG_DIR",configRoot),("SAPIENS_DATA_DIR",dataDirectory host) ]
  let command = (proc binary (["--port", "0", "--data-dir", dataDirectory host, "--desktop"] ++ telemetryArguments))
        { cwd = Just (runtimeDirectory host), std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe
        , env = Just (hostEnvironment overrides environment)
        , create_group = True, use_process_jobs = True, detach_console = True }
  launchHost host command

launchHost :: Host -> CreateProcess -> IO String
launchHost host command = mask $ \restore -> do
  closeHost host
  (Just input, Just output, Just errors, child) <- createProcess command
  reply <- newChan
  guard <- newMVar ()
  let owned = ServerProcess child input output errors Nothing Nothing reply guard Nothing (hostPulse host)
  writeIORef (serverProcess host) (Just owned)
  (do
    mapM_ (\stream -> hSetEncoding stream utf8 >> hSetNewlineMode stream universalNewlineMode) [input, output, errors]
    recent <- newIORef BS.empty
    let drainErrors = do
          bytes <- BS.hGetSome errors 4096
          unless (BS.null bytes) $ do
            modifyIORef' recent $ \old -> let combined=old<>bytes in BS.drop (BS.length combined-8192) combined
            drainErrors
    collect <- async (drainErrors `catch` \(_ :: IOException) -> pure ())
    writeIORef (serverProcess host) (Just owned {errorReader=Just collect})
    readiness <- newEmptyMVar
    drain <- async $ do
      result <- try (awaitHost host output) :: IO (Either SomeException String)
      putMVar readiness result
      case result of
        Left _ -> pure ()
        Right _ -> (forever (hGetLine output >>= \line -> forM_ (stripPrefix "UPDATE: " line) (writeChan reply))) `catch` \(_ :: IOException) -> pure ()
    writeIORef (serverProcess host) (Just owned {outputReader=Just drain,errorReader=Just collect})
    restore (takeMVar readiness >>= either (\e -> do
      void (Clock.within (hostPulse host) errorDrainTimeout (waitCatch collect))
      bytes <- readIORef recent
      unless (BS.null bytes) $ handle (\(_ :: IOException) -> pure ()) $ do
        folder <- configDirectory
        logPath <- containedPath folder (folder </> "desktop-server.log")
        BS.writeFile logPath bytes
      throwIO e) pure)) `onException` closeHost host

awaitHost :: Host -> Handle -> IO String
awaitHost host output = do
  uri <- awaitServerAddress (hostPulse host) output
  let base = uri { uriPath = "", uriQuery = "", uriFragment = "" }
  manager <- newManager defaultManagerSettings
  request <- parseRequest (show base ++ "/api/health")
  response <- httpLbs request { responseTimeout = responseTimeoutMicro 10000000 } manager
  case decode (responseBody response) of
    Just (Object fields) | K.lookup "status" fields == Just (String "ok") -> writeIORef (origin host) (Just base) >> pure (show uri)
    _ -> ioError $ userError "Server readiness check failed"

watchHost :: Host -> (String -> IO ()) -> IO ()
watchHost host recover = mask_ $ do
  server <- readIORef (serverProcess host) >>= maybe (fail "No application server to watch.") pure
  let poll = withProcessHandle (processHandle server) $ \state -> case state of
        OpenExtHandle root _ -> signaled root
        OpenHandle root -> signaled root
        ClosedHandle _ -> pure True
      signaled root = (==ProcessExited) <$> pollProcess root
      awaitExit = do
        exited <- poll
        unless exited (Clock.nextTick (hostPulse host) >> awaitExit)
  observer <- async $ do
    result <- try awaitExit
    recover $ case result of
      Left (e :: IOException) -> displayException e
      Right () -> "The application server stopped. Choose a folder to reopen your workspace."
  writeIORef (serverProcess host) (Just server {exitWatcher=Just observer})

closeHost :: Host -> IO ()
closeHost host = mask_ $ do
  current <- atomicModifyIORef' (serverProcess host) (\owned -> (Nothing,owned))
  writeIORef (origin host) Nothing
  mapM_ stopServer current `onException` restoreServer host current

restoreServer :: Host -> Maybe ServerProcess -> IO ()
restoreServer host server = atomicModifyIORef' (serverProcess host) (\now -> (maybe unwatched Just now,()))
  where unwatched = fmap (\owned -> owned {exitWatcher=Nothing}) server

stopServer :: ServerProcess -> IO Bool
stopServer server = mask_ $ do
  mapM_ cancel (exitWatcher server)
  stop `finally`
    (mapM_ cancel (catMaybes [outputReader server,errorReader server]) `finally` mapM_ closeStream streams)
  where
    streams = [processInput server, processOutput server, processErrors server]
    stop = do
      let input = processInput server
      (hPutStrLn input hostStopLine >> hFlush input >> hClose input) `catch` \(_ :: IOException) -> pure ()
      result <- Clock.within (serverPulse server) gracefulStopTimeout (waitForJobExit (serverPulse server) (processHandle server))
      when (isNothing result) $ do
        terminateProcess (processHandle server)
        confirmed <- Clock.within (serverPulse server) forcedStopTimeout (waitForJobExit (serverPulse server) (processHandle server))
        when (isNothing confirmed) $ ioError $ userError "The application server could not be stopped"
      pure (result == Just ExitSuccess)

closeStream :: Handle -> IO ()
closeStream stream = hClose stream `catch` \(_ :: IOException) -> pure ()

updateCommand :: Host -> HostCommand -> IO (Maybe HostReply)
updateCommand host command = do
 server <- readIORef (serverProcess host) >>= maybe (fail "Application server unavailable") pure
 reader <- maybe (fail "Application output reader unavailable") pure (outputReader server)
 Update.sendUpdateCommand (hostPulse host) (updateGuard server) (processInput server) (updateReply server) reader command

newtype HostStopUnconfirmed = HostStopUnconfirmed IOException deriving Show

instance Exception HostStopUnconfirmed where
 displayException (HostStopUnconfirmed problem) =
  "The application server could not be confirmed stopped. "
   ++ "Close Sapiens and reopen it from the installed shortcut before using the Workspace. " ++ displayException problem

stopQuietHost :: Host -> IO ()
stopQuietHost host = mask_ $ do
 server <- atomicModifyIORef' (serverProcess host) (\owned -> (Nothing,owned)) >>= maybe (fail "Application server unavailable") pure
 writeIORef (origin host) Nothing
 graceful <- stopServer server `catch` (throwIO . HostStopUnconfirmed) `onException` restoreServer host (Just server)
 unless graceful (fail "The idle backend did not shut down cleanly. The update was cancelled.")
