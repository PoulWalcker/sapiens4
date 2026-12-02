{-# LANGUAGE CPP #-}
module Main where

import Platform (ClientOS(..), nativeOS)
import Types
import qualified Clock
import Admission (Start(..))
import Data.Bool (bool)
import Synchronous (trySynchronous)
#if defined(mingw32_HOST_OS) || defined(darwin_HOST_OS)
import Installation (checkCandidateData, withConfigAccess, withInstalledVersion)
#endif
import MigrationVersion (currentVersion, versionText)
import DataRoot
import HostServer
import qualified HostUpdateProtocol as Update
import qualified Telemetry
import Assets
import BuildUI
import BuildIcons
import Computer
import Server
import Setup
import Mcp
import YokeReplay (catchUpMain)
import qualified Network.HTTP.Types as H
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson hiding (pairs)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.String
import Data.IORef (readIORef)
import Data.Maybe
import GHC.IO.Encoding (setLocaleEncoding)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.Wai.Handler.Warp hiding (run)
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Process
#ifndef mingw32_HOST_OS
import System.Posix.Signals
#else
import qualified GHC.ConsoleHandler as Console
#endif

main :: IO ()
main = launch `catches` [Handler (\(code::ExitCode) -> throwIO code), Handler report]
 where
 launch = do
  args <- getArgs
  case args of
   ["--version"] -> putStrLn (T.unpack (versionText currentVersion))
   "mcp":_ -> withInstalledVersion (pure ()) >> run args
   _ -> withInstalledVersion (run args)
 report (e::SomeException) = do
  let detail = case fromException e of Just (APIError _ message) -> T.unpack message; Nothing -> storageMessage e
  desktop <- elem "--desktop" <$> getArgs
  mode <- lookupEnv "SAPIENS_STORAGE_MODE"
  when (desktop && isJust mode) $ putStr startupErrorPrefix >> BL.putStrLn (encode detail)
  hPutStrLn stderr detail
  exitFailure
#if !defined(mingw32_HOST_OS) && !defined(darwin_HOST_OS)
withInstalledVersion :: IO a -> IO a
withInstalledVersion = id
#endif

run :: [String] -> IO ()
run args = do
 setLocaleEncoding utf8
 mapM_ (`hSetEncoding` utf8) [stdin,stdout,stderr]
 hSetBuffering stdout LineBuffering
 root <- repository
 setEnv "SAPIENS_REPOSITORY" root
 case args of
  ["build-ui"] -> buildUI root
  ["build-icons"] -> buildIcons root
  ["control",config,payload] -> jsonCommand $ do
   value <- either (failure 400 . T.pack) pure (eitherDecode (BL.fromStrict (TE.encodeUtf8 (T.pack payload))))
   require (case value of Object _ -> True; _ -> False) 400 "Expected a JSON object"
   (code,result) <- control config value
   BL.putStrLn (encode result)
   pure (if code<200 || code>=300 then ExitFailure 1 else ExitSuccess)
  "control":_ -> jsonCommand (failure 400 "Usage: sapiens4 control CONFIG JSON")
  "computer":rest -> jsonCommand (computerMain root rest)
  "relay":rest -> relayMain root (normalized rest)
  "mcp":rest -> mcpMain withInstalledVersion (option "--url" ("http://127.0.0.1:" <> show defaultPort) (normalized rest))
  ["yoke","catch-up","--from",from,"--data-dir",directory] -> jsonCommand (catchUpMain (T.pack from) directory)
  "yoke":_ -> jsonCommand (failure (H.statusCode H.badRequest400) "Usage: sapiens4 yoke catch-up --from URL --data-dir DIRECTORY")
  _ -> hostMain root (normalized args)
defaultPort :: Int
defaultPort = 4174

opener :: String
opener = case nativeOS of
 MacOS -> "open"
 Windows -> "explorer"
 _ -> "xdg-open"

jsonCommand :: IO ExitCode -> IO ()
jsonCommand action = do
 code <- action `catch` (\(e::SomeException) -> case fromException e :: Maybe AsyncException of
  Just _ -> throwIO e
  Nothing -> do
   let message=case fromException e of Just (APIError _ value)->value; Nothing->T.pack (displayException e)
   BL.putStrLn (encode (obj [("error",str message)]))
   pure (ExitFailure 1))
 exitWith code
repository :: IO FilePath
repository = do
 supplied <- lookupEnv "SAPIENS_REPOSITORY"
 case supplied of
  Just path -> canonicalizePath path
  Nothing -> do
   cwd <- getCurrentDirectory
   here <- doesDirectoryExist (cwd</>"app")
   executable <- getExecutablePath
   let runtime=takeDirectory (takeDirectory (takeDirectory executable))
   assets <- doesFileExist (runtime</>"app/shell/index.html")
   canonicalizePath (if assets then runtime else if here then cwd else runtime)
idleReportTimeout :: Clock.Duration
idleReportTimeout = Clock.seconds 5

hostMain :: FilePath -> [String] -> IO ()
hostMain root args = do
 when ("--help" `elem` args || "-h" `elem` args) $ putStrLn "Usage: sapiens4 [--port PORT] [--data-dir DIRECTORY] [--open]" >> exitSuccess
 validated (validateOptions ["--port","--data-dir",Telemetry.startupConsentOption] ["--open","--desktop"] args)
 consent <- traverse (either (failure 400 . T.pack) pure . eitherDecode . BL.pack) (optionValue Telemetry.startupConsentOption args)
 port <- validated (parseIntegerOption "--port" (show defaultPort) args)
 require (port>=0 && port<=65535) 400 "Port must be between 0 and 65535"
 directory <- externalStoragePath =<< case optionValue "--data-dir" args of
  Just path | null path -> failure 400 "Data directory must not be empty"
            | otherwise -> makeAbsolute path
  Nothing -> do
   source <- doesFileExist (root</>"corpora/Main.hs")
   if source then
    let explicit path = if null path then fail "SAPIENS_DATA_DIR must not be empty" else makeAbsolute path
    in lookupEnv "SAPIENS_DATA_DIR" >>= maybe (pure (root</>".sapiens4")) explicit
    else defaultDataDirectory
 void (asset root "/")
 void (asset root "/workspace/app.js")
#if defined(mingw32_HOST_OS) || defined(darwin_HOST_OS)
 start <- bool Serving PreparingUpdate <$> checkCandidateData directory
 config <- configDirectory
 let ownConfig = withConfigAccess config
#else
 let start = Serving
     ownConfig = id
#endif
 ownConfig $ bracket (startHost consent directory port start) hostStop $ \host -> do
  let url="http://127.0.0.1:"<>show (hostPort host)<>"/workspace/"
  putStrLn ("Sapiens4: "<>url<>"\nLMDB store: "<>directory</>"corpora.lmdb")
  finished <- newEmptyMVar
  let shutdown=void (tryPutMVar finished ())
  installShutdown shutdown
  when ("--desktop" `elem` args) $ void $ forkIO $ do
   let commands = do
        command <- getLine
        let (verb,token) = break (==' ') command
            reply message = putStrLn ("UPDATE:" ++ token ++ " " ++ Update.renderHostReply message)
            reportIdle action = do
             result <- trySynchronous (Clock.within (serviceClock (hostService host)) idleReportTimeout action)
             reply $ case result of
              Right (Just True) -> Update.Quiet
              Right (Just False) -> Update.Busy
              _ -> Update.CommandError
             commands
            finishUpdate action response after = do
             result <- trySynchronous action
             case result of
              Right () -> reply response >> after >> commands
              Left _ -> reply Update.CommandError >> shutdown
        case Update.parseHostCommand verb of
         Just Update.CheckBusy -> reportIdle (not <$> hostBusy host)
         Just Update.Quiesce -> reportIdle (hostQuiesce host)
         Just Update.Resume -> hostResume host >> reply Update.Resumed >> commands
         Just Update.PrepareReady -> finishUpdate (hostPrepareReady host) Update.Prepared (pure ())
         Just Update.Activate -> finishUpdate (hostActivate host) Update.Active $ do
          reporters <- readIORef (serviceTelemetry (hostService host))
          void $ trySynchronous $ forM_ reporters $ \reporter -> Telemetry.emit reporter Telemetry.AppUpdated
         Nothing | verb == Update.hostStopLine -> shutdown
                 | otherwise -> commands
   commands `catch` \(_::IOException) -> shutdown
  when ("--open" `elem` args) (void (createProcess (proc opener [url])))
  takeMVar finished

parseIntegerOption :: String -> String -> [String] -> Validation Int
parseIntegerOption key def args = case reads (option key def args) of
 [(port,"")] -> Right port
 _ -> Left (APIError 400 ("Invalid "<>T.pack key))

relayMain :: FilePath -> [String] -> IO ()
relayMain root args = do
 when ("--help" `elem` args || "-h" `elem` args) $ putStrLn "Usage: sapiens4 relay --origin ORIGIN [--bind ADDRESS] [--port PORT] [--db FILE] [--connection-file FILE] [--beta]" >> exitSuccess
 validated (validateOptions ["--origin","--bind","--port","--db","--connection-file"] ["--beta"] args)
 bind <- option "--bind" <$> (fromMaybe "127.0.0.1" <$> lookupEnv "SAPIENS_RELAY_BIND") <*> pure args
 portDefault <- fromMaybe "4180" <$> lookupEnv "PORT"
 port <- validated (parseIntegerOption "--port" portDefault args)
 dbDefault <- fromMaybe ".sapiens4-relay/relay.lmdb" <$> lookupEnv "SAPIENS_RELAY_DB"
 urlEnv <- lookupEnv "SAPIENS_RELAY_ORIGIN"
 railway <- lookupEnv "RAILWAY_PUBLIC_DOMAIN"
 let database=option "--db" dbDefault args
     suppliedOrigin = optionValue "--origin" args
     public = suppliedOrigin `mplus` urlEnv `mplus` (("https://"<>) <$> railway)
     connectionPath=option "--connection-file" (replaceExtension database "connection.json") args
 publicOrigin <- maybe (failure 400 "Relay --origin is required") pure (public >>= \value -> if null value then Nothing else Just value)
 railwayEnv <- lookupEnv "RAILWAY_ENVIRONMENT_ID"
 forM_ railwayEnv $ \_ -> do
  mount <- lookupEnv "RAILWAY_VOLUME_MOUNT_PATH"
  dbPath <- makeAbsolute database
  mountPath <- traverse makeAbsolute mount
  require (maybe False (\p -> addTrailingPathSeparator p `isPrefixOfPath` dbPath) mountPath) 400 "Attach a persistent Railway volume at /data before deploying the relay"
 admin <- maybe "" T.pack <$> lookupEnv "SAPIENS_RELAY_ADMIN_TOKEN"
 config <- provision connectionPath (T.pack publicOrigin) admin
 betaEnv <- lookupEnv "SAPIENS_RELAY_BETA"
 relay <- newRelay root database (at config "token") (at config "relay") ("--beta" `elem` args || betaEnv==Just "1")
 let settings=setPort port $ setHost (fromStringHost bind) $ setGracefulCloseTimeout1 1000 $ setInstallShutdownHandler installShutdown $ setBeforeMainLoop (putStrLn ("Relay connection file: "<>connectionPath<>"\nRemote relay ready.")) defaultSettings
 runSettings settings (relayApplication relay) `finally` relayClose relay
 where isPrefixOfPath prefix path=take (length prefix) path==prefix
       fromStringHost = Data.String.fromString
installShutdown :: IO () -> IO ()
installShutdown action = do
#ifndef mingw32_HOST_OS
 void (installHandler sigTERM (Catch action) Nothing)
 void (installHandler sigINT (Catch action) Nothing)
#else
 void (Console.installHandler (Console.Catch (const action)))
#endif

normalized :: [String] -> [String]
normalized = concatMap (\arg -> case break (=='=') arg of (key,'=':value) | take 2 key=="--" -> [key,value]; _ -> [arg])
validateOptions :: [String] -> [String] -> [String] -> Validation ()
validateOptions values flags = check
 where
 check [] = pure ()
 check (key:rest) | key `elem` flags = check rest
 check (key:value:rest) | key `elem` values = check rest
 check (key:_) = Left (APIError 400 ("Unknown option or missing argument: "<>T.pack key))
