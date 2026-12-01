{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE CPP #-}
module Provider where

import Platform (ClientOS(..), nativeOS)
import Control.Concurrent
import Control.Concurrent.Async
import Control.Exception
import Control.Monad
import Data.Aeson hiding (pairs)
import Data.Aeson.Types (Parser)
import Text.Read (readMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Control.Concurrent.STM (atomically)
import Cancellation (isCancelled, awaitCancelled)
import Data.Char (toUpper)
import Data.List (find,isPrefixOf,isSuffixOf,nub,sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Process hiding (runProcess)
import qualified Clock
import Text.Regex.TDFA ((=~))
#ifndef mingw32_HOST_OS
import System.Posix.Signals
#endif
import Types
import Population (readModelSettings, readProviders, ModelSettingsDraft(..), Provider(..), ProviderModel(..), Providers(..), EventFormat(..))
import qualified Computer as Computer

data ProviderEvent
 = SessionStarted Text | ToolStarted Text Text | ToolCompleted Text Text
 | AgentMessage Text | ProviderFailed Value | OtherEvent
 deriving (Eq, Show)
instance FromJSON ProviderEvent where
 parseJSON = withObject "Provider event" $ \o -> do
  kind <- o .: "type" :: Parser Text
  case kind of
   "thread.started" -> SessionStarted <$> o .: "thread_id"
   "turn.failed" -> pure (ProviderFailed (Object o))
   "item.started" -> itemEvent True =<< o .: "item"
   "item.completed" -> itemEvent False =<< o .: "item"
   _ -> pure OtherEvent
  where
  itemEvent started = withObject "Provider item" $ \item -> do
   kind <- item .: "type" :: Parser Text
   let value=Object item
       label=T.take 200 (text (get value "command" `fallback` get value "tool" `fallback` str kind))
       identity=text (get value "id" `fallback` str label)
   if kind `elem` ["command_execution","mcp_tool_call","web_search","file_change"] then
    pure ((if started then ToolStarted else ToolCompleted) identity label)
   else if not started && kind=="agent_message" then AgentMessage <$> item .: "text" else pure OtherEvent

data ProviderState = ProviderState
 { providerTools :: M.Map Text Text, providerMessage :: Maybe Text }

providerStep :: Double -> ProviderEvent -> ProviderState -> Value -> Validation (ProviderState,Value)
providerStep time event state activity = case event of
 ProviderFailed details -> Left (APIError 500 ("Provider turn failed: " <> jsonText details))
 _ -> Right (updated,mergeFields [("updated",toJSON time),("phase",str (if M.null tools then "Waiting for model" else "Running tool")),("tool",str (fromMaybe "" (listToMaybe (M.elems tools))))] reported)
 where
 updated=case event of
  ToolStarted key label -> state { providerTools=M.insert key label (providerTools state) }
  ToolCompleted key _ -> state { providerTools=M.delete key (providerTools state) }
  AgentMessage message -> state { providerMessage=Just message }
  _ -> state
 tools=providerTools updated
 reported=case event of
  SessionStarted session -> put "session" (str session) activity
  ToolCompleted _ label -> put "last_action" (str label) activity
  _ -> activity

runModelSettings :: Service -> Text -> IO ModelSelection
runModelSettings s owner = do
 configured <- readModelSettings s
 pure (M.findWithDefault (modelSettingsDefault configured) owner (modelSettingsOverrides configured))

findProvider :: Providers -> ProviderId -> IO Provider
findProvider configured key = maybe (failure 400 "Unsupported model provider") pure (find ((==key) . providerId) (providersList configured))

providerFor :: Service -> ModelSelection -> IO (Provider,FilePath)
providerFor s config = do
 configured <- readProviders (repositoryRoot s)
 provider <- findProvider configured (selectionProvider config)
 binary <- providerBinary (serviceClock s) provider >>= maybe (failure 503 (providerLabel provider <> " CLI was not found on this host.")) pure
 pure (provider,binary)

providersView :: FilePath -> IO Value
providersView root = do
 configured <- providersList <$> readProviders root
 let entry provider = obj
      [ ("id",str (providerName (providerId provider))),("name",str (providerLabel provider))
      , ("recommended",toJSON (providerRecommended provider)),("models",toJSON (providerModels provider)) ]
 pure (obj [("providers",arr (map entry configured))])

providerArguments :: Provider -> FilePath -> ModelSelection -> [String]
providerArguments provider workdir config = concatMap expand (providerRun provider)
 where
 effort = selectionEffort config
 expand "{effort-args}" = if T.null effort then [] else map fill (providerEffort provider)
 expand arg = [fill arg]
 fill = T.unpack . T.replace "{workdir}" (T.pack workdir) . T.replace "{model}" (selectionModel config) . T.replace "{effort}" effort

validateModelSettingsDraft :: Service -> ModelSettingsDraft -> IO ()
validateModelSettingsDraft s draft = do
 configured <- readProviders (repositoryRoot s)
 forM_ (modelSettingsDefault draft : M.elems (modelSettingsOverrides draft)) $ \choice -> do
  provider <- findProvider configured (selectionProvider choice)
  let listed = find ((== selectionModel choice) . modelName) (providerModels provider)
  model <- maybe (failure 400 "The selected model is not in the current provider catalog.") pure listed
  require (T.null (selectionEffort choice) || selectionEffort choice `elem` modelEfforts model) 400 "The selected effort is not supported by this model."

providerBinary :: Clock.Clock -> Provider -> IO (Maybe FilePath)
providerBinary clock provider = do
 override <- lookupEnv ("SAPIENS_" ++ map toUpper (T.unpack (providerName (providerId provider))) ++ "_BINARY")
 case override of
  Just p | not (null p) -> findExecutable p
  _ -> do
   path <- findExecutable (providerCommand provider)
   home <- getHomeDirectory
   local <- fromMaybe (home </> "AppData/Local") <$> lookupEnv "LOCALAPPDATA"
   roaming <- fromMaybe (home </> "AppData/Roaming") <$> lookupEnv "APPDATA"
   listed <- concat <$> mapM (installed [("~",home),("%LOCALAPPDATA%",local),("%APPDATA%",roaming)]) (providerPaths provider)
   existing <- filterM doesFileExist (nub (maybeToList path ++ listed))
   runnable <- filterM (fmap executable . getPermissions) existing
   versions <- forM runnable $ \p -> do
    result <- try (Clock.within clock (Clock.seconds 10) (readProcessWithExitCode p ["--version"] ""))
     :: IO (Either SomeException (Maybe (ExitCode,String,String)))
    case result of
     Left errorValue | Just (_ :: SomeAsyncException) <- fromException errorValue -> throwIO errorValue
     Left errorValue | Just (_ :: AsyncCancelled) <- fromException errorValue -> throwIO errorValue
     _ -> pure ()
    let version = case result of
         Right (Just (ExitSuccess,out,_)) ->
          let (_,_,_,numbers) = out =~ ("([0-9]+)\\.([0-9]+)\\.([0-9]+)" :: String) :: (String,String,String,[String])
          in mapMaybe readMaybe numbers
         _ -> [] :: [Int]
    pure (version,p)
   pure (snd <$> listToMaybe (reverse (sortOn id (filter (not . null . fst) versions))))
 where
 installed roots entry = foldM expand [""] $ case splitDirectories entry of
  first:rest -> fromMaybe first (lookup first roots) : rest
  [] -> []
 expand roots part
  | '*' `elem` part = concat <$> forM roots (\root -> do
     present <- doesDirectoryExist root
     names <- if present then listDirectory root else pure []
     pure [root </> name | name <- names, matches part name])
  | otherwise = pure [root </> part | root <- roots]
 matches part name = let (before,after) = break (=='*') part in length name >= length part - 1 && before `isPrefixOf` name && drop 1 after `isSuffixOf` name

events :: EventFormat -> Value -> IO [ProviderEvent]
events format = case format of
 CodexJson -> fmap (:[]) . decodeValue 500
 ClaudeStream -> claudeEvents
 AgyStream -> agyEvents

claudeEvents :: Value -> IO [ProviderEvent]
claudeEvents value = case (at value "type", at value "subtype") of
 ("system","init") -> (\session -> [SessionStarted session]) <$> field 502 value "session_id"
 ("result",subtype) -> do
  isError <- field 502 value "is_error" :: IO Bool
  case subtype of
   "success" | not isError -> (\result -> [AgentMessage result]) <$> field 502 value "result"
   _ -> pure [ProviderFailed value]
 ("assistant",_) | has value "error" && get value "error" /= Null -> pure [ProviderFailed value]
 ("assistant",_) -> pure [ToolStarted (at tool "id") (at tool "name") | tool <- contents, kind "tool_use" tool]
 ("user",_) -> pure [ToolCompleted (at tool "tool_use_id") "Tool completed" | tool <- contents, kind "tool_result" tool]
 _ -> pure []
 where
 contents = items (get value "message") "content"
 kind expected tool = at tool "type" == expected

agyEvents :: Value -> IO [ProviderEvent]
agyEvents value = case at value "event" of
 "init" -> (\session -> [SessionStarted session]) <$> field 502 value "conversation_id"
 "result" -> case at final "status" of
  "SUCCESS" -> (\response -> [AgentMessage response]) <$> field 502 final "response"
  _ -> pure [ProviderFailed value]
 "step_update" -> case at stepInfo "step_type" of
  "tool" -> pure [step (T.pack (show (int (get stepInfo "step_index")))) (at stepInfo "tool_name")]
  _ -> pure []
 _ -> pure []
 where
 final = get value "result"
 stepInfo = get value "step_update"
 step = case at stepInfo "state" of
  "ACTIVE" -> ToolStarted
  _ -> ToolCompleted

killTree :: ProcessHandle -> IO ()
killTree ph = do
 result <- getProcessExitCode ph
 when (isNothing result) $ do
  pid <- getPid ph
  case pid of
   Nothing -> terminateProcess ph
   Just root -> do
#ifdef mingw32_HOST_OS
    terminateProcess ph
#else
    let send sig p = signalProcess sig p `catch` (\(_::IOException) -> pure ())
        collect stopped pending = do
         mapM_ (send sigSTOP) pending
         (_,out,_) <- readProcessWithExitCode "ps" ["-axo","pid=,ppid="] ""
         let known = nub (stopped++pending)
             children = nub [child | line <- lines out,[p,pp] <- [words line],Just child <- [readMaybe p],Just parent <- [readMaybe pp],parent `elem` known,child `notElem` known]
         if null children then pure known else collect known children
    stopped <- collect [] [root] `catch` (\(_::SomeException) -> pure [root])
    mapM_ (send sigKILL) (reverse stopped)
#endif
  pure ()
invoke :: Service -> Run -> Text -> IO Text
invoke s run input = do
 foreground <- Computer.captureForeground (serviceClock s) (repositoryRoot s) (workspaceRoot s (agentIdText (runOwner run)))
 invokeModel s run input `finally` do
  lease <- locked s (readIORef (serviceLease s))
  when (lease==Just (runOwner run,runId run)) $ do
   warning <- Computer.restoreForeground (serviceClock s) (repositoryRoot s) foreground
   forM_ warning $ \message -> modifyIORef' (runActivity run) (put "warning" (str message))
   locked s $ do
    current <- readIORef (serviceLease s)
    when (current==lease) $ writeIORef (serviceLease s) Nothing
invokeModel :: Service -> Run -> Text -> IO Text
invokeModel s run input = do
 cancelled <- atomically (isCancelled (runCancel run))
 require (not cancelled) 409 "Stopped by Admin"
 before <- getMonotonicTimeNSec
 require (before < runDeadline run) 504 "Call time limit exhausted between decision nodes"
 let config = runModelConfig run
     workdir = workspaceRoot s (agentIdText (runOwner run))
 (provider,binary) <- providerFor s config
 let args = providerArguments provider workdir config
     name = providerLabel provider
 let readEvents = events (providerEvents provider)
 environment <- getEnvironment
 started <- realToFrac . (*1000) <$> getPOSIXTime :: IO Double
 writeIORef (runActivity run) (obj [("started",toJSON started),("updated",toJSON started),("phase",str "Waiting for model"),("last_action",str "")])
 notifyChange s
 let agencyRun = "SAPIENS_AGENCY_RUN"
     childEnvironment = (agencyRun,T.unpack (runIdText (runId run))) : filter ((/= agencyRun) . fst) environment
     command = (proc binary args)
      { cwd=Just workdir,env=Just childEnvironment,std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe
      , create_group=True,use_process_jobs=True,detach_console=nativeOS == Windows }
 bracket (createProcess command) cleanup $ \handles -> do
  (hin,hout,herr,ph) <- case handles of
   (Just inputHandle,Just outputHandle,Just errorHandle,process) -> pure (inputHandle,outputHandle,errorHandle,process)
   _ -> failure 500 "Provider process did not expose its configured pipes"
  modifyMVar_ (runProcess run) (const (pure (Just ph)))
  mapM_ (`hSetBinaryMode` True) [hin,hout,herr]
  stream <- newIORef (ProviderState M.empty Nothing)
  recent <- newIORef []
  errors <- newIORef []
  timedOut <- newIORef False
  let append ref t = modifyIORef' ref (take 20 . (t:))
      consume line = do
       append recent line
       case eitherDecodeStrict' (TE.encodeUtf8 line) of
        Left _ -> pure ()
        Right rawEvent -> do
         parsed <- readEvents rawEvent
         forM_ parsed $ \event -> do
          state <- readIORef stream
          activity <- readIORef (runActivity run)
          time <- realToFrac . (*1000) <$> getPOSIXTime :: IO Double
          (updated,reported) <- validated (providerStep time event state activity)
          writeIORef stream updated
          writeIORef (runActivity run) reported
          when (reported /= activity) (notifyChange s)
      drain h f = let loop = do eof <- hIsEOF h; unless eof (BC.hGetLine h >>= f . TE.decodeUtf8With (\_ _ -> Just '\xfffd') >> loop) in loop
  withAsync ((BS.hPut hin (TE.encodeUtf8 input) `catch` (\(_::IOException) -> pure ())) `finally` hClose hin) $ \writer ->
   withAsync (drain herr (append errors)) $ \stderrReader ->
    withAsync (do
      now <- getMonotonicTimeNSec
      let remaining = if now >= runDeadline run then 0 else runDeadline run - now
      cancelled <- Clock.within (serviceClock s) (Clock.milliseconds (toInteger (remaining `div` 1000000))) (atomically (awaitCancelled (runCancel run)))
      writeIORef timedOut (isNothing cancelled)
      killTree ph) $ \_ -> do
     drain hout consume
     exit <- waitForProcess ph
     void (waitCatch writer)
     void (waitCatch stderrReader)
     stop <- atomically (isCancelled (runCancel run))
     expired <- readIORef timedOut
     require (not stop) 409 "Stopped by Admin; review external effects before retrying"
     require (not expired) 504 (name <> " exceeded 1800s; its process tree was stopped.")
     err <- T.unlines . reverse <$> readIORef errors
     out <- T.unlines . reverse <$> readIORef recent
     message <- providerMessage <$> readIORef stream
     require (exit == ExitSuccess) 500 (name <> " execution failed: " <> err <> out)
     maybe (failure 500 (name <> " completed without a successful result.")) pure message
 where cleanup (hin,hout,herr,ph) = do
        killTree ph
        void (waitForProcess ph)
        forM_ (catMaybes [hin,hout,herr]) $ \h -> hClose h `catch` (\(_::IOException) -> pure ())
        modifyMVar_ (runProcess run) (const (pure Nothing))
