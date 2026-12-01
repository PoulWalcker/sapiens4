{-# LANGUAGE CPP #-}
module Registry where

import Platform (ClientOS(..), nativeOS)
import Types
import Endpoints (Endpoints(..), BuiltinRelay(..), readEndpoints)
import Admission (admissionOpen)
import qualified Telemetry
import DataRoot
import qualified Service as Service
import Bridge
import Client
import Crypto (confirmationCode)
import Setup
import Control.Concurrent
import Control.Concurrent.Async (Async, async, cancel, poll)
import Control.Exception
import Control.Monad
import Data.Aeson hiding (pairs)
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (find, nub)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import System.Directory
import System.FilePath

data LocalHost = LocalHost { localRegistry :: Registry, startLocal :: IO (), stopLocal :: IO () }

openedHosts :: LocalHost -> IO [LocalHost]
openedHosts host = do
 children <- readIORef (registryLocals (localRegistry host))
 descendants <- mapM openedHosts (M.elems children)
 pure (host : concat descendants)

data Registry = Registry
 { registryService :: Service, registryBridge :: Bridge
 , registryOpenChild :: StorageChoice -> FilePath -> IO LocalHost
 , registryBuiltins :: [BuiltinRelay]
 , registryGuide :: Text
 , registryGuard :: MVar (), registrySaved :: IORef Value
 , registryLocals :: IORef (M.Map Text LocalHost)
 , registryClients :: IORef (M.Map Text Client)
 , registryPending :: IORef (M.Map Text Pairing)
 , registryPairClients :: IORef (M.Map Text Client)
 , registryClosed :: IORef Bool
 , registryCleanup :: MVar (Maybe (Async ()))
 }

localAvailable :: Bool
localAvailable = nativeOS `elem` [MacOS,Windows,Linux]
registryLock :: Registry -> IO a -> IO a
registryLock registry = withMVar (registryGuard registry) . const
saveRegistry :: Registry -> IO ()
saveRegistry registry = readIORef (registrySaved registry) >>= saveValue (registryService registry) "local/registry"

newRegistry :: Service -> Bridge -> (StorageChoice -> FilePath -> IO LocalHost) -> IO Registry
newRegistry service bridge openChild = do
 saved <- loadValue service "local/registry" (obj [("locals",arr []),("remotes",empty)])
 void (Service.corporaIdentity service)
 endpoints <- readEndpoints
 registry <- Registry service bridge openChild (builtinRelays endpoints) (relayGuide endpoints) <$> newMVar () <*> newIORef saved
   <*> newIORef M.empty <*> newIORef M.empty
   <*> newIORef M.empty <*> newIORef M.empty <*> newIORef False <*> newMVar Nothing
 recoverRelays registry
 pure registry

local :: Registry -> Text -> IO Registry
local registry identity | identity == serviceCorporaId (registryService registry) = pure registry
local registry identity = do
 opened <- readIORef (registryLocals registry)
 case M.lookup identity opened of
  Just value -> pure (localRegistry value)
  Nothing -> do
   saved <- readIORef (registrySaved registry)
   require (str identity `elem` items saved "locals") 404 "Unknown corpora"
   let parent = serviceRoot (registryService registry)
   folder <- childPath parent identity
   exists <- doesFileExist (folder </> "corpora-identity.json")
   require exists 409 "Corpora files are unavailable. Restore them before opening."
   bracketOnError (registryOpenChild registry (AttachChild parent identity) folder) stopLocal $ \child -> do
    let bridge = registryBridge (localRegistry child)
    ownRelay <- savedRelay bridge
    mainRelay <- savedRelay (registryBridge registry)
    when (ownRelay == empty && mainRelay /= empty) $ saveRelay bridge mainRelay
    modifyIORef' (registryLocals registry) (M.insert identity child)
    pure (localRegistry child)

registryRecords :: Registry -> IO Value
registryRecords registry = registryLock registry $ do
 saved <- readIORef (registrySaved registry)
 mainIdentity <- Service.corporaIdentity (registryService registry)
 localRecords <- if not localAvailable then pure [] else forM (get mainIdentity "id" : items saved "locals") $ \identity -> do
  selected <- local registry (text identity)
  metadata <- Service.corporaIdentity (registryService selected)
  status <- bridgeStatus (registryBridge selected)
  pure $ merge metadata $ obj [("location",str "Local"),("paired",get status "paired")]
 let remoteRecords = [put "location" (str "Remote") (get config "corpora") | (_,config) <- pairs (get saved "remotes")]
 pure $ obj [("local_available",Bool localAvailable),("corpora",arr (localRecords ++ remoteRecords))]

data RouteTarget = LocalTarget Service Bridge | RemoteTarget Client

registryRoute :: Registry -> Text -> Text -> Text -> Maybe Value -> IO (Int, BL.ByteString, Text)
registryRoute registry identity method path input = do
 target <- registryLock registry $ do
  saved <- readIORef (registrySaved registry)
  if has (get saved "remotes") identity then do
   admissionOpen (serviceAdmission (registryService registry)) >>= \open ->
    require open 503 "Remote Corpora are unavailable until startup completes"
   cache <- readIORef (registryClients registry)
   client <- case M.lookup identity cache of
    Just value -> pure value
    Nothing -> do
     requireOpen registry
     reporter <- readIORef (serviceTelemetry (registryService registry))
     value <- newClient (bridgeCrypto (registryBridge registry)) (get (get saved "remotes") identity) >>= \client -> pure client {clientTelemetry=reporter}
     modifyIORef' (registryClients registry) (M.insert identity value)
     pure value
   pure (RemoteTarget client)
  else do
   require localAvailable 404 "Local corpora are unavailable on this device"
   selected <- local registry identity
   pure (LocalTarget (registryService selected) (registryBridge selected))
 require ("/api/" `T.isPrefixOf` path && not ("/api/host" `T.isPrefixOf` path) && not (T.any (=='%') $ T.takeWhile (/='?') path) && not (".." `T.isInfixOf` path) && not (T.any (=='\\') path)) 400 "Invalid corpora API path"
 if "/api/remote" `T.isPrefixOf` path then case target of
  RemoteTarget _ -> failure 403 "Pairing approval is available on the host only"
  LocalTarget _ bridge -> do
   value <- if path == "/api/remote" && method == "GET" then bridgeStatus bridge
    else if method == "POST" then remoteAction registry bridge path (fromMaybe empty input)
    else failure 404 "Not found"
   pure (200,encode value,"application/json")
 else case target of
  LocalTarget service _ -> Service.dispatch Telemetry.Direct service (Service.Route method path) input
  RemoteTarget client -> do
   result@(status,body,_) <- clientRequest client method path input
   registryLock registry $ do
    saved <- readIORef (registrySaved registry)
    clients <- readIORef (registryClients registry)
    require (has (get saved "remotes") identity && maybe False ((== clientConfig client) . clientConfig) (M.lookup identity clients)) 410 "Remote connection was revoked"
    let payload = fromMaybe Null (decode body)
        metadata = if path == "/api/state" then get payload "corpora" else if path `elem` ["/api/corpora","/api/corpora/lifecycle"] then payload else Null
    when (status == 200 && at metadata "id" == identity && get (get (get saved "remotes") identity) "corpora" /= metadata) $ do
     let updated = put "corpora" metadata (get (get saved "remotes") identity)
     writeIORef (registrySaved registry) $ put "remotes" (put identity updated $ get saved "remotes") saved
     saveRegistry registry
   pure result

remoteAction :: Registry -> Bridge -> Text -> Value -> IO Value
remoteAction registry bridge path input = registryLock registry $ do
 saved <- readIORef (registrySaved registry)
 require (not $ boolean $ get (get saved "relay_servers") "reset_pending") 409 "Relay switch interrupted. Restart the app to finish."
 case path of
  "/api/remote/pair" -> if has saved "relay_servers" then do
    connection <- selectedConnection registry
    require (boolean (get input "saved") && not (boolean $ get input "local")) 409 "Choose the relay in Remote Control Relay Servers."
    identity <- Service.corporaIdentity (bridgeService bridge)
    cleanupRelays id registry (Just $ at connection "relay") (Just $ at identity "id")
    createPairing bridge connection
   else createPairing bridge input
  "/api/remote/approve" -> approvePairing bridge input
  "/api/remote/revoke" -> revokeBridge bridge True
  _ -> failure 404 "Not found"

registryCreate :: Registry -> Value -> IO Value
registryCreate registry input = do
 require localAvailable 403 "Local corpora are unavailable on this device"
 let name = at input "name"; scope = fallback (get input "scope") (str "")
 let known = null (filter (`notElem` ["name","scope"]) (keys input))
     named = not (T.null $ T.strip name) && T.length name <= 200
     scoped = case scope of String value -> T.length value <= maxTextLength; _ -> False
 require (known && named && scoped) 400 "Provide a corpora name and scope of work"
 identity <- UUID.toText <$> UUID.nextRandom
 folder <- childPath (serviceRoot (registryService registry)) identity
 createDirectoryIfMissing True (takeDirectory folder)
 makePrivateDirectory folder
 writeJSON (folder </> "corpora-identity.json") $ obj [("version",num 1),("corpora_id",str identity)]
 mainIdentity <- Service.corporaIdentity (registryService registry)
 bracketOnError (registryOpenChild registry CreateCorpora folder) stopLocal $ \child -> do
  let selected = localRegistry child
      service = registryService selected
      bridge = registryBridge selected
  locked service $ saveValue service "corpora-settings" $ obj
   [ ("name",str $ T.strip name),("scope",str $ T.strip $ text scope),("device",get mainIdentity "device")
   , ("status",str "paused"),("revision",num 1),("operations",empty) ]
  metadata <- Service.corporaIdentity service
  registryLock registry $ mask_ $ do
   ownRelay <- savedRelay bridge
   mainRelay <- savedRelay (registryBridge registry)
   when (ownRelay==empty && mainRelay/=empty) $ saveRelay bridge mainRelay
   saved <- readIORef (registrySaved registry)
   let updated = put "locals" (arr $ items saved "locals" ++ [str identity]) saved
   saveValue (registryService registry) "local/registry" updated
   writeIORef (registrySaved registry) updated
   modifyIORef' (registryLocals registry) (M.insert identity child)
  emitTelemetry service Telemetry.CorporaCreated
  pure $ put "location" (str "Local") metadata

data Pairing = Pairing Text Text PairingProgress
data PairingProgress = AwaitingApproval | PairApproved Value | PairFailed Text PairingProgress | PairCancelled PairingProgress
data PairingEvent = ApprovePair Value | FailPair Text | CancelPair
instance ToJSON Pairing where
 toJSON (Pairing identity code progress) = merge (obj [("id",str identity),("code",str code)]) (fields progress)
  where
  fields AwaitingApproval = obj [("state",str "waiting")]
  fields (PairApproved corpora) = obj [("state",str "approved"),("corpora",put "location" (str "Remote") corpora)]
  fields (PairFailed reason prior) = merge (fields prior) (obj [("state",str "failed"),("error",str reason)])
  fields (PairCancelled prior) = put "state" (str "cancelled") (fields prior)
pairWaiting :: Pairing -> Bool
pairWaiting (Pairing _ _ AwaitingApproval) = True
pairWaiting _ = False
pairCancelled :: Pairing -> Bool
pairCancelled (Pairing _ _ (PairCancelled _)) = True
pairCancelled _ = False
advancePairing :: PairingEvent -> Pairing -> Pairing
advancePairing event pairing@(Pairing identity code progress) = Pairing identity code $ case event of
 CancelPair | pairCancelled pairing -> progress
 CancelPair -> PairCancelled progress
 FailPair _ | pairCancelled pairing -> progress
 FailPair reason -> PairFailed reason progress
 ApprovePair _ | pairCancelled pairing -> progress
 ApprovePair corpora -> PairApproved corpora
canApprovePairing :: Bool -> Maybe Pairing -> Bool
canApprovePairing closed pending = not closed && maybe False (not . pairCancelled) pending

beginPair :: Registry -> Value -> IO Value
beginPair registry input = do
 reporter <- readIORef (serviceTelemetry (registryService registry))
 let bridge = registryBridge registry
 invited <- invitation (bridgeCrypto bridge) (hostKeys bridge) input
 let client = invited {clientTelemetry=reporter}
 identity <- newId
 config <- readMVar (clientConfig client)
 code <- confirmationCode (get input "desktop") (get config "public") (at input "room")
 let item = Pairing identity code AwaitingApproval
 registryLock registry $ do
  saved <- readIORef (registrySaved registry)
  require (not $ boolean $ get (get saved "relay_servers") "reset_pending") 409 "Relay switch interrupted. Restart the app to finish."
  pending <- readIORef (registryPending registry)
  require (all (not . pairWaiting) pending) 409 "A connection is already waiting for approval"
  requireOpen registry
  writeIORef (registryPending registry) (M.singleton identity item)
  modifyIORef' (registryPairClients registry) (M.insert identity client)
 let run = do
      corpora <- pairClient client input
      registryLock registry $ do
       closed <- readIORef (registryClosed registry)
       pending <- readIORef (registryPending registry)
       when (canApprovePairing closed (M.lookup identity pending)) $ do
        saved <- readIORef (registrySaved registry)
        opened <- readIORef (registryLocals registry)
        let corporaId = at corpora "id"
        let elsewhere = corporaId /= serviceCorporaId (registryService registry) && M.notMember corporaId opened
        require (elsewhere && str corporaId `notElem` items saved "locals") 409 "This corpora is already available locally"
        configValue <- readMVar (clientConfig client)
        writeIORef (registrySaved registry) $ put "remotes" (put corporaId configValue $ get saved "remotes") saved
        saveRegistry registry
        modifyIORef' (registryPending registry) (M.adjust (advancePairing (ApprovePair corpora)) identity)
     failed (errorValue :: SomeException) = registryLock registry $
      modifyIORef' (registryPending registry) $ M.adjust (advancePairing (FailPair (exceptionMessage errorValue))) identity
     finish = closeClient client >> registryLock registry (modifyIORef' (registryPairClients registry) (M.delete identity))
 void $ forkIO $ (run `catch` failed) `finally` finish
 pure (toJSON item)

exceptionMessage :: SomeException -> Text
exceptionMessage errorValue = case fromException errorValue of
 Just (APIError _ message) -> message
 Nothing -> T.pack $ displayException errorValue

pairing :: Registry -> Text -> Bool -> IO Value
pairing registry identity cancelPairing = registryLock registry $ do
 pending <- readIORef (registryPending registry)
 item <- maybe (failure 404 "Unknown pairing") pure (M.lookup identity pending)
 if not cancelPairing then pure (toJSON item) else do
  let updated = advancePairing CancelPair item
  modifyIORef' (registryPending registry) (M.insert identity updated)
  clients <- readIORef (registryPairClients registry)
  mapM_ revokeClient (M.lookup identity clients)
  pure (toJSON updated)

closeRegistry :: Registry -> IO ()
closeRegistry registry = do
 modifyMVar_ (registryCleanup registry) $ \task -> mapM_ cancel task >> pure Nothing
 (clients,pending,opened) <- registryLock registry $ do
  writeIORef (registryClosed registry) True
  (,,) <$> readIORef (registryClients registry) <*> readIORef (registryPairClients registry) <*> readIORef (registryLocals registry)
 mapM_ revokeClient (M.elems clients ++ M.elems pending)
 mapM_ stopLocal opened

requireOpen :: Registry -> IO ()
requireOpen registry = readIORef (registryClosed registry) >>= \closed -> require (not closed) 503 "Sapiens4 is stopping"

recoverRelays :: Registry -> IO ()
recoverRelays registry = do
 saved <- readIORef (registrySaved registry)
 let state=get saved "relay_servers"
 when (boolean (get state "reset_pending")) $ do
  let servers = items (withBuiltins (registryBuiltins registry) state) "servers"
  selected <- maybe (failure 409 "Selected relay is unavailable") pure (findId (at state "selected") servers)
  resetConnections registry (get selected "connection")
  writeIORef (registrySaved registry) (put "remotes" empty (put "relay_servers" (remove ["reset_pending"] state) saved))
  saveRegistry registry

relayState :: Registry -> IO Value
relayState registry = do
 saved <- readIORef (registrySaved registry)
 let builtins = registryBuiltins registry
 if has saved "relay_servers" then pure (withBuiltins builtins (get saved "relay_servers")) else do
  let state = obj [("servers",arr (map builtinRow builtins)),("selected",str "sapiens-beta"),("revision",num 1),("beta_accepted",Bool False)]
  writeIORef (registrySaved registry) (put "relay_servers" state saved)
  saveRegistry registry
  pure state

builtinRow :: BuiltinRelay -> Value
builtinRow relay = obj
 [("id",str (builtinId relay)),("name",str (builtinName relay)),("address",str $ origin <> "/beta")
 ,("available",Bool (builtinAvailable relay)),("archived",Bool False),("builtin",Bool True)
 ,("connection",obj [("format",str connectionFormat),("relay",str origin),("beta",Bool True)])]
 where origin = builtinOrigin relay

withBuiltins :: [BuiltinRelay] -> Value -> Value
withBuiltins builtins state = put "servers" (arr (map current builtins ++ filter (not . boolean . (`get` "builtin")) rows)) state
 where
 rows = items state "servers"
 current relay = let row = builtinRow relay in maybe row (\saved -> put "archived" (get saved "archived") row) (findId (builtinId relay) rows)

findRelay :: Value -> Text -> IO Value
findRelay state identity = maybe (failure 404 "Unknown relay server") pure $ findId identity (items state "servers")

relayView :: Registry -> Maybe Text -> IO Value
relayView registry identity = registryLock registry $ relayState registry >>= \state -> maybe (pure $ publicRelays registry state) (findRelay state) identity

publicRelays :: Registry -> Value -> Value
publicRelays registry state = obj
 [("selected",get state "selected"),("revision",get state "revision"),("beta_accepted",get state "beta_accepted")
 ,("guide",str (registryGuide registry)),("servers",arr $ map public $ items state "servers")]
 where public row = merge (remove ["connection"] row) $ obj [("address",fallback (get row "address") $ get (get row "connection") "relay"),("beta",Bool $ boolean $ get (get row "connection") "beta")]

selectedConnection :: Registry -> IO Value
selectedConnection registry = do
 state <- relayState registry
 row <- findRelay state (at state "selected")
 require (not (boolean $ get row "archived") && boolean (get row "available")) 409 "Select an available relay."
 require (not (boolean $ get (get row "connection") "beta") || boolean (get state "beta_accepted")) 409 "Accept the beta terms before pairing."
 pure $ get row "connection"

data RelayChange = RelayChange Value Bool
planRelayChange :: Text -> Value -> Value -> Validation RelayChange
planRelayChange key state input = do
 check (get input "revision" == get state "revision") 409 "Relay settings changed. Reopen the selector."
 let action = at input "action"; identity = at input "id"
 row <- if T.null identity then pure Null else maybe (Left (APIError 404 "Unknown relay server")) Right (findId identity (items state "servers"))
 (changed,reset) <- case action of
  "save" -> do
   check (not (boolean (get row "builtin"))) 409 "Built-in relays cannot be edited."
   let name = at input "name"
   check (not (T.null $ T.strip name) && T.length name <= 200) 400 "Enter a name (up to 200 characters)."
   connection <- either (\(APIError _ message) -> Left (APIError 409 message)) Right (connectionValue (get input "connection"))
   let base = if row /= Null then row else obj [("id",str key),("archived",Bool False),("available",Bool True),("builtin",Bool False)]
       different = row /= Null && connection /= get row "connection"
       updated = merge (if different then remove ["address"] base else base) $ obj [("name",str $ T.strip name),("connection",connection)]
       rows = if row == Null then items state "servers" ++ [updated] else map (\old -> if get old "id" == get row "id" then updated else old) (items state "servers")
       selected = identity == at state "selected"
   pure (put "servers" (arr rows) $ if different && selected then put "beta_accepted" (Bool False) state else state, different && selected)
  "switch" -> do
   check (row /= Null && not (boolean $ get row "archived") && boolean (get row "available")) 409 "This relay is unavailable."
   let reset = identity /= at state "selected"
   pure (put "selected" (str identity) $ if reset then put "beta_accepted" (Bool False) state else state,reset)
  value | value `elem` ["archive","restore"] -> do
   check (row /= Null) 404 "Unknown relay server"
   check (action /= "archive" || identity /= at state "selected") 409 "Switch servers before archiving this relay."
   pure (put "servers" (arr $ map (\old -> if at old "id" == identity then put "archived" (Bool $ action == "archive") old else old) $ items state "servers") state,False)
  "accept-beta" -> do
   check (get input "accepted" == Bool True) 400 "Accept the beta terms to continue."
   pure (put "beta_accepted" (Bool True) state,False)
  _ -> Left (APIError 400 "Unknown relay action")
 check (not reset || get input "confirm_revoke" == Bool True) 409 "Confirm revoking all paired devices and remote corpora connections."
 let next = put "revision" (num $ int (get state "revision") + 1) changed
 pure (RelayChange next reset)

relayChange :: Registry -> Value -> IO Value
relayChange registry input = registryLock registry $ do
 state <- relayState registry
 key <- newId
 RelayChange next reset <- validated (planRelayChange key state input)
 modifyIORef' (registrySaved registry) $ put "relay_servers" next
 when reset $ do
  queueRelayCleanup registry
  modifyIORef' (registrySaved registry) $ put "remotes" empty . put "relay_servers" (put "reset_pending" (Bool True) next)
  saveRegistry registry
  selected <- findRelay next (at next "selected")
  resetConnections registry (get selected "connection")
  modifyIORef' (registrySaved registry) $ put "relay_servers" next
 saveRegistry registry
 pure $ put "reset" (Bool reset) $ publicRelays registry next

queueRelayCleanup :: Registry -> IO ()
queueRelayCleanup registry = do
 saved <- readIORef (registrySaved registry)
 identity <- Service.corporaIdentity (registryService registry)
 entries <- forM (get identity "id":items saved "locals") $ \key -> do
  selected <- local registry (text key)
  config <- loadValue (registryService selected) "local/device" Null
  let connection = obj [("relay",get config "relay"),("room",get config "room"),("token",get config "token"),("corpora_id",key)]
  pure $ if all (has config) ["relay","room","token"] then Just connection else Nothing
 writeIORef (registrySaved registry) $ put "relay_cleanup" (arr $ nub $ items saved "relay_cleanup" ++ catMaybes entries) saved

cleanupRelays :: (IO () -> IO ()) -> Registry -> Maybe Text -> Maybe Text -> IO ()
cleanupRelays save registry relay identity = do
 saved <- readIORef (registrySaved registry)
 forM_ (items saved "relay_cleanup") $ \item -> when (maybe True (== at item "relay") relay && maybe True (== at item "corpora_id") identity) $ do
  closed <- readIORef (registryClosed registry)
  unless closed $ do
   deleted <- deleteRoom item
   when deleted $ save $ do
    current <- readIORef (registrySaved registry)
    when (item `elem` items current "relay_cleanup") $ do
     writeIORef (registrySaved registry) $ put "relay_cleanup" (arr $ filter (/=item) $ items current "relay_cleanup") current
     saveRegistry registry

resetConnections :: Registry -> Value -> IO ()
resetConnections registry connection = do
 modifyIORef' (registryPending registry) $ M.map (advancePairing CancelPair)
 clients <- atomicModifyIORef' (registryClients registry) (\current -> (M.empty,current))
 pending <- readIORef (registryPairClients registry)
 mapM_ revokeClient (M.elems clients ++ M.elems pending)
 saved <- readIORef (registrySaved registry)
 children <- mapM (local registry . text) (items saved "locals")
 forM_ (registry:children) $ \r -> do
  void (revokeBridge (registryBridge r) False)
  saveRelay (registryBridge r) connection
 startRegistry registry

startRegistry :: Registry -> IO ()
startRegistry registry = modifyMVar_ (registryCleanup registry) $ \old -> do
 running <- maybe (pure False) (fmap isNothing . poll) old
 closed <- readIORef (registryClosed registry)
 saved <- readIORef (registrySaved registry)
 let idle = running || closed || null (items saved "relay_cleanup")
 if idle then pure old
 else Just <$> async (cleanupRelays (registryLock registry) registry Nothing Nothing)

prepareRegistry :: Registry -> IO ()
prepareRegistry registry = when localAvailable $ registryLock registry $ do
 saved <- readIORef (registrySaved registry)
 mapM_ (local registry . text) (items saved "locals")
