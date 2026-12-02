module Sapiens.BrowserNative where

import Prelude
import Data.Array as A
import Control.Monad.Except (runExcept)
import Data.Either (Either(..), hush)
import Foreign (readString, unsafeToForeign)
import Data.Int as I
import Data.Number (abs)
import Data.String as S
import Effect.Class (liftEffect)
import Effect.Exception (Error, catchException, error, throwException)
import Effect.Ref as Ref
import Data.Foldable (traverse_)
import Web.Event.Event as Event
import Sapiens.BrowserDatabase as Database
import Sapiens.Data as D
import Control.Promise (Promise, fromAff, toAffE)
import Data.Argonaut.Core (Json)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Traversable (traverse)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Aff (Aff, attempt, throwError, makeAff, effectCanceler)
import Web.Event.Event (Event, EventType)
import Web.Event.EventTarget (EventTarget, addEventListener, eventListener, removeEventListener)
import Web.Socket.Event.CloseEvent as CloseEvent
import Web.Socket.Event.EventTypes as SocketEvent
import Web.Socket.Event.MessageEvent as MessageEvent
import Web.Socket.ReadyState (ReadyState)
import Web.Socket.WebSocket (WebSocket)
import Web.Socket.WebSocket as WebSocket
import Web.DOM.Document as Document
import Web.DOM.Element as Element
import Web.HTML (window)
import Web.HTML.History (DocumentTitle(..), URL(..))
import Web.HTML.History as History
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.Storage.Storage (Storage)
import Web.Storage.Storage as Storage

newtype Selector = Selector String
newtype Attribute = Attribute String
newtype StyleProperty = StyleProperty String
newtype StyleId = StyleId String
newtype StorageKey = StorageKey String
newtype SocketUrl = SocketUrl String
newtype BaseURL = BaseURL String
newtype Locale = Locale String
newtype CacheName = CacheName String
newtype EventSource = EventSource String
newtype Algorithm = Algorithm String

foreign import data Camera :: Type
foreign import data Response :: Type
foreign import environment :: Effect Json
foreign import now :: Effect Number
foreign import uuid :: Effect String
foreign import domException :: Error -> Boolean
foreign import callback :: String -> (Json -> Effect Unit) -> Effect (Effect Unit)
foreign import eventData :: Event -> Effect Json
foreign import focus :: String -> Effect Unit
foreign import selectRange :: String -> Int -> Int -> Effect Unit
foreign import measure :: String -> Effect Json
foreign import measureChildren :: String -> Effect (Array Json)
foreign import cssProperty :: Selector -> String -> Effect String
foreign import setStyle :: Selector -> StyleProperty -> String -> Effect Unit
foreign import setAttribute :: Selector -> Attribute -> String -> Effect Unit
foreign import nativeMessage :: Json -> Effect Unit
foreign import clipboard :: String -> Effect (Promise Unit)
type FileSelection =
  { name :: String
  , mime :: Maybe String
  , size :: Number
  , data :: String
  }

foreign import cameraStop :: Camera -> Effect Unit
foreign import qrImageImpl :: String -> Json -> Effect (Promise String)
foreign import parseURL :: BaseURL -> String -> Json
foreign import encodeURI :: String -> String
foreign import decodeURI :: String -> String
foreign import base64Encode :: String -> String
foreign import base64Decode :: String -> Json
foreign import byteKey :: Json -> String
foreign import startHostCrypto :: Effect (Promise Unit)
foreign import byteLength :: String -> Int
foreign import parseTime :: String -> Number
foreign import formatDate :: Locale -> Json -> String -> String
foreign import registerWorker :: String -> Effect (Promise Unit)
foreign import workerInstall :: String -> (Json -> Effect (Promise Unit)) -> Effect Unit
foreign import workerFetch :: (Json -> Boolean) -> (Json -> Effect (Promise Response)) -> Effect Unit
foreign import cacheAll :: CacheName -> Array String -> Effect (Promise Unit)
foreign import cacheKeys :: Effect (Promise (Array String))
foreign import cacheDelete :: String -> Effect (Promise Unit)
foreign import fetchResponse :: String -> Effect (Promise Response)
foreign import activateWorker :: Effect (Promise Unit)

foreign import removeAttribute :: Selector -> Attribute -> Effect Unit
foreign import timestamp :: Number -> String

foreign import styleSheet :: StyleId -> String -> Effect Unit
foreign import callbackResult :: String -> (Json -> Effect Json) -> Effect Unit

foreign import subscribeEvent :: EventSource -> String -> (Event -> Effect Unit) -> Effect (Effect Unit)

foreign import subscribeMedia :: String -> Effect Unit -> Effect (Effect Unit)

foreign import data Node :: Type
foreign import data File :: Type
foreign import data Image :: Type
foreign import sameSocket :: Socket -> Socket -> Boolean
foreign import queryAll :: String -> Effect (Array Node)
foreign import property :: Node -> String -> Effect Json
foreign import setProperty :: Node -> String -> Json -> Effect Unit
foreign import nodeAttribute :: Node -> Attribute -> String -> Effect Unit
foreign import listen :: Selector -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import detail :: Event -> Int
foreign import callback2 :: String -> (Json -> Json -> Effect Unit) -> Effect Unit
foreign import topFrame :: Effect Boolean
foreign import observeStorage :: (StorageKey -> String -> Effect Unit) -> Effect Unit
foreign import nativeAvailable :: Effect Boolean
foreign import pickFile :: String -> Effect (Promise (Nullable File))
foreign import fileInfo :: File -> {name :: String, mime :: String, size :: Number}
foreign import readFile :: File -> Effect (Promise String)
foreign import canvasQR :: Image -> Int -> Int -> Effect String
foreign import loadImage :: String -> Effect (Promise Image)
foreign import imageSize :: Image -> {width :: Int, height :: Int}
foreign import videoImage :: String -> Effect (Nullable Image)
foreign import videoSize :: Image -> {width :: Int, height :: Int}
foreign import getCamera :: Json -> Effect (Promise Camera)
foreign import attachCamera :: String -> Camera -> Effect (Promise Unit)
foreign import requestImpl :: String -> Json -> Effect (Promise Json)
foreign import requestBytesImpl :: String -> Json -> Effect (Promise Json)

type HttpRequest = { method :: String, body :: String, headers :: Json }

request :: String -> HttpRequest -> Effect (Promise Json)
request url {method, body, headers} = requestImpl url $ D.json
  {method, headers, body: if bodyless method then D.null else D.text body, timeout: 20000, redirect: "error", cache: "no-store"}

bodyless :: String -> Boolean
bodyless method = case method of
  "GET" -> true
  "HEAD" -> true
  _ -> false

requestBytes :: String -> Json -> Effect (Promise Json)
requestBytes url headers = requestBytesImpl url $ D.json {headers, timeout: 20000, redirect: "error", cache: "no-store"}

chooseFile :: String -> Int -> Aff (Maybe FileSelection)
chooseFile accept limit = do
  selected <- toAffE $ pickFile accept
  case toMaybe selected of
    Nothing -> pure Nothing
    Just file -> do
      let info = fileInfo file
      when (info.size > I.toNumber limit) $ throwError $ error "File is too large."
      content <- toAffE $ readFile file
      case S.indexOf (S.Pattern ",") content of
        Nothing -> throwError $ error "Could not read this file."
        Just index ->
          let mime = if info.mime == "" then Nothing else Just info.mime
          in pure $ Just {name: info.name, mime, size: info.size, data: S.drop (index + 1) content}

readQR :: Image -> {width :: Int, height :: Int} -> Int -> Effect Json
readQR image size limit = do
  let scale = min 1.0 $ I.toNumber limit / I.toNumber (max size.width size.height)
  result <- canvasQR image (I.round $ I.toNumber size.width * scale) (I.round $ I.toNumber size.height * scale)
  pure $ D.json {data: result, width: size.width, height: size.height}

decodeQR :: String -> Int -> Effect (Promise Json)
decodeQR source limit = fromAff do
  image <- toAffE $ loadImage source
  let size = imageSize image
  when (I.toNumber size.width * I.toNumber size.height > 20000000.0) $ throwError $ error "Image dimensions are too large."
  liftEffect $ readQR image size limit

cameraQR :: String -> Int -> Effect Json
cameraQR selector limit = do
  image <- toMaybe <$> videoImage selector
  maybe (pure $ D.json {data: ""}) (\value -> readQR value (videoSize value) limit) image

cameraStart :: String -> Effect (Promise Camera)
cameraStart selector = fromAff do
  camera <- toAffE $ getCamera $ D.json {video: {facingMode: {ideal: "environment"}}, audio: false}
  nodes <- liftEffect $ queryAll selector
  result <- attempt do
    when (A.null nodes) $ throwError $ error "Camera view closed."
    toAffE $ attachCamera selector camera
  case result of
    Right _ -> pure camera
    Left failure -> do
      liftEffect $ cameraStop camera
      throwError failure

foreign import data Registration :: Type
foreign import data Worker :: Type
foreign import subscribeRaw :: EventSource -> String -> (Event -> Effect Unit) -> Effect (Effect Unit)
foreign import promptInstall :: Event -> Effect (Promise Unit)
foreign import registration :: Effect (Promise (Nullable Registration))
foreign import registrationUpdate :: Registration -> Effect (Promise Unit)
foreign import registrationWorkers :: Registration -> Array (Nullable Worker)
foreign import workerState :: Worker -> Effect String
foreign import workerStateChange :: Worker -> Effect Unit -> Effect (Effect Unit)
foreign import cachedResponse :: CacheName -> String -> Boolean -> Effect (Promise (Nullable Response))
foreign import scrollTo :: String -> Number -> Effect Unit
foreign import dialogOpen :: Node -> Effect Boolean
foreign import openDialog :: Node -> Effect Unit
foreign import closeDialog :: Node -> Effect Unit
foreign import digestImpl :: Algorithm -> Array String -> Effect (Promise (Array Int))
foreign import markupNodes :: String -> Array Node
foreign import nodeType :: Node -> Int
foreign import nodeText :: Node -> String
foreign import nodeTag :: Node -> String
foreign import nodeAttrs :: Node -> Json
foreign import nodeChildren :: Node -> Array Node
foreign import nodeSource :: Node -> String

type Socket = WebSocket

listenTo :: EventType -> (Event -> Effect Unit) -> EventTarget -> Effect (Effect Unit)
listenTo name action target = do
  listener <- eventListener action
  addEventListener name listener false target
  pure $ removeEventListener name listener false target

openSocket :: SocketUrl -> Effect Unit -> (String -> Effect Unit) -> (Int -> Effect Unit) -> Effect Socket
openSocket (SocketUrl url) opened message closed = do
  socket <- WebSocket.create url []
  let target = WebSocket.toEventTarget socket
      on name action = void $ listenTo name action target
  on SocketEvent.onOpen $ const opened
  on SocketEvent.onMessage $ message <<< messageText
  on SocketEvent.onClose $ closed <<< maybe 0 CloseEvent.code <<< CloseEvent.fromEvent
  on SocketEvent.onError $ const $ WebSocket.close socket
  pure socket

messageText :: Event -> String
messageText event = fromMaybe "" $ MessageEvent.fromEvent event >>= hush <<< runExcept <<< readString <<< MessageEvent.data_

socketSend :: Socket -> String -> Effect Unit
socketSend = WebSocket.sendString

socketClose :: Socket -> Effect Unit
socketClose = WebSocket.close

socketState :: Socket -> Effect ReadyState
socketState = WebSocket.readyState

historyPush :: Json -> Effect Unit
historyPush value = do
  w <- window
  href <- Window.location w >>= Location.href
  Window.history w >>= History.pushState (unsafeToForeign value) (DocumentTitle "") (URL href)

historyReplace :: String -> Effect Unit
historyReplace path = window >>= Window.history >>= History.replaceState (unsafeToForeign D.null) (DocumentTitle "") (URL path)

reload :: Effect Unit
reload = window >>= Window.location >>= Location.reload

confirm :: String -> Effect Boolean
confirm text = window >>= Window.confirm text

rootAttribute :: String -> Effect String
rootAttribute name = do
  root <- window >>= Window.document >>= HTMLDocument.toDocument >>> Document.documentElement
  fromMaybe "" <<< join <$> traverse (Element.getAttribute name) root

localStorage :: Effect Storage
localStorage = window >>= Window.localStorage

sessionStorage :: Effect Storage
sessionStorage = window >>= Window.sessionStorage

recoverStorage :: forall a. a -> Effect a -> Effect a
recoverStorage fallback = catchException \failure -> if domException failure then pure fallback else throwException failure

storageRead :: String -> Effect String
storageRead key = recoverStorage "" $ fromMaybe "" <$> (localStorage >>= Storage.getItem key)

storageWrite :: StorageKey -> String -> Effect Boolean
storageWrite (StorageKey key) value = recoverStorage false do
  storage <- localStorage
  Storage.setItem key value storage
  pure true

storageRemove :: String -> Effect Unit
storageRemove key = localStorage >>= Storage.removeItem key

storageKeys :: Effect (Array String)
storageKeys = do
  storage <- localStorage
  count <- Storage.length storage
  A.catMaybes <$> traverse (flip Storage.key storage) (if count > 0 then A.range 0 (count - 1) else [])

sessionRead :: String -> Effect String
sessionRead key = fromMaybe "" <$> (sessionStorage >>= Storage.getItem key)

sessionWrite :: StorageKey -> String -> Effect Unit
sessionWrite (StorageKey key) value = sessionStorage >>= Storage.setItem key value

database :: Database.Location -> String -> Database.Operation -> Effect (Promise Json)
database = Database.database

foreign import keepInstallEvent :: Event -> Effect Unit
foreign import takeInstallEvent :: Effect (Nullable Event)

installEventName :: String -> Boolean
installEventName name = case name of
  "beforeinstallprompt" -> true
  _ -> false

subscribe :: EventSource -> String -> (Json -> Effect Unit) -> Effect (Effect Unit)
subscribe target name emit = subscribeRaw target name \event -> do
  when (installEventName name) do
    Event.preventDefault event
    keepInstallEvent event
  eventData event >>= emit

installPrompt :: Effect (Promise Unit)
installPrompt = fromAff do
  event <- liftEffect $ toMaybe <$> takeInstallEvent
  traverse_ (toAffE <<< promptInstall) event

data WorkerPhase = WorkerActivated | WorkerRedundant | WorkerPending

workerPhase :: String -> WorkerPhase
workerPhase state = case state of
  "activated" -> WorkerActivated
  "redundant" -> WorkerRedundant
  _ -> WorkerPending

updateWorker :: Effect (Promise Unit)
updateWorker = fromAff do
  current <- toMaybe <$> toAffE registration
  traverse_ (\r -> do
    toAffE $ registrationUpdate r
    traverse_ (\worker -> makeAff \done -> do
      cleanup <- Ref.new (pure unit)
      let finish outcome = do
            join $ Ref.read cleanup
            done outcome
          check = do
            state <- workerState worker
            case workerPhase state of
              WorkerActivated -> finish $ Right unit
              WorkerRedundant -> finish $ Left $ error "Update unavailable"
              WorkerPending -> pure unit
      remove <- workerStateChange worker check
      Ref.write remove cleanup
      check
      pure $ effectCanceler remove) $ A.head $ A.mapMaybe toMaybe $ registrationWorkers r) current

cacheResponse :: CacheName -> String -> Effect (Promise Response)
cacheResponse key url = fromAff do
  cached <- toMaybe <$> toAffE (cachedResponse key url true)
  maybe (toAffE $ fetchResponse url) pure cached

scroll :: String -> Number -> Effect Unit
scroll selector value = do
  current <- measure selector
  when (abs (D.n "scrollTop" current - value) > 1.0) $ scrollTo selector value

showDialog :: String -> Boolean -> Effect Unit
showDialog selector open = queryAll selector >>= traverse_ (\node -> do
  opened <- dialogOpen node
  when (open /= opened) $ if open then openDialog node else closeDialog node)

newtype DigestPrefix = DigestPrefix String

digest :: DigestPrefix -> Array String -> Effect (Promise (Array Int))
digest (DigestPrefix prefix) keys = digestImpl (Algorithm "SHA-256") $ [base64Encode prefix] <> keys

parseMarkup :: String -> Json
parseMarkup = D.array <<< map read <<< markupNodes
  where
  read node = case nodeType node of
    3 -> D.json {text: nodeText node}
    1 -> D.json {tag: nodeTag node, attrs: nodeAttrs node, children: map read $ nodeChildren node, text: nodeText node, source: nodeSource node}
    _ -> D.empty

qrImage :: String -> Effect (Promise String)
qrImage text = qrImageImpl text $ D.json {width: 320, margin: 3}
