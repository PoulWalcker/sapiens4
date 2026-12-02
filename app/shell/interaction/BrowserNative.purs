module Sapiens.BrowserNative where

import Prelude
import Control.Alt ((<|>))
import Control.Monad.Except (runExcept)
import Control.Promise (Promise, fromAff, toAffE)
import Data.Argonaut.Core (Json)
import Data.Array as A
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either, hush)
import Data.Foldable (lookup, traverse_)
import Data.Int as I
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Nullable (Nullable, notNull, null, toMaybe)
import Data.Number (abs)
import Data.String as S
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, attempt, effectCanceler, makeAff, nonCanceler, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (Error, catchException, error, throwException, try)
import Effect.Ref as Ref
import Foreign (Foreign, readString, unsafeToForeign)
import Foreign.Index (readProp)
import Foreign.Object (Object)
import Foreign.Object as Object
import Promise.Aff as PromiseAff
import Sapiens.BrowserDatabase as Database
import Sapiens.Data as D
import Web.Clipboard as Clipboard
import Web.DOM.ChildNode as ChildNode
import Web.DOM.Document as Document
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.HTMLCollection as HTMLCollection
import Web.DOM.Node (Node)
import Web.DOM.Node as Node
import Web.DOM.NodeList as NodeList
import Web.DOM.NonElementParentNode as NonElementParentNode
import Web.DOM.ParentNode (QuerySelector(..))
import Web.DOM.ParentNode as ParentNode
import Web.Event.Event (Event, EventType(..))
import Web.Event.Event as Event
import Web.Event.EventTarget (EventTarget, addEventListener, eventListener, removeEventListener)
import Web.Fetch.AbortController (AbortSignal)
import Web.Fetch.Headers as Headers
import Web.Fetch.RequestCache as RequestCache
import Web.Fetch.RequestRedirect as RequestRedirect
import Web.Fetch.Response as Fetch
import Web.File.File (File)
import Web.File.File as File
import Web.File.FileList as FileList
import Web.File.FileReader as FileReader
import Web.HTML (window)
import Web.HTML.Event.ErrorEvent as ErrorEvent
import Web.HTML.History (DocumentTitle(..), URL(..))
import Web.HTML.History as History
import Web.HTML.HTMLDialogElement as HTMLDialogElement
import Web.HTML.HTMLDocument (HTMLDocument)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLDocument.VisibilityState (VisibilityState(..))
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.HTMLInputElement (HTMLInputElement)
import Web.HTML.HTMLInputElement as HTMLInputElement
import Web.HTML.HTMLSelectElement as HTMLSelectElement
import Web.HTML.HTMLTextAreaElement (HTMLTextAreaElement)
import Web.HTML.HTMLTextAreaElement as HTMLTextAreaElement
import Web.HTML.Location as Location
import Web.HTML.Navigator as Navigator
import Web.HTML.Window as Window
import Web.Socket.Event.CloseEvent as CloseEvent
import Web.Socket.Event.EventTypes as SocketEvent
import Web.Socket.Event.MessageEvent as MessageEvent
import Web.Socket.ReadyState (ReadyState)
import Web.Socket.WebSocket (WebSocket)
import Web.Socket.WebSocket as WebSocket
import Web.Storage.Event.StorageEvent as StorageEvent
import Web.Storage.Storage (Storage)
import Web.Storage.Storage as Storage
import Web.UIEvent.InputEvent as InputEvent
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Web.UIEvent.MouseEvent as MouseEvent
import Web.UIEvent.UIEvent as UIEvent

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
newtype DigestPrefix = DigestPrefix String

type Socket = WebSocket
type Response = Fetch.Response
type HttpRequest = { method :: String, body :: String, headers :: Json }
type FetchInit = {method :: String, headers :: Json, body :: Nullable String, redirect :: String, cache :: String, signal :: AbortSignal}
type Selection = {start :: Int, end :: Int}

type FileSelection =
  { name :: String
  , mime :: Maybe String
  , size :: Number
  , data :: String
  }

data TextField = InputField HTMLInputElement | AreaField HTMLTextAreaElement
data WorkerPhase = WorkerActivated | WorkerRedundant | WorkerPending

foreign import data NativeBridge :: Type
foreign import data MediaQueryList :: Type
foreign import data Viewport :: Type
foreign import data Camera :: Type
foreign import data Image :: Type
foreign import data Registration :: Type
foreign import data Worker :: Type

foreign import nativeBridge :: Effect (Nullable NativeBridge)
foreign import postNative :: NativeBridge -> Json -> Effect Unit
foreign import maxTouchPoints :: Effect Int
foreign import standalone :: Effect Boolean
foreign import orientationType :: Effect (Nullable String)
foreign import secureContext :: Effect Boolean
foreign import topFrame :: Effect Boolean
foreign import matchMedia :: String -> Effect MediaQueryList
foreign import mediaMatches :: MediaQueryList -> Effect Boolean
foreign import mediaTarget :: MediaQueryList -> EventTarget
foreign import visualViewport :: Effect (Nullable Viewport)
foreign import viewportTarget :: Viewport -> EventTarget
foreign import viewportHeight :: Viewport -> Effect Number
foreign import viewportScale :: Viewport -> Effect Number

foreign import callback :: String -> (Json -> Effect Unit) -> Effect (Effect Unit)
foreign import callback2 :: String -> (Json -> Json -> Effect Unit) -> Effect Unit
foreign import callbackResult :: String -> (Json -> Effect Json) -> Effect Unit
foreign import composedPath :: Event -> Effect (Array EventTarget)
foreign import reason :: Event -> Foreign
foreign import dataset :: Element -> Effect (Object String)
foreign import computedStyle :: Element -> String -> Effect String
foreign import setInlineStyle :: Element -> StyleProperty -> String -> Effect Unit

foreign import domException :: Error -> Boolean
foreign import observeStorage :: (StorageKey -> String -> Effect Unit) -> Effect Unit
foreign import sameSocket :: Socket -> Socket -> Boolean
foreign import fetchWith :: String -> FetchInit -> Effect (Promise Response)
foreign import timeoutSignal :: Int -> Effect AbortSignal

foreign import now :: Effect Number
foreign import uuid :: Effect String
foreign import parseURL :: BaseURL -> String -> Json
foreign import encodeURI :: String -> String
foreign import decodeURI :: String -> String
foreign import base64Encode :: String -> String
foreign import base64Decode :: String -> Json
foreign import byteKey :: Json -> String
foreign import byteLength :: String -> Int
foreign import digestImpl :: Algorithm -> Array String -> Effect (Promise (Array Int))
foreign import startHostCrypto :: Effect (Promise Unit)
foreign import parseTime :: String -> Number
foreign import formatDate :: Locale -> Json -> String -> String
foreign import timestamp :: Number -> String

foreign import canvasQR :: Image -> Int -> Int -> Effect String
foreign import loadImage :: String -> Effect (Promise Image)
foreign import imageSize :: Image -> {width :: Int, height :: Int}
foreign import videoImage :: String -> Effect (Nullable Image)
foreign import videoSize :: Image -> {width :: Int, height :: Int}
foreign import getCamera :: Json -> Effect (Promise Camera)
foreign import attachCamera :: String -> Camera -> Effect (Promise Unit)
foreign import cameraStop :: Camera -> Effect Unit
foreign import qrImageImpl :: String -> Json -> Effect (Promise String)

foreign import registerWorker :: String -> Effect (Promise Unit)
foreign import workerInstall :: String -> (Json -> Effect (Promise Unit)) -> Effect Unit
foreign import workerFetch :: (Json -> Boolean) -> (Json -> Effect (Promise Response)) -> Effect Unit
foreign import cacheAll :: CacheName -> Array String -> Effect (Promise Unit)
foreign import cacheKeys :: Effect (Promise (Array String))
foreign import cacheDelete :: String -> Effect (Promise Unit)
foreign import cachedResponse :: CacheName -> String -> Boolean -> Effect (Promise (Nullable Response))
foreign import fetchResponse :: String -> Effect (Promise Response)
foreign import activateWorker :: Effect (Promise Unit)
foreign import registration :: Effect (Promise (Nullable Registration))
foreign import registrationUpdate :: Registration -> Effect (Promise Unit)
foreign import registrationWorkers :: Registration -> Array (Nullable Worker)
foreign import workerState :: Worker -> Effect String
foreign import workerStateChange :: Worker -> Effect Unit -> Effect (Effect Unit)
foreign import keepInstallEvent :: Event -> Effect Unit
foreign import takeInstallEvent :: Effect (Nullable Event)
foreign import promptInstall :: Event -> Effect (Promise Unit)

foreign import markupNodes :: String -> Array Node
foreign import nodeText :: Node -> String
foreign import nodeAttrs :: Node -> Json
foreign import nodeChildren :: Node -> Array Node
foreign import nodeSource :: Node -> String

blankIfMissing :: Maybe String -> String
blankIfMissing value = case value of
  Just text -> text
  Nothing -> ""

nativeMessage :: Json -> Effect Unit
nativeMessage value = nativeBridge >>= traverse_ (flip postNative value) <<< toMaybe

nativeAvailable :: Effect Boolean
nativeAvailable = isJust <<< toMaybe <$> nativeBridge

mediaQuery :: String -> Effect Boolean
mediaQuery condition = matchMedia condition >>= mediaMatches

environment :: Effect Json
environment = do
  w <- window
  location <- Window.location w
  document <- Window.document w
  navigator <- Window.navigator w
  origin <- Location.origin location
  href <- Location.href location
  path <- Location.pathname location
  hash <- Location.hash location
  search <- Location.search location
  contentType <- Document.contentType $ HTMLDocument.toDocument document
  body <- HTMLDocument.body document >>= maybe (pure Object.empty) (dataset <<< HTMLElement.toElement)
  userAgent <- Navigator.userAgent navigator
  platform <- Navigator.platform navigator
  touchPoints <- maxTouchPoints
  homeScreen <- standalone
  installed <- if homeScreen then pure true else mediaQuery "(display-mode: standalone)"
  dark <- mediaQuery "(prefers-color-scheme: dark)"
  touch <- mediaQuery "(pointer: coarse)"
  width <- Window.innerWidth w
  height <- Window.innerHeight w
  orientation <- blankIfMissing <<< toMaybe <$> orientationType
  viewport <- toMaybe <$> visualViewport
  visibleHeight <- maybe (pure 0.0) viewportHeight viewport
  scale <- maybe (pure 0.0) viewportScale viewport
  visibility <- HTMLDocument.visibilityState document
  secure <- secureContext
  native <- nativeAvailable
  online <- Navigator.onLine navigator
  pure $ D.json
    { origin, href, path, hash, search, contentType, body, userAgent, platform, touchPoints, installed, dark, touch
    , width, height, orientation, viewportHeight: if visibleHeight == 0.0 then I.toNumber height else visibleHeight
    , viewportScale: if scale == 0.0 then 1.0 else scale, hidden: visibility == Hidden, secure, native, online
    }

localStorage :: Effect Storage
localStorage = window >>= Window.localStorage

sessionStorage :: Effect Storage
sessionStorage = window >>= Window.sessionStorage

recoverStorage :: forall a. a -> Effect a -> Effect a
recoverStorage fallback = catchException \failure -> if domException failure then pure fallback else throwException failure

storageRead :: String -> Effect String
storageRead key = recoverStorage "" $ blankIfMissing <$> (localStorage >>= Storage.getItem key)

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
sessionRead key = blankIfMissing <$> (sessionStorage >>= Storage.getItem key)

sessionWrite :: StorageKey -> String -> Effect Unit
sessionWrite (StorageKey key) value = sessionStorage >>= Storage.setItem key value

database :: Database.Location -> String -> Database.Operation -> Effect (Promise Json)
database = Database.database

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
messageText event = blankIfMissing $ MessageEvent.fromEvent event >>= hush <<< runExcept <<< readString <<< MessageEvent.data_

socketSend :: Socket -> String -> Effect Unit
socketSend = WebSocket.sendString

socketClose :: Socket -> Effect Unit
socketClose = WebSocket.close

socketState :: Socket -> Effect ReadyState
socketState = WebSocket.readyState

bodyless :: String -> Boolean
bodyless method = case method of
  "GET" -> true
  "HEAD" -> true
  _ -> false

mimeType :: Response -> String
mimeType response = blankIfMissing $ lookup "content-type" $ Headers.toArray $ Fetch.headers response

request :: String -> HttpRequest -> Effect (Promise Json)
request url {method, body, headers} = fromAff do
  signal <- liftEffect $ timeoutSignal 20000
  response <- toAffE $ fetchWith url
    { method, headers, body: if bodyless method then null else notNull body, signal
    , redirect: RequestRedirect.toString RequestRedirect.Error, cache: RequestCache.toString RequestCache.NoStore
    }
  text <- PromiseAff.toAffE $ Fetch.text response
  pure $ D.json {status: Fetch.status response, mime: mimeType response, text}

eventTarget :: EventSource -> Effect (Maybe EventTarget)
eventTarget (EventSource name) = case name of
  "document" -> Just <<< HTMLDocument.toEventTarget <$> page
  "viewport" -> map viewportTarget <<< toMaybe <$> visualViewport
  _ -> Just <<< Window.toEventTarget <$> window

subscribeEvent :: EventSource -> String -> (Event -> Effect Unit) -> Effect (Effect Unit)
subscribeEvent source name emit = eventTarget source >>= maybe (pure $ pure unit) (listenTo (EventType name) emit)

installEventName :: String -> Boolean
installEventName name = case name of
  "beforeinstallprompt" -> true
  _ -> false

subscribe :: EventSource -> String -> (Json -> Effect Unit) -> Effect (Effect Unit)
subscribe target name emit = subscribeEvent target name \event -> do
  when (installEventName name) do
    Event.preventDefault event
    keepInstallEvent event
  eventData event >>= emit

subscribeMedia :: String -> Effect Unit -> Effect (Effect Unit)
subscribeMedia condition emit = matchMedia condition >>= listenTo (EventType "change") (const emit) <<< mediaTarget

listen :: Selector -> String -> (Event -> Effect Unit) -> Effect Unit
listen (Selector selector) name action = withElement selector $ void <<< listenTo (EventType name) action <<< Element.toEventTarget

detail :: Event -> Int
detail = maybe 0 UIEvent.detail <<< UIEvent.fromEvent

failureMessage :: Event -> String
failureMessage event = blankIfMissing $ (ErrorEvent.fromEvent event >>= written <<< ErrorEvent.message) <|> rejection
  where
  written message = if S.null message then Nothing else Just message
  rejection = hush $ runExcept $ readProp "message" (reason event) >>= readString

eventData :: Event -> Effect Json
eventData event = do
  let EventType kind = Event.type_ event
      keyboard = KeyboardEvent.fromEvent event
      mouse = MouseEvent.fromEvent event
      pressed keyboardFlag mouseFlag = maybe false keyboardFlag keyboard || maybe false mouseFlag mouse
      key = blankIfMissing $ (KeyboardEvent.key <$> keyboard) <|> (StorageEvent.fromEvent event >>= StorageEvent.key)
      composing = maybe false KeyboardEvent.isComposing keyboard || maybe false InputEvent.isComposing (InputEvent.fromEvent event)
      target = Event.target event >>= Element.fromEventTarget
      read :: forall a. a -> (Element -> Effect a) -> Effect a
      read fallback field = maybe (pure fallback) field target
  id <- read "" Element.id
  value <- read "" fieldValue
  isChecked <- read false checked
  range <- read noSelection selection
  open <- read false dialogOpen
  values <- read Object.empty dataset
  path <- composedPath event
  ancestors <- A.filter (_ /= "") <$> traverse (maybe (pure "") Element.id <<< Element.fromEventTarget) path
  pure $ D.json
    { type: kind, message: failureMessage event, key, code: blankIfMissing $ KeyboardEvent.code <$> keyboard
    , shift: pressed KeyboardEvent.shiftKey MouseEvent.shiftKey, meta: pressed KeyboardEvent.metaKey MouseEvent.metaKey
    , ctrl: pressed KeyboardEvent.ctrlKey MouseEvent.ctrlKey, composing, id, tag: blankIfMissing $ Element.tagName <$> target
    , value, checked: isChecked, start: range.start, end: range.end, open, dataset: values, ancestors
    , storageKey: key, x: maybe 0 MouseEvent.clientX mouse, y: maybe 0 MouseEvent.clientY mouse
    }

page :: Effect HTMLDocument
page = window >>= Window.document

query :: String -> Effect (Maybe Element)
query selector = page >>= ParentNode.querySelector (QuerySelector selector) <<< HTMLDocument.toParentNode

queryAll :: String -> Effect (Array Element)
queryAll selector = do
  nodes <- page >>= ParentNode.querySelectorAll (QuerySelector selector) <<< HTMLDocument.toParentNode >>= NodeList.toArray
  pure $ A.mapMaybe Element.fromNode nodes

withElement :: String -> (Element -> Effect Unit) -> Effect Unit
withElement selector action = query selector >>= traverse_ action

rootAttribute :: String -> Effect String
rootAttribute name = do
  root <- page >>= HTMLDocument.toDocument >>> Document.documentElement
  blankIfMissing <<< join <$> traverse (Element.getAttribute name) root

focus :: String -> Effect Unit
focus selector = withElement selector $ traverse_ HTMLElement.focus <<< HTMLElement.fromElement

textField :: Element -> Maybe TextField
textField node = (InputField <$> HTMLInputElement.fromElement node) <|> (AreaField <$> HTMLTextAreaElement.fromElement node)

selectRange :: String -> Int -> Int -> Effect Unit
selectRange selector start end = withElement selector $ traverse_ select <<< textField
  where
  select = case _ of
    InputField input -> HTMLInputElement.setSelectionRange start end "none" input
    AreaField area -> HTMLTextAreaElement.setSelectionRange start end "none" area

noSelection :: Selection
noSelection = {start: 0, end: 0}

selectable :: String -> Boolean
selectable kind = A.elem kind ["text", "search", "url", "tel", "password"]

selection :: Element -> Effect Selection
selection node = case textField node of
  Just (InputField input) -> do
    kind <- HTMLInputElement.type_ input
    if selectable kind then {start: _, end: _} <$> HTMLInputElement.selectionStart input <*> HTMLInputElement.selectionEnd input else pure noSelection
  Just (AreaField area) -> {start: _, end: _} <$> HTMLTextAreaElement.selectionStart area <*> HTMLTextAreaElement.selectionEnd area
  Nothing -> pure noSelection

fieldValue :: Element -> Effect String
fieldValue node = case textField node of
  Just (InputField input) -> HTMLInputElement.value input
  Just (AreaField area) -> HTMLTextAreaElement.value area
  Nothing -> maybe (pure "") HTMLSelectElement.value $ HTMLSelectElement.fromElement node

checked :: Element -> Effect Boolean
checked = maybe (pure false) HTMLInputElement.checked <<< HTMLInputElement.fromElement

dialogOpen :: Element -> Effect Boolean
dialogOpen = maybe (pure false) HTMLDialogElement.open <<< HTMLDialogElement.fromElement

focused :: Element -> Effect Boolean
focused node = page >>= HTMLDocument.activeElement >>= maybe (pure false) \active -> do
  let current = HTMLElement.toNode active
      target = Element.toNode node
  (&&) <$> Node.contains current target <*> Node.contains target current

geometry :: Element -> Effect Json
geometry node = do
  rect <- Element.getBoundingClientRect node
  scrollTop <- Element.scrollTop node
  scrollHeight <- Element.scrollHeight node
  clientHeight <- Element.clientHeight node
  clientWidth <- Element.clientWidth node
  scrollWidth <- Element.scrollWidth node
  values <- dataset node
  value <- fieldValue node
  range <- selection node
  text <- Node.textContent $ Element.toNode node
  active <- focused node
  open <- dialogOpen node
  pure $ D.json
    { x: rect.x, y: rect.y, width: rect.width, height: rect.height, top: rect.top, bottom: rect.bottom
    , scrollTop, scrollHeight, clientHeight, clientWidth, scrollWidth, dataset: values, value
    , start: range.start, end: range.end, text, focused: active, open
    }

measure :: String -> Effect Json
measure selector = query selector >>= maybe (pure D.empty) geometry

measureChildren :: String -> Effect (Array Json)
measureChildren selector = query selector >>= maybe (pure []) \node ->
  ParentNode.children (Element.toParentNode node) >>= HTMLCollection.toArray >>= traverse geometry

scrollTo :: String -> Number -> Effect Unit
scrollTo selector value = withElement selector $ Element.setScrollTop value

scroll :: String -> Number -> Effect Unit
scroll selector value = do
  current <- measure selector
  when (abs (D.n "scrollTop" current - value) > 1.0) $ scrollTo selector value

cssProperty :: Selector -> String -> Effect String
cssProperty (Selector selector) name = query selector >>= maybe (pure "") (map S.trim <<< flip computedStyle name)

setStyle :: Selector -> StyleProperty -> String -> Effect Unit
setStyle (Selector selector) name value = withElement selector \node -> setInlineStyle node name value

setAttribute :: Selector -> Attribute -> String -> Effect Unit
setAttribute (Selector selector) (Attribute name) value = withElement selector $ Element.setAttribute name value

removeAttribute :: Selector -> Attribute -> Effect Unit
removeAttribute (Selector selector) (Attribute name) = withElement selector $ Element.removeAttribute name

styleSheet :: StyleId -> String -> Effect Unit
styleSheet (StyleId id) css = do
  document <- page
  existing <- NonElementParentNode.getElementById id $ HTMLDocument.toNonElementParentNode document
  sheet <- maybe (create $ HTMLDocument.toDocument document) pure existing
  Node.setTextContent css $ Element.toNode sheet
  where
  create document = do
    sheet <- Document.createElement "style" document
    Element.setId id sheet
    root <- Document.documentElement document
    traverse_ (Node.appendChild (Element.toNode sheet) <<< Element.toNode) root
    pure sheet

showDialog :: String -> Boolean -> Effect Unit
showDialog selector open = queryAll selector >>= traverse_ (traverse_ toggle <<< HTMLDialogElement.fromElement)
  where
  toggle dialog = do
    opened <- HTMLDialogElement.open dialog
    when (open /= opened) $ if open then HTMLDialogElement.showModal dialog else HTMLDialogElement.close Nothing dialog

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

clipboard :: String -> Effect (Promise Unit)
clipboard text = fromAff do
  board <- liftEffect $ window >>= Window.navigator >>= Clipboard.clipboard
  maybe (throwError $ error "Clipboard unavailable.") (PromiseAff.toAffE <<< Clipboard.writeText text) board

hiddenInput :: String
hiddenInput = "position:fixed;left:-10000px;width:1px;height:1px;opacity:0"

pickFile :: String -> Aff (Maybe File)
pickFile accept = makeAff \done -> do
  document <- page
  element <- Document.createElement "input" $ HTMLDocument.toDocument document
  case HTMLInputElement.fromElement element of
    Nothing -> done $ Left $ error "File picker unavailable."
    Just input -> do
      HTMLInputElement.setType "file" input
      HTMLInputElement.setAccept accept input
      Element.setAttribute "style" hiddenInput element
      HTMLDocument.body document >>= traverse_ (Node.appendChild (Element.toNode element) <<< HTMLElement.toNode)
      settled <- Ref.new false
      let finish outcome = do
            finished <- Ref.read settled
            unless finished do
              Ref.write true settled
              ChildNode.remove $ Element.toChildNode element
              done outcome
          on name action = void $ listenTo (EventType name) (const action) $ Element.toEventTarget element
      on "cancel" $ finish $ Right Nothing
      on "change" $ HTMLInputElement.files input >>= finish <<< Right <<< (_ >>= FileList.item 0)
      clicked <- try $ HTMLElement.click $ HTMLInputElement.toHTMLElement input
      either (finish <<< Left) pure clicked
  pure nonCanceler

readerError :: Foreign -> Error
readerError failure = error $ fromMaybe "Could not read this file." $ hush $ runExcept $ readProp "message" failure >>= readString

readDataURL :: File -> Aff String
readDataURL file = makeAff \done -> do
  reader <- FileReader.fileReader
  let on name action = void $ listenTo (EventType name) (const action) $ FileReader.toEventTarget reader
  on "error" $ FileReader.error reader >>= done <<< Left <<< readerError
  on "abort" $ done $ Left $ error "File reading was cancelled."
  on "load" $ FileReader.result reader >>= done <<< lmap (const $ error "Could not read this file.") <<< runExcept <<< readString
  FileReader.readAsDataURL (File.toBlob file) reader
  pure nonCanceler

chooseFile :: String -> Int -> Aff (Maybe FileSelection)
chooseFile accept limit = do
  selected <- pickFile accept
  case selected of
    Nothing -> pure Nothing
    Just file -> do
      let size = File.size file
      when (size > I.toNumber limit) $ throwError $ error "File is too large."
      content <- readDataURL file
      case S.indexOf (S.Pattern ",") content of
        Nothing -> throwError $ error "Could not read this file."
        Just index -> pure $ Just {name: File.name file, mime: unwrap <$> File.type_ file, size, data: S.drop (index + 1) content}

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

qrImage :: String -> Effect (Promise String)
qrImage text = qrImageImpl text $ D.json {width: 320, margin: 3}

installPrompt :: Effect (Promise Unit)
installPrompt = fromAff do
  event <- liftEffect $ toMaybe <$> takeInstallEvent
  traverse_ (toAffE <<< promptInstall) event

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

digest :: DigestPrefix -> Array String -> Effect (Promise (Array Int))
digest (DigestPrefix prefix) keys = digestImpl (Algorithm "SHA-256") $ [base64Encode prefix] <> keys

parseMarkup :: String -> Json
parseMarkup = D.array <<< map read <<< markupNodes
  where
  read node = case Element.fromNode node, Node.nodeTypeIndex node of
    Just element, _ -> D.json
      {tag: Element.localName element, attrs: nodeAttrs node, children: map read $ nodeChildren node, text: nodeText node, source: nodeSource node}
    Nothing, 3 -> D.json {text: nodeText node}
    Nothing, _ -> D.empty
