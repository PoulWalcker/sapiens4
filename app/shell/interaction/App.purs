module Sapiens.App where

import Sapiens.Form as F
import Prelude
import Sapiens.Environment (Environment)
import Sapiens.Platform as Platform
import Control.Alt ((<|>))
import Control.Parallel (parallel, sequential)
import Control.Promise (toAffE)
import Data.Argonaut.Core (Json, toString)
import Data.Array as A
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Foldable (traverse_)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, Milliseconds(..), delay, try)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Effect.Ref as Ref
import Sapiens.Telemetry as Telemetry
import Halogen as H
import Halogen.Subscription as HS
import Sapiens.BrowserFFI as B
import Sapiens.Action (Action(..), AppUpdateNotice(..), Success(..))
import Sapiens.Connections as C
import Sapiens.CorporaEffects as Corpora
import Sapiens.Data as D
import Sapiens.Browser as Browser
import Sapiens.DialogEffects as Dialog
import Sapiens.Effects as E
import Sapiens.Model as M
import Sapiens.Navigation as N
import Sapiens.View as View
import Sapiens.Work as Work
import Sapiens.Updates as Updates
import Sapiens.Update as U
import Sapiens.Workspace as Workspace
import Web.Event.Event as Event
import Sapiens.Voice as Voice

component :: forall q. C.Runtime -> H.Component q Environment Void Aff
component runtime = H.mkComponent
  { initialState:M.initial
  , render:View.render
  , eval:H.mkEval $ H.defaultEval {handleAction=handle runtime,initialize=Just Initialize,finalize=Just Finalize}
  }

decodeUpdateNotice :: Json -> Maybe AppUpdateNotice
decodeUpdateNotice value = toString value >>= updateNotice

updateNotice :: String -> Maybe AppUpdateNotice
updateNotice notice = case notice of
  "available" -> Just OfferAvailable
  "none" -> Just OfferHidden
  "updating" -> Just Preparing
  "busy" -> Just Blocked
  "error" -> Just Failed
  _ -> Nothing

handle :: C.Runtime -> E.Dispatch
handle runtime input = session input
  where
  dispatch = handle runtime
  reconnectHostCrypto = void $ H.fork $ void $ H.liftAff $ try $ toAffE B.startHostCrypto
  checkAppUpdate = do
    m <- H.get
    now <- liftEffect B.now
    when (m.env.native && not (M.remote m) && now - m.appUpdateCheckedAt >= M.appUpdateCheckMillis) do
      H.modify_ _ {appUpdateCheckedAt=now}
      liftEffect $ B.nativeMessage $ D.json {appUpdate:"check"}
  session action = case action of
    Initialize -> do
      H.modify_ _ {feedback="Connecting…"}
      void $ H.subscribe $ const Poll <$> Updates.events runtime.updates
      let listen (Tuple target event) =
            void $ H.subscribe $ (Global <<< Browser.globalEvent event) <$> HS.makeEmitter (B.subscribe (B.EventSource target) event)
      traverse_ listen
        [Tuple "window" "error",Tuple "window" "unhandledrejection",Tuple "window" "resize",Tuple "viewport" "resize",Tuple "window" "online",Tuple "window" "storage",Tuple "window" "pagehide",Tuple "window" "pageshow",Tuple "window" "popstate",Tuple "window" "beforeinstallprompt",Tuple "document" "visibilitychange",Tuple "document" "click"]
      void $ H.subscribe $ GlobalEvent "keydown" <$> HS.makeEmitter (B.subscribeEvent (B.EventSource "document") "keydown")
      void $ H.subscribe $ HS.makeEmitter \emit -> B.subscribeMedia "(prefers-color-scheme: dark)" $ emit RefreshTheme
      void $ H.subscribe $ (NativeReport <<< Browser.nativeReport) <$> HS.makeEmitter (B.callback "sapiensBrowserEvent")
      now <- liftEffect B.now
      savedTheme <- liftEffect $ B.storageRead "sapi-color-theme"
      browserConsent <- liftEffect $ B.storageRead Telemetry.browserConsentKey
      H.modify_ _ {browserTelemetryEnabled=Telemetry.consentGiven browserConsent}
      H.modify_ \m -> m {now=now,theme=fromMaybe m.theme $ A.find (\known -> Just known == savedTheme) ["dark","light"]}
      m <- H.get
      when (m.env.native && not (M.remote m)) do
        void $ H.subscribe $ HS.makeEmitter \emit ->
          B.callback "sapiensAppUpdate" (traverse_ (emit <<< AppUpdateStatus) <<< decodeUpdateNotice)
        checkAppUpdate
      let ios = N.ios m.env
          mobile = ios || D.matches "Android" (m.env.userAgent)
          required = M.remote m && mobile && not (m.env.installed)
      H.modify_ _ { installRequired=required }
      when (M.remote m) do
        liftEffect $ B.historyReplace $ m.env.path
        void $ H.fork $ void $ H.liftAff $ try $ toAffE $ B.registerWorker "/sw.js"
      unless required $ dispatch LoadRegistry
      E.sync runtime
      dispatch TelemetryTick
    Finalize -> liftEffect $ C.dispose runtime
    Poll -> checkAppUpdate *> reconnectHostCrypto *> dispatch TelemetryTick *> E.runUpdate runtime dispatch U.Poll
    TelemetryConsent on -> do
      unless on $ H.modify_ _ {telemetryEnabled=false}
      E.attempt (C.json "/api/host/telemetry" "PUT" (D.json {enabled:on})) \result -> case result of
        Left failure -> H.modify_ _ {telemetryEnabled=false,telemetryError=message failure}
        Right value -> do
          H.modify_ _ {telemetryEnabled=D.b "enabled" value,telemetryInterval=D.n "heartbeat_interval_ms" value,telemetryError=D.s "error" value}
          liftEffect $ Ref.write {at:0.0,host:""} runtime.telemetryChecked
          dispatch TelemetryTick
    BrowserTelemetryConsent on -> do
      unless on $ H.modify_ _ {browserTelemetryEnabled=false}
      saved <- liftEffect $ B.storageWrite (B.StorageKey Telemetry.browserConsentKey) (show on)
      if saved then H.modify_ _ {browserTelemetryEnabled=on,telemetryError=""}
      else H.modify_ _ {browserTelemetryEnabled=false,telemetryError="Could not save browser consent. The last saved setting applies after reload."}
      dispatch TelemetryTick
    TelemetryTick -> do
      m <- H.get
      now <- liftEffect B.now
      checked <- liftEffect $ Ref.read runtime.telemetryChecked
      let host = if M.remote m then m.active else "local"
      let reachable = not (M.remote m) || (m.active /= "" && M.online m)
          stale = host /= checked.host || now-checked.at >= Telemetry.statusPollMillis
      when (reachable && stale) do
        liftEffect $ Ref.write {at:now,host} runtime.telemetryChecked
        E.attempt (if M.remote m then E.api runtime m "/api/telemetry" "GET" D.null else C.json "/api/host/telemetry" "GET" D.null) \result -> do
          case result of
            Left failure -> H.modify_ _ {telemetryError=message failure}
            Right value ->
              H.modify_ _ {telemetryEnabled=D.b "enabled" value,telemetryInterval=D.n "heartbeat_interval_ms" value,telemetryError=D.s "error" value}
          telemetryHeartbeat
      telemetryHeartbeat
    Copy text caption -> do
      result <- H.liftAff $ try $ toAffE $ B.clipboard text
      E.notify $ case result of
        Right _ -> caption
        Left _ -> "Could not copy. You can select the task body to copy it."
    Resize -> do
      updateEnvironment
      E.sync runtime
    GlobalEvent name event -> do
      data_ <- liftEffect $ B.eventData event
      m <- H.get
      when (U.shortcut (Browser.key data_) m) $ liftEffect $ Event.preventDefault event
      dispatch $ Global $ Browser.globalEvent name data_
    Global event -> do
      case event of
        Browser.Click _ -> E.runUpdate runtime dispatch U.UserActivity
        Browser.KeyDown _ -> E.runUpdate runtime dispatch U.UserActivity
        _ -> pure unit
      E.runUpdate runtime dispatch $ U.Global event
      dispatch TelemetryTick
    RefreshTheme -> do
      saved <- liftEffect $ B.storageRead "sapi-color-theme"
      env <- liftEffect Platform.environment
      H.modify_ _ {theme=fromMaybe (if env.dark then "dark" else "light") $ A.find (\known -> Just known == saved) ["dark","light"]}
      E.sync runtime
    Theme -> H.get >>= \m -> E.runUpdate runtime dispatch $ U.SetTheme $ if m.theme == "dark" then "light" else "dark"
    Persist -> E.runUpdate runtime dispatch U.Persist
    Mutate path method body success -> do
      m <- H.get
      H.modify_ \s -> s {dialog=map ((M.setDialogBusy true)) s.dialog}
      E.attempt (E.api runtime m path method body) \result -> E.inEpoch m.epoch \current ->
        when ((_.identity <$> current.dialog) == (_.identity <$> m.dialog)) do
          H.modify_ \s -> s {dialog=map ((M.setDialogBusy false)) s.dialog}
          case result of
            Left failure -> E.notify $ message failure
            Right value -> case success of
              CloseAndRefresh caption -> dispatch CloseDialog *> E.notify caption *> dispatch Poll
              SavedPrompt content -> do
                H.modify_ \s -> s {dialog=map (\d -> d {fields=d.fields {path=D.s "path" value},content=F.savedPrompt d.fields.node (D.s "path" value) content d.content}) s.dialog}
                E.notify "Prompt saved for subsequent decisions."
              _ -> dispatch Poll
    Submit event next -> liftEffect (Event.preventDefault event) *> dispatch next
    Link event next -> do
      m <- H.get
      let prevent = case next of
            OpenLink _ -> Workspace.native m
            _ -> true
      when prevent $ liftEffect $ Event.preventDefault event
      liftEffect $ Event.stopPropagation event
      dispatch next
    _ -> conversation action
  conversation action = case action of
    Draft value -> E.runUpdate runtime dispatch $ U.Draft value
    MentionCursor -> do
      box <- liftEffect $ Platform.measure "#message-input"
      E.runUpdate runtime dispatch $ U.MentionAt (box.start) (box.end)
    MentionChoice index -> E.runUpdate runtime dispatch $ U.ChooseMention index
    MessageKey event -> do
      data_ <- Browser.key <$> liftEffect (B.eventData event)
      plan <- U.messageKey data_ <$> H.get
      when plan.prevent $ liftEffect $ Event.preventDefault event
      when plan.stop $ liftEffect $ Event.stopPropagation event
      traverse_ (E.runUpdate runtime dispatch) plan.actions
    Send -> E.runUpdate runtime dispatch U.Send
    ToggleExpanded key -> E.runUpdate runtime dispatch $ U.ToggleExpanded key
    RemoveAttachment id -> E.runUpdate runtime dispatch $ U.RemoveAttachment id
    PrepareDraft preset placeholder -> E.captureScroll *> E.runUpdate runtime dispatch (U.PrepareDraft preset placeholder)
    Feedback -> do
      m <- H.get
      dispatch $ Navigate $ N.Chat N.Conversation
      dispatch $ Draft $ M.draft m <> (if M.draft m == "" then "" else "\n\n") <> "Feedback: "
      focusComposer
    _ -> workspace action
  workspace action = case action of
    Select id -> do
      E.captureScroll
      E.persistLocal
      E.runUpdate runtime dispatch $ U.Select id
    SetScope scope -> do
      m <- H.get
      dispatch $ Select $ m.snapshot.main_agent_id
      E.runUpdate runtime dispatch $ U.SetScope scope
    Navigate (N.Work N.Memo _) -> dispatch CloseMenu *> dispatch (Browser Browser.OpenMemo)
    Navigate activity -> E.captureScroll *> E.runUpdate runtime dispatch (U.Navigate activity)
    DefaultWork -> H.get >>= dispatch <<< Navigate <<< Work.defaultActivity
    SetPeriod period -> E.runUpdate runtime dispatch $ U.SetPeriod period
    Search search -> E.runUpdate runtime dispatch $ U.Search search
    ToggleSearch -> E.runUpdate runtime dispatch U.ToggleSearch
    TogglePane pane -> E.runUpdate runtime dispatch $ U.TogglePane pane
    Home -> do
      m <- H.get
      if M.remote m && m.env.installed && (N.ios m.env) then do
        E.persistLocal
        void $ H.liftAff $ try $ sequential $ parallel (toAffE B.updateWorker) <|> parallel (delay $ Milliseconds 12000.0)
        E.persistLocal
        liftEffect B.reload
      else do
        H.modify_ _ {panes=[N.ChatPane,N.Sidebar,N.Workspace]}
        dispatch $ Select $ m.snapshot.main_agent_id
    RetryDocument key -> E.runUpdate runtime dispatch $ U.RetryDocument key
    Menu key -> E.runUpdate runtime dispatch $ U.SetMenu key
    CloseMenu -> E.runUpdate runtime dispatch U.CloseMenu
    Scroll -> E.captureScroll *> E.persistLocal
    UserScroll -> H.modify_ _ {scrollPosition=Nothing,restoringScroll=false}
    AppUpdateStatus notice -> H.modify_ \m -> case notice of
      OfferAvailable | not (M.updateInProgress m.appUpdate) -> m {appUpdate=M.UpdateAvailable}
      OfferHidden | not (M.updateInProgress m.appUpdate) -> m {appUpdate=M.UpdateHidden}
      Preparing -> m {appUpdate=M.UpdatePreparing}
      Blocked -> m {appUpdate=M.UpdateBusy}
      Failed -> m {appUpdate=M.UpdateFailed}
      _ -> m
    StartAppUpdate -> do
      m <- H.get
      unless (M.updateInProgress m.appUpdate) do
        H.modify_ _ {appUpdate=M.UpdateDownloading}
        liftEffect $ B.nativeMessage $ D.json {appUpdate:"start"}
    NativeReport report -> E.runUpdate runtime dispatch $ U.QueueNative report
    DrainNative -> E.runUpdate runtime dispatch U.DrainNative
    Browser command -> do
      m <- H.get
      let {op,fields} = Browser.request command
      E.attempt (do
        void $ E.api runtime m (M.ownerPath m <> "/control") "POST" $ D.put "op" (D.text $ "workspace_" <> op) fields
        E.api runtime m "/api/state" "GET" D.null) $ browserReceived m.epoch m.selected op
    Address text -> E.runUpdate runtime dispatch $ U.Address text
    OpenAddress -> do
      m <- H.get
      traverse_ (dispatch <<< Browser) $ Browser.addressCommand m.address $ if M.hasTab m then Just (M.activeTab m).id else Nothing
    EditAddress -> E.runUpdate runtime dispatch U.EditAddress
    OpenFile -> do
      m <- H.get
      let directory = if M.isGroup $ M.selected m then (M.selected m).workspace else D.replace "[\\\\/][^\\\\/]+$" "" $ (M.notes m m.selected).path
      dispatch CloseMenu
      if Workspace.native m then liftEffect $ B.nativeMessage $ D.json {pickFile: true, owner: m.selected, directory} else do
        H.modify_ _ {address=directory <> "/",addressOpen=true}
        liftEffect $ B.focus "#browser-address"
    OpenLink url -> do
      m <- H.get
      when (Workspace.native m) $ dispatch $ Browser $ Browser.Open (Browser.WebAddress url) Nothing
    _ -> do
      handled <- Corpora.handle runtime dispatch action
      voiced <- if handled then pure true else Voice.handle runtime dispatch action
      unless voiced $ Dialog.handle runtime dispatch action
  browserReceived epoch owner op = E.runUpdate runtime dispatch <<< U.BrowserReceived epoch owner op <<< either (Left <<< message) Right
  focusComposer = liftEffect $ B.focus "#message-input"
  updateEnvironment = liftEffect Platform.environment >>= \env -> H.modify_ _ {env=env}
  telemetryHeartbeat = do
    m <- H.get
    env <- liftEffect Platform.environment
    now <- liftEffect B.now
    previous <- liftEffect $ Ref.read runtime.telemetryHeartbeat
    permitted <- liftEffect $ Telemetry.deviceConsent m.browserTelemetryEnabled env
    let reachable = not (M.remote m) || (m.active /= "" && M.online m)
    when (Telemetry.heartbeatDue m.telemetryEnabled permitted m.telemetryInterval previous now env && reachable) do
      liftEffect $ Ref.write now runtime.telemetryHeartbeat
      let fields = Telemetry.metadata (M.remote m) (M.activeRecord m) now env
      let send = if M.remote m then E.api runtime m "/api/telemetry/heartbeat" "POST" fields else C.json "/api/host/telemetry/heartbeat" "POST" fields
      E.attempt send (const $ pure unit)
