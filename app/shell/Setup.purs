module Sapiens.Setup where

import Prelude
import Data.Array as A
import Data.Traversable (traverse)
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as S
import Effect (Effect)
import Effect.Ref as Ref
import Sapiens.BrowserNative as N
import Sapiens.Data as D
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.Event.Event as Event
import Web.HTML.HTMLButtonElement as HTMLButtonElement
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.HTMLInputElement (HTMLInputElement)
import Web.HTML.HTMLInputElement as HTMLInputElement

data Choice = Fresh | Existing
derive instance eqChoice :: Eq Choice

type Setup = {choice :: Choice, directory :: String, busy :: Boolean, termsVersion :: String}

elements :: forall a. (Element -> Maybe a) -> N.Selector -> Effect (Array a)
elements cast (N.Selector selector) = A.mapMaybe cast <$> N.queryAll selector

disable :: N.Selector -> Boolean -> Effect Unit
disable selector flag = elements Just selector >>= traverse_ \node -> do
  traverse_ (HTMLButtonElement.setDisabled flag) $ HTMLButtonElement.fromElement node
  traverse_ (HTMLInputElement.setDisabled flag) $ HTMLInputElement.fromElement node

hide :: N.Selector -> Boolean -> Effect Unit
hide selector flag = elements HTMLElement.fromElement selector >>= traverse_ (HTMLElement.setHidden flag)

caption :: N.Selector -> String -> Effect Unit
caption selector text = elements Just selector >>= traverse_ (Node.setTextContent text <<< Element.toNode)

hint :: N.Selector -> String -> Effect Unit
hint selector text = elements HTMLElement.fromElement selector >>= traverse_ (HTMLElement.setTitle text)

consentBoxes :: Effect (Array HTMLInputElement)
consentBoxes = elements HTMLInputElement.fromElement $ N.Selector "#terms-consent"

accepted :: Effect Boolean
accepted = do
  flags <- consentBoxes >>= traverse HTMLInputElement.checked
  pure $ fromMaybe false $ A.head flags

blocked :: Setup -> Effect Boolean
blocked state = do
  consent <- accepted
  pure $ state.busy || not consent || state.termsVersion == ""

render :: Setup -> Effect Unit
render state = do
  choices <- N.queryAll ".setup-choice"
  let pressed index = if (index == 0) == (state.choice == Fresh) then "true" else "false"
  traverse_ (\{index, value} -> Element.setAttribute "aria-pressed" (pressed index) value) $
    A.mapWithIndex (\index value -> {index, value}) choices
  disabled <- blocked state
  disable (N.Selector "button") disabled
  disable (N.Selector "#terms-consent") state.busy
  disable (N.Selector "#get-started") $ disabled || (state.choice == Existing && state.directory == "")
  let selected = state.choice == Existing && state.directory /= ""
  N.setAttribute (N.Selector "#storage-existing") (N.Attribute "data-change") $ if selected then "true" else "false"
  hide (N.Selector "#storage-change") $ not selected
  let parts = A.filter (_ /= "") $ S.split (S.Pattern "/") $ S.replaceAll (S.Pattern "\\") (S.Replacement "/") state.directory
      path = (if A.length parts > 2 then "…/" else "") <> S.joinWith "/" (A.takeEnd 2 parts)
  caption (N.Selector "#storage-directory") $ if state.directory == "" then "Open existing data or start in an empty folder." else path
  hint (N.Selector "#storage-directory") state.directory

main :: Effect Unit
main = do
  state <- Ref.new {choice: Fresh, directory: "", busy: false, termsVersion: ""}
  let
    update = Ref.read state >>= render
    showSetup = update *> hide (N.Selector "main") false
    post message = do
      current <- Ref.read state
      consent <- accepted
      N.nativeMessage $ D.merge message $ D.json {terms_accepted: consent, terms_version: current.termsVersion}
    loading = Ref.modify_ (_ {busy = true}) state *> update
    pick = do
      current <- Ref.read state
      disabled <- blocked current
      unless disabled do
        loading
        post $ D.json {storage: "pick"}
    select choice = do
      current <- Ref.read state
      disabled <- blocked current
      unless disabled $ if choice == Existing && current.directory == "" then pick else Ref.modify_ (_ {choice = choice}) state *> update
    legal document event = do
      Event.stopPropagation event
      native <- N.nativeAvailable
      when native do
        Event.preventDefault event
        post $ D.json {storage: "document", document}
  N.callback2 "setTermsState" \consent version -> do
    consentBoxes >>= traverse_ (HTMLInputElement.setChecked $ D.flag consent)
    Ref.modify_ (_ {termsVersion = D.str version}) state
    update
  void $ N.callback "storagePicked" \directory -> do
    Ref.modify_ (\s -> if D.str directory == "" then s {busy = false} else s {busy = false, directory = D.str directory, choice = Existing}) state
    update
  void $ N.callback "showStorageSetup" $ const showSetup
  void $ N.callback "storageError" \message -> do
    caption (N.Selector "#error") $ D.str message
    Ref.modify_ (_ {busy = false}) state
    showSetup
  void $ N.callback "storageLoading" $ const loading
  N.listen (N.Selector "#storage-new") "click" $ const $ select Fresh
  N.listen (N.Selector "#storage-pick") "click" $ const $ select Existing
  N.listen (N.Selector "#storage-change") "click" $ const pick
  N.listen (N.Selector "#terms-consent") "change" $ const update
  N.listen (N.Selector "#terms-link") "click" $ legal "terms-of-service"
  N.listen (N.Selector "#privacy-link") "click" $ legal "privacy-policy"
  N.listen (N.Selector "#get-started") "click" \event -> when (N.detail event <= 1) do
    current <- Ref.read state
    disabled <- blocked current
    unless (disabled || (current.choice == Existing && current.directory == "")) do
      loading
      post $ D.json {storage: if current.choice == Fresh then "new" else "existing", directory: current.directory}
