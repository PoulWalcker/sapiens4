module Sapiens.ClientPreferences where

import Prelude
import Data.Argonaut.Core (Json, toObject)
import Data.Array as A
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Control.Monad.Except (runExcept)
import Data.Either (hush)
import Foreign (readString)
import Web.Event.CustomEvent as CustomEvent
import Data.String as S
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as O
import Sapiens.BrowserNative as N
import Sapiens.Data as D

allowed :: String -> Boolean
allowed key = A.elem key ["sapi-color-theme", "s4.active"] || hasPrefix (S.Pattern "s4.workspace.") key

hasPrefix :: S.Pattern -> String -> Boolean
hasPrefix prefix key = isJust (S.stripPrefix prefix key)

install :: Json -> Effect Unit
install arguments = do
  top <- N.topFrame
  environment <- N.environment
  let arg index = fromMaybe D.null $ A.index (D.arr arguments) index
      address = D.str $ arg 0
      root = D.str $ arg 1
      saved = toObject $ arg 2
      token = D.str $ arg 3
  when (top && D.s "origin" environment == D.s "origin" (N.parseURL (N.BaseURL "") address)) do
    let notify key value = when (allowed key) $ N.nativeMessage $ D.json {clientPreferences: {key, value}}
        preferenceKeys = A.filter allowed <$> N.storageKeys
        publish = preferenceKeys >>= traverse_ (\key -> N.storageRead key >>= traverse_ (notify key))
    previous <- N.storageRead "s4.native.storage"
    for_ previous \stored -> when (stored /= "" && stored /= root) do
      keys <- N.storageKeys
      traverse_ N.storageRemove $ A.filter (\key -> allowed key || hasPrefix (S.Pattern "s4.snapshot.") key) keys
    void $ N.storageWrite (N.StorageKey "s4.native.storage") root
    restored <- N.sessionRead "s4.native.restore"
    when (restored /= Just token) $ for_ saved \values -> do
      keys <- preferenceKeys
      traverse_ N.storageRemove $ A.filter (\key -> not (O.member key values)) keys
      let restore (Tuple key value) = if allowed key then N.storageWrite (N.StorageKey key) (D.str value) else pure true
      written <- traverse restore (O.toUnfoldable values :: Array (Tuple String Json))
      when (A.all identity written) $ N.sessionWrite (N.StorageKey "s4.native.restore") token
    N.observeStorage \(N.StorageKey key) value -> notify key value
    publish
    void $ N.subscribe (N.EventSource "window") "sapiens-preferences-ready" $ const publish
    void $ N.subscribeEvent (N.EventSource "window") "sapiens-preferences-flush" \event -> do
      N.setAttribute (N.Selector "html") (N.Attribute "inert") ""
      keys <- preferenceKeys
      values <- O.fromFoldable <<< A.catMaybes <$> traverse (\key -> map (Tuple key) <$> N.storageRead key) keys
      let nonce = CustomEvent.fromEvent event >>= hush <<< runExcept <<< readString <<< CustomEvent.detail
      N.nativeMessage $ D.json {preferencesFlush: {nonce: maybe D.null D.text nonce, values}}
    void $ N.subscribeEvent (N.EventSource "window") "sapiens-preferences-resume" $ const $ N.removeAttribute (N.Selector "html") (N.Attribute "inert")
    void $ N.subscribe (N.EventSource "window") "pagehide" $ const publish

main :: Effect Unit
main = void $ N.callback "sapiensPreferences" install
