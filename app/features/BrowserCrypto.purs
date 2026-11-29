module Sapiens.BrowserCrypto where

import Prelude
import Control.Promise (Promise, fromAff, toAffE)
import Data.Argonaut.Core (Json, toNumber, toString, toObject)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as A
import Data.Either (Either(..), either)
import Data.Int as I
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.String.CodeUnits as S
import Effect (Effect)
import Effect.Aff (attempt, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception as E
import Effect.Ref as Ref
import Sapiens.BrowserNative as N
import Sapiens.Data as D

foreign import data Bytes :: Type
foreign import decodeBytes :: String -> Nullable Bytes
foreign import encodeBytes :: Bytes -> String
foreign import bytesLength :: Bytes -> Int
foreign import textBytes :: String -> Bytes
foreign import bytesText :: Bytes -> Nullable String
foreign import nativeKeyPair :: Effect { publicKey :: Bytes, secretKey :: Bytes }
foreign import nativePublicKey :: Bytes -> Bytes
foreign import nativeRandom :: Int -> Effect Bytes
foreign import lowOrder :: Bytes -> Bytes -> Boolean
foreign import wipe :: Bytes -> Effect Unit
foreign import sealBytes :: Bytes -> Bytes -> Bytes -> Bytes -> Bytes
foreign import openBytes :: Bytes -> Bytes -> Bytes -> Bytes -> Nullable Bytes
foreign import failValue :: forall a. String -> a
foreign import attemptValue :: forall a. (Unit -> a) -> Nullable a
foreign import publish ::
  { keyPair :: Effect Json, publicKey :: String -> String, randomBytes :: Number -> Effect String
  , box :: String -> Sealing -> String, startHost :: Effect (Promise Unit)
  , unbox :: String -> Sealing -> Nullable String
  , perform :: String -> Json -> Effect Json
  } -> Effect Unit

type Sealing = { nonce :: String, peer :: String, secret :: String }

data HostOrigin = LoopbackHttp | OtherOrigin

derive instance eqHostOrigin :: Eq HostOrigin

hostOrigin :: Json -> HostOrigin
hostOrigin location = case D.s "protocol" location of
  "http:" | A.elem (D.s "host" location) ["127.0.0.1", "localhost"] -> LoopbackHttp
  _ -> OtherOrigin

decode :: Maybe Int -> String -> Either String Bytes
decode size value = do
  when (S.length value > 22000000) $ Left "Invalid encoded value"
  bytes <- maybe (Left "Invalid encoded value") Right $ toMaybe $ decodeBytes value
  when (maybe false (_ /= bytesLength bytes) size || encodeBytes bytes /= value) $ Left "Invalid encoded value"
  pure bytes

keyPair :: Effect Json
keyPair = do
  pair <- nativeKeyPair
  let result = D.json {publicKey: encodeBytes pair.publicKey, secretKey: encodeBytes pair.secretKey}
  wipe pair.secretKey
  pure result

publicKey :: String -> String
publicKey = either failValue (encodeBytes <<< nativePublicKey) <<< decode (Just 32)

randomBytes :: Int -> Effect String
randomBytes size = do
  when (size < 0 || size > 65536) $ E.throw "Invalid random length"
  encodeBytes <$> nativeRandom size

keys :: Sealing -> Either String { peer :: Bytes, secret :: Bytes }
keys sealing = do
  pk <- decode (Just 32) sealing.peer
  sk <- decode (Just 32) sealing.secret
  when (lowOrder pk sk) $ Left "Invalid peer key"
  pure {peer: pk, secret: sk}

encrypt :: Bytes -> Sealing -> Either String String
encrypt message sealing = do
  when (bytesLength message > 16000000) $ Left "Remote message is too large"
  n <- decode (Just 24) sealing.nonce
  k <- keys sealing
  pure $ encodeBytes $ sealBytes message n k.peer k.secret

decrypt :: String -> Sealing -> Either String Bytes
decrypt ciphertext sealing = do
  cipher <- decode Nothing ciphertext
  when (bytesLength cipher < 16 || bytesLength cipher > 16000016) $ Left "Invalid encrypted message"
  n <- decode (Just 24) sealing.nonce
  k <- keys sealing
  maybe (Left "Invalid encrypted message") Right $ toMaybe $ openBytes cipher n k.peer k.secret

box :: String -> Sealing -> String
box text sealing = either failValue identity $ encrypt (textBytes text) sealing

unbox :: String -> Sealing -> Maybe String
unbox ciphertext sealing = join $ toMaybe $ attemptValue \_ ->
  either (const Nothing) (toMaybe <<< bytesText) $ decrypt ciphertext sealing

perform :: String -> Json -> Effect Json
perform operation input = case operation of
  "keypair" -> keyPair
  "random" -> case toNumber (D.get "size" input) >>= I.fromNumber of
    Just size -> D.text <$> randomBytes size
    Nothing -> E.throw "Invalid random length"
  "seal" -> do
    nonce <- randomBytes 24
    plaintext <- either E.throw pure $ maybe (Left "Invalid encoded value") (decode Nothing) $ toString $ D.get "plaintext" input
    ciphertext <- either E.throw pure $ encrypt plaintext {nonce, peer: D.s "peer" input, secret: D.s "secret" input}
    pure $ D.json {sender: publicKey $ D.s "secret" input, nonce, ciphertext}
  "open" -> do
    let frame = D.get "frame" input
    when (D.s "sender" frame /= D.s "peer" input) $ E.throw "Unexpected sender"
    let sealing = {nonce: D.s "nonce" frame, peer: D.s "peer" input, secret: D.s "secret" input}
    D.text <<< encodeBytes <$> either E.throw pure (decrypt (D.s "ciphertext" frame) sealing)
  _ -> E.throw "Unsupported crypto operation"

createHost :: Effect (Effect (Promise Unit))
createHost = do
  state <- Ref.new {started: false, paused: false, socket: Nothing, reconnect: Nothing}
  let
    connect = makeAff \done -> do
      current <- Ref.read state
      active <- maybe (pure false) (map (_ < 2) <<< N.socketState) current.socket
      if current.paused || active then done $ Right unit
      else do
        environment <- N.environment
        let url = D.replace "^http" "ws" (D.s "origin" environment) <> "/api/host/crypto"
        socketRef <- Ref.new Nothing
        socket <- N.openSocket (N.SocketUrl url) (done $ Right unit)
          (\raw -> do
            sock <- Ref.read socketRef
            case sock of
              Nothing -> pure unit
              Just connection | S.length raw > 24000000 -> N.socketClose connection
              Just connection -> case jsonParser raw of
                Right job | isJust (toObject job) -> do
                  result <- E.try $ perform (D.s "operation" job) $ D.get "input" job
                  ready <- N.socketState connection
                  when (ready == 1) $ N.socketSend connection $ D.encode $ case result of
                    Right value -> D.json {id: D.get "id" job, ok: true, result: value}
                    Left _ -> D.json {id: D.get "id" job, ok: false}
                _ -> N.socketClose connection)
          (\_ -> do
            done $ Right unit
            owner <- Ref.read socketRef
            active <- _.socket <$> Ref.read state
            let owns = case owner, active of
                  Just a, Just b -> N.sameSocket a b
                  _, _ -> false
            when owns $ Ref.modify_ (_ {socket = Nothing}) state
            paused <- _.paused <$> Ref.read state
            unless paused do
              timer <- N.setTimer 1000 $ void $ fromAff connect
              Ref.modify_ (_ {reconnect = Just timer}) state)
        Ref.write (Just socket) socketRef
        Ref.modify_ (_ {socket = Just socket}) state
      pure nonCanceler
  pure $ fromAff do
    current <- liftEffect $ Ref.read state
    environment <- liftEffect N.environment
    let location = N.parseURL (N.BaseURL "") $ D.s "origin" environment
    when (not current.started && hostOrigin location == LoopbackHttp) do
      probe <- attempt $ toAffE $ N.request "/api/host/crypto" {method: "GET", body: "", headers: D.empty}
      case probe of
        Right response | D.n "status" response >= 200.0 && D.n "status" response < 300.0 && D.b "browser_crypto" (D.parse $ D.s "text" response) -> do
          liftEffect do
            Ref.modify_ (_ {started = true}) state
            void $ N.subscribe (N.EventSource "window") "pagehide" \_ -> do
              Ref.modify_ (_ {paused = true}) state
              s <- Ref.read state
              maybe (pure unit) N.clearTimer s.reconnect
              maybe (pure unit) N.socketClose s.socket
            void $ N.subscribe (N.EventSource "window") "pageshow" \_ -> do
              Ref.modify_ (_ {paused = false}) state
              void $ fromAff connect
          connect
        _ -> pure unit

main :: Effect Unit
main = do
  startHost <- createHost
  publish {keyPair, publicKey, randomBytes: \value -> case I.fromNumber value of
    Nothing -> E.throw "Invalid random length"
    Just size -> randomBytes size
    , box, unbox: \ciphertext sealing -> toNullable (unbox ciphertext sealing), perform, startHost}
