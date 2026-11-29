module Sapiens.BrowserDatabase where

import Prelude
import Control.Promise (Promise, fromAff)
import Data.Argonaut.Core (Json)
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (bracket, effectCanceler, makeAff)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Sapiens.Data as D

foreign import data Database :: Type
type Location = { name :: String, version :: Int, stores :: Array String }

type Transaction = { mode :: String, store :: String, operation :: String, args :: Array Json }

data Operation = Get String | GetAll | Put String Json | Delete String

foreign import openDatabase :: Location -> (String -> Effect Unit) -> (Database -> Effect Unit) -> Effect (Effect Unit)
foreign import closeDatabase :: Database -> Effect Unit
foreign import transact :: Database -> Transaction -> (String -> Effect Unit) -> (Json -> Effect Unit) -> Effect (Effect Unit)

transaction :: String -> Operation -> Transaction
transaction store operation = case operation of
  Get key -> {mode: "readonly", store, operation: "get", args: [D.text key]}
  GetAll -> {mode: "readonly", store, operation: "getAll", args: []}
  Put key value -> {mode: "readwrite", store, operation: "put", args: [value, D.text key]}
  Delete key -> {mode: "readwrite", store, operation: "delete", args: [D.text key]}

database :: Location -> String -> Operation -> Effect (Promise Json)
database location store operation = fromAff do
  let failure message = error $ case message of
        "blocked" -> "Close other tabs and try again."
        "abort" -> "Device storage failed."
        _ -> message
      request = transaction store operation
  bracket
    (makeAff \done -> effectCanceler <$> openDatabase location (done <<< Left <<< failure) (done <<< Right))
    (liftEffect <<< closeDatabase)
    (\connection -> makeAff \done -> effectCanceler <$> transact connection request (done <<< Left <<< failure) (done <<< Right))

