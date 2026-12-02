module Sapiens.Environment where

import Prelude
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (JsonDecodeError, decodeJson)
import Data.Either (Either)
import Data.Maybe (Maybe(..))
import Foreign.Object (Object)
import Sapiens.Data as D

type Environment =
  { origin :: String, href :: String, path :: String, hash :: String, search :: String
  , contentType :: String, body :: Object String, userAgent :: String, platform :: String
  , touchPoints :: Number, installed :: Boolean, dark :: Boolean, touch :: Boolean
  , width :: Number, height :: Number, orientation :: Maybe String
  , viewportHeight :: Number, viewportScale :: Number, hidden :: Boolean
  , secure :: Boolean, native :: Boolean, online :: Boolean
  }

decode :: Json -> Either JsonDecodeError Environment
decode = decodeJson

data Device = IPad | IPhone | AndroidDevice | WindowsPC | Mac | LinuxDevice | OtherDevice

device :: Environment -> Device
device env = classify env.userAgent
  where
  classify ua
    | D.matches "iPad" ua || (D.matches "Macintosh" ua && env.touchPoints > 1.0) = IPad
    | D.matches "iPhone" ua = IPhone
    | D.matches "Android" ua = AndroidDevice
    | D.matches "Windows" ua = WindowsPC
    | D.matches "Macintosh" ua = Mac
    | D.matches "Linux" ua = LinuxDevice
    | otherwise = OtherDevice

deviceName :: Device -> String
deviceName value = case value of
  IPad -> "iPad"
  IPhone -> "iPhone"
  AndroidDevice -> "Android device"
  WindowsPC -> "Windows PC"
  Mac -> "Mac"
  LinuxDevice -> "Linux device"
  OtherDevice -> "Remote device"

data Os = IPadOS | IOS | AndroidOS | WindowsOS | MacOS | LinuxOS

deviceOs :: Device -> Maybe Os
deviceOs value = case value of
  IPad -> Just IPadOS
  IPhone -> Just IOS
  AndroidDevice -> Just AndroidOS
  WindowsPC -> Just WindowsOS
  Mac -> Just MacOS
  LinuxDevice -> Just LinuxOS
  OtherDevice -> Nothing

osName :: Os -> String
osName value = case value of
  IPadOS -> "iPadOS"
  IOS -> "iOS"
  AndroidOS -> "Android"
  WindowsOS -> "Windows"
  MacOS -> "macOS"
  LinuxOS -> "Linux"

deviceFamily :: Environment -> Device -> String
deviceFamily env value =
  let phone = D.matches "iPhone|Android.*Mobile" env.userAgent
  in case value, deviceOs value of
    _, Nothing -> "unknown"
    IPad, _ -> "tablet"
    AndroidDevice, _ | not phone -> "tablet"
    _, _ | phone -> "phone"
    _, _ -> "desktop"

clientDetails :: Environment -> { name :: String, family :: String, os :: Maybe String, version :: String }
clientDetails env =
  let ua = env.userAgent
      kind = device env
      pattern = "(?:CPU (?:iPhone )?OS|iPhone OS|Android|Windows NT|Mac OS X) ([0-9_.]+)"
  in {name: deviceName kind, os: osName <$> deviceOs kind, family: deviceFamily env kind
     ,version:if D.matches pattern ua then D.replace "_" "." (D.replace ("^.*?" <> pattern <> ".*$") "$1" ua) else ""}
