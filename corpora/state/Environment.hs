module Environment
 ( nativeOS, readNativeDevice
 , EnvironmentId(..), EnvironmentRecord(..), deviceKey, sameDevice ) where

import Control.Exception
import Data.Aeson
import Crypto.Hash.SHA256 (hmac)
import qualified Data.ByteString as B
import Data.Char (isHexDigit)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import Numeric (showHex)
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.Info (os)
import System.Process
import qualified Clock
import TelemetryModel

nativeOS :: ClientOS
nativeOS = case os of
 "darwin" -> MacOS
 "mingw32" -> Windows
 "linux" -> Linux
 _ -> UnknownOS

newtype EnvironmentId = EnvironmentId Text deriving (Eq, Show)
instance ToJSON EnvironmentId where
 toJSON (EnvironmentId key) = String key
instance FromJSON EnvironmentId where
 parseJSON = withText "Environment ID" (pure . EnvironmentId)

data EnvironmentRecord = EnvironmentRecord { environmentId :: EnvironmentId, environmentDevice :: Maybe Text } deriving (Eq, Show)
instance ToJSON EnvironmentRecord where
 toJSON record = object ["id" .= environmentId record, "device" .= environmentDevice record]
instance FromJSON EnvironmentRecord where
 parseJSON = withObject "Environment" (\o -> EnvironmentRecord <$> o .: "id" <*> o .:? "device")

deviceKey :: DeviceIdentity -> Text
deviceKey (DeviceIdentity _ key) = key

sameDevice :: Maybe Text -> EnvironmentRecord -> Bool
sameDevice current record = case (current, environmentDevice record) of
 (Just now, Just saved) -> now == saved
 (Just _, Nothing) -> True
 (Nothing, _) -> True

deviceNamespace :: B.ByteString
deviceNamespace = "sapiens4.telemetry.device.v1:"

deriveDevice :: DeviceSource -> Text -> Maybe DeviceIdentity
deriveDevice source input = do
 normalized <- if source==LinuxMachineID then Just (T.toLower (T.strip input))
  else T.filter (/='-') . UUID.toText <$> UUID.fromText (T.strip input)
 let wellFormed = T.length normalized==32 && T.all isHexDigit normalized
     placeholder = T.all (=='0') normalized || T.all (=='f') normalized
 if not wellFormed || placeholder then Nothing
 else let digest = hmac (TE.encodeUtf8 normalized) (deviceNamespace<>TE.encodeUtf8 (deviceSourceName source))
          hex byte = let value=showHex byte "" in if length value==1 then '0':value else value
      in Just (DeviceIdentity source (T.pack (concatMap hex (B.unpack digest))))

nativeLookupTimeout :: Clock.Duration
nativeLookupTimeout = Clock.seconds 2

powershellModulePath :: String
powershellModulePath = "PSModulePath"

readNativeDevice :: Clock.Clock -> IO (Maybe DeviceIdentity)
readNativeDevice clock = do
 result <- Clock.within clock nativeLookupTimeout (lookupDevice `catch` \(_::IOException) -> pure Nothing)
 pure (result >>= id)
 where
 command binary arguments = do
  environment <- filter ((/=powershellModulePath) . fst) <$> getEnvironment
  (status,output,_) <- readCreateProcessWithExitCode (proc binary arguments)
   {env=Just environment,use_process_jobs=True,detach_console=nativeOS==Windows} ""
  pure (if status==ExitSuccess then Just (T.strip (T.pack output)) else Nothing)
 lookupDevice = case nativeOS of
  MacOS -> do
   output <- command "/usr/sbin/ioreg" ["-rd1","-c","IOPlatformExpertDevice"]
   let extract line = case T.splitOn "\"" line of
        _:"IOPlatformUUID":_:value:_ -> Just value
        _ -> Nothing
   pure (output >>= listToMaybe . mapMaybe extract . T.lines >>= deriveDevice MacPlatformUUID)
  Windows -> do
   let query = "$ErrorActionPreference='Stop'; (Get-CimInstance -ClassName Win32_ComputerSystemProduct -Property UUID).UUID"
   output <- command "powershell.exe" ["-NoProfile","-NonInteractive","-Command",query]
   pure (output >>= deriveDevice WindowsSMBIOSUUID)
  Linux -> either (const Nothing) (deriveDevice LinuxMachineID) . TE.decodeUtf8' <$> B.readFile "/etc/machine-id"
  _ -> pure Nothing
