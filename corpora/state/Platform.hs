module Platform (ClientOS(..), nativeOS) where
import System.Info (os)

data ClientOS = Windows | MacOS | Linux | Android | IOS | IPadOS | UnknownOS deriving (Eq, Show, Enum, Bounded)

nativeOS :: ClientOS
nativeOS = case os of
 "darwin" -> MacOS
 "mingw32" -> Windows
 "linux" -> Linux
 _ -> UnknownOS
