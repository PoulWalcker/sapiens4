{-# LANGUAGE CPP #-}
module V00_02_03 (sourceVersion,targetVersion,prepare,recover,newOptions) where
import qualified Append4 as A
import qualified Append4.KV as K
import qualified Append4.Flat as F
import qualified Append4.Convert as Convert
import Control.Exception
import Control.Monad
import Data.Aeson
import System.Directory
import System.FilePath
import System.FileLock
import MigrationVersion
#ifndef mingw32_HOST_OS
import qualified System.Posix.IO as P
import qualified System.Posix.Unistd as P
#endif

sourceVersion,targetVersion :: AppVersion
sourceVersion = AppVersion "v00.02.02"
targetVersion = AppVersion "v00.02.03"

syncParent :: FilePath -> IO ()
#ifdef mingw32_HOST_OS
syncParent _ = pure ()
#else
syncParent p = bracket (P.openFd (takeDirectory p) P.ReadOnly P.defaultFileFlags) P.closeFd P.fileSynchronise
#endif

recover :: FilePath -> IO ()
recover target = do
 exists <- doesFileExist target
 previous <- doesFileExist (target<>".v00.02.02")
 when (not exists && previous) $ do
  renameFile (target<>".v00.02.02") target
  syncParent target

prepare :: A.Options -> FilePath -> IO ()
prepare options target = do
 exists <- doesFileExist target
 when exists $ do
  old <- not <$> K.isSingleStorage target
  when old $ bracket (tryLockFile (target<.>"lock") Exclusive >>= maybe (fail "Store is already open") pure) unlockFile $ \_ -> do
   version <- A.getOfflineValue target versionKey
   unless (version==Just (String (versionText sourceVersion))) (fail "Flat migration requires v00.02.02")
   let stage=target<>".v00.02.03.staging"; backup=target<>".v00.02.02"
   forM_ [stage,stage<>"-lock",stage<>".lock"] $ \p -> do
    present <- doesFileExist p
    when present (removeFile p)
   Convert.convert (newOptions options) target stage
   bracket (K.openStoreWith (newOptions options) stage) K.closeStore $ \store ->
    K.transaction store $ K.putValue store versionKey (F.TextAtom (versionText targetVersion))
   marker <- K.getOfflineValue stage versionKey
   unless (marker==Just (F.TextAtom (versionText targetVersion))) (fail "Flat migration marker verification failed")
   backed <- doesFileExist backup
   when backed (fail "A previous v00.02.02 backup already exists; originals retained")
   renameFile target backup
   syncParent target
   renameFile stage target
   syncParent target

newOptions :: A.Options -> K.Options
newOptions opts = K.Options history (A.initialMapBytes opts) (A.maximumMapBytes opts)
 where history = case A.historyPolicy opts of A.KeepHistory -> K.KeepHistory; A.CurrentOnly -> K.CurrentOnly
