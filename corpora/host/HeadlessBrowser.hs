module HeadlessBrowser (startHeadlessBrowser, configuredBrowser) where

import Platform (ClientOS(..), nativeOS)
import BrowserCrypto (BrowserCrypto, awaitBrowser, awaitNoBrowser)
import Onboarding (withOwnedProcess)
import Control.Concurrent.Async (asyncWithUnmask, cancel, race)
import Control.Exception
import Control.Monad
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import System.Directory
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Info (os)
import System.IO (IOMode(WriteMode), hPutStrLn, stderr, withFile)
import System.Process

data BrowserSetting = Disabled | Configured FilePath | Discover

data BrowserRun = Connected | NeverConnected

browserSetting :: Maybe String -> BrowserSetting
browserSetting = maybe Discover fromValue
 where
  fromValue value
   | null value = Discover
   | otherwise = fromMaybe (Configured value) (lookup value keywords)
  keywords = [("off", Disabled)]

configuredBrowser :: IO (Maybe FilePath)
configuredBrowser = lookupEnv "SAPIENS_HEADLESS_BROWSER" >>= findBrowser . browserSetting

startHeadlessBrowser :: BrowserCrypto -> Int -> IO (IO ())
startHeadlessBrowser crypto port = do
 setting <- browserSetting <$> lookupEnv "SAPIENS_HEADLESS_BROWSER"
 found <- findBrowser setting
 case (setting,found) of
  (Disabled,_) -> pure (pure ())
  (_,Nothing) -> do
   hPutStrLn stderr "Remote control in headless mode needs Chrome, Chromium or Edge; set SAPIENS_HEADLESS_BROWSER to its path."
   pure (pure ())
  (_,Just browser) -> do
   temporary <- getTemporaryDirectory
   let profile = temporary </> ("sapiens4-headless-browser-" <> show port)
   worker <- asyncWithUnmask $ \unmask -> unmask (supervise crypto browser profile port restartLimit)
   pure (cancel worker `finally` removeProfile profile)

findBrowser :: BrowserSetting -> IO (Maybe FilePath)
findBrowser setting = case setting of
 Disabled -> pure Nothing
 Configured path -> pure (Just path)
 Discover -> listToMaybe <$> (browserCandidates >>= filterM doesFileExist)

browserCandidates :: IO [FilePath]
browserCandidates = case os of
 "darwin" -> pure
  [ "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
  , "/Applications/Chromium.app/Contents/MacOS/Chromium"
  , "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge" ]
 "mingw32" -> do
  programs <- fromMaybe "C:\\Program Files" <$> lookupEnv "PROGRAMFILES"
  programsX86 <- fromMaybe "C:\\Program Files (x86)" <$> lookupEnv "PROGRAMFILES(X86)"
  pure
   [ programs </> "Google" </> "Chrome" </> "Application" </> "chrome.exe"
   , programsX86 </> "Google" </> "Chrome" </> "Application" </> "chrome.exe"
   , programsX86 </> "Microsoft" </> "Edge" </> "Application" </> "msedge.exe"
   , programs </> "Microsoft" </> "Edge" </> "Application" </> "msedge.exe" ]
 _ -> catMaybes <$> mapM findExecutable
  ["google-chrome", "google-chrome-stable", "chromium", "chromium-browser", "microsoft-edge"]

browserArgs :: FilePath -> Int -> [String]
browserArgs profile port =
 [ "--headless=new", "--user-data-dir=" <> profile, "--no-first-run", "--no-default-browser-check"
 , "--disable-extensions", "--disable-background-networking", "--disable-sync", "--disable-component-update"
 , "--disable-default-apps", "--mute-audio", "--disable-gpu", "--renderer-process-limit=1"
 , "http://127.0.0.1:" <> show port <> "/host-crypto.html" ]

restartLimit :: Int
restartLimit = 3

supervise :: BrowserCrypto -> FilePath -> FilePath -> Int -> Int -> IO ()
supervise crypto browser profile port remaining
 | remaining <= 0 = do
    output <- browserOutput profile
    hPutStrLn stderr ("The headless browser for remote control keeps stopping; remote control is unavailable." <> output)
 | otherwise = do
    run <- runBrowser crypto browser profile port
    supervise crypto browser profile port $ case run of
     Connected -> restartLimit
     NeverConnected -> remaining - 1

runBrowser :: BrowserCrypto -> FilePath -> FilePath -> Int -> IO BrowserRun
runBrowser crypto browser profile port = do
 createDirectoryIfMissing True profile
 outcome <- try $ withFile (browserLog profile) WriteMode $ \output -> do
  let command = (browserCommand browser (browserArgs profile port)) {std_in=NoStream,std_out=UseHandle output,std_err=UseHandle output}
  withOwnedProcess command $ \(_,_,_,process) -> do
   first <- race (waitForProcess process) (awaitBrowser crypto)
   case first of
    Left _ -> pure NeverConnected
    Right () -> race (waitForProcess process) (awaitNoBrowser crypto) >> pure Connected
 case outcome of
  Left (failure :: IOException) -> do
   hPutStrLn stderr ("The headless browser for remote control did not start: " <> show failure)
   pure NeverConnected
  Right run -> pure run

browserCommand :: FilePath -> [String] -> CreateProcess
browserCommand browser args
 | nativeOS == Windows = proc browser args
 | otherwise = proc "/bin/sh" (["-c", stopWithHost, browser] <> args)

stopWithHost :: String
stopWithHost = unwords
 [ "host=$PPID; \"$0\" \"$@\" & browser=$!;"
 , "(while kill -0 \"$host\" 2>/dev/null; do sleep 1; done; kill \"$browser\" 2>/dev/null) & watcher=$!;"
 , "wait \"$browser\"; status=$?; kill \"$watcher\" 2>/dev/null; exit \"$status\"" ]

browserLog :: FilePath -> FilePath
browserLog profile = profile </> "sapiens4-browser.log"

browserOutput :: FilePath -> IO String
browserOutput profile = (do
 contents <- readFile (browserLog profile)
 let recent = drop (length (lines contents) - 5) (lines contents)
 pure (if null recent then "" else '\n' : unlines recent)) `catch` \(_ :: IOException) -> pure ""

removeProfile :: FilePath -> IO ()
removeProfile profile = removePathForcibly profile `catch` \(_ :: IOException) -> pure ()
