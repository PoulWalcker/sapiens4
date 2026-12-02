module BuildUI where

import Types
import Crypto (hash)
import Control.Monad
import Data.Aeson hiding (pairs)
import qualified Data.ByteString as B
import Data.List
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment
import System.FilePath
import System.Info
import System.Process

filesUnder :: FilePath -> IO [FilePath]
filesUnder root = do
 entries <- listDirectory root
 concat <$> mapM (\entry -> let p=root</>entry in doesDirectoryExist p >>= \d -> if d then filesUnder p else pure [p]) entries
buildUI :: FilePath -> IO ()
buildUI root = do
 let libs=root</>"build/dependencies"
     work=root</>"build/purescript"
     output=root</>".build/web"
     stamp=output</>"source.sha256"
 source <- filter ((`elem` [".purs",".js"]).takeExtension) <$> filesUnder (root</>"app")
 let inputs = sort source ++ [work</>"spago.yaml",work</>"spago.lock",libs</>"package.json",root</>"build/BuildUI.hs"]
 raw <- B.concat <$> mapM (\p -> (TE.encodeUtf8 (T.pack (makeRelative root p)) <>) <$> B.readFile p) inputs
 let fingerprint=hash raw
 saved <- doesFileExist stamp >>= \exists -> if exists then readText stamp else pure ""
 let bundles = ["app.js","sw.js","guest.js","remote-vendor.js","remote-crypto.js","voice-worklet.js","theme.js","setup.js","preferences.js","host-crypto.js"]
 present <- and <$> mapM (doesFileExist . (output</>)) bundles
 unless (saved==fingerprint && present) $ do
  version <- readProcess "node" ["--version"] ""
  let components = map (reads . T.unpack) (T.splitOn "." (T.drop 1 (T.strip (T.pack version)))) :: [[(Int,String)]]
  require (case components of [(major,"")]:[(minor,"")]:_ -> (major,minor)>=(22,5); _ -> False) 500 "Building the UI requires Node.js 22.5 or newer on PATH."
  path <- getEnv "PATH"
  setEnv "PATH" (if os=="mingw32" then path else (libs</>"node_modules/.bin")++[searchPathSeparator]++path)
  setEnv "XDG_CACHE_HOME" (libs</>".cache")
  setEnv "npm_config_cache" (libs</>".cache/npm")
  when (os=="mingw32") (setEnv "LOCALAPPDATA" (libs</>".cache"))
  installed <- doesFileExist (libs</>"node_modules/.bin/purs")
  unless installed (withCurrentDirectory libs (tool "npm" ["install","--package-lock=false","--include=dev"]))
  when (os=="mingw32") $ do
   let bin=libs</>".cache/bin"
   createDirectoryIfMissing True bin
   copyFile (libs</>"node_modules/purescript/purs.bin") (bin</>"purs.exe")
   current <- getEnv "PATH"
   setEnv "PATH" (bin++[searchPathSeparator]++current)
   runtime <- lookupEnv "GHCRTS"
   setEnv "GHCRTS" (maybe "" (<> " ") runtime <> "-N1")
  let vendor=libs</>".cache/remote-vendor.entry.js"
  createDirectoryIfMissing True (takeDirectory vendor)
  writeFile vendor "export {default as nacl} from 'tweetnacl'; export {default as jsQR} from 'jsqr'; export {default as QRCode} from 'qrcode';\n"
  tool "esbuild" [vendor,"--bundle","--platform=browser","--format=iife","--global-name=RemoteVendor","--minify",
    "--legal-comments=eof","--outfile="<>output</>"remote-vendor.js"]
  removeFile vendor
  withCurrentDirectory work $ do
   tool "spago" ["install","--quiet"]
   sourceJSON <- readTool "spago" ["sources","--json","--quiet"]
   sources <- either (failure 500 . T.pack) pure (eitherDecodeStrict (TE.encodeUtf8 (T.pack sourceJSON)))
   createDirectoryIfMissing True output
   tool "purs" (["compile"] ++ (sources::[String]) ++ [root</>"app/**/*.purs","--output",output</>"modules"])
  let bundles =
        [ ("Sapiens.Main","app.js"), ("Sapiens.ServiceWorker","sw.js"), ("Sapiens.Guest","guest.js")
        , ("Sapiens.BrowserCrypto","remote-crypto.js"), ("Sapiens.VoiceWorklet","voice-worklet.js")
        , ("Sapiens.Theme","theme.js"), ("Sapiens.Setup","setup.js"), ("Sapiens.ClientPreferences","preferences.js")
        , ("Sapiens.HostCrypto","host-crypto.js") ]
  forM_ bundles $ \(modName,filename) -> do
   let entry=output</>filename<>".entry.js"
   writeFile entry ("import {main} from \"./modules/"<>modName<>"/index.js\";main();\n")
   tool "esbuild" [entry,"--bundle","--minify","--format=iife","--target=es2020","--legal-comments=none","--outfile="<>output</>filename]
   removeFile entry
  writeText stamp fingerprint
 where
 tool name args = command name args >>= \(program,arguments) -> callProcess program arguments
 readTool name args = command name args >>= \(program,arguments) -> readProcess program arguments ""
 command name args
  | os=="mingw32", Just entry <- lookup name [("spago","spago/bin/bundle.js"),("esbuild","esbuild/bin/esbuild")] =
     pure ("node",(root</>"build/dependencies/node_modules"</>entry):args)
  | os=="mingw32", "npm" <- name = do
     script <- findExecutable (name<>".cmd") >>= maybe (ioError $ userError $ "Missing build tool: "<>name) pure
     pure ("cmd.exe",["/d","/c",script]++args)
  | otherwise = pure (name,args)
