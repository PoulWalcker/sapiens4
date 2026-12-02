module BuildIcons (buildIcons) where

import Crypto (hash)
import HeadlessBrowser (configuredBrowser)
import Html (leaf, node, render)
import Types (failure)
import Control.Exception (bracket)
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
import System.Exit (ExitCode(..))
import System.FilePath
import System.Process

data Icon = Icon { svg :: FilePath, ico :: FilePath }

icons :: [Icon]
icons =
 [ Icon "app/shell/favicon.svg" "environments/windows/AppIcon.ico"
 , Icon "app/shell/favicon-dark.svg" "environments/windows/AppIconDark.ico" ]

frameSizes :: [Int]
frameSizes = [16,20,24,32,40,48,64,128,256]

buildIcons :: FilePath -> IO ()
buildIcons root = do
 browser <- configuredBrowser >>= maybe (failure 500 "Rendering icons needs Chrome, Chromium or Edge; set SAPIENS_HEADLESS_BROWSER to its path.") pure
 bracket scratch removePathForcibly $ \temporary -> forM_ icons $ \icon -> do
  copyFile (root </> svg icon) (temporary </> "icon.svg")
  frames <- mapM (renderFrame browser temporary) frameSizes
  BL.writeFile (root </> ico icon) (BB.toLazyByteString (iconFile (zip frameSizes frames)))
 digests <- forM (concatMap (\icon -> [svg icon, ico icon]) icons) $ \path ->
  (\bytes -> T.unpack (hash bytes) <> "  " <> path) <$> B.readFile (root </> path)
 writeFile (root </> "environments/windows/icons.sha256") (unlines digests)

scratch :: IO FilePath
scratch = do
 directory <- (</> "sapiens4-icons") <$> getTemporaryDirectory
 removePathForcibly directory
 createDirectory directory
 pure directory

renderFrame :: FilePath -> FilePath -> Int -> IO B.ByteString
renderFrame browser temporary size = do
 let page = temporary </> ("icon-" <> show size <> ".html")
     image = temporary </> ("icon-" <> show size <> ".png")
     side = show size <> "px"
     picture = leaf "img" [("src","icon.svg"),("width",T.pack (show size)),("height",T.pack (show size)),("style","display:block")]
 TIO.writeFile page (render [node "body" [("style","margin:0")] [picture]])
 (code, _, errors) <- readProcessWithExitCode browser
  [ "--headless=new", "--user-data-dir=" <> (temporary </> "profile"), "--no-first-run", "--no-default-browser-check"
  , "--disable-gpu", "--hide-scrollbars", "--force-device-scale-factor=1", "--default-background-color=00000000"
  , "--window-size=" <> show size <> "," <> show size, "--screenshot=" <> image, page ] ""
 when (code /= ExitSuccess) $ failure 500 (T.pack ("Browser could not render the " <> side <> " icon frame: " <> errors))
 png <- B.readFile image
 unless (pngSide png == Just size) $ failure 500 (T.pack ("Browser rendered a wrong icon frame for " <> side))
 removeFile image
 pure png

pngSide :: B.ByteString -> Maybe Int
pngSide png
 | B.take 8 png /= B.pack [137,80,78,71,13,10,26,10] = Nothing
 | width == height = Just width
 | otherwise = Nothing
 where
  word offset = foldl (\value byte -> value * 256 + fromIntegral byte) 0 (B.unpack (B.take 4 (B.drop offset png)))
  width = word 16
  height = word 20

iconFile :: [(Int, B.ByteString)] -> BB.Builder
iconFile frames = header <> mconcat (zipWith entry offsets frames) <> foldMap (BB.byteString . snd) frames
 where
  header = BB.word16LE 0 <> BB.word16LE 1 <> BB.word16LE (fromIntegral (length frames))
  start = 6 + 16 * length frames
  offsets = scanl (+) start (map (B.length . snd) frames)
  entry offset (size, png) =
   BB.word8 (fromIntegral (size `mod` 256)) <> BB.word8 (fromIntegral (size `mod` 256)) <> BB.word8 0 <> BB.word8 0
   <> BB.word16LE 1 <> BB.word16LE 32 <> BB.word32LE (fromIntegral (B.length png)) <> BB.word32LE (fromIntegral offset)
