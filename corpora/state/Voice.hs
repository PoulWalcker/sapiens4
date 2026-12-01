{-# LANGUAGE OverloadedStrings #-}
module Voice
 ( Pcm, pcmBytes, pcmFromWav, wavFromPcm
 , Progress(..), Cut(..), PiecePlan(..), startProgress, planPiece
 , receivePiece, cancelRecording, retryTranscription, draftable
 , recoverVoice, startTranscriber, busyVoice
 ) where

import Admission (admissionOpen, withAdmission)
import Control.Concurrent (MVar, newMVar, modifyMVar_, withMVar, swapMVar)
import Control.Concurrent.Async (asyncWithUnmask, cancel, AsyncCancelled(..))
import Control.Exception (IOException, SomeException, SomeAsyncException, fromException, try, tryJust, throwIO, finally, mask_)
import Control.Monad
import Data.Aeson hiding (pairs)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isHexDigit)
import Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Network.HTTP.Client as H
import qualified Network.Socket as Socket
import Network.HTTP.Client.MultipartFormData (formDataBody, partBS, partFileSource)
import Network.HTTP.Types.Status (statusCode)
import System.Directory
import System.Environment (lookupEnv)
import System.FilePath
import System.IO (hPutStrLn, stderr)
import qualified AppStorage as A
import qualified Clock
import Endpoints (Endpoints(..), readEndpoints)
import Types
import qualified Store as DB

sampleRate, bytesPerSecond, pieceLimit, messageLimit, minimumTail, maxParts :: Int
sampleRate = 16000
bytesPerSecond = sampleRate * 2
pieceLimit = 5 * bytesPerSecond
messageLimit = 60 * bytesPerSecond
minimumTail = bytesPerSecond `div` 2
maxParts = 60

newtype Pcm = Pcm BS.ByteString

pcmBytes :: Pcm -> BS.ByteString
pcmBytes (Pcm bytes) = bytes

pcmFromWav :: BS.ByteString -> Either Text Pcm
pcmFromWav wav
 | BS.length wav < 44 || tag 0 /= "RIFF" || tag 8 /= "WAVE" || tag 12 /= "fmt " = Left "Voice audio must be a WAV file"
 | word16 20 /= 1 || word16 22 /= 1 || word32 24 /= sampleRate || word16 34 /= 16 = Left "Voice audio must be 16 kHz mono 16-bit PCM"
 | tag 36 /= "data" || word32 40 /= BS.length body = Left "Voice audio is incomplete"
 | BS.null body || odd (BS.length body) || BS.length body > pieceLimit = Left "Voice pieces must hold up to 5 seconds of audio"
 | otherwise = Right (Pcm body)
 where
 body = BS.drop 44 wav
 tag i = BS.take 4 (BS.drop i wav)
 byte i = fromIntegral (BS.index wav i) :: Int
 word16 i = byte i + 256 * byte (i + 1)
 word32 i = word16 i + 65536 * word16 (i + 2)

wavFromPcm :: BS.ByteString -> BS.ByteString
wavFromPcm pcm = BL.toStrict $ BB.toLazyByteString $ mconcat
 [ BB.byteString "RIFF", w32 (36 + size), BB.byteString "WAVEfmt ", w32 16, w16 1, w16 1
 , w32 sampleRate, w32 bytesPerSecond, w16 2, w16 16, BB.byteString "data", w32 size, BB.byteString pcm ]
 where
 size = BS.length pcm
 w32, w16 :: Int -> BB.Builder
 w32 = BB.word32LE . fromIntegral
 w16 = BB.word16LE . fromIntegral

data Progress = Progress { nextPiece :: Int, nextPart :: Int, buffered :: Int, finished :: Bool } deriving (Eq, Show)

instance FromJSON Progress where
 parseJSON = withObject "voice progress" $ \o ->
  Progress <$> o .: "next_piece" <*> o .: "next_part" <*> o .: "buffered" <*> o .: "finished"

startProgress :: Progress
startProgress = Progress 0 0 0 False

data Cut = Cut { cutPart :: Int, cutBytes :: Int } deriving (Eq, Show)

data PiecePlan = DuplicatePiece | AppendPiece Progress [Cut] deriving (Eq, Show)

planPiece :: Progress -> Int -> Bool -> Int -> Either Text PiecePlan
planPiece progress index final size
 | index < nextPiece progress = Right DuplicatePiece
 | finished progress = Left "This recording is already finished"
 | index > nextPiece progress = Left "Voice piece arrived out of order; resend from the missing piece"
 | nextPart progress + length cuts > maxParts = Left "Recordings are limited to 60 minutes"
 | otherwise = Right (AppendPiece (Progress (index + 1) (nextPart progress + length cuts) remaining final) cuts)
 where
 total = buffered progress + size
 whole = total `div` messageLimit
 rest = total `mod` messageLimit
 cuts = [Cut (nextPart progress + k) messageLimit | k <- [0 .. whole - 1]]
     ++ [Cut (nextPart progress + whole) rest | final, rest >= minimumTail]
 remaining = if final then 0 else rest

receivePiece :: Service -> Text -> Value -> IO Value
receivePiece s a d = do
 let recording = at d "recording"
     final = get d "final" == Bool True
 validRecording recording
 index <- case get d "index" of
  Number n | n >= 0 && n <= 100000 && n == fromIntegral (round n :: Int) -> pure (round n)
  _ -> failure 400 "Voice piece index must be a whole number"
 require (case get d "data" of String t -> T.length t <= 300000; _ -> False) 413 "Voice pieces must be 5 seconds or shorter"
 wav <- either (const (failure 400 "Invalid voice data")) pure (B64.decode (TE.encodeUtf8 (at d "data")))
 pcm <- either (failure 400) pure (pcmFromWav wav)
 let dir = recordingDir s a recording
 createDirectoryIfMissing True dir
 progress <- readProgress s (VoiceRecording a recording)
 case planPiece progress index final (BS.length (pcmBytes pcm)) of
  Left problem -> failure 409 problem
  Right DuplicatePiece -> do
   notePiece s (VoiceRecording a recording) (finished progress)
   reply recording True . filter (createdBy index) <$> recordingParts s a recording
  Right (AppendPiece next cuts) -> do
   waiting <- readIfPresent (bufferFile dir (nextPiece progress))
   when (BS.length waiting < buffered progress) $ failure 500 "Voice recording state is damaged"
   let audio = BS.take (buffered progress) waiting <> pcmBytes pcm
   saved <- recordingParts s a recording
   (rows, leftover) <- foldM (saveCut s a recording index saved) ([], audio) cuts
   atomicBytes (bufferFile dir (nextPiece next)) (BL.fromStrict leftover)
   mask_ $ do
    saveValue s (progressKey (VoiceRecording a recording)) (progressJSON next)
    notePiece s (VoiceRecording a recording) (finished next)
   afterCommit s $ do
    removeIfPresent (bufferFile dir (nextPiece progress))
    when (finished next) $ removeIfPresent (bufferFile dir (nextPiece next))
   pure (reply recording False (filter draftable (reverse rows)))
 where
 reply recording duplicate rows = obj [("recording",str recording),("duplicate",Bool duplicate),("messages",arr rows)]
 createdBy i v = draftable v && get v "piece" == num i

saveCut :: Service -> Text -> Text -> Int -> [Value] -> ([Value], BS.ByteString) -> Cut -> IO ([Value], BS.ByteString)
saveCut s a recording piece saved (rows, audio) cut = do
 let (part, rest) = BS.splitAt (cutBytes cut) audio
 case filter (\v -> get v "part" == num (cutPart cut)) saved of
  existing : _ -> pure (existing : rows, rest)
  [] -> do
   let name = "voice-" <> T.pack (show (cutPart cut + 1)) <> ".wav"
   i <- newId
   let path = serviceRoot s </> "uploads" </> T.unpack a </> T.unpack i </> T.unpack name
   atomicBytes path (BL.fromStrict (wavFromPcm part))
   let row = obj [("id",str i),("agent",str a),("kind",str "voice"),("name",str name),("value",str (T.pack path))
                 ,("size",num (BS.length part + 44)),("recording",str recording),("part",num (cutPart cut)),("piece",num piece)
                 ,("duration_ms",num (BS.length part * 1000 `div` bytesPerSecond)),("transcript_status",str "pending")]
   DB.saveAttachment s row
   pure (row : rows, rest)

recordingParts :: Service -> Text -> Text -> IO [Value]
recordingParts s a recording = filter (\v -> at v "kind" == "voice" && at v "recording" == recording) <$> DB.attachments s a

draftable :: Value -> Bool
draftable v = get v "sent" /= Bool True && get v "cancelled" /= Bool True

validRecording :: Text -> IO ()
validRecording recording = require (T.length recording == 36 && T.all (\c -> isHexDigit c || c == '-') recording) 400 "Invalid voice recording id"

recordingDir :: Service -> Text -> Text -> FilePath
recordingDir s a recording = serviceRoot s </> "uploads" </> T.unpack a </> "voice" </> T.unpack recording

cancelRecording :: Service -> Text -> Text -> IO Value
cancelRecording s a recording = do
 validRecording recording
 let dir = recordingDir s a recording
 createDirectoryIfMissing True dir
 mask_ $ do
  saveValue s (progressKey (VoiceRecording a recording)) (put "cancelled" (Bool True) (progressJSON startProgress { finished = True }))
  notePiece s (VoiceRecording a recording) True
 buffers <- filter (\name -> takeExtension name == ".pcm") <$> listDirectory dir
 parts <- recordingParts s a recording
 let drafts=filter draftable parts
 forM_ drafts $ \row -> DB.updateAttachment s (put "cancelled" (Bool True) row)
 DB.dropDrafts s a drafts
 afterCommit s $ do
  forM_ buffers (removeIfPresent . (dir </>))
  forM_ (filter (not . boolean . (`get` "sent")) parts) $ \row -> do
   let audio = T.unpack (at row "value")
   removeIfPresent audio
   removeIfEmpty (takeDirectory audio)
 pure (obj [("recording",str recording),("cancelled",arr (map (`get` "id") drafts))])

retryTranscription :: Service -> Text -> Text -> IO Value
retryTranscription s a i = do
 row <- maybe (failure 404 "Unknown voice message") pure . findId i =<< DB.attachments s a
 require (at row "kind" == "voice" && draftable row) 404 "Unknown voice message"
 require (at row "transcript_status" == "failed") 409 "Only a failed transcription can be retried"
 let retried = remove ["transcript_error"] (put "transcript_status" (str "pending") row)
 DB.updateAttachment s retried
 pure retried

bufferFile :: FilePath -> Int -> FilePath
bufferFile dir piece = dir </> ("buffer-" <> show piece <> ".pcm")

progressJSON :: Progress -> Value
progressJSON p = obj [("next_piece",num (nextPiece p)),("next_part",num (nextPart p)),("buffered",num (buffered p)),("finished",Bool (finished p))]

data VoiceRecording = VoiceRecording Text Text

progressKey :: VoiceRecording -> Text
progressKey (VoiceRecording owner recording) = "voice/"<>owner<>"/"<>recording
readProgress :: Service -> VoiceRecording -> IO Progress
readProgress s (VoiceRecording owner recording) = do
 p <- loadValue s (progressKey (VoiceRecording owner recording)) (progressJSON startProgress) >>= decodeValue 500
 let positions = nextPiece p>=0 && nextPart p>=0 && nextPart p<=maxParts
     buffer = buffered p>=0 && buffered p<messageLimit && even (buffered p)
     closed = not (finished p) || buffered p==0
 require (positions && buffer && closed) 500 "Voice recording state is damaged"
 pure p

recoverVoice :: Service -> IO ()
recoverVoice s = do
 saved <- A.recordsAt 2 (serviceStore s) "voice/"
 forM_ [(owner,recording) | (key,v)<-saved,boolean (get v "cancelled"),["voice",owner,recording]<-[T.splitOn "/" key]] $ \(owner,recording) ->
  void (cancelRecording s owner recording)

readIfPresent :: FilePath -> IO BS.ByteString
readIfPresent path = doesFileExist path >>= \exists -> if exists then BS.readFile path else pure BS.empty

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = doesFileExist path >>= \exists -> when exists (removeFile path)

removeIfEmpty :: FilePath -> IO ()
removeIfEmpty dir = doesDirectoryExist dir >>= \exists -> when exists (listDirectory dir >>= \entries -> when (null entries) (removeDirectory dir))

startTranscriber :: Service -> IO (IO ())
startTranscriber s = mask_ $ do
 gate <- newMVar (Just [])
 let register socket = modifyMVar_ gate $ \active -> case active of
      Nothing -> throwIO AsyncCancelled
      Just sockets -> pure (Just (socket:sockets))
 manager <- H.newManager H.defaultManagerSettings
  { H.managerResponseTimeout = H.responseTimeoutMicro 300000000
  , H.managerIdleConnectionCount = 0
  , H.managerRawConnection = H.rawConnectionModifySocket register
  }
 base <- lookupEnv "SAPIENS_WHISPER_URL" >>= maybe (whisperOrigin <$> readEndpoints) pure
 worker <- Clock.subscribe (serviceClock s) $ \_ -> do
  outcome <- tryTranscription (admissionOpen (serviceAdmission s) >>= \open -> if open then transcribeNext s gate manager base else pure False)
   `finally` modifyMVar_ gate (pure . fmap (const []))
  case outcome of
   Left problem -> hPutStrLn stderr ("Voice transcription failed: "<>take 500 (show problem))
   Right _ -> pure ()
 pure $ mask_ $ do
  sockets <- swapMVar gate Nothing
  forM_ sockets $ mapM_ $ \socket -> do
   void (try (Socket.shutdown socket Socket.ShutdownBoth) :: IO (Either IOException ()))
   Socket.close socket
  cancel worker

tryTranscription :: IO a -> IO (Either SomeException a)
tryTranscription = tryJust $ \problem -> case fromException problem :: Maybe SomeAsyncException of
 Just _ -> Nothing
 Nothing -> Just problem

transcribeNext :: Service -> MVar (Maybe [Socket.Socket]) -> H.Manager -> String -> IO Bool
transcribeNext s gate manager base = do
 pending <- locked s (DB.pendingVoices s)
 case pending of
  [] -> pure False
  row : _ -> do
   result <- tryTranscription (whisper manager base (T.unpack (at row "value")))
   case result of
    Left problem | unreachable problem -> pure False
    _ -> do
     let outcome = case result of
          Right text -> obj [("transcript",str text),("transcript_status",str "done")]
          Left problem -> obj [("transcript_status",str "failed"),("transcript_error",str (T.pack (take 300 (show problem))))]
     saved <- withAdmission (serviceAdmission s) True $ withMVar gate $ \active -> forM_ active $ \_ -> locked s $ do
       current <- filter (\fresh -> get fresh "id" == get row "id" && draftable fresh) <$> DB.attachments s (at row "agent")
       forM_ current $ \fresh -> DB.updateAttachment s (merge fresh outcome)
     pure (saved == Just ())
 where
 unreachable problem = case fromException problem of
  Just (H.HttpExceptionRequest _ (H.ConnectionFailure _)) -> True
  _ -> False

vocabulary :: BS.ByteString
vocabulary = "Sapiens4, Sapi, Sapis, ChiefSapi, CORPORA, corpora, Remote Control, relay, Utana, sapiens4.ai, Whisper, Haskell, PureScript."

whisper :: H.Manager -> String -> FilePath -> IO Text
whisper manager base path = do
 request <- H.parseRequest (base <> "/inference")
 upload <- formDataBody [partBS "response_format" "json", partBS "temperature" "0.0", partBS "prompt" vocabulary, partFileSource "file" path] request
 response <- H.httpLbs upload manager
 let status = statusCode (H.responseStatus response)
 when (status /= 200) $ failure 502 ("Whisper answered HTTP " <> T.pack (show status))
 case decode (H.responseBody response) of
  Just value | String raw <- get value "text" -> pure (T.unwords (T.words raw))
  _ -> failure 502 "Whisper returned no text"

recentPieces :: Word64 -> M.Map (Text,Text) Word64 -> M.Map (Text,Text) Word64
recentPieces now = M.filter (\lastPiece -> now - lastPiece < 60 * 1000000000)

notePiece :: Service -> VoiceRecording -> Bool -> IO ()
notePiece s (VoiceRecording owner recording) closed = do
 now <- getMonotonicTimeNSec
 atomicModifyIORef' (serviceVoicePieces s) $ \pieces ->
  let key = (owner,recording)
      live = recentPieces now pieces
  in (if closed then M.delete key live else M.insert key now live, ())

busyVoice :: Service -> IO Bool
busyVoice s = do
 now <- getMonotonicTimeNSec
 atomicModifyIORef' (serviceVoicePieces s) $ \pieces ->
  let live = recentPieces now pieces
  in (live, not (M.null live))
