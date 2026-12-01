module NoteTemplate (Owner(..), renderMemo, escape) where
import Data.Aeson (encode, Value(String))
import qualified Data.ByteString.Lazy as L
import qualified Data.Text.Encoding as TE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Char
import Data.Maybe
str :: Text -> Value
str = String
jsonText :: Value -> Text
jsonText = TE.decodeUtf8 . L.toStrict . encode
escape :: Text -> Text
escape = T.concatMap (\c -> fromMaybe (T.singleton c) (lookup c [('&',"&amp;"),('<',"&lt;"),('>',"&gt;"),('"',"&quot;"),('\'',"&#x27;")]))
data Owner = Owner Text Text

renderMemo :: Owner -> Text -> Text
renderMemo (Owner name purpose) content = render
 [ node "section" [("id","about")] [yaml about], text "\n"
 , node "section" [("id","map")] [node "nav" [] links], text "\n"
 , node "section" [("id","content")] snippets, text "\n" ]
 where
 about = "who: " <> jsonText (str name) <> "\npurpose: " <> jsonText (str purpose)
 chunks = foldl append [] (T.lines content)
 append entries line
  | startsEntry line = entries ++ [line]
  | otherwise = case reverse entries of
     [] -> [line]
     current:earlier -> reverse earlier ++ [current <> "\n" <> line]
 startsEntry line = startsKey line && T.any (== ':') line
 startsKey line = maybe False (\(c,_) -> isAlpha c || c == '_') (T.uncons line)
 values = zip [0::Int ..] (filter (not . T.null . T.strip) chunks)
 title x = let t = T.takeWhile (\c -> isAlphaNum c || c `elem` ['_','-']) x in if T.isPrefixOf ":" (T.drop (T.length t) x) then t else "remembered"
 anchor i = "entry-" <> T.pack (show i)
 links = concat [[node "a" [("href","#" <> anchor i)] [text (title x)], text (" — saved " <> title x), leaf "br"] | (i,x) <- values]
 snippets = concat [[node "article" [("id",anchor i)] [yaml x], text "\n"] | (i,x) <- values]
 yaml body = node "pre" [] [node "code" [("class","language-yaml")] [text body]]

newtype Html = Html Text

render :: [Html] -> Text
render = foldMap (\(Html markup) -> markup)

text :: Text -> Html
text = Html . escape

node :: Text -> [(Text,Text)] -> [Html] -> Html
node tag attributes children = Html (open <> render children <> "</" <> tag <> ">")
 where open = "<" <> tag <> foldMap (\(key,value) -> " " <> key <> "=\"" <> escape value <> "\"") attributes <> ">"

leaf :: Text -> Html
leaf tag = Html ("<" <> tag <> ">")
