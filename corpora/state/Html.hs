module Html (Html, render, text, node, leaf, escape) where
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

newtype Html = Html Text

escape :: Text -> Text
escape = T.concatMap (\c -> fromMaybe (T.singleton c) (lookup c [('&',"&amp;"),('<',"&lt;"),('>',"&gt;"),('"',"&quot;"),('\'',"&#x27;")]))

render :: [Html] -> Text
render = foldMap (\(Html markup) -> markup)

text :: Text -> Html
text = Html . escape

node :: Text -> [(Text,Text)] -> [Html] -> Html
node tag attributes children = Html (startTag tag attributes <> render children <> "</" <> tag <> ">")

leaf :: Text -> [(Text,Text)] -> Html
leaf tag attributes = Html (startTag tag attributes)

startTag :: Text -> [(Text,Text)] -> Text
startTag tag attributes = "<" <> tag <> foldMap (\(key,value) -> " " <> key <> "=\"" <> escape value <> "\"") attributes <> ">"
