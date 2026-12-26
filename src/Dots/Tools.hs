module Dots.Tools
  ( Tool (..)
  , ToolEnv (..)
  , basicTools
  , macNotify
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isDigit, isSpace)
import Data.IORef
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (TimeZone, UTCTime, defaultTimeLocale, formatTime, utcToZonedTime)
import Dots.Llm (ToolSpec (..))
import Dots.Net (htmlToText, parseDuckDuckGo)
import Dots.Store (Store, addInbox, getDot, remember)
import Dots.Types
import Network.URI (escapeURIString, isUnreserved)
import System.Info (os)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

data Tool = Tool {toolSpec :: ToolSpec, toolRun :: Value -> IO Text}

data ToolEnv = ToolEnv
  { teStore :: Store
  , teDot :: Dot
  , teNow :: IO UTCTime
  , teTz :: TimeZone
  , teNotify :: Text -> Text -> IO ()
  , teFetch :: Text -> IO (Either Text Text)
  , teNotifyCount :: IORef Int
  }

maxNotifications, pageChars :: Int
maxNotifications = 3
pageChars = 3000

basicTools :: ToolEnv -> [Tool]
basicTools env =
  [ Tool (spec "current_time" "Get the current date and time on the user's Mac." []) (guarded . const (currentTime env))
  , Tool (spec "web_search" "Search the web. Returns titles, links and short snippets." [("query", "Search words")]) (guarded . webSearch env)
  , Tool
      ( ToolSpec "web_fetch" "Read a public web page. Text comes in parts of 3000 characters." $
          schema
            [ ("url", object ["type" .= ("string" :: Text), "description" .= ("Full http or https URL" :: Text)])
            , ("part", object ["type" .= ("integer" :: Text), "description" .= ("Part number, default 1" :: Text)])
            ]
            ["url"]
      )
      (guarded . webFetch env)
  , Tool (spec "remember" "Save a short note to long-term memory for later runs." [("note", "One short fact")]) (guarded . rememberNote env)
  , Tool
      (spec "notify" "Notify the user and add an inbox message. Only for news to see now." [("title", "Short title"), ("message", "Message, a few short sentences")])
      (guarded . notifyUser env)
  ]

spec :: Text -> Text -> [(Text, Text)] -> ToolSpec
spec name desc props =
  ToolSpec name desc $
    schema [(K.fromText k, object ["type" .= ("string" :: Text), "description" .= d]) | (k, d) <- props] (map (K.fromText . fst) props)

schema :: [(K.Key, Value)] -> [K.Key] -> Value
schema props required = object ["type" .= ("object" :: Text), "properties" .= object props, "required" .= required]

guarded :: IO (Either Text Text) -> IO Text
guarded act = either ("Error: " <>) id <$> act

str :: Value -> Text -> Either Text Text
str (Object o) key | Just (String s) <- KM.lookup (K.fromText key) o, not (T.null (T.strip s)) = Right (T.strip s)
str _ key = Left ("Missing argument: " <> key)

currentTime :: ToolEnv -> IO (Either Text Text)
currentTime env = do
  now <- teNow env
  let local = T.pack (formatTime defaultTimeLocale "%d/%m/%Y, %H:%M:%S %Z" (utcToZonedTime (teTz env) now))
  pure (Right (isoTime now <> " (local: " <> local <> ")"))

webSearch :: ToolEnv -> Value -> IO (Either Text Text)
webSearch env args = case str args "query" of
  Left e -> pure (Left e)
  Right q -> do
    page <- teFetch env ("https://html.duckduckgo.com/html/?q=" <> T.pack (escapeURIString isUnreserved (T.unpack q)))
    pure $ fmap formatResults page

formatResults :: Text -> Text
formatResults html = case parseDuckDuckGo html of
  [] -> "No results."
  rs -> T.intercalate "\n" [T.pack (show n) <> ". " <> title <> "\n   " <> url <> "\n   " <> snippet | (n, (title, url, snippet)) <- zip [1 :: Int ..] rs]

webFetch :: ToolEnv -> Value -> IO (Either Text Text)
webFetch env args = case str args "url" of
  Left e -> pure (Left e)
  Right url -> do
    page <- teFetch env url
    pure $ page >>= \body -> pick url (if looksHtml body then htmlToText body else body)
  where
    wanted = case args of
      Object o -> case KM.lookup "part" o of
        Just (Number n) | Just i <- toBoundedInteger n -> max 1 i
        Just (String s) | T.all isDigit s, not (T.null s), T.length s < 6 -> max 1 (read (T.unpack s))
        _ -> 1
      _ -> 1 :: Int
    pick url text =
      let total = max 1 ((T.length text + pageChars - 1) `div` pageChars)
          chunk = T.take pageChars (T.drop ((wanted - 1) * pageChars) text)
          footer
            | total == 1 = ""
            | wanted < total = "\n\n[part " <> tshow wanted <> " of " <> tshow total <> ". Call web_fetch again with part=" <> tshow (wanted + 1) <> " for more.]"
            | otherwise = "\n\n[part " <> tshow wanted <> " of " <> tshow total <> "]"
       in if wanted > total
            then Left ("Part " <> tshow wanted <> " does not exist: the page has " <> tshow total <> " parts")
            else Right ("Page: " <> url <> "\n\n" <> chunk <> footer)

looksHtml :: Text -> Bool
looksHtml t = any (`T.isInfixOf` T.toLower (T.take 2000 t)) ["<html", "<body", "<!doctype html", "<head", "<p>", "<div"]

tshow :: Int -> Text
tshow = T.pack . show

normalize :: Text -> Text
normalize = T.toLower . T.unwords . T.words

memoryNotes :: Text -> [Text]
memoryNotes = map (normalize . dropStamp) . T.splitOn "\n"
  where
    dropStamp line = case T.splitAt 19 line of
      (stamp, rest) | isStamp (T.unpack stamp) -> rest
      _ -> line
    isStamp s = length s == 19 && and (zipWith ok "- dddd-dd-dd dd:dd " s)
    ok 'd' c = isDigit c
    ok p c = p == c

rememberNote :: ToolEnv -> Value -> IO (Either Text Text)
rememberNote env args = case str args "note" of
  Left e -> pure (Left e)
  Right n -> do
    let note = T.take 500 n
    known <- maybe [] (memoryNotes . dotMemory) <$> getDot (teStore env) (dotId (teDot env))
    if normalize note `elem` known
      then pure (Right "Already in memory: not new.")
      else do
        now <- teNow env
        remember (teStore env) (teTz env) (dotId (teDot env)) note now
        pure (Right "Saved.")

findLinks :: Text -> [Text]
findLinks t
  | T.null r = []
  | Just rest <- scheme = case T.takeWhile urlChar rest of
      body
        | T.null body -> findLinks (T.drop 4 r)
        | otherwise -> T.dropWhileEnd (`elem` (".,;:!?" :: String)) (T.take (T.length r - T.length rest) r <> body) : findLinks (T.drop (T.length r - T.length rest + T.length body) r)
  | otherwise = findLinks (T.drop 4 r)
  where
    r = snd (T.breakOn "http" t)
    scheme = T.stripPrefix "https://" r `orElse` T.stripPrefix "http://" r
    orElse a b = maybe b Just a
    urlChar c = not (isSpace c) && c `notElem` ("<>\"')]" :: String)

notifyUser :: ToolEnv -> Value -> IO (Either Text Text)
notifyUser env args = do
  count <- readIORef (teNotifyCount env)
  if count >= maxNotifications
    then pure (Right "Limit reached: no more notifications in this run.")
    else case (str args "message", str args "title") of
      (Left e, _) -> pure (Left e)
      (_, Left e) -> pure (Left e)
      (Right m, Right t) -> do
        let message = T.take 2000 m
            links = findLinks message
            reported = findLinks (dotMemory (teDot env))
        if not (null links) && all (`elem` reported) links
          then pure (Right "Not sent: all links were reported before.")
          else do
            modifyIORef' (teNotifyCount env) (+ 1)
            let title = T.take 120 t
            _ <- addInbox (teStore env) (dotId (teDot env)) title message
            teNotify env (dotName (teDot env) <> ": " <> title) (T.take 200 message)
            pure (Right "Sent.")

macNotify :: Text -> Text -> IO ()
macNotify title body = do
  let (cmd, args)
        | os == "darwin" =
            ( "osascript"
            , ["-e", "on run argv", "-e", "display notification (item 2 of argv) with title (item 1 of argv)", "-e", "end run", T.unpack title, T.unpack body]
            )
        | otherwise = ("notify-send", [T.unpack title, T.unpack body])
  r <- try . timeout 10000000 $ readProcessWithExitCode cmd args ""
  case r of
    Left (_ :: IOException) -> pure ()
    Right _ -> pure ()
