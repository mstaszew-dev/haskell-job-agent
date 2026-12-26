module Dots.Server
  ( ServerEnv (..), app, broadcast
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (Exception, SomeAsyncException (..), SomeException, fromException, throwIO, try)
import Data.Aeson (Object, Value (..), eitherDecodeStrict, encode, object, toJSON, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder (byteString, lazyByteString)
import Data.Char (ord)
import Data.Maybe (fromMaybe)
import Data.Scientific (Scientific, isInteger, toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient)
import Network.HTTP.Types
import Network.Wai
import System.Directory (doesFileExist)
import System.FilePath (takeExtension, (</>))
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Dots.Human
import Dots.Runner
import Dots.Store
import Dots.Types

data ServerEnv = ServerEnv
  { seStore :: Store
  , seGate :: Gate
  , seRunner :: Runner
  , seEvents :: TChan Event
  , seModelName :: Text
  , seModelOk :: IO Bool
  , sePublicDir :: FilePath
  , sePort :: Int
  }

data HttpError = HttpError Int Text deriving Show
instance Exception HttpError

broadcast :: TChan Event -> Event -> IO ()
broadcast ch = atomically . writeTChan ch

bad :: Text -> IO a
bad = throwIO . HttpError 400

notFound :: IO a
notFound = throwIO (HttpError 404 "Not found")

app :: ServerEnv -> Application
app env req respond = do
  r <- try (route env req)
  resp <- case r of
    Right x -> pure x
    Left e -> case fromException e of
      Just (SomeAsyncException _) -> throwIO e
      Nothing -> case fromException e of
        Just (HttpError code msg) -> pure (jsonResponse code (object ["error" .= msg]))
        Nothing -> do
          hPutStrLn stderr ("Unhandled request error: " <> show (e :: SomeException))
          pure (jsonResponse 500 (object ["error" .= ("Internal error" :: Text)]))
  respond resp

route :: ServerEnv -> Request -> IO Response
route env req = case checkRequest (sePort env) req of
  Just problem -> pure (jsonResponse 403 (object ["error" .= problem]))
  Nothing -> case pathInfo req of
    ("api" : rest@(_ : _)) -> api env req (take 3 rest)
    segs -> serveStatic env segs

checkRequest :: Int -> Request -> Maybe Text
checkRequest port req
  | header "Host" `notElem` map Just hosts = Just "Bad host"
  | requestMethod req `elem` ["GET", "HEAD"] = Nothing
  | Just o <- header "Origin", o `notElem` map ("http://" <>) hosts = Just "Bad origin"
  | not ("application/json" `T.isPrefixOf` fromMaybe "" (header "Content-Type")) = Just "JSON only"
  | otherwise = Nothing
  where
    hosts = ["127.0.0.1:" <> T.pack (show port), "localhost:" <> T.pack (show port)]
    header n = decodeUtf8Lenient <$> lookup n (requestHeaders req)

statusOf :: Int -> Status
statusOf 200 = status200
statusOf 201 = status201
statusOf 202 = status202
statusOf 403 = status403
statusOf 400 = status400
statusOf 404 = status404
statusOf 413 = status413
statusOf n = if n >= 500 then status500 else mkStatus n ""

jsonResponse :: Int -> Value -> Response
jsonResponse code v = responseLBS (statusOf code)
  [(hContentType, "application/json"), (hCacheControl, "no-store")] (encode v)

statusValue :: ServerEnv -> IO Value
statusValue env = do
  ok <- seModelOk env
  unread <- unreadCount (seStore env)
  waiting <- gateList (seGate env)
  (running, queued) <- runnerStatus (seRunner env)
  reviews <- listReviews (seStore env)
  pure (object
    [ "reviews" .= reviews, "model" .= seModelName env, "hasApiKey" .= ok, "unread" .= unread
    , "waiting" .= waiting, "running" .= running, "queued" .= queued ])

api :: ServerEnv -> Request -> [Text] -> IO Response
api env req path = case (path, requestMethod req) of
  (["status"], "GET") -> statusValue env >>= ok
  (["events"], "GET") -> pure (events env)
  (["dots"], "GET") -> listDots st >>= ok . toJSON
  (["dots"], "POST") -> do
    inp <- readObject req >>= parseDotInput
    dot <- createDot st inp
    broadcast ch EvDots
    pure (jsonResponse 201 (toJSON dot))
  ("dots" : did : action, m) -> do
    getDot st did >>= maybe (throwIO (HttpError 404 "No such dot")) (const (pure ()))
    case (action, m) of
      ([], "PATCH") -> do
        patch <- readObject req >>= parseDotPatch
        updateDot st did patch >>= maybe notFound (\dot -> broadcast ch EvDots >> ok (toJSON dot))
      ([], "DELETE") -> deleteDot st did >> broadcast ch EvDots >> ok (object ["deleted" .= True])
      (["resume"], "POST") -> gateResume (seGate env) did >>= \r -> ok (object ["resumed" .= r])
      (["runs"], "GET") -> listRuns st did 30 >>= ok . toJSON
      (["run"], "POST") -> do
        msg <- readObject req >>= \o -> text o "message" 4000 False
        _ <- enqueue (seRunner env) (Job did (maybe Manual (const Chat) msg) msg)
        pure (jsonResponse 202 (object ["queued" .= True]))
      _ -> notFound
  (["reviews", i, "approve"], "POST") -> do
    rid <- maybe notFound pure (readMaybe (T.unpack i))
    did <- approveReview st rid >>= maybe notFound pure
    _ <- enqueue (seRunner env) (Job did Approval (Just (T.pack (show rid))))
    broadcast ch EvStatus
    ok (object ["approved" .= True])
  (["reviews", i, "reject"], "POST") -> do
    rid <- maybe notFound pure (readMaybe (T.unpack i))
    done <- rejectReview st rid
    if done then broadcast ch EvStatus >> ok (object ["rejected" .= True]) else notFound
  (["inbox"], "GET") -> listInbox st 100 >>= ok . toJSON
  (["inbox", "read"], "POST") -> markRead st Nothing >> broadcast ch EvStatus >> ok (object ["ok" .= True])
  (["inbox", i, "read"], "POST") -> do
    mapM_ (markRead st . Just) (readMaybe (T.unpack i))
    broadcast ch EvStatus
    ok (object ["ok" .= True])
  _ -> notFound
  where
    st = seStore env
    ch = seEvents env
    ok = pure . jsonResponse 200

events :: ServerEnv -> Response
events env = responseStream status200
  [(hContentType, "text/event-stream"), (hCacheControl, "no-cache")] $ \write flush -> do
    ch <- atomically (dupTChan (seEvents env))
    let emit name payload = do
          write (byteString "event: " <> byteString name <> byteString "\ndata: " <> lazyByteString (encode payload) <> byteString "\n\n")
          flush
    statusValue env >>= emit "status"
    let loop = do
          timer <- registerDelay pingMicros
          next <- atomically ((Just <$> readTChan ch) <|> (Nothing <$ (readTVar timer >>= check)))
          case next of
            Nothing -> write (byteString ": ping\n\n") >> flush
            Just EvStatus -> statusValue env >>= emit "status"
            Just (EvRun r) -> emit "run" (toJSON r)
            Just EvDots -> emit "dots" Null
          loop
    loop
  where pingMicros = 25 * 1000000

readObject :: Request -> IO Object
readObject req = do
  raw <- readBody 0 []
  if B.null raw then pure KM.empty else case eitherDecodeStrict raw of
    Right (Object o) -> pure o
    _ -> bad "Invalid JSON"
  where
    readBody size acc = do
      chunk <- getRequestBodyChunk req
      if B.null chunk then pure (B.concat (reverse acc)) else do
        let size' = size + B.length chunk
        if size' > 64000 then throwIO (HttpError 413 "Body too large") else readBody size' (chunk : acc)

utf16Length :: Text -> Int
utf16Length = T.foldl' (\n c -> n + if ord c > 0xFFFF then 2 else 1) 0

text :: Object -> Text -> Int -> Bool -> IO (Maybe Text)
text o key maxLen required = case KM.lookup (K.fromText key) o of
  Nothing | not required -> pure Nothing
  Just (String s) | not (T.null (T.strip s)) && utf16Length s <= maxLen -> pure (Just (T.strip s))
  _ -> bad (key <> " must be text, 1 to " <> T.pack (show maxLen) <> " characters")

required :: Object -> Text -> Int -> IO Text
required o key maxLen = fromMaybe T.empty <$> text o key maxLen True

every :: Object -> IO (Maybe (Maybe Int))
every o = case KM.lookup "everyMinutes" o of
  Nothing -> pure Nothing
  Just Null -> pure (Just Nothing)
  Just (Number n) | Just m <- whole n, m >= 1, m <= 10080 -> pure (Just (Just m))
  _ -> bad "everyMinutes must be null or a whole number from 1 to 10080"
  where
    whole :: Scientific -> Maybe Int
    whole n = if isInteger n then toBoundedInteger n else Nothing

flag :: Object -> Text -> IO (Maybe Bool)
flag o key = case KM.lookup (K.fromText key) o of
  Nothing -> pure Nothing
  Just (Bool b) -> pure (Just b)
  _ -> bad (key <> " must be true or false")

toolsetOf :: Object -> IO (Maybe Toolset)
toolsetOf o = case KM.lookup "toolset" o of
  Nothing -> pure Nothing
  Just (String "basic") -> pure (Just Basic)
  Just (String "apply") -> pure (Just ApplyTools)
  _ -> bad "toolset must be one of basic, apply"

parseDotInput :: Object -> IO DotInput
parseDotInput o = do
  name <- required o "name" 60
  goal <- required o "goal" 4000
  mins <- every o
  enabled <- flag o "enabled"
  ts <- toolsetOf o
  pure (DotInput name goal (fromMaybe Nothing mins) (fromMaybe True enabled) (fromMaybe Basic ts))

parseDotPatch :: Object -> IO DotPatch
parseDotPatch o = do
  name <- text o "name" 60 False
  goal <- text o "goal" 4000 False
  mins <- every o
  enabled <- flag o "enabled"
  ts <- toolsetOf o
  memory <- case KM.lookup "memory" o of
    Nothing -> pure Nothing
    Just (String s) | utf16Length s <= 6000 -> pure (Just s)
    _ -> bad "memory must be text up to 6000 characters"
  pure (DotPatch name goal mins enabled ts memory)

serveStatic :: ServerEnv -> [Text] -> IO Response
serveStatic env segs
  | any unsafe segs = notFound
  | otherwise = do
      let rel = if null segs then "index.html" else foldr1 (</>) (map T.unpack segs)
          file = sePublicDir env </> rel
      exists <- doesFileExist file
      if exists then pure (responseFile status200 (headers file) file Nothing) else notFound
  where
    unsafe s = s == ".." || s == "." || T.any (\c -> c == '/' || c == '\\' || c == '\0') s
    headers file =
      [ (hContentType, contentType (takeExtension file))
      , (hCacheControl, "no-cache")
      , ("Content-Security-Policy", "default-src 'self'; style-src 'self'; script-src 'self'; connect-src 'self'; img-src 'self' data:")
      , ("X-Content-Type-Options", "nosniff")
      ]

contentType :: String -> ByteString
contentType ext = case ext of
  ".html" -> "text/html; charset=utf-8"
  ".js" -> "text/javascript; charset=utf-8"
  ".css" -> "text/css; charset=utf-8"
  ".webmanifest" -> "application/manifest+json"
  ".png" -> "image/png"
  ".svg" -> "image/svg+xml"
  _ -> "application/octet-stream"
