module Dots.Llm
  ( Role (..)
  , ToolCall (..)
  , ChatMsg (..)
  , ToolSpec (..)
  , Reply (..)
  , Model (..)
  , LlmError (..)
  , Attempt (..)
  , encodeRequest
  , decodeReply
  , stripThink
  , parseModels
  , loadedLength
  , listsModel
  , withRetries
  , runProc
  , lmStudio
  , lmStudioWith
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (Exception, IOException, SomeException, bracket, finally, throwIO, try)
import Control.Monad (forever, void)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as A
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Dots.Config (Config (..))
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.IO
import System.Process

data Role = System | User | Assistant | ToolRole
  deriving (Eq, Show)

data ToolCall = ToolCall {tcId :: Text, tcName :: Text, tcArgs :: Text}
  deriving (Eq, Show)

data ChatMsg = ChatMsg
  { cmRole :: Role
  , cmContent :: Text
  , cmToolCalls :: [ToolCall]
  , cmToolCallId :: Maybe Text
  }
  deriving (Eq, Show)

data ToolSpec = ToolSpec {tsName :: Text, tsDescription :: Text, tsParams :: Value}
  deriving (Eq, Show)

data Reply = Reply {rContent :: Text, rToolCalls :: [ToolCall]}
  deriving (Eq, Show)

data Model = Model
  { modelName :: Text
  , modelChat :: Int -> [ChatMsg] -> [ToolSpec] -> IO Reply
  , modelLimit :: IO Int
  , modelOk :: IO Bool
  }

newtype LlmError = LlmError Text
  deriving (Show)

instance Exception LlmError

roleText :: Role -> Text
roleText System = "system"
roleText User = "user"
roleText Assistant = "assistant"
roleText ToolRole = "tool"

encodeRequest :: Text -> Bool -> Int -> [ChatMsg] -> [ToolSpec] -> LBS.ByteString
encodeRequest model noThink maxTokens msgs tools =
  A.encode . object $
    [ "model" .= model
    , "messages" .= map msgJson (markSystem msgs)
    , "temperature" .= (0.3 :: Double)
    , "max_tokens" .= maxTokens
    ]
      ++ ["tools" .= map toolJson tools | not (null tools)]
  where
    markSystem ms
      | not noThink = ms
      | otherwise = go ms
    go [] = []
    go (m : rest)
      | cmRole m == System = m {cmContent = cmContent m <> "\n/no_think"} : rest
      | otherwise = m : go rest

msgJson :: ChatMsg -> Value
msgJson m = object $ base ++ calls ++ callId
  where
    emptyAsst = cmRole m == Assistant && not (null (cmToolCalls m)) && T.null (cmContent m)
    base =
      [ "role" .= roleText (cmRole m)
      , "content" .= (if emptyAsst then Null else String (cmContent m))
      ]
    calls = ["tool_calls" .= map callJson (cmToolCalls m) | not (null (cmToolCalls m))]
    callId = maybe [] (\i -> ["tool_call_id" .= i]) (cmToolCallId m)

callJson :: ToolCall -> Value
callJson c =
  object
    [ "id" .= tcId c
    , "type" .= ("function" :: Text)
    , "function" .= object ["name" .= tcName c, "arguments" .= tcArgs c]
    ]

toolJson :: ToolSpec -> Value
toolJson t =
  object
    [ "type" .= ("function" :: Text)
    , "function" .= object ["name" .= tsName t, "description" .= tsDescription t, "parameters" .= tsParams t]
    ]

decodeReply :: LBS.ByteString -> Either Text Reply
decodeReply bytes = case A.decode bytes of
  Nothing -> Left "Bad reply from LM Studio."
  Just v
    | Just msg <- errorMessage v -> Left msg
    | otherwise -> case firstMessage v of
        Nothing -> Left "No message in LM Studio reply."
        Just m ->
          let raw = case KM.lookup "content" m of
                Just (String s) -> s
                _ -> ""
              content = stripThink raw
              calls = case KM.lookup "tool_calls" m of
                Just (Array xs) -> mapMaybe openAiCall (V.toList xs)
                _ -> []
           in Right $
                if null calls
                  then let (rest, fb) = extractToolCalls content in Reply (T.strip rest) fb
                  else Reply content calls

errorMessage :: Value -> Maybe Text
errorMessage (Object o) = case KM.lookup "error" o of
  Just (Object e) -> Just (case KM.lookup "message" e of Just (String s) -> s; _ -> "no details")
  Just (String s) -> Just s
  _ -> Nothing
errorMessage _ = Nothing

firstMessage :: Value -> Maybe A.Object
firstMessage (Object o) = case KM.lookup "choices" o of
  Just (Array xs) | (Object c : _) <- V.toList xs -> case KM.lookup "message" c of
    Just (Object m) -> Just m
    _ -> Nothing
  _ -> Nothing
firstMessage _ = Nothing

openAiCall :: Value -> Maybe ToolCall
openAiCall (Object o) = do
  Object f <- KM.lookup "function" o
  String name <- KM.lookup "name" f
  let cid = case KM.lookup "id" o of Just (String s) -> s; _ -> ""
  pure (ToolCall cid name (argsText (KM.lookup "arguments" f)))
openAiCall _ = Nothing

argsText :: Maybe Value -> Text
argsText (Just (String s)) = s
argsText (Just Null) = "{}"
argsText (Just v) = lazyText (A.encode v)
argsText Nothing = "{}"

lazyText :: LBS.ByteString -> Text
lazyText = TE.decodeUtf8Lenient . LBS.toStrict

stripThink :: Text -> Text
stripThink = T.strip . go
  where
    go t =
      let (pre, rest) = T.breakOn "<think>" t
          pre' = case T.breakOnEnd "</think>" pre of
            (a, b) | T.null a -> pre | otherwise -> b
       in if T.null rest
            then pre'
            else case T.breakOn "</think>" rest of
              (_, e) | T.null e -> pre'
              (_, e) -> pre' <> go (T.drop (T.length "</think>") e)

extractToolCalls :: Text -> (Text, [ToolCall])
extractToolCalls t0 = let (txt, calls) = go t0 in (txt, zipWith number [1 :: Int ..] calls)
  where
    number n (name, args) = ToolCall ("call_" <> T.pack (show n)) name args
    go t =
      let (pre, rest) = T.breakOn "<tool_call>" t
       in if T.null rest
            then (pre, [])
            else
              let afterOpen = T.drop (T.length "<tool_call>") rest
                  (body, close) = T.breakOn "</tool_call>" afterOpen
                  after = T.drop (T.length "</tool_call>") close
                  (restTxt, restCalls) = go after
               in case parseCall body of
                    Just c -> (pre <> restTxt, c : restCalls)
                    Nothing -> (pre <> T.take (T.length rest - T.length after) rest <> restTxt, restCalls)

parseCall :: Text -> Maybe (Text, Text)
parseCall body = case A.decode (LBS.fromStrict (TE.encodeUtf8 (T.strip body))) of
  Just (Object o) -> do
    String name <- KM.lookup "name" o
    pure (name, argsText (KM.lookup "arguments" o))
  _ -> parseXmlCall body

parseXmlCall :: Text -> Maybe (Text, Text)
parseXmlCall body =
  let (_, r0) = T.breakOn "<function=" body
   in if T.null r0
        then Nothing
        else
          let afterFn = T.drop (T.length "<function=") r0
              (rawName, rest1) = T.breakOn ">" afterFn
              name = T.strip rawName
           in if T.null name || T.null rest1
                then Nothing
                else
                  let afterGt = T.drop 1 rest1
                      (inner, _) = T.breakOn "</function>" afterGt
                      params = parseXmlParams inner
                      obj = Object (KM.fromList [(K.fromText k, String v) | (k, v) <- params])
                   in Just (name, TE.decodeUtf8 (LBS.toStrict (A.encode obj)))

parseXmlParams :: Text -> [(Text, Text)]
parseXmlParams = go
  where
    go t =
      let (_, r) = T.breakOn "<parameter=" t
       in if T.null r
            then []
            else
              let afterP = T.drop (T.length "<parameter=") r
                  (rawKey, rest1) = T.breakOn ">" afterP
                  key = T.strip rawKey
               in if T.null key || T.null rest1
                    then []
                    else
                      let afterGt = T.drop 1 rest1
                          (val, next) = splitParamEnd key afterGt
                       in (key, T.strip val) : go next
    splitParamEnd key s =
      let cands =
            [ (T.length pre, pre, T.drop (T.length tag) post)
            | tag <- ["</parameter>", "</" <> key <> ">"]
            , let (pre, post) = T.breakOn tag s
            , not (T.null post)
            ]
              <> [ (T.length pre, pre, post)
                 | let (pre, post) = T.breakOn "<parameter=" s
                 , not (T.null post)
                 ]
       in case cands of
            [] -> (s, "")
            xs -> let (_, pre, next) = earliest xs in (pre, next)
    earliest [x] = x
    earliest (x@(n1, _, _) : y@(n2, _, _) : zs) = earliest ((if n1 <= n2 then x else y) : zs)
    earliest [] = (0, "", "")

data Attempt a = Done a | Retry Text | Fatal Text

withRetries :: (Int -> IO ()) -> IO (Attempt a) -> IO a
withRetries sleep act = go [2, 5, 15 :: Int]
  where
    go delays = do
      r <- act
      case r of
        Done a -> pure a
        Fatal e -> throwIO (LlmError e)
        Retry e -> case delays of
          [] -> throwIO (LlmError e)
          d : ds -> sleep d >> go ds

parseModels :: LBS.ByteString -> Maybe [A.Object]
parseModels bytes = case A.decode bytes of
  Just (Object o) | Just (Array xs) <- KM.lookup "data" o -> Just [m | Object m <- V.toList xs]
  _ -> Nothing

findModel :: Text -> [A.Object] -> Maybe A.Object
findModel name ms = case [m | m <- ms, KM.lookup "id" m == Just (String name)] of
  m : _ -> Just m
  [] -> Nothing

listsModel :: Text -> LBS.ByteString -> Bool
listsModel name bytes = maybe False (\ms -> maybe False (const True) (findModel name ms)) (parseModels bytes)

loadedLength :: Text -> LBS.ByteString -> Maybe Int
loadedLength name bytes = do
  ms <- parseModels bytes
  m <- findModel name ms
  Number n <- KM.lookup (K.fromText "loaded_context_length") m
  toBoundedInteger n

trimSlash :: Text -> Text
trimSlash = T.dropWhileEnd (== '/')

runCurl :: [String] -> IO (Either Text (Int, LBS.ByteString))
runCurl = runProc "curl"

runProc :: FilePath -> [String] -> IO (Either Text (Int, LBS.ByteString))
runProc cmd args = do
  r <- try $ withFile "/dev/null" WriteMode $ \devnull ->
    bracket
      (createProcess (proc cmd args) {std_in = NoStream, std_out = CreatePipe, std_err = UseHandle devnull})
      stop
      ( \(_, mout, _, ph) -> case mout of
          Nothing -> throwIO (userError "no stdout pipe")
          Just out -> do
            hSetBinaryMode out True
            bytes <- BS.hGetContents out
            code <- waitForProcess ph
            pure (code, bytes)
      )
  pure $ case r :: Either IOException (ExitCode, BS.ByteString) of
    Left _ -> Left "curl could not start"
    Right (ExitFailure n, _) -> Left ("curl failed (exit " <> T.pack (show n) <> ")")
    Right (ExitSuccess, bytes) ->
      let (body, tl) = BC.breakEnd (== '\n') bytes
          status = fromMaybe 0 (readInt (BC.unpack (BC.strip tl)))
       in Right (status, LBS.fromStrict (BS.dropEnd 1 body))
  where
    readInt s = case reads s of [(n, "")] -> Just n; _ -> Nothing
    stop (_, mout, _, ph) = do
      quiet (terminateProcess ph)
      quiet (void (waitForProcess ph))
      maybe (pure ()) (quiet . hClose) mout
    quiet a = void (try a :: IO (Either IOException ()))

withBodyFile :: LBS.ByteString -> (FilePath -> IO a) -> IO a
withBodyFile body k = do
  dir <- getTemporaryDirectory
  bracket
    (openBinaryTempFile dir "dots_llm_req.json")
    (\(p, h) -> hClose h `finally` removeQuiet p)
    (\(p, h) -> LBS.hPut h body >> hClose h >> k p)

removeQuiet :: FilePath -> IO ()
removeQuiet p = void (try (removeFile p) :: IO (Either SomeException ()))

socksArgs :: Config -> [String]
socksArgs cfg
  | T.null (cfgSocks cfg) = []
  | otherwise = ["--socks5-hostname", T.unpack (cfgSocks cfg)]

chatOnce :: Config -> LBS.ByteString -> IO (Attempt Reply)
chatOnce cfg body = withBodyFile body $ \path -> do
  r <-
    runCurl
      ( ["-sS"]
          <> socksArgs cfg
          <> [ "--max-time", "600"
             , "-H", "Content-Type: application/json"
             , "--data-binary", "@" <> path
             , "-w", "\n%{http_code}"
             , T.unpack (trimSlash (cfgLmUrl cfg)) <> "/v1/chat/completions"
             ]
      )
  pure $ case r of
    Left e -> Retry ("Model unreachable: " <> e)
    Right (status, resp)
      | status == 429 || status >= 500 -> Retry ("Model error " <> T.pack (show status))
      | status >= 200 && status < 300 -> either Fatal Done (decodeReply resp)
      | otherwise ->
          Fatal
            ( "Model error " <> T.pack (show status) <> ": "
                <> fromMaybe "no details" (A.decode resp >>= errorMessage)
            )

fetchModels :: Config -> IO (Maybe LBS.ByteString)
fetchModels cfg = do
  r <-
    runCurl
      ( ["-sS", "-m", "10"]
          <> socksArgs cfg
          <> [ "-w", "\n%{http_code}"
             , T.unpack (trimSlash (cfgLmUrl cfg)) <> "/api/v0/models"
             ]
      )
  pure $ case r of
    Right (200, b) -> Just b
    _ -> Nothing

lmStudio :: Config -> IO Model
lmStudio = lmStudioWith (\s -> threadDelay (s * 1000000))

lmStudioWith :: (Int -> IO ()) -> Config -> IO Model
lmStudioWith sleep cfg = do
  let name = cfgLmModel cfg
      probe = maybe False (listsModel name) <$> fetchModels cfg
  okRef <- newIORef False
  lastLimit <- newIORef (8192 :: Int)
  probe >>= writeIORef okRef
  void . forkIO . forever $ do
    threadDelay (5 * 60 * 1000000)
    r <- try probe
    writeIORef okRef (either (const False :: SomeException -> Bool) id r)
  let limit = case cfgContextLimit cfg of
        Just n -> pure n
        Nothing -> do
          fresh <- (>>= loadedLength name) <$> fetchModels cfg
          case fresh of
            Just n -> writeIORef lastLimit n >> pure n
            Nothing -> readIORef lastLimit
      chat maxTokens msgs tools =
        let body = encodeRequest name (cfgNoThink cfg) maxTokens msgs tools
         in withRetries sleep (chatOnce cfg body)
  pure Model {modelName = name, modelChat = chat, modelLimit = limit, modelOk = readIORef okRef}
