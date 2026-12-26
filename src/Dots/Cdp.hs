module Dots.Cdp
  ( Chrome
  , Session (..)
  , ChromeError (..)
  , launchChrome
  , send
  , events
  , attachedSessions
  , newTarget
  , closeChrome
  , chromeAlive
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forever, void, when)
import Data.Aeson (FromJSON, Key, Value (..), decode, encode, object, withObject, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseMaybe, (.:))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Client
import Network.URI (URI (..), URIAuth (..), parseURI)
import Network.WebSockets qualified as WS
import System.Directory (doesFileExist, getSymbolicLinkTarget, removeFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals (nullSignal, sigKILL, signalProcess)
import System.Process
import System.Timeout (timeout)

newtype ChromeError = ChromeError Text deriving (Show)

instance Exception ChromeError

data Session = Session {sesId :: Text, sesTarget :: Text} deriving (Eq, Show)

type Reply = Either Text Value

data Hub = Hub
  { hNextId :: TVar Int
  , hPending :: TVar (Map Int (TMVar Reply))
  , hClosed :: TVar (Maybe Text)
  , hEvents :: TChan (Maybe Text, Text, Value)
  , hSessions :: TVar (Map Text Session)
  , hLock :: MVar ()
  }

data Chrome = Chrome
  { chProc :: ProcessHandle
  , chConn :: WS.Connection
  , chHub :: Hub
  , chReader :: ThreadId
  }

field :: FromJSON a => Key -> Value -> Maybe a
field k = parseMaybe (withObject "value" (.: k))

tryAsync :: IO a -> IO (Either SomeException a)
tryAsync = tryJust (\e -> if isJust (fromException e :: Maybe SomeAsyncException) then Nothing else Just e)

failChrome :: Text -> IO a
failChrome = throwIO . ChromeError

launchChrome :: FilePath -> FilePath -> Bool -> IO Chrome
launchChrome chrome profile headless = do
  checkProfileFree profile
  let portFile = profile </> "DevToolsActivePort"
  removeIfExists portFile
  let args =
        ["--remote-debugging-port=0", "--user-data-dir=" <> profile, "--no-first-run", "--no-default-browser-check"]
          <> ["--headless=new" | headless]
          <> ["about:blank"]
  (_, _, _, ph) <- createProcess (proc chrome args) {std_in = NoStream, std_out = NoStream, std_err = NoStream}
  let abort e = terminateProcess ph >> void (waitForProcess ph) >> throwIO e
  (do
      port <- waitForPort ph portFile
      wsUrl <- fetchWsUrl port
      connectChrome ph wsUrl)
    `catch` \(e :: SomeException) -> case fromException e of
      Just (SomeAsyncException _) -> abort e
      Nothing -> abort (maybe (ChromeError ("Could not start Chrome: " <> T.pack (displayException e))) id (fromException e))

removeIfExists :: FilePath -> IO ()
removeIfExists f = do
  r <- tryAsync (removeFile f)
  case r of
    Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
    _ -> pure ()

checkProfileFree :: FilePath -> IO ()
checkProfileFree profile = do
  r <- tryAsync (getSymbolicLinkTarget (profile </> "SingletonLock"))
  case r of
    Right target | Just pid <- lockPid target -> do
      alive <- pidAlive pid
      when alive $ failChrome ("Chrome is already running with this profile (process " <> T.pack (show pid) <> "). Close it first; it was not touched.")
    _ -> pure ()

lockPid :: FilePath -> Maybe Int
lockPid target = case reads (reverse (takeWhile (/= '-') (reverse target))) of
  [(n, "")] | n > 0 -> Just n
  _ -> Nothing

pidAlive :: Int -> IO Bool
pidAlive pid = do
  r <- try (signalProcess nullSignal (fromIntegral pid))
  pure $ case r of
    Right () -> True
    Left e -> not (isDoesNotExistError e)

waitForPort :: ProcessHandle -> FilePath -> IO Int
waitForPort ph portFile = go (100 :: Int)
  where
    go 0 = failChrome "Chrome did not open a DevTools port within 10 seconds"
    go n = do
      exited <- getProcessExitCode ph
      when (isJust exited) $ failChrome "Chrome exited before it opened a DevTools port"
      ok <- doesFileExist portFile
      mp <- if ok then readPort else pure Nothing
      case mp of
        Just p -> pure p
        Nothing -> threadDelay 100000 >> go (n - 1)
    readPort = do
      r <- tryAsync (readFile portFile)
      pure $ case r of
        Right txt | (l : _) <- lines txt, [(p, "")] <- reads l -> Just p
        _ -> Nothing

fetchWsUrl :: Int -> IO String
fetchWsUrl port = do
  mgr <- newManager defaultManagerSettings {managerResponseTimeout = responseTimeoutMicro 5000000}
  req <- parseRequest ("http://127.0.0.1:" <> show port <> "/json/version")
  go mgr req (50 :: Int)
  where
    go mgr req n = do
      r <- tryAsync (httpLbs req mgr)
      case r of
        Right resp
          | Just v <- decode (responseBody resp)
          , Just u <- parseMaybe (.: "webSocketDebuggerUrl") v -> pure (u :: String)
        _
          | n <= 0 -> failChrome "Chrome did not report a browser websocket URL"
          | otherwise -> threadDelay 100000 >> go mgr req (n - 1)

connectChrome :: ProcessHandle -> String -> IO Chrome
connectChrome ph wsUrl = do
  (host, port, path) <- case parseURI wsUrl of
    Just u | Just a <- uriAuthority u, [(p, "")] <- reads (drop 1 (uriPort a)) -> pure (uriRegName a, p, uriPath u)
    _ -> failChrome "Chrome gave a bad websocket URL"
  hub <-
    Hub <$> newTVarIO 1 <*> newTVarIO M.empty <*> newTVarIO Nothing <*> newBroadcastTChanIO <*> newTVarIO M.empty <*> newMVar ()
  ready <- newEmptyMVar
  readerTid <- forkIO $ do
    r <- tryAsync $ WS.runClient host port path $ \conn -> do
      putMVar ready (Right conn)
      readLoop conn hub
    let why = case r of
          Left e -> T.pack (displayException e)
          Right () -> "connection closed"
    _ <- tryPutMVar ready (Left why)
    markClosed hub why
  conn <- readMVar ready >>= either (\w -> failChrome ("Could not connect to Chrome: " <> w)) pure
  let chrome = Chrome {chProc = ph, chConn = conn, chHub = hub, chReader = readerTid}
  _ <- send chrome Nothing "Target.setDiscoverTargets" (object ["discover" .= True])
  _ <- send chrome Nothing "Target.setAutoAttach" autoAttachParams
  pure chrome

autoAttachParams :: Value
autoAttachParams = object ["autoAttach" .= True, "waitForDebuggerOnStart" .= False, "flatten" .= True]

markClosed :: Hub -> Text -> IO ()
markClosed hub why = atomically $ do
  old <- readTVar (hClosed hub)
  when (old == Nothing) $ writeTVar (hClosed hub) (Just why)
  ps <- readTVar (hPending hub)
  mapM_ (\v -> tryPutTMVar v (Left ("Chrome connection lost: " <> why))) (M.elems ps)
  writeTVar (hPending hub) M.empty
  writeTVar (hSessions hub) M.empty

readLoop :: WS.Connection -> Hub -> IO ()
readLoop conn hub = forever $ do
  raw <- WS.receiveData conn
  case decode raw of
    Just (Object o) -> handleMessage conn hub o
    _ -> pure ()

handleMessage :: WS.Connection -> Hub -> KM.KeyMap Value -> IO ()
handleMessage conn hub o
  | Just (Number n) <- KM.lookup "id" o = do
      let reply = case KM.lookup "error" o of
            Just e -> Left (fromMaybe "protocol error" (field "message" e))
            Nothing -> Right (fromMaybe Null (KM.lookup "result" o))
      atomically $ do
        ps <- readTVar (hPending hub)
        case M.lookup (truncate n) ps of
          Just v -> void (tryPutTMVar v reply)
          Nothing -> pure ()
  | Just (String method) <- KM.lookup "method" o = do
      let sid = case KM.lookup "sessionId" o of
            Just (String t) -> Just t
            _ -> Nothing
          params = fromMaybe (object []) (KM.lookup "params" o)
      track conn hub method params
      atomically (writeTChan (hEvents hub) (sid, method, params))
  | otherwise = pure ()

track :: WS.Connection -> Hub -> Text -> Value -> IO ()
track conn hub method params = case method of
  "Target.attachedToTarget"
    | Just (sid, tid, ty) <- parseMaybe (withObject "params" attached) params
    , ty `elem` ["page", "iframe" :: Text] -> do
        atomically (modifyTVar' (hSessions hub) (M.insert sid (Session sid tid)))
        void . forkIO . void . tryAsync $ sendRaw conn hub (Just sid) "Target.setAutoAttach" autoAttachParams
  "Target.detachedFromTarget"
    | Just sid <- field "sessionId" params ->
        atomically (modifyTVar' (hSessions hub) (M.delete sid))
  _ -> pure ()
  where
    attached v = do
      sid <- v .: "sessionId"
      info <- v .: "targetInfo"
      tid <- info .: "targetId"
      ty <- info .: "type"
      pure (sid, tid, ty)

sendRaw :: WS.Connection -> Hub -> Maybe Text -> Text -> Value -> IO Value
sendRaw conn hub msid method params = do
  slot <- newEmptyTMVarIO
  reg <- atomically $ do
    closed <- readTVar (hClosed hub)
    case closed of
      Just why -> pure (Left why)
      Nothing -> do
        n <- readTVar (hNextId hub)
        writeTVar (hNextId hub) (n + 1)
        modifyTVar' (hPending hub) (M.insert n slot)
        pure (Right n)
  n <- either (\why -> failChrome ("Chrome is not connected: " <> why)) pure reg
  let msg = object (["id" .= n, "method" .= method, "params" .= params] <> ["sessionId" .= s | Just s <- [msid]])
      forget = atomically (modifyTVar' (hPending hub) (M.delete n))
  r <- (do
      w <- tryAsync (withMVar (hLock hub) (\_ -> WS.sendTextData conn (encode msg)))
      case w of
        Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
        Left e -> failChrome (method <> ": could not send: " <> T.pack (displayException e))
        Right () -> timeout 30000000 (atomically (takeTMVar slot)))
    `finally` forget
  case r of
    Nothing -> failChrome (method <> ": no answer from Chrome within 30 seconds")
    Just (Left m) -> failChrome (method <> ": " <> m)
    Just (Right v) -> pure v

send :: Chrome -> Maybe Session -> Text -> Value -> IO Value
send c ms = sendRaw (chConn c) (chHub c) (sesId <$> ms)

events :: Chrome -> IO (TChan (Maybe Text, Text, Value))
events c = atomically (dupTChan (hEvents (chHub c)))

attachedSessions :: Chrome -> IO [Session]
attachedSessions c = M.elems <$> readTVarIO (hSessions (chHub c))

newTarget :: Chrome -> Text -> IO Session
newTarget c url = do
  r <- send c Nothing "Target.createTarget" (object ["url" .= url])
  tid <- maybe (failChrome "Target.createTarget gave no targetId") pure (field "targetId" r)
  let hub = chHub c
      find' = atomically $ do
        ss <- readTVar (hSessions hub)
        case [s | s <- M.elems ss, sesTarget s == tid] of
          (s : _) -> pure s
          [] -> retry
  found <- timeout 5000000 find'
  case found of
    Just s -> pure s
    Nothing -> do
      a <- send c Nothing "Target.attachToTarget" (object ["targetId" .= tid, "flatten" .= True])
      sid <- maybe (failChrome "Target.attachToTarget gave no sessionId") pure (field "sessionId" a)
      let s = Session sid tid
      atomically (modifyTVar' (hSessions hub) (M.insert sid s))
      pure s

closeChrome :: Chrome -> IO ()
closeChrome c = do
  _ <- tryAsync (timeout 5000000 (send c Nothing "Browser.close" (object [])))
  exited <- timeout 5000000 (waitForProcess (chProc c))
  when (exited == Nothing) $ do
    terminateProcess (chProc c)
    e2 <- timeout 3000000 (waitForProcess (chProc c))
    when (e2 == Nothing) $ do
      mpid <- getPid (chProc c)
      mapM_ (\p -> tryAsync (signalProcess sigKILL p)) mpid
      void (waitForProcess (chProc c))
  killThread (chReader c)
  markClosed (chHub c) "Chrome was closed"

chromeAlive :: Chrome -> IO Bool
chromeAlive c = do
  closed <- readTVarIO (hClosed (chHub c))
  exited <- getProcessExitCode (chProc c)
  pure (closed == Nothing && exited == Nothing)
