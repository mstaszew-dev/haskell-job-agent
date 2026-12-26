{-# LANGUAGE TemplateHaskell #-}

module Dots.Browser
  ( MailResult (..)
  , Browser (..)
  , BrowserOpts (..)
  , BrowserError (..)
  , newBrowser
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (foldM, forM, forM_, forever, unless, void, when)
import Data.Aeson (FromJSON (..), Key, Result (..), Value (..), fromJSON, object, withObject, (.!=), (.:?), (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.IORef
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dots.Cdp
import Dots.View
import Language.Haskell.TH (litE, runIO, stringL)
import Language.Haskell.TH.Syntax (addDependentFile)
import Network.URI (URI (..), URIAuth (..), parseURI)
import System.Directory (doesFileExist, makeAbsolute)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

snapshotJs :: Text
snapshotJs =
  T.pack
    $(do
        addDependentFile "src/Dots/snapshot.js"
        s <- runIO (TE.decodeUtf8 <$> BS.readFile "src/Dots/snapshot.js")
        litE (stringL (T.unpack s)))

data MailResult = MailText Text | MailNotLoggedIn Text deriving (Eq, Show)

newtype BrowserError = BrowserError Text

instance Show BrowserError where
  show (BrowserError t) = T.unpack t

instance Exception BrowserError

data Browser = Browser
  { brOpen :: Text -> IO Text
  , brRead :: Int -> IO Text
  , brFind :: Text -> IO Text
  , brClick :: Text -> IO Text
  , brType :: Text -> Text -> Bool -> IO Text
  , brSelect :: Text -> Text -> IO Text
  , brUpload :: Text -> FilePath -> IO Text
  , brBack :: IO Text
  , brLinks :: IO [Text]
  , brMail :: Text -> IO MailResult
  , brFront :: IO ()
  , brClose :: IO ()
  }

data BrowserOpts = BrowserOpts
  { boChrome, boProfile :: FilePath
  , boHeadless :: Bool
  , boMailHost :: Maybe Text
  , boUrlGuard :: Text -> IO (Either Text URI)
  }

data Live = Live
  { lvChrome :: Chrome
  , lvWatcher :: ThreadId
  , lvWork :: Session
  , lvMail :: Maybe Session
  }

data Env = Env
  { evOpts :: BrowserOpts
  , evLive :: IORef (Maybe Live)
  , evLock :: MVar ()
  , evMail :: TVar (Maybe Text)
  }

data Frame = Frame {frSes :: Session, _frId :: Text, frCtx :: Int, frChain :: [(Session, Text)]}

data FrameSnap = FrameSnap {fsText :: Text, fsControls :: [Control], fsCaptcha :: Bool, fsLinks :: [Text]}

instance FromJSON FrameSnap where
  parseJSON = withObject "FrameSnap" $ \o ->
    FrameSnap <$> o .:? "text" .!= "" <*> o .:? "controls" .!= [] <*> o .:? "captcha" .!= False <*> o .:? "links" .!= []

fail' :: Text -> IO a
fail' = throwIO . BrowserError

path :: [Key] -> Value -> Maybe Value
path ks v = foldM (\acc k -> case acc of Object o -> KM.lookup k o; _ -> Nothing) v ks

str :: Maybe Value -> Maybe Text
str (Just (String t)) = Just t
str _ = Nothing

num :: Maybe Value -> Maybe Int
num v = case fmap fromJSON v of
  Just (Success n) -> Just n
  _ -> Nothing

doubles :: Maybe Value -> [Double]
doubles v = case fmap fromJSON v of
  Just (Success xs) -> xs
  _ -> []

tryAsync :: IO a -> IO (Either SomeException a)
tryAsync = tryJust (\e -> if isJust (fromException e :: Maybe SomeAsyncException) then Nothing else Just e)

tryChrome :: IO a -> IO (Either ChromeError a)
tryChrome = try

hostOf :: Text -> Maybe Text
hostOf u = do
  uri <- parseURI (T.unpack u)
  a <- uriAuthority uri
  pure (T.toLower (T.pack (uriRegName a)))

isBlocked :: BrowserOpts -> Text -> Bool
isBlocked o h = h == "linkedin.com" || ".linkedin.com" `T.isSuffixOf` h || Just h == (T.toLower <$> boMailHost o)

patternsFor :: BrowserOpts -> [Text]
patternsFor o =
  ["*://linkedin.com/*", "*://*.linkedin.com/*"]
    <> concat [["*://" <> h <> "/*", "*://" <> h <> ":*/*"] | Just h <- [boMailHost o]]

enableGuards :: Chrome -> BrowserOpts -> Session -> IO ()
enableGuards c o s = do
  _ <- send c (Just s) "Page.enable" (object [])
  void (send c (Just s) "Fetch.enable" (object ["patterns" .= [object ["urlPattern" .= p] | p <- patternsFor o]]))

watcher :: Chrome -> Env -> IO ()
watcher c env = do
  ch <- events c
  forever $ do
    (msid, method, params) <- atomically (readTChan ch)
    case method of
      "Target.attachedToTarget"
        | Just sid <- str (path ["sessionId"] params)
        , Just ty <- str (path ["targetInfo", "type"] params)
        , ty `elem` ["page", "iframe"] ->
            spawn (enableGuards c (evOpts env) (Session sid ""))
      "Page.javascriptDialogOpening"
        | Just sid <- msid -> spawn $ do
            let ty = fromMaybe "" (str (path ["type"] params))
            void (send c (Just (Session sid "")) "Page.handleJavaScriptDialog" (object ["accept" .= (ty `elem` ["alert", "beforeunload"])]))
      "Fetch.requestPaused"
        | Just sid <- msid
        , Just rid <- str (path ["requestId"] params) -> spawn $ do
            mail <- readTVarIO (evMail env)
            let url = fromMaybe "" (str (path ["request", "url"] params))
                allow = Just sid == mail && isJust (boMailHost (evOpts env)) && (T.toLower <$> boMailHost (evOpts env)) == hostOf url
            if allow
              then void (send c (Just (Session sid "")) "Fetch.continueRequest" (object ["requestId" .= rid]))
              else void (send c (Just (Session sid "")) "Fetch.failRequest" (object ["requestId" .= rid, "errorReason" .= ("BlockedByClient" :: Text)]))
      _ -> pure ()
  where
    spawn act = void (forkIO (void (tryAsync act)))

openTab :: Chrome -> BrowserOpts -> IO Session
openTab c o = do
  s <- newTarget c "about:blank"
  enableGuards c o s
  pure s

discard :: Live -> IO ()
discard l = do
  killThread (lvWatcher l)
  void (tryAsync (closeChrome (lvChrome l)))

ensure :: Env -> IO Live
ensure env = do
  ml <- readIORef (evLive env)
  alive <- maybe (pure False) (chromeAlive . lvChrome) ml
  live <- case ml of
    Just l | alive -> pure l
    _ -> do
      forM_ ml discard
      atomically (writeTVar (evMail env) Nothing)
      let o = evOpts env
      c <- launchChrome (boChrome o) (boProfile o) (boHeadless o)
      tid <- forkIO (void (tryAsync (watcher c env)))
      s <- openTab c o `onException` (killThread tid >> closeChrome c)
      let l = Live c tid s Nothing
      writeIORef (evLive env) (Just l)
      pure l
  sessions <- attachedSessions (lvChrome live)
  if lvWork live `elem` sessions
    then pure live
    else do
      s <- openTab (lvChrome live) (evOpts env)
      let l = live {lvWork = s}
      writeIORef (evLive env) (Just l)
      pure l

setLive :: Env -> Live -> IO ()
setLive env = writeIORef (evLive env) . Just

targetInfo :: Chrome -> Session -> IO (Text, Text)
targetInfo c s = do
  r <- send c Nothing "Target.getTargetInfo" (object ["targetId" .= sesTarget s])
  pure (fromMaybe "" (str (path ["targetInfo", "url"] r)), fromMaybe "" (str (path ["targetInfo", "title"] r)))

waitReady :: Chrome -> Session -> IO ()
waitReady c s = do
  start <- getMonotonicTime
  let go = do
        r <- timeout 3000000 (tryChrome (send c (Just s) "Runtime.evaluate" (object ["expression" .= ("document.readyState" :: Text), "returnByValue" .= True])))
        now <- getMonotonicTime
        case r of
          Just (Right v) | str (path ["result", "value"] v) == Just "complete" -> pure ()
          _ -> when (now - start < 15) (threadDelay 100000 >> go)
  go

settle :: Chrome -> Session -> IO ()
settle c s = waitReady c s >> threadDelay 1200000 >> waitReady c s

frameIds :: Value -> [Text]
frameIds node = maybe [] pure (str (path ["frame", "id"] node)) <> concat [frameIds ch | Just (Array cs) <- [path ["childFrames"] node], ch <- foldr (:) [] cs]

framesOf :: Chrome -> [Session] -> [(Session, Text)] -> Session -> IO [Frame]
framesOf c sessions chain sess = do
  tree <- send c (Just sess) "Page.getFrameTree" (object [])
  let ids = maybe [] frameIds (path ["frameTree"] tree)
  local <- fmap concat . forM ids $ \fid -> do
    r <- tryChrome (send c (Just sess) "Page.createIsolatedWorld" (object ["frameId" .= fid, "worldName" .= ("dots" :: Text)]))
    pure $ case r of
      Right v | Just ctx <- num (path ["executionContextId"] v) -> [Frame sess fid ctx chain]
      _ -> []
  let others = [s | s <- sessions, sesId s /= sesId sess, sesTarget s `notElem` (sesTarget sess : ids), sesTarget s `notElem` map (sesTarget . fst) chain]
  kids <-
    if null others
      then pure []
      else do
        _ <- tryChrome (send c (Just sess) "DOM.enable" (object []))
        _ <- tryChrome (send c (Just sess) "DOM.getDocument" (object ["depth" .= (0 :: Int)]))
        fmap concat . forM others $ \s -> do
          o <- tryChrome (send c (Just sess) "DOM.getFrameOwner" (object ["frameId" .= sesTarget s]))
          case o of
            Right _ -> framesOf c sessions (chain <> [(sess, sesTarget s)]) s
            Left _ -> pure []
  pure (local <> kids)

framesIn :: Chrome -> Session -> IO [Frame]
framesIn c root = do
  sessions <- attachedSessions c
  framesOf c sessions [] root

checkExc :: Value -> IO ()
checkExc r = case path ["exceptionDetails"] r of
  Just d -> fail' ("Page script failed: " <> fromMaybe "" (str (path ["exception", "description"] d) `orElse` str (path ["text"] d)))
  Nothing -> pure ()
  where
    orElse (Just a) _ = Just a
    orElse Nothing b = b

evalFrame :: Chrome -> Frame -> Text -> IO Value
evalFrame c fr expr = do
  r <- send c (Just (frSes fr)) "Runtime.evaluate" (object ["expression" .= expr, "contextId" .= frCtx fr, "returnByValue" .= True])
  checkExc r
  pure (fromMaybe Null (path ["result", "value"] r))

callOn :: Chrome -> Session -> Text -> Text -> [Value] -> IO Value
callOn c s oid fn args = do
  r <- send c (Just s) "Runtime.callFunctionOn" (object ["objectId" .= oid, "functionDeclaration" .= fn, "arguments" .= [object ["value" .= a] | a <- args], "returnByValue" .= True])
  checkExc r
  pure (fromMaybe Null (path ["result", "value"] r))

snapshotOf :: Chrome -> Session -> IO (Snapshot, [Text])
snapshotOf c root = do
  frs <- framesIn c root
  snaps <- fmap concat . forM (zip [0 :: Int ..] frs) $ \(i, fr) -> do
    r <- tryAsync (evalFrame c fr (snapshotJs <> "(\"f" <> T.pack (show i) <> "-\")"))
    pure $ case r of
      Right v | Success fs <- fromJSON v -> [(i, fs)]
      _ -> []
  (url, title) <- targetInfo c root
  let mainText = case snaps of ((0, fs) : _) -> fsText fs; _ -> ""
      extras = [fsText fs | (i, fs) <- snaps, i /= 0, not (T.null (T.strip (fsText fs)))]
      txt = if null extras then mainText else mainText <> "\n--- (frames) ---\n" <> T.intercalate "\n---\n" extras
      snap = Snapshot url title (any (fsCaptcha . snd) snaps) (concatMap (fsControls . snd) snaps) txt
  pure (snap, nub (concatMap (fsLinks . snd) snaps))

viewOf :: Chrome -> Session -> Int -> IO Text
viewOf c root part = do
  (s, _) <- snapshotOf c root
  pure (renderView s part)

findElement :: Chrome -> Session -> Text -> IO (Frame, Text)
findElement c root ref = do
  idx <- case T.stripPrefix "f" ref >>= \r -> case T.splitOn "-" r of
    [a, b] | not (T.null a), not (T.null b), T.all isDigit a, T.all isDigit b -> Just (read (T.unpack a) :: Int)
    _ -> Nothing of
    Just i -> pure i
    Nothing -> fail' ("Bad ref \"" <> ref <> "\". Use a ref like f0-12 from browser_read.")
  frs <- framesIn c root
  let missing = fail' ("No control " <> ref <> " on the page now. Call browser_read again.")
  case drop idx frs of
    [] -> missing
    (fr : _) -> do
      r <- send c (Just (frSes fr)) "Runtime.evaluate" (object ["expression" .= ("document.querySelector('[data-dots-ref=\"" <> ref <> "\"]')" :: Text), "contextId" .= frCtx fr])
      case str (path ["result", "objectId"] r) of
        Just oid -> pure (fr, oid)
        Nothing -> missing

chainOffset :: Chrome -> [(Session, Text)] -> IO (Double, Double)
chainOffset c = foldM step (0, 0)
  where
    step (ax, ay) (ps, fid) = do
      _ <- send c (Just ps) "DOM.enable" (object [])
      _ <- send c (Just ps) "DOM.getDocument" (object ["depth" .= (0 :: Int)])
      o <- send c (Just ps) "DOM.getFrameOwner" (object ["frameId" .= fid])
      bn <- maybe (fail' "No frame owner") pure (num (path ["backendNodeId"] o))
      m <- send c (Just ps) "DOM.getBoxModel" (object ["backendNodeId" .= bn])
      case doubles (path ["model", "content"] m) of
        (x : y : _) -> pure (ax + x, ay + y)
        _ -> fail' "No frame box"

jsClick :: Chrome -> Frame -> Text -> IO ()
jsClick c fr oid = void (callOn c (frSes fr) oid "function(){this.click()}" [])

clickElement :: Chrome -> Session -> Frame -> Text -> IO ()
clickElement c root fr oid = do
  _ <- callOn c (frSes fr) oid "function(){this.scrollIntoView({block:'center',inline:'center'})}" []
  st <-
    callOn c (frSes fr) oid
      "function(){var r=this.getBoundingClientRect();if(r.width===0||r.height===0)return 'bad';var e=this.ownerDocument.elementFromPoint(r.left+r.width/2,r.top+r.height/2);return e&&(e===this||this.contains(e))?'ok':'bad'}"
      []
  q <- tryChrome (send c (Just (frSes fr)) "DOM.getContentQuads" (object ["objectId" .= oid]))
  let quad = case q of
        Right v -> case path ["quads"] v of
          Just (Array qs) | (first : _) <- foldr (:) [] qs -> doubles (Just first)
          _ -> []
        Left _ -> []
  case (st, quad) of
    (String "ok", [x1, y1, x2, y2, x3, y3, x4, y4]) -> do
      off <- tryChrome (chainOffset c (frChain fr))
      case off of
        Right (ox, oy) -> do
          let x = ox + (x1 + x2 + x3 + x4) / 4
              y = oy + (y1 + y2 + y3 + y4) / 4
              mouse t = send c (Just root) "Input.dispatchMouseEvent" (object (["type" .= (t :: Text), "x" .= x, "y" .= y] <> ["button" .= ("left" :: Text) | t /= "mouseMoved"] <> ["clickCount" .= (1 :: Int) | t /= "mouseMoved"]))
          mapM_ mouse ["mouseMoved", "mousePressed", "mouseReleased"]
        Left _ -> jsClick c fr oid
    _ -> jsClick c fr oid

previousEntry :: Chrome -> Session -> IO (Maybe Int)
previousEntry c s = do
  h <- send c (Just s) "Page.getNavigationHistory" (object [])
  let cur = fromMaybe 0 (num (path ["currentIndex"] h))
      entries = case path ["entries"] h of
        Just (Array es) -> foldr (:) [] es
        _ -> []
  pure $ case (cur > 0, drop (cur - 1) entries) of
    (True, e : _)
      | maybe True (\u -> u == "" || u == "about:blank") (str (path ["url"] e)) -> Nothing
      | otherwise -> num (path ["id"] e)
    _ -> Nothing

goBackRaw :: Chrome -> Session -> IO ()
goBackRaw c s = do
  prev <- previousEntry c s
  case prev of
    Just eid -> void (send c (Just s) "Page.navigateToHistoryEntry" (object ["entryId" .= eid]))
    Nothing -> void (send c (Just s) "Page.navigate" (object ["url" .= ("about:blank" :: Text)]))

verdict :: BrowserOpts -> Text -> IO (Maybe Text)
verdict o url
  | url == "about:blank" || T.null url = pure Nothing
  | "chrome-error:" `T.isPrefixOf` url = pure (Just "That page did not load or is blocked (LinkedIn and private hosts are blocked).")
  | otherwise = case hostOf url of
      Just h
        | any (`T.isPrefixOf` T.toLower url) ["http://", "https://"] ->
            if isBlocked o h
              then pure (Just (left h (h <> " is not allowed for applying")))
              else either (Just . left h) (const Nothing) <$> boUrlGuard o url
      _ -> pure (Just (left (T.take 40 url) "not a web page"))
  where
    left h why = "Left a page that is not allowed (" <> h <> "): " <> why

checkWork :: Env -> Live -> IO ()
checkWork env live = do
  let c = lvChrome live
  (url, _) <- targetInfo c (lvWork live)
  v <- verdict (evOpts env) url
  forM_ v $ \why -> do
    _ <- tryChrome (goBackRaw c (lvWork live))
    waitReady c (lvWork live)
    fail' why

drain :: TChan a -> IO [a]
drain ch = do
  m <- atomically (tryReadTChan ch)
  case m of
    Nothing -> pure []
    Just x -> (x :) <$> drain ch

findPopup :: Session -> [(Maybe Text, Text, Value)] -> Maybe Text
findPopup work evs = case [tid | (_, "Target.targetCreated", p) <- evs, str (path ["targetInfo", "type"] p) == Just "page", str (path ["targetInfo", "openerId"] p) == Just (sesTarget work), Just tid <- [str (path ["targetInfo", "targetId"] p)]] of
  [] -> Nothing
  xs -> Just (last xs)

sessionFor :: Chrome -> Text -> IO Session
sessionFor c tid = do
  found <- timeout 5000000 (poll (50 :: Int))
  case found of
    Just (Just s) -> pure s
    _ -> do
      a <- send c Nothing "Target.attachToTarget" (object ["targetId" .= tid, "flatten" .= True])
      sid <- maybe (fail' "Could not attach to the new tab") pure (str (path ["sessionId"] a))
      pure (Session sid tid)
  where
    poll 0 = pure Nothing
    poll n = do
      ss <- attachedSessions c
      case [s | s <- ss, sesTarget s == tid] of
        (s : _) -> pure (Just s)
        [] -> threadDelay 100000 >> poll (n - 1)

waitUrl :: Chrome -> Session -> IO ()
waitUrl c s = go (50 :: Int)
  where
    go 0 = pure ()
    go n = do
      r <- tryChrome (targetInfo c s)
      case r of
        Right (u, _) | not (T.null u), u /= "about:blank" -> pure ()
        _ -> threadDelay 100000 >> go (n - 1)

finish :: Env -> TChan (Maybe Text, Text, Value) -> Int -> IO Text
finish env ch part = do
  live0 <- ensure env
  let c = lvChrome live0
  settle c (lvWork live0)
  evs <- drain ch
  live <- case findPopup (lvWork live0) evs of
    Nothing -> pure live0
    Just tid -> do
      s <- sessionFor c tid
      enableGuards c (evOpts env) s
      waitUrl c s
      let l = live0 {lvWork = s}
      setLive env l
      settle c s
      pure l
  checkWork env live
  awaitFrames c (lvWork live)
  viewOf c (lvWork live) part

awaitFrames :: Chrome -> Session -> IO ()
awaitFrames c s = do
  r <- tryChrome (send c (Just s) "Runtime.evaluate" (object ["expression" .= ("document.querySelectorAll('iframe').length" :: Text), "returnByValue" .= True]))
  let want = either (const 0) (fromMaybe 0 . num . path ["result", "value"]) r
  when (want > (0 :: Int)) (go want (30 :: Int))
  where
    go _ 0 = pure ()
    go want n = do
      frs <- tryChrome (framesIn c s)
      case frs of
        Right fs | length fs > want -> pure ()
        _ -> threadDelay 100000 >> go want (n - 1)

withLock :: Env -> IO a -> IO a
withLock env act =
  withMVar (evLock env) (const act) `catch` \(ChromeError m) -> fail' m

action :: Env -> (Chrome -> Session -> TChan (Maybe Text, Text, Value) -> IO a) -> IO a
action env f = withLock env $ do
  live <- ensure env
  ch <- events (lvChrome live)
  f (lvChrome live) (lvWork live) ch

newBrowser :: BrowserOpts -> IO Browser
newBrowser opts = do
  live <- newIORef Nothing
  lock <- newMVar ()
  mailV <- newTVarIO Nothing
  mailLoginRef <- newIORef False
  let env = Env opts live lock mailV
      withEl ref k = action env $ \c root ch -> do
        (fr, oid) <- findElement c root ref
        k c root fr oid
        finish env ch 1
  pure
    Browser
      { brOpen = \url -> action env $ \c root ch -> do
          let host = hostOf url
          forM_ host $ \h -> when (isBlocked opts h) (fail' (h <> " is not allowed for applying"))
          g <- boUrlGuard opts url
          either fail' (const (pure ())) g
          _ <- send c (Just root) "Page.navigate" (object ["url" .= url])
          finish env ch 1
      , brRead = \part -> withLock env $ do
          l <- ensure env
          viewOf (lvChrome l) (lvWork l) part
      , brFind = \q -> withLock env $ do
          l <- ensure env
          (s, _) <- snapshotOf (lvChrome l) (lvWork l)
          pure (findInView s q)
      , brClick = \ref -> withEl ref $ \c root fr oid -> clickElement c root fr oid
      , brType = \ref txt submit -> do
          when (T.length txt > 4000) (fail' "Text is too long (max 4000 characters).")
          withEl ref $ \c root fr oid -> do
            _ <- callOn c (frSes fr) oid "function(){this.focus();if(typeof this.select==='function')this.select();else document.execCommand('selectAll')}" []
            _ <- send c (Just root) "Input.insertText" (object ["text" .= txt])
            _ <-
              callOn c (frSes fr) oid
                "function(t){var cur=this.isContentEditable?this.innerText:this.value;if(cur!==t&&!this.isContentEditable){var d=Object.getOwnPropertyDescriptor(Object.getPrototypeOf(this),'value');if(d&&d.set)d.set.call(this,t);else this.value=t}this.dispatchEvent(new Event('input',{bubbles:true}));this.dispatchEvent(new Event('change',{bubbles:true}))}"
                [String txt]
            when submit $ do
              let key t = send c (Just root) "Input.dispatchKeyEvent" (object (["type" .= (t :: Text), "key" .= ("Enter" :: Text), "code" .= ("Enter" :: Text), "windowsVirtualKeyCode" .= (13 :: Int)] <> ["text" .= ("\r" :: Text) | t == "keyDown"]))
              mapM_ key ["keyDown", "keyUp"]
      , brSelect = \ref v -> withEl ref $ \c _ fr oid -> do
          r <-
            callOn c (frSes fr) oid
              "function(v){if(this.tagName!=='SELECT')return 'notselect';var o=[].slice.call(this.options);var l=v.toLowerCase();var m=o.find(function(x){return x.textContent.trim()===v})||o.find(function(x){return x.value===v})||o.find(function(x){return x.textContent.trim().toLowerCase()===l})||o.find(function(x){return x.value.toLowerCase()===l});if(!m)return 'nomatch';this.selectedIndex=m.index;this.dispatchEvent(new Event('input',{bubbles:true}));this.dispatchEvent(new Event('change',{bubbles:true}));return 'ok'}"
              [String v]
          case r of
            String "ok" -> pure ()
            String "notselect" -> fail' (ref <> " is not a select. Use browser_type or browser_click.")
            _ -> fail' ("The select has no option \"" <> v <> "\". Use browser_find to see its options.")
      , brUpload = \ref file -> do
          abs' <- makeAbsolute file
          ok <- doesFileExist abs'
          unless ok (fail' ("File not found: " <> T.pack file))
          withEl ref $ \c root fr oid -> do
            kind <- callOn c (frSes fr) oid "function(){return this.tagName==='INPUT'&&this.type==='file'?'file':'other'}" []
            if kind == String "file"
              then void (send c (Just (frSes fr)) "DOM.setFileInputFiles" (object ["files" .= [abs'], "objectId" .= oid]))
              else do
                chan <- events c
                _ <- send c (Just (frSes fr)) "Page.enable" (object [])
                _ <- send c (Just (frSes fr)) "DOM.enable" (object [])
                _ <- send c (Just (frSes fr)) "Page.setInterceptFileChooserDialog" (object ["enabled" .= True])
                (do
                    clickElement c root fr oid
                    got <- timeout 10000000 (atomically (waitChooser chan))
                    case got of
                      Nothing -> fail' "No file chooser opened. Use a ref that opens a file upload."
                      Just bn -> void (send c (Just (frSes fr)) "DOM.setFileInputFiles" (object ["files" .= [abs'], "backendNodeId" .= bn])))
                  `finally` void (tryChrome (send c (Just (frSes fr)) "Page.setInterceptFileChooserDialog" (object ["enabled" .= False])))
      , brBack = action env $ \c root ch -> do
          prev <- previousEntry c root
          when (isNothing prev) (fail' "There is no earlier page to go back to.")
          goBackRaw c root
          finish env ch 1
      , brLinks = withLock env $ do
          l <- ensure env
          snd <$> snapshotOf (lvChrome l) (lvWork l)
      , brMail = \url -> withLock env $ do
          l0 <- ensure env
          let c = lvChrome l0
          sessions <- attachedSessions c
          ms <- case lvMail l0 of
            Just s | s `elem` sessions -> pure s
            _ -> do
              s <- openTab c opts
              setLive env l0 {lvMail = Just s}
              pure s
          atomically (writeTVar mailV (Just (sesId ms)))
          _ <- send c (Just ms) "Page.navigate" (object ["url" .= url])
          waitReady c ms
          threadDelay 3600000
          waitReady c ms
          (final, _) <- targetInfo c ms
          if hostOf final /= hostOf url
            then do
              writeIORef mailLoginRef True
              void (tryChrome (send c Nothing "Target.activateTarget" (object ["targetId" .= sesTarget ms])))
              pure (MailNotLoggedIn (fromMaybe final (hostOf final)))
            else do
              writeIORef mailLoginRef False
              r <- send c (Just ms) "Runtime.evaluate" (object ["expression" .= ("document.body ? document.body.innerText : ''" :: Text), "returnByValue" .= True])
              pure (MailText (T.take 2500 (fromMaybe "" (str (path ["result", "value"] r)))))
      , brFront = withLock env $ do
          ml <- readIORef live
          alive <- maybe (pure False) (chromeAlive . lvChrome) ml
          needMail <- readIORef mailLoginRef
          forM_ ml $ \l -> when alive $ do
            let target = case (needMail, lvMail l) of
                  (True, Just ms) -> ms
                  _ -> lvWork l
            void (tryChrome (send (lvChrome l) Nothing "Target.activateTarget" (object ["targetId" .= sesTarget target])))
      , brClose = withMVar lock $ \_ -> do
          ml <- readIORef live
          writeIORef live Nothing
          forM_ ml discard
      }
  where
    waitChooser chan = do
      (_, m, p) <- readTChan chan
      if m == "Page.fileChooserOpened"
        then maybe retry' pure (num (path ["backendNodeId"] p))
        else waitChooser chan
    retry' = retry
