module Dots.Fakes
  ( Seen (..)
  , Rig (..)
  , modelFrom
  , scripted
  , say
  , callOf
  , calls
  , noon
  , withRig
  , newDot
  , seenOf
  ) where

import Control.Exception (bracket, throwIO)
import Data.Aeson (Value, encode)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime, utc)
import Dots.Agent
import Dots.Config
import Dots.Human (newGate)
import Dots.Llm hiding (Attempt (..))
import Dots.Runner (Job)
import Dots.Store
import Dots.Types
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

data Seen = Seen {seenMax :: Int, seenMsgs :: [ChatMsg], seenTools :: [ToolSpec]}
  deriving (Show)

data Rig = Rig
  { rigDeps :: Deps
  , rigStore :: Store
  , rigEvents :: IORef [Event]
  , rigNotified :: IORef [(Text, Text)]
  , rigLogs :: IORef [Text]
  , rigApplied :: IORef [(Dot, Job)]
  }

noon :: UTCTime
noon = UTCTime (fromGregorian 2026 12 14) (secondsToDiffTime (12 * 3600))

modelFrom :: Int -> (Int -> [ChatMsg] -> [ToolSpec] -> IO Reply) -> IO (Model, IORef [Seen])
modelFrom limit f = do
  seen <- newIORef []
  let chat n msgs tools = modifyIORef seen (++ [Seen n msgs tools]) >> f n msgs tools
  pure (Model "fake" chat (pure limit) (pure True), seen)

scripted :: [Reply] -> IO (Model, IORef [Seen])
scripted replies = do
  queue <- newIORef replies
  modelFrom 8192 $ \_ _ _ -> do
    q <- readIORef queue
    case q of
      [] -> throwIO (LlmError "no more replies")
      r : rest -> writeIORef queue rest >> pure r

say :: Text -> Reply
say t = Reply t []

callOf :: Text -> Value -> Text -> ToolCall
callOf name args cid = ToolCall cid name (TE.decodeUtf8 (LBS.toStrict (encode args)))

calls :: [ToolCall] -> Reply
calls = Reply ""

seenOf :: IORef [Seen] -> IO [Seen]
seenOf = readIORef

withRig :: (Rig -> IO a) -> IO a
withRig act = withSystemTempDirectory "dots-agent" $ \dir ->
  bracket (openStore (dir </> "dots.db")) closeStore $ \store -> do
    cfg <- loadConfig [("DOTS_WORKER_ID", "test"), ("HOME", dir), ("DOTS_PUBLIC_DIR", dir)]
    gate <- newGate (pure ())
    events <- newIORef []
    notified <- newIORef []
    logs <- newIORef []
    applied <- newIORef []
    (model, _) <- modelFrom 8192 (\_ _ _ -> throwIO (LlmError "no model"))
    let deps =
          Deps
            { dStore = store
            , dModel = model
            , dGate = gate
            , dEvents = \e -> modifyIORef events (++ [e])
            , dNotify = \t b -> modifyIORef notified (++ [(t, b)])
            , dNow = pure noon
            , dTz = utc
            , dFetch = \_ -> pure (Left "no network in tests")
            , dLog = \t -> modifyIORef logs (++ [t])
            , dCfg = cfg
            , dApplyRun = \d j -> modifyIORef applied (++ [(d, j)])
            }
    act (Rig deps store events notified logs applied)

newDot :: Rig -> Maybe Int -> Toolset -> IO Dot
newDot rig every ts = createDot (rigStore rig) (DotInput "Watcher" "Watch things" every True ts)
