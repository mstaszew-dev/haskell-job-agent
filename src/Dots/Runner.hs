module Dots.Runner
  ( Job (..), Runner
  , isDue, newRunner, enqueue, tick, runnerStatus, startRunner, stopRunner
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, concurrently_)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException (..), SomeException, finally, fromException, mask, throwIO, try)
import Control.Monad (forM_, forever, when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import System.IO (hPutStrLn, stderr)
import Dots.Types

data Job = Job { jobDotId :: Text, jobTrigger :: Trigger, jobInput :: Maybe Text }
  deriving (Eq, Show)

data Runner = Runner
  { rRun :: Job -> IO ()
  , rChanged :: IO ()
  , rCurrent :: TVar (Maybe Job)
  , rQueue :: TVar [Job]
  , rAsync :: TVar (Maybe (Async ()))
  }

isDue :: Dot -> UTCTime -> Bool
isDue dot now
  | not (dotEnabled dot) = False
  | otherwise = case dotEveryMinutes dot of
      Nothing -> False
      Just mins -> case dotLastRunAt dot of
        Nothing -> True
        Just ts -> case parseIso ts of
          Nothing -> False
          Just t -> diffUTCTime now t >= fromIntegral mins * 60

newRunner :: (Job -> IO ()) -> IO () -> IO Runner
newRunner run changed = Runner run changed <$> newTVarIO Nothing <*> newTVarIO [] <*> newTVarIO Nothing

enqueue :: Runner -> Job -> IO Bool
enqueue r job = do
  ok <- atomically $ do
    cur <- readTVar (rCurrent r)
    q <- readTVar (rQueue r)
    let busy = fmap jobDotId cur == Just (jobDotId job) || any ((== jobDotId job) . jobDotId) q
    if jobTrigger job == Schedule && busy
      then pure False
      else writeTVar (rQueue r) (q ++ [job]) >> pure True
  when ok (safeChanged r)
  pure ok

tick :: Runner -> [Dot] -> UTCTime -> IO ()
tick r dots now = forM_ dots $ \d ->
  when (isDue d now) $ enqueue r (Job (dotId d) Schedule Nothing) >> pure ()

runnerStatus :: Runner -> IO (Maybe Text, [Text])
runnerStatus r = atomically $ do
  cur <- readTVar (rCurrent r)
  q <- readTVar (rQueue r)
  pure (jobDotId <$> cur, map jobDotId q)

worker :: Runner -> IO ()
worker r = forever $ mask $ \restore -> do
  job <- atomically $ do
    q <- readTVar (rQueue r)
    case q of
      [] -> retry
      (j : rest) -> writeTVar (rQueue r) rest >> writeTVar (rCurrent r) (Just j) >> pure j
  restore (do
    safeChanged r
    res <- try (rRun r job)
    case res of
      Left e -> logFailure (jobDotId job) e
      Right () -> pure ())
    `finally` (atomically (writeTVar (rCurrent r) Nothing) >> safeChanged r)

safeChanged :: Runner -> IO ()
safeChanged r = try (rChanged r) >>= either (logFailure "on-change callback") pure

logFailure :: Text -> SomeException -> IO ()
logFailure dotId e = case fromException e of
  Just (SomeAsyncException _) -> throwIO e
  Nothing -> hPutStrLn stderr ("Run of " <> T.unpack dotId <> " failed: " <> show e)

startRunner :: Runner -> Int -> IO [Dot] -> IO (Async ())
startRunner r tickUs getDots = do
  a <- async (concurrently_ (worker r) tickLoop)
  atomically (writeTVar (rAsync r) (Just a))
  pure a
  where
    tickLoop = forever $ do
      res <- try (getDots >>= \ds -> getCurrentTime >>= tick r ds)
      case res of
        Left e -> logFailure "tick" e
        Right () -> pure ()
      threadDelay tickUs

stopRunner :: Runner -> IO ()
stopRunner r = readTVarIO (rAsync r) >>= mapM_ cancel
