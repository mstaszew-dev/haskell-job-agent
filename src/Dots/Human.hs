module Dots.Human
  ( Waiting (..), WaitResult (..), Gate
  , newGate, gateWait, gateResume, gateList
  ) where

import Control.Concurrent.STM
import Control.Exception (SomeAsyncException (..), SomeException, fromException, mask, onException, throwIO, try)
import System.IO (hPutStrLn, stderr)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Dots.Types (isoTime)

data Waiting = Waiting { wDotId, wReason :: Text, wSince :: Text } deriving (Eq, Show)

instance ToJSON Waiting where
  toJSON w = object ["dotId" .= wDotId w, "reason" .= wReason w, "since" .= wSince w]

data WaitResult = Resumed | TimedOut deriving (Eq, Show)

data Entry = Entry { eToken :: Int, eResult :: TMVar WaitResult, eInfo :: Waiting }

data Gate = Gate
  { gEntries :: TVar (Map Text Entry)
  , gNext :: TVar Int
  , gChanged :: IO ()
  }

newGate :: IO () -> IO Gate
newGate cb = Gate <$> newTVarIO M.empty <*> newTVarIO 0 <*> pure cb

gateWait :: Gate -> Text -> Text -> Int -> IO WaitResult
gateWait g dotId reason timeoutUs = do
  since <- isoTime <$> getCurrentTime
  result <- newEmptyTMVarIO
  expired <- registerDelay timeoutUs
  mask $ \restore -> do
    token <- atomically $ do
      old <- M.lookup dotId <$> readTVar (gEntries g)
      mapM_ (\e -> putTMVar (eResult e) TimedOut) old
      t <- readTVar (gNext g)
      writeTVar (gNext g) (t + 1)
      modifyTVar' (gEntries g) (M.insert dotId (Entry t result (Waiting dotId reason since)))
      pure t
    let dropEntry = atomically $ do
          m <- readTVar (gEntries g)
          case M.lookup dotId m of
            Just e | eToken e == token -> writeTVar (gEntries g) (M.delete dotId m) >> pure True
            _ -> pure False
        awaitResult = do
          safeChanged g
          (res, removed) <- atomically $
            (do r <- takeTMVar result; pure (r, False))
            `orElse` (do
              readTVar expired >>= check
              done <- tryTakeTMVar result
              case done of
                Just r -> pure (r, False)
                Nothing -> do
                  modifyTVar' (gEntries g) (M.update (\e -> if eToken e == token then Nothing else Just e) dotId)
                  pure (TimedOut, True))
          if removed then safeChanged g else pure ()
          pure res
    restore awaitResult `onException` (dropEntry >>= \r -> if r then safeChanged g else pure ())

safeChanged :: Gate -> IO ()
safeChanged g = do
  r <- try (gChanged g)
  case r of
    Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
           | otherwise -> hPutStrLn stderr ("Gate on-change callback failed: " <> show (e :: SomeException))
    Right () -> pure ()

gateResume :: Gate -> Text -> IO Bool
gateResume g dotId = do
  found <- atomically $ do
    m <- readTVar (gEntries g)
    case M.lookup dotId m of
      Nothing -> pure False
      Just e -> do
        writeTVar (gEntries g) (M.delete dotId m)
        putTMVar (eResult e) Resumed
        pure True
  if found then safeChanged g else pure ()
  pure found

gateList :: Gate -> IO [Waiting]
gateList g = map eInfo . M.elems <$> readTVarIO (gEntries g)
