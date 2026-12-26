module Dots.RunnerSpec (spec) where

import Control.Concurrent.Async (cancel)
import Control.Concurrent.MVar
import Control.Exception (throwIO, ErrorCall (..))
import Control.Concurrent.Async (waitCatch)
import Data.IORef
import Data.Text (Text)
import Data.Time
import Dots.Runner
import Dots.Types
import Test.Hspec

mkDot :: Maybe Int -> Bool -> Maybe String -> Dot
mkDot ev en lr = Dot
  { dotId = "d1", dotName = "n", dotGoal = "g", dotEveryMinutes = ev, dotEnabled = en
  , dotToolset = Basic, dotMemory = "", dotCreatedAt = "2026-12-14T09:00:00.000Z"
  , dotLastRunAt = fmap (\s -> isoTime (read s)) lr }

t0 :: UTCTime
t0 = read "2026-12-14 10:00:00 UTC"

job :: Text -> Trigger -> Job
job i t = Job i t Nothing

spec :: Spec
spec = do
  describe "isDue" $ do
    it "is false when disabled" $ isDue (mkDot (Just 5) False Nothing) t0 `shouldBe` False
    it "is false without interval" $ isDue (mkDot Nothing True Nothing) t0 `shouldBe` False
    it "is true when never run" $ isDue (mkDot (Just 5) True Nothing) t0 `shouldBe` True
    it "is false before the interval" $
      isDue (mkDot (Just 5) True (Just "2026-12-14 09:56:00 UTC")) t0 `shouldBe` False
    it "is true at exactly the interval" $
      isDue (mkDot (Just 5) True (Just "2026-12-14 09:55:00 UTC")) t0 `shouldBe` True
    it "is true after the interval" $
      isDue (mkDot (Just 5) True (Just "2026-12-14 09:00:00 UTC")) t0 `shouldBe` True

  describe "Runner" $ do
    it "runs queued jobs FIFO and reports status" $ do
      started <- newEmptyMVar
      release <- newEmptyMVar
      order <- newIORef []
      let run j = do
            modifyIORef' order (jobDotId j :)
            putMVar started ()
            takeMVar release
      r <- newRunner run (pure ())
      w <- startRunner r 60000000 (pure [])
      enqueue r (job "a" Manual) `shouldReturn` True
      takeMVar started
      enqueue r (job "b" Manual) `shouldReturn` True
      enqueue r (job "c" Manual) `shouldReturn` True
      runnerStatus r `shouldReturn` (Just "a", ["b", "c"])
      putMVar release ()
      takeMVar started
      putMVar release ()
      takeMVar started
      putMVar release ()
      readIORef order `shouldReturn` ["c", "b", "a"]
      cancel w

    it "refuses a schedule job for a dot running or queued, but queues manual" $ do
      started <- newEmptyMVar
      release <- newEmptyMVar
      r <- newRunner (\_ -> putMVar started () >> takeMVar release) (pure ())
      w <- startRunner r 60000000 (pure [])
      enqueue r (job "a" Manual) `shouldReturn` True
      takeMVar started
      enqueue r (job "a" Schedule) `shouldReturn` False
      enqueue r (job "a" Manual) `shouldReturn` True
      enqueue r (job "b" Schedule) `shouldReturn` True
      enqueue r (job "b" Schedule) `shouldReturn` False
      runnerStatus r `shouldReturn` (Just "a", ["a", "b"])
      putMVar release ()
      takeMVar started >> putMVar release ()
      takeMVar started >> putMVar release ()
      cancel w

    it "keeps working after a job throws" $ do
      ran <- newEmptyMVar
      r <- newRunner (\j -> if jobDotId j == "bad" then throwIO (ErrorCall "boom") else putMVar ran (jobDotId j)) (pure ())
      w <- startRunner r 60000000 (pure [])
      _ <- enqueue r (job "bad" Manual)
      _ <- enqueue r (job "good" Manual)
      takeMVar ran `shouldReturn` "good"
      cancel w

    it "tick queues only due dots, once" $ do
      started <- newEmptyMVar
      release <- newEmptyMVar
      r <- newRunner (\_ -> putMVar started () >> takeMVar release) (pure ())
      w <- startRunner r 60000000 (pure [])
      let due = mkDot (Just 5) True Nothing
          idle = (mkDot Nothing True Nothing) { dotId = "idle" }
      tick r [due, idle] t0
      takeMVar started
      tick r [due, idle] t0
      runnerStatus r `shouldReturn` (Just "d1", [])
      putMVar release ()
      cancel w

    it "calls on-change when the queue changes" $ do
      n <- newIORef (0 :: Int)
      r <- newRunner (\_ -> pure ()) (modifyIORef' n (+ 1))
      _ <- enqueue r (job "a" Manual)
      readIORef n >>= (`shouldSatisfy` (>= 1))

    it "a throwing on-change callback does not stop later jobs" $ do
      ran <- newEmptyMVar
      r <- newRunner (putMVar ran . jobDotId) (throwIO (ErrorCall "cb"))
      w <- startRunner r 60000000 (pure [])
      _ <- enqueue r (job "a" Manual)
      _ <- enqueue r (job "b" Manual)
      takeMVar ran `shouldReturn` "a"
      takeMVar ran `shouldReturn` "b"
      cancel w

    it "clears the current job after a cancel" $ do
      started <- newEmptyMVar
      r <- newRunner (\_ -> putMVar started () >> (newEmptyMVar >>= takeMVar)) (pure ())
      w <- startRunner r 60000000 (pure [])
      _ <- enqueue r (job "a" Manual)
      takeMVar started
      runnerStatus r `shouldReturn` (Just "a", [])
      cancel w
      _ <- waitCatch w
      runnerStatus r `shouldReturn` (Nothing, [])
