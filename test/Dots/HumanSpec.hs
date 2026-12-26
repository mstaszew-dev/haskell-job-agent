module Dots.HumanSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, wait)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (ErrorCall (..), throwIO)
import Data.IORef
import Dots.Human
import Dots.Types (parseIso)
import Test.Hspec

waitUntilListed :: Gate -> Int -> IO ()
waitUntilListed g n = do
  xs <- gateList g
  if length xs >= n then pure () else threadDelay 200 >> waitUntilListed g n

spec :: Spec
spec = describe "Human gate" $ do
  it "resume unknown returns False" $ do
    g <- newGate (pure ())
    gateResume g "nope" `shouldReturn` False

  it "times out and removes the entry, calling on-change" $ do
    n <- newIORef (0 :: Int)
    g <- newGate (modifyIORef' n (+ 1))
    gateWait g "d1" "captcha" 10000 `shouldReturn` TimedOut
    gateList g `shouldReturn` []
    readIORef n `shouldReturn` 2

  it "lists a waiting dot with ISO since, and resume ends the wait" $ do
    g <- newGate (pure ())
    w <- async (gateWait g "d1" "login" 5000000)
    waitUntilListed g 1
    [Waiting i r s] <- gateList g
    (i, r) `shouldBe` ("d1", "login")
    parseIso s `shouldSatisfy` (/= Nothing)
    gateResume g "d1" `shouldReturn` True
    wait w `shouldReturn` Resumed
    gateList g `shouldReturn` []
    gateResume g "d1" `shouldReturn` False

  it "a second wait for the same dot ends the first as timeout" $ do
    g <- newGate (pure ())
    w1 <- async (gateWait g "d1" "first" 5000000)
    waitUntilListed g 1
    w2 <- async (gateWait g "d1" "second" 5000000)
    wait w1 `shouldReturn` TimedOut
    waitUntilListed g 1
    map wReason <$> gateList g `shouldReturn` ["second"]
    gateResume g "d1" `shouldReturn` True
    wait w2 `shouldReturn` Resumed

  it "calls on-change outside STM (callback can run STM)" $ do
    tv <- newTVarIO (0 :: Int)
    done <- newEmptyMVar
    g <- newGate (atomically (modifyTVar' tv (+ 1)) >> tryPutMVar done () >> pure ())
    gateWait g "d1" "x" 10000 `shouldReturn` TimedOut
    takeMVar done
    readTVarIO tv >>= (`shouldSatisfy` (>= 2))

  it "cancelling a blocked wait removes its entry" $ do
    g <- newGate (pure ())
    w <- async (gateWait g "d1" "x" 5000000)
    waitUntilListed g 1
    cancel w
    gateList g `shouldReturn` []
    gateResume g "d1" `shouldReturn` False

  it "a throwing callback does not leave a stale entry or break the wait" $ do
    g <- newGate (throwIO (ErrorCall "boom"))
    gateWait g "d1" "x" 10000 `shouldReturn` TimedOut
    gateList g `shouldReturn` []
