module Dots.AgentSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel)
import Control.Exception (ErrorCall (..), throwIO)
import Data.Aeson (object, (.=))
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Agent
import Dots.Config (Config (..))
import Dots.Context (Mode (..), reserve)
import Dots.Fakes
import Dots.Llm hiding (Attempt (..))
import Dots.Runner (Job (..))
import Dots.Store
import Dots.Tools (Tool (..), ToolEnv (..), basicTools)
import Dots.Types
import System.Timeout (timeout)
import Test.Hspec

hd :: [a] -> a
hd (x : _) = x
hd [] = error "hd: empty"

run1 :: Rig -> Dot -> Trigger -> Maybe Text -> IO Run
run1 rig dot trig input = do
  runJob (rigDeps rig) (Job (dotId dot) trig input)
  hd <$> listRuns (rigStore rig) (dotId dot) 1

withModel :: Rig -> Model -> Rig
withModel rig m = rig {rigDeps = (rigDeps rig) {dModel = m}}

withMaxSteps :: Int -> Rig -> Rig
withMaxSteps n rig = rig {rigDeps = (rigDeps rig) {dCfg = (dCfg (rigDeps rig)) {cfgMaxSteps = n}}}

toolMsgs :: Seen -> [Text]
toolMsgs s = [cmContent m | m <- seenMsgs s, cmRole m == ToolRole]

stepResults :: Run -> [Text]
stepResults = map stepResult . runSteps

noArgs :: Text -> Text -> ToolCall
noArgs n i = callOf n (object []) i

spec :: Spec
spec = describe "Agent" $ do
  it "runs tools, saves memory, sends a notification and stores the report" $ withRig $ \rig0 -> do
    (m, seen) <- scripted
      [ calls [callOf "remember" (object ["note" .= ("Saw X" :: Text)]) "remember", callOf "notify" (object ["title" .= ("News" :: Text), "message" .= ("X happened" :: Text)]) "notify"]
      , say "Report: X happened."
      ]
    let rig = withModel rig0 m
    dot <- newDot rig (Just 60) Basic
    r <- run1 rig dot Schedule Nothing
    runStatus r `shouldBe` Done
    runOutput r `shouldBe` Just "Report: X happened."
    map stepTool (runSteps r) `shouldBe` ["remember", "notify"]
    readIORef (rigNotified rig) `shouldReturn` [("Watcher: News", "X happened")]
    Just d <- getDot (rigStore rig) (dotId dot)
    dotMemory d `shouldSatisfy` T.isInfixOf "Saw X"
    inbox <- listInbox (rigStore rig) 10
    map inTitle inbox `shouldBe` ["News"]
    s <- seenOf seen
    toolMsgs (s !! 1) `shouldBe` ["Saved.", "Sent."]

  it "tool errors go back to the model once, without a second Error prefix" $ withRig $ \rig0 -> do
    (m, _) <- scripted
      [ calls [callOf "web_fetch" (object ["url" .= ("http://127.0.0.1:4747/api/dots" :: Text)]) "a", noArgs "nope" "b"]
      , say "done"
      ]
    let rig = rig0 {rigDeps = (rigDeps rig0) {dModel = m, dFetch = \_ -> pure (Left "address not allowed")}}
    dot <- newDot rig Nothing Basic
    r <- run1 rig dot Manual Nothing
    runStatus r `shouldBe` Done
    stepResults r `shouldBe` ["Error: address not allowed", "Error: Unknown tool nope"]

  it "a model error fails the run with its text" $ withRig $ \rig0 -> do
    (m, _) <- modelFrom 8192 (\_ _ _ -> throwIO (LlmError "Model error 401"))
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    r <- run1 rig dot Chat (Just "hi")
    runStatus r `shouldBe` Errored
    runError r `shouldBe` Just "Model error 401"

  it "another thrown exception ends the run as error" $ withRig $ \rig0 -> do
    (m, _) <- modelFrom 8192 (\_ _ _ -> throwIO (ErrorCall "boom"))
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    r <- run1 rig dot Manual Nothing
    runStatus r `shouldBe` Errored
    runError r `shouldBe` Just "boom"

  it "an async cancel propagates and the run is closed as error" $ withRig $ \rig0 -> do
    started <- newIORef False
    (m, _) <- modelFrom 8192 (\_ _ _ -> writeIORef started True >> threadDelay 60000000 >> pure (say "x"))
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    a <- async (runJob (rigDeps rig) (Job (dotId dot) Manual Nothing))
    let waitStart = readIORef started >>= \s -> if s then pure () else threadDelay 10000 >> waitStart
    timeout 5000000 waitStart `shouldReturn` Just ()
    cancel a
    [r] <- listRuns (rigStore rig) (dotId dot) 1
    runStatus r `shouldBe` Errored

  it "stops at the step limit and asks for a final report without tools" $ withRig $ \rig0 -> do
    (m, seen) <- scripted [calls [noArgs "current_time" "t1"], calls [noArgs "current_time" "t2"], say "final"]
    let rig = withMaxSteps 2 (withModel rig0 m)
    dot <- newDot rig Nothing Basic
    r <- run1 rig dot Manual Nothing
    runOutput r `shouldBe` Just "final"
    length (runSteps r) `shouldBe` 2
    s <- seenOf seen
    length s `shouldBe` 3
    map (length . seenTools) s `shouldBe` [5, 5, 0]
    let lastMsg = last (seenMsgs (last s))
    (cmRole lastMsg, cmContent lastMsg) `shouldBe` (User, "Step limit reached. Report now, without tools.")

  it "step limit with bad JSON and unknown tools: every result is an Error and the run ends done" $ withRig $ \rig0 -> do
    let bad = calls [ToolCall "b" "current_time" "{\"bad", noArgs "foo" "f"]
    (m, _) <- modelFrom 8192 $ \_ _ tools -> pure (if null tools then say "the report" else bad)
    let rig = withMaxSteps 20 (withModel rig0 m)
    dot <- newDot rig Nothing Basic
    r <- run1 rig dot Manual Nothing
    runStatus r `shouldBe` Done
    runOutput r `shouldBe` Just "the report"
    length (runSteps r) `shouldBe` 40
    all (T.isPrefixOf "Error:" . stepResult) (runSteps r) `shouldBe` True
    take 2 (stepResults r) `shouldBe` ["Error: arguments are not valid JSON", "Error: Unknown tool foo"]

  it "previous done runs become chat history" $ withRig $ \rig0 -> do
    dot <- newDot rig0 Nothing Basic
    (m1, _) <- scripted [say "first answer"]
    _ <- run1 (withModel rig0 m1) dot Chat (Just "first question")
    (m2, seen) <- scripted [say "x"]
    _ <- run1 (withModel rig0 m2) dot Chat (Just "second")
    s <- seenOf seen
    map cmContent (drop 1 (seenMsgs (hd s))) `shouldBe` ["first question", "first answer", "second"]

  it "history keeps the last 5 done runs, each output cut to 600 chars, skipping failed runs" $ withRig $ \rig0 -> do
    dot <- newDot rig0 Nothing Basic
    let longOut = T.replicate 700 "o"
    mapM_
      (\i -> do
         (m, _) <- scripted [say (if i == 1 then longOut else T.pack ("out" <> show i))]
         run1 (withModel rig0 m) dot Chat (Just (T.pack ("q" <> show i))))
      [1 .. 7 :: Int]
    (mf, _) <- modelFrom 8192 (\_ _ _ -> throwIO (LlmError "bad"))
    _ <- run1 (withModel rig0 mf) dot Chat (Just "failed q")
    (m, seen) <- scripted [say "x"]
    _ <- run1 (withModel rig0 m) dot Manual Nothing
    s <- seenOf seen
    let msgs = drop 1 (seenMsgs (hd s))
    map cmContent msgs `shouldBe` concat [[T.pack ("q" <> show i), T.pack ("out" <> show i)] | i <- [3 .. 7 :: Int]] ++ ["Scheduled run. Work on your goal now, then report."]

  it "a long old output is cut to 600 characters in history" $ withRig $ \rig0 -> do
    dot <- newDot rig0 Nothing Basic
    (m1, _) <- scripted [say (T.replicate 700 "o")]
    _ <- run1 (withModel rig0 m1) dot Chat (Just "q")
    (m2, seen) <- scripted [say "x"]
    _ <- run1 (withModel rig0 m2) dot Chat (Just "next")
    s <- seenOf seen
    T.length (cmContent (seenMsgs (hd s) !! 2)) `shouldBe` 600

  it "remember skips a note that is already in memory" $ withRig $ \rig0 -> do
    (m, _) <- scripted
      [ calls [callOf "remember" (object ["note" .= ("seen: A | https://a.example/1" :: Text)]) "1", callOf "remember" (object ["note" .= (" Seen: A | https://a.example/1 " :: Text)]) "2"]
      , say "done"
      ]
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    r <- run1 rig dot Manual Nothing
    stepResults r `shouldBe` ["Saved.", "Already in memory: not new."]
    Just d <- getDot (rigStore rig) (dotId dot)
    length (T.splitOn "\n" (dotMemory d)) `shouldBe` 1

  it "notify refuses when every link was in memory at run start" $ withRig $ \rig0 -> do
    dot0 <- newDot rig0 Nothing Basic
    remember (rigStore rig0) (dTz (rigDeps rig0)) (dotId dot0) "seen: A | https://a.example/1" noon
    let n t msg i = callOf "notify" (object ["title" .= (t :: Text), "message" .= (msg :: Text)]) i
    (m, _) <- scripted
      [ calls [n "old" "Job A: https://a.example/1." "1", n "mixed" "https://a.example/1 and https://b.example/2" "2", n "plain" "No links here." "3", n "longer" "https://a.example/12" "4"]
      , say "done"
      ]
    let rig = withModel rig0 m
    r <- run1 rig dot0 Manual Nothing
    stepResults r `shouldBe` ["Not sent: all links were reported before.", "Sent.", "Sent.", "Sent."]
    map fst <$> readIORef (rigNotified rig) `shouldReturn` ["Watcher: mixed", "Watcher: plain", "Watcher: longer"]

  it "notify allows 3 per run, and the count starts fresh in the next run" $ withRig $ \rig0 -> do
    let n i = callOf "notify" (object ["title" .= ("t" :: Text), "message" .= (T.pack ("m" <> show (i :: Int)))]) (T.pack (show i))
    (m, _) <- scripted [calls (map n [1 .. 4]), say "done", calls [n 5], say "done"]
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    r1 <- run1 rig dot Manual Nothing
    last (stepResults r1) `shouldBe` "Limit reached: no more notifications in this run."
    r2 <- run1 rig dot Manual Nothing
    stepResults r2 `shouldBe` ["Sent."]

  it "the system prompt says earlier reports are old, and gives schedule and memory" $ withRig $ \rig0 -> do
    (m, seen) <- scripted [say "x", say "y"]
    let rig = withModel rig0 m
    dot <- newDot rig (Just 60) Basic
    _ <- run1 rig dot Schedule Nothing
    dot2 <- newDot rig Nothing Basic
    _ <- run1 rig dot2 Manual Nothing
    [s1, s2] <- seenOf seen
    let p1 = cmContent (hd (seenMsgs s1))
        p2 = cmContent (hd (seenMsgs s2))
    p1 `shouldSatisfy` T.isInfixOf "Earlier reports are old"
    p1 `shouldSatisfy` T.isInfixOf "You run every 60 minutes, and when the user writes to you."
    p2 `shouldSatisfy` T.isInfixOf "You run only when the user asks, and when the user writes to you."
    p1 `shouldSatisfy` T.isInfixOf "Your memory:\n(empty)"
    p1 `shouldSatisfy` T.isInfixOf "Current time: 2026-12-14T12:00:00.000Z."
    p1 `shouldSatisfy` (not . T.isInfixOf "LinkedIn")

  it "basicSystemPrompt shows the goal, name and memory" $ withRig $ \rig -> do
    dot <- newDot rig Nothing Basic
    let p = basicSystemPrompt dot {dotMemory = "- note"} noon (dTz (rigDeps rig))
    p `shouldSatisfy` T.isInfixOf "You are \"Watcher\", an independent background agent"
    p `shouldSatisfy` T.isInfixOf "Your goal:\nWatch things"
    p `shouldSatisfy` T.isInfixOf "Your memory:\n- note"

  it "every model call uses max_tokens = reserve limit, the summarizer too" $ withRig $ \rig0 -> do
    (m, seen) <- modelFrom 1500 $ \_ _ tools -> pure (if null tools then say "- summary" else say "x")
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    _ <- run1 rig dot Manual Nothing
    s <- seenOf seen
    s `shouldSatisfy` (not . null)
    map seenMax s `shouldSatisfy` all (== reserve 1500)

  it "the summarizer call has no tools and max_tokens = reserve limit" $ withRig $ \rig0 -> do
    dot <- newDot rig0 Nothing Basic
    (mh, _) <- modelFrom 8192 (\_ _ _ -> pure (say (T.replicate 600 "h")))
    mapM_ (\i -> run1 (withModel rig0 mh) dot Chat (Just (T.pack ("q" <> show (i :: Int))))) [1 .. 3]
    (m, seen) <- modelFrom 2000 $ \_ _ tools -> pure (if null tools then say "- sum" else say "x")
    _ <- run1 (withModel rig0 m) dot Manual Nothing
    s <- seenOf seen
    let sums = [x | x <- s, null (seenTools x)]
    length sums `shouldBe` 1
    map seenMax s `shouldSatisfy` all (== reserve 2000)
    cmContent (hd (seenMsgs (hd sums))) `shouldSatisfy` T.isInfixOf "You compress chat history"

  it "reads the model limit once per run and cfgContextLimit wins" $ withRig $ \rig0 -> do
    asked <- newIORef (0 :: Int)
    (m0, _) <- scripted [calls [noArgs "current_time" "1"], calls [noArgs "current_time" "2"], say "done"]
    let m = m0 {modelLimit = modifyIORef asked (+ 1) >> pure 8192}
        rig = withMaxSteps 5 (withModel rig0 m)
    dot <- newDot rig Nothing Basic
    _ <- run1 rig dot Manual Nothing
    readIORef asked `shouldReturn` 1
    let rigO = rig {rigDeps = (rigDeps rig) {dCfg = (dCfg (rigDeps rig)) {cfgContextLimit = Just 4096}}}
    (m2, seen2) <- scripted [say "x"]
    let m2' = m2 {modelLimit = modifyIORef asked (+ 1) >> pure 8192}
    _ <- run1 (withModel rigO m2') dot Manual Nothing
    readIORef asked `shouldReturn` 1
    s <- seenOf seen2
    map seenMax s `shouldBe` [reserve 4096]

  it "context notes go to the log and never into the messages" $ withRig $ \rig0 -> do
    (m, seen) <- modelFrom 1500 $ \_ _ _ -> pure (say "x")
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    _ <- run1 rig dot Manual Nothing
    logs <- readIORef (rigLogs rig)
    logs `shouldSatisfy` any (T.isPrefixOf "Context:")
    s <- seenOf seen
    concatMap (map cmContent . seenMsgs) s `shouldSatisfy` all (not . T.isInfixOf "Context:")

  it "dEvents gets EvRun at start and finish, and EvStatus" $ withRig $ \rig0 -> do
    (m, _) <- scripted [say "x"]
    let rig = withModel rig0 m
    dot <- newDot rig Nothing Basic
    _ <- run1 rig dot Manual Nothing
    evs <- readIORef (rigEvents rig)
    let runs = [r | EvRun r <- evs]
    map runStatus runs `shouldBe` [Running, Done]
    evs `shouldSatisfy` elem EvStatus
    last evs `shouldBe` EvStatus

  it "an apply dot calls dApplyRun and starts no basic run" $ withRig $ \rig0 -> do
    (m, seen) <- scripted [say "x"]
    let rig = withModel rig0 m
    dot <- newDot rig Nothing ApplyTools
    let job = Job (dotId dot) Manual Nothing
    runJob (rigDeps rig) job
    applied <- readIORef (rigApplied rig)
    map (\(d, j) -> (dotId d, j)) applied `shouldBe` [(dotId dot, job)]
    listRuns (rigStore rig) (dotId dot) 5 `shouldReturn` []
    seenOf seen >>= \s -> length s `shouldBe` 0
    Just d <- getDot (rigStore rig) (dotId dot)
    dotLastRunAt d `shouldSatisfy` (/= Nothing)

  it "a missing dot is ignored" $ withRig $ \rig -> do
    runJob (rigDeps rig) (Job "nope" Manual Nothing)
    readIORef (rigEvents rig) `shouldReturn` []

  it "runLoop returns the output and steps, and a tool that throws becomes an Error step" $ withRig $ \rig -> do
    (m, _) <- scripted [calls [noArgs "boom" "1"], say "ok"]
    dot <- newDot rig Nothing Basic
    let env = ToolEnv (rigStore rig) dot (pure noon) (dTz (rigDeps rig)) (\_ _ -> pure ()) (\_ -> pure (Left "x")) undefined
        boom = (hd (basicTools env)) {toolRun = \_ -> throwIO (ErrorCall "kaput")}
        spec' = (toolSpec boom) {tsName = "boom"}
    LoopResult out steps <- runLoop m ChatTurns (\_ -> pure ()) 3 [boom {toolSpec = spec'}] [ChatMsg User "go" [] Nothing]
    out `shouldBe` "ok"
    map stepResult steps `shouldBe` ["Error: kaput"]
