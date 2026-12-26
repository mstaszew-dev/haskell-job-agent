module Dots.StoreSpec (spec) where

import Control.Exception (bracket)
import Data.Aeson (ToJSON, Value, object, toJSON, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime, utc)
import Database.SQLite.Simple qualified as S
import Dots.Store
import Dots.Types
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

withStore :: (Store -> IO a) -> IO a
withStore act = withSystemTempDirectory "dots-test" $ \d ->
  bracket (openStore (d </> "dots.db")) closeStore act

input :: DotInput
input = DotInput "A" "Watch" (Just 30) True Basic

noPatch :: DotPatch
noPatch = DotPatch Nothing Nothing Nothing Nothing Nothing Nothing

noon :: UTCTime
noon = UTCTime (fromGregorian 2026 12 14) (secondsToDiffTime (12 * 3600))

fresh :: Store -> IO Dot
fresh s = createDot s (DotInput "N" "g" Nothing True Basic)

spec :: Spec
spec = describe "Store" $ do
  it "creates, updates and deletes a dot with its runs and inbox" $ withStore $ \s -> do
    dot <- createDot s input
    (dotEnabled <$$> updateDot s (dotId dot) noPatch {dpEnabled = Just False}) >>= (`shouldBe` Just False)
    run <- startRun s (dotId dot) Manual Nothing
    _ <- finishRun s (runId run) (Finish Done (Just "ok") Nothing [Step "t" "{}" "r"])
    _ <- addInbox s (dotId dot) "Hi" "Body"
    unreadCount s >>= (`shouldBe` 1)
    (map (map stepTool . runSteps) <$> listRuns s (dotId dot) 10) >>= (`shouldBe` [["t"]])
    deleteDot s (dotId dot) >>= (`shouldBe` True)
    length <$> listInbox s 10 >>= (`shouldBe` 0)
    getRun s (runId run) >>= (`shouldBe` Nothing)

  it "remember appends dated lines and keeps memory within the limit" $ withStore $ \s -> do
    dot <- fresh s
    remember s utc (dotId dot) "first" (UTCTime (fromGregorian 2026 12 10) (secondsToDiffTime 36000))
    remember s utc (dotId dot) "second" (UTCTime (fromGregorian 2026 12 10) (secondsToDiffTime 39600))
    (dotMemory <$$> getDot s (dotId dot)) >>= (`shouldBe` Just "- 2026-12-10 10:00 first\n- 2026-12-10 11:00 second")
    _ <- updateDot s (dotId dot) noPatch {dpMemory = Just (T.replicate 7000 "x")}
    (T.length . dotMemory <$$> getDot s (dotId dot)) >>= (`shouldBe` Just 6000)

  it "keeps the last 6000 chars of memory" $ withStore $ \s -> do
    dot <- fresh s
    _ <- updateDot s (dotId dot) noPatch {dpMemory = Just (T.replicate 7000 "x")}
    remember s utc (dotId dot) "NEWNOTE" noon
    Just d <- getDot s (dotId dot)
    T.length (dotMemory d) `shouldBe` 6000
    dotMemory d `shouldSatisfy` T.isSuffixOf "NEWNOTE"

  it "remember line format" $ withStore $ \s -> do
    dot <- fresh s
    remember s utc (dotId dot) "  note  " noon
    Just d <- getDot s (dotId dot)
    dotMemory d `shouldSatisfy` T.isPrefixOf "- 2026-12-14 12:00 "
    dotMemory d `shouldBe` "- 2026-12-14 12:00 note"

  it "toolset defaults to basic and can be set" $ withStore $ \s -> do
    dot <- fresh s
    dotToolset dot `shouldBe` Basic
    (dotToolset <$$> updateDot s (dotId dot) noPatch {dpToolset = Just ApplyTools}) >>= (`shouldBe` Just ApplyTools)
    b <- createDot s (DotInput "B" "g" Nothing True ApplyTools)
    dotToolset b `shouldBe` ApplyTools

  it "old databases get the toolset column" $ withSystemTempDirectory "dots-old" $ \d -> do
    let path = d </> "dots.db"
    c <- S.open path
    S.execute_ c "CREATE TABLE dots (id TEXT PRIMARY KEY, name TEXT NOT NULL, goal TEXT NOT NULL, every_minutes INTEGER, enabled INTEGER NOT NULL, memory TEXT NOT NULL DEFAULT '', created_at TEXT NOT NULL, last_run_at TEXT)"
    S.execute_ c "INSERT INTO dots (id, name, goal, enabled, created_at) VALUES ('x', 'Old', 'g', 1, '2026-01-01')"
    S.close c
    s <- openStore path
    (dotToolset <$$> getDot s "x") >>= (`shouldBe` Just Basic)
    closeStore s
    openStore path >>= closeStore

  it "step result is cut to 1500" $ withStore $ \s -> do
    dot <- fresh s
    run <- startRun s (dotId dot) Chat (Just "hi")
    r <- finishRun s (runId run) (Finish Done Nothing Nothing [Step "t" "{}" (T.replicate 2000 "y")])
    map (T.length . stepResult) (runSteps r) `shouldBe` [1500]

  it "Hebrew round-trips" $ withStore $ \s -> do
    dot <- createDot s (DotInput "חיפוש עבודה" "מטרה" Nothing True Basic)
    (dotName <$$> getDot s (dotId dot)) >>= (`shouldBe` Just "חיפוש עבודה")

  it "running runs become error on open" $ withSystemTempDirectory "dots-restart" $ \d -> do
    let path = d </> "dots.db"
    s <- openStore path
    dot <- fresh s
    run <- startRun s (dotId dot) Schedule Nothing
    closeStore s
    s2 <- openStore path
    Just r <- getRun s2 (runId run)
    runStatus r `shouldBe` Errored
    runError r `shouldBe` Just "Interrupted by restart"
    runFinishedAt r `shouldSatisfy` (/= Nothing)
    closeStore s2

  it "seeds Example: AI news on an empty db, every 360, disabled" $ withStore $ \s -> do
    ds <- listDots s
    map dotName ds `shouldBe` ["Example: AI news"]
    map dotEveryMinutes ds `shouldBe` [Just 360]
    map dotEnabled ds `shouldBe` [False]
    map dotToolset ds `shouldBe` [Basic]

  it "does not seed twice" $ withSystemTempDirectory "dots-seed" $ \d -> do
    let path = d </> "dots.db"
    openStore path >>= closeStore
    s <- openStore path
    length <$> listDots s >>= (`shouldBe` 1)
    closeStore s

  it "JSON matches the TS shapes" $ withStore $ \s -> do
    dot <- createDot s input
    run <- startRun s (dotId dot) Manual Nothing
    item <- addInbox s (dotId dot) "T" "B"
    let j :: Value -> Value
        j = id
        keys :: ToJSON a => a -> Value
        keys = toJSON
    keys dot `shouldBe` j (object
      [ "id" .= dotId dot, "name" .= ("A" :: Text), "goal" .= ("Watch" :: Text), "everyMinutes" .= (30 :: Int)
      , "enabled" .= True, "toolset" .= ("basic" :: Text), "memory" .= ("" :: Text)
      , "createdAt" .= dotCreatedAt dot, "lastRunAt" .= (Nothing :: Maybe Text) ])
    keys run `shouldBe` j (object
      [ "id" .= runId run, "dotId" .= dotId dot, "trigger" .= ("manual" :: Text), "input" .= (Nothing :: Maybe Text)
      , "status" .= ("running" :: Text), "output" .= (Nothing :: Maybe Text), "error" .= (Nothing :: Maybe Text)
      , "steps" .= ([] :: [Step]), "startedAt" .= runStartedAt run, "finishedAt" .= (Nothing :: Maybe Text) ])
    keys item `shouldBe` j (object
      [ "id" .= inId item, "dotId" .= dotId dot, "dotName" .= ("A" :: Text), "title" .= ("T" :: Text)
      , "body" .= ("B" :: Text), "createdAt" .= inCreatedAt item, "read" .= False ])
    T.length (dotCreatedAt dot) `shouldBe` 24

  it "history returns the last n done runs, oldest first" $ withStore $ \s -> do
    dot <- fresh s
    ids <- mapM (\n -> do
      r <- startRun s (dotId dot) Manual Nothing
      _ <- finishRun s (runId r) (Finish (if n == (2 :: Int) then Errored else Done) (Just (T.pack (show n))) Nothing [])
      pure (runId r)) [1 .. 4]
    h <- historyRuns s (dotId dot) 2
    map runId h `shouldBe` [ids !! 2, ids !! 3]
    listRuns s (dotId dot) 10 >>= (map runId >>> (`shouldBe` reverse ids))

  it "markRead marks one or all" $ withStore $ \s -> do
    dot <- fresh s
    a <- addInbox s (dotId dot) "a" "x"
    _ <- addInbox s (dotId dot) "b" "x"
    markRead s (Just (inId a))
    unreadCount s >>= (`shouldBe` 1)
    markRead s Nothing
    unreadCount s >>= (`shouldBe` 0)

  it "reopens an existing database with its dots" $ do
    withSystemTempDirectory "dots-reopen" $ \d -> do
      let db = d </> "dots.db"
      bracket (openStore db) closeStore $ \s -> do _ <- fresh s; pure ()
      bracket (openStore db) closeStore $ \s -> do
        ds <- listDots s
        ds `shouldSatisfy` (not . null)
  where
    (<$$>) f = fmap (fmap f)
    infixl 4 <$$>
    f >>> g = g . f
