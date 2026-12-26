{-# LANGUAGE LambdaCase #-}
module Dots.Store
  ( Store, openStore, closeStore
  , listDots, getDot, createDot, updateDot, deleteDot, markRunStarted, remember
  , startRun, finishRun, getRun, listRuns, historyRuns
  , addInbox, listInbox, markRead, unreadCount
  , queueReview, listReviews, approveReview, rejectReview, takeReview
  ) where

import Control.Concurrent.MVar
import Control.Monad (void, when)
import Data.Aeson (decodeStrict, encode)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (TimeZone, UTCTime, defaultTimeLocale, formatTime, getCurrentTime, utcToLocalTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 (nextRandom)
import Database.SQLite.Simple
import Dots.Types

newtype Store = Store (MVar Connection)

memoryLimit, resultLimit :: Int
memoryLimit = 6000
resultLimit = 1500

withDb :: Store -> (Connection -> IO a) -> IO a
withDb (Store m) = withMVar m

now :: IO Text
now = isoTime <$> getCurrentTime

openStore :: FilePath -> IO Store
openStore path = do
  c <- open path
  void (query_ c "PRAGMA journal_mode = WAL" :: IO [Only Text])
  execute_ c "PRAGMA foreign_keys = ON"
  mapM_ (execute_ c)
    [ "CREATE TABLE IF NOT EXISTS dots (\
      \id TEXT PRIMARY KEY, name TEXT NOT NULL, goal TEXT NOT NULL, every_minutes INTEGER, \
      \enabled INTEGER NOT NULL, memory TEXT NOT NULL DEFAULT '', created_at TEXT NOT NULL, last_run_at TEXT)"
    , "CREATE TABLE IF NOT EXISTS runs (\
      \id INTEGER PRIMARY KEY AUTOINCREMENT, dot_id TEXT NOT NULL REFERENCES dots(id) ON DELETE CASCADE, \
      \trigger TEXT NOT NULL, input TEXT, status TEXT NOT NULL, output TEXT, error TEXT, \
      \steps TEXT NOT NULL DEFAULT '[]', started_at TEXT NOT NULL, finished_at TEXT)"
    , "CREATE INDEX IF NOT EXISTS runs_by_dot ON runs(dot_id, id)"
    , "CREATE TABLE IF NOT EXISTS inbox (\
      \id INTEGER PRIMARY KEY AUTOINCREMENT, dot_id TEXT NOT NULL REFERENCES dots(id) ON DELETE CASCADE, \
      \title TEXT NOT NULL, body TEXT NOT NULL, created_at TEXT NOT NULL, read INTEGER NOT NULL DEFAULT 0)"
    , "CREATE TABLE IF NOT EXISTS reviews (\
      \id INTEGER PRIMARY KEY AUTOINCREMENT, dot_id TEXT NOT NULL REFERENCES dots(id) ON DELETE CASCADE, \
      \job_key TEXT NOT NULL UNIQUE, company TEXT NOT NULL, title TEXT NOT NULL, url TEXT NOT NULL, source TEXT, \
      \note TEXT NOT NULL, state TEXT NOT NULL DEFAULT 'pending', created_at TEXT NOT NULL)"
    ]
  cols <- query_ c "PRAGMA table_info(dots)" :: IO [(Int, Text, Text, Int, Maybe Text, Int)]
  when (T.pack "toolset" `notElem` [n | (_, n, _, _, _, _) <- cols]) $
    execute_ c "ALTER TABLE dots ADD COLUMN toolset TEXT NOT NULL DEFAULT 'basic'"
  t <- now
  execute c "UPDATE runs SET status = 'error', error = 'Interrupted by restart', finished_at = ? WHERE status = 'running'" (Only t)
  execute_ c "UPDATE reviews SET state = 'pending' WHERE state = 'approved'"
  store <- Store <$> newMVar c
  empty <- null <$> listDots store
  when empty $ void $ createDot store DotInput
    { diName = "Example: AI news"
    , diGoal = "Find the 3 most important AI model releases from the last day. Remember what you already reported, so you do not repeat it. Notify me only when there is something new."
    , diEveryMinutes = Just 360
    , diEnabled = False
    , diToolset = Basic
    }
  pure store

closeStore :: Store -> IO ()
closeStore (Store m) = withMVar m close

type DotRow = (Text, Text, Text, Maybe Int, Int, Text, Text, Text, Maybe Text)

dotCols :: Query
dotCols = "id, name, goal, every_minutes, enabled, toolset, memory, created_at, last_run_at"

toDot :: DotRow -> Dot
toDot (i, n, g, e, en, ts, m, c, l) = Dot i n g e (en == 1) (if ts == "apply" then ApplyTools else Basic) m c l

dotGet :: Connection -> Text -> IO (Maybe Dot)
dotGet c i = fmap toDot . listToMaybe <$> query c ("SELECT " <> dotCols <> " FROM dots WHERE id = ?") (Only i)

dotUpdate :: Connection -> Text -> DotPatch -> IO (Maybe Dot)
dotUpdate c i p = dotGet c i >>= \case
  Nothing -> pure Nothing
  Just d -> do
    execute c "UPDATE dots SET name = ?, goal = ?, every_minutes = ?, enabled = ?, toolset = ?, memory = ? WHERE id = ?"
      ( fromMaybe (dotName d) (dpName p), fromMaybe (dotGoal d) (dpGoal p)
      , fromMaybe (dotEveryMinutes d) (dpEveryMinutes p)
      , fromEnum' (fromMaybe (dotEnabled d) (dpEnabled p))
      , toolsetText (fromMaybe (dotToolset d) (dpToolset p))
      , T.takeEnd memoryLimit (fromMaybe (dotMemory d) (dpMemory p)), i )
    dotGet c i
  where fromEnum' b = if b then 1 else 0 :: Int

listDots :: Store -> IO [Dot]
listDots s = withDb s $ \c -> map toDot <$> query_ c ("SELECT " <> dotCols <> " FROM dots ORDER BY created_at")

getDot :: Store -> Text -> IO (Maybe Dot)
getDot s i = withDb s (`dotGet` i)

createDot :: Store -> DotInput -> IO Dot
createDot s inp = withDb s $ \c -> do
  i <- UUID.toText <$> nextRandom
  t <- now
  execute c "INSERT INTO dots (id, name, goal, every_minutes, enabled, toolset, created_at) VALUES (?, ?, ?, ?, ?, ?, ?)"
    (i, diName inp, diGoal inp, diEveryMinutes inp, if diEnabled inp then 1 else 0 :: Int, toolsetText (diToolset inp), t)
  fromMaybe (error "createDot: row missing") <$> dotGet c i

updateDot :: Store -> Text -> DotPatch -> IO (Maybe Dot)
updateDot s i p = withDb s $ \c -> dotUpdate c i p

deleteDot :: Store -> Text -> IO Bool
deleteDot s i = withDb s $ \c -> execute c "DELETE FROM dots WHERE id = ?" (Only i) >> (> 0) <$> changes c

markRunStarted :: Store -> Text -> UTCTime -> IO ()
markRunStarted s i at = withDb s $ \c -> execute c "UPDATE dots SET last_run_at = ? WHERE id = ?" (isoTime at, i)

remember :: Store -> TimeZone -> Text -> Text -> UTCTime -> IO ()
remember s tz i note at = withDb s $ \c -> dotGet c i >>= \case
  Nothing -> pure ()
  Just d -> do
    let stamp = T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (utcToLocalTime tz at))
        line = "- " <> stamp <> " " <> T.strip note
        mem = if T.null (dotMemory d) then line else dotMemory d <> "\n" <> line
    void $ dotUpdate c i emptyPatch { dpMemory = Just mem }

emptyPatch :: DotPatch
emptyPatch = DotPatch Nothing Nothing Nothing Nothing Nothing Nothing

type RunRow = (Int, Text, Text, Maybe Text, Text, Maybe Text, Maybe Text, Text, Text, Maybe Text)

runCols :: Query
runCols = "id, dot_id, trigger, input, status, output, error, steps, started_at, finished_at"

toRun :: RunRow -> Run
toRun (i, d, tr, inp, st, o, e, steps, sa, fa) =
  Run i d trig inp status o e (fromMaybe [] (decodeStrict (encodeUtf8 steps))) sa fa
  where
    trig = case tr of "schedule" -> Schedule; "chat" -> Chat; "approval" -> Approval; _ -> Manual
    status = case st of "done" -> Done; "error" -> Errored; _ -> Running

runGet :: Connection -> Int -> IO (Maybe Run)
runGet c i = fmap toRun . listToMaybe <$> query c ("SELECT " <> runCols <> " FROM runs WHERE id = ?") (Only i)

startRun :: Store -> Text -> Trigger -> Maybe Text -> IO Run
startRun s d tr inp = withDb s $ \c -> do
  t <- now
  execute c "INSERT INTO runs (dot_id, trigger, input, status, started_at) VALUES (?, ?, ?, 'running', ?)"
    (d, triggerText tr, inp, t)
  i <- fromIntegral <$> lastInsertRowId c
  fromMaybe (error "startRun: row missing") <$> runGet c i

finishRun :: Store -> Int -> Finish -> IO Run
finishRun s i f = withDb s $ \c -> do
  t <- now
  let steps = [st { stepResult = T.take resultLimit (stepResult st) } | st <- fSteps f]
  execute c "UPDATE runs SET status = ?, output = ?, error = ?, steps = ?, finished_at = ? WHERE id = ?"
    (statusText (fStatus f), fOutput f, fError f, decodeUtf8 (BL.toStrict (encode steps)), t, i)
  fromMaybe (error "finishRun: row missing") <$> runGet c i

getRun :: Store -> Int -> IO (Maybe Run)
getRun s i = withDb s (`runGet` i)

listRuns :: Store -> Text -> Int -> IO [Run]
listRuns s d n = withDb s $ \c ->
  map toRun <$> query c ("SELECT " <> runCols <> " FROM runs WHERE dot_id = ? ORDER BY id DESC LIMIT ?") (d, n)

historyRuns :: Store -> Text -> Int -> IO [Run]
historyRuns s d n = withDb s $ \c ->
  reverse . map toRun <$> query c ("SELECT " <> runCols <> " FROM runs WHERE dot_id = ? AND status = 'done' ORDER BY id DESC LIMIT ?") (d, n)

inboxSql :: Query
inboxSql = "SELECT inbox.id, inbox.dot_id, dots.name, inbox.title, inbox.body, inbox.created_at, inbox.read \
           \FROM inbox JOIN dots ON dots.id = inbox.dot_id "

toInbox :: (Int, Text, Text, Text, Text, Text, Int) -> InboxItem
toInbox (i, d, dn, t, b, c, r) = InboxItem i d dn t b c (r == 1)

addInbox :: Store -> Text -> Text -> Text -> IO InboxItem
addInbox s d title body = withDb s $ \c -> do
  t <- now
  execute c "INSERT INTO inbox (dot_id, title, body, created_at) VALUES (?, ?, ?, ?)" (d, title, body, t)
  i <- fromIntegral <$> lastInsertRowId c
  maybe (error "addInbox: row missing") toInbox . listToMaybe <$> query c (inboxSql <> "WHERE inbox.id = ?") (Only (i :: Int))

listInbox :: Store -> Int -> IO [InboxItem]
listInbox s n = withDb s $ \c -> map toInbox <$> query c (inboxSql <> "ORDER BY inbox.id DESC LIMIT ?") (Only n)

markRead :: Store -> Maybe Int -> IO ()
markRead s m = withDb s $ \c -> case m of
  Nothing -> execute_ c "UPDATE inbox SET read = 1"
  Just i -> execute c "UPDATE inbox SET read = 1 WHERE id = ?" (Only i)

unreadCount :: Store -> IO Int
unreadCount s = withDb s $ \c -> do
  r <- query_ c "SELECT COUNT(*) FROM inbox WHERE read = 0"
  pure (case r of [Only n] -> n; _ -> 0)

type ReviewRow = (Int, Text, Text, Text, Text, Text, Maybe Text, Text, Text)

reviewSql :: Query
reviewSql = "SELECT reviews.id, reviews.dot_id, dots.name, reviews.company, reviews.title, reviews.url, reviews.source, reviews.note, reviews.created_at \
            \FROM reviews JOIN dots ON dots.id = reviews.dot_id "

toReview :: ReviewRow -> Review
toReview (i, d, dn, co, ti, u, src, n, c) = Review i d dn co ti u src n c

queueReview :: Store -> Text -> Text -> (Text, Text, Text, Maybe Text) -> Text -> IO Bool
queueReview s d key (company, title, url, source) note = withDb s $ \c -> do
  t <- now
  execute c "INSERT OR IGNORE INTO reviews (dot_id, job_key, company, title, url, source, note, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    (d, key, company, title, url, source, note, t)
  (> 0) <$> changes c

listReviews :: Store -> IO [Review]
listReviews s = withDb s $ \c -> map toReview <$> query_ c (reviewSql <> "WHERE reviews.state = 'pending' ORDER BY reviews.id")

approveReview :: Store -> Int -> IO (Maybe Text)
approveReview s i = withDb s $ \c -> do
  execute c "UPDATE reviews SET state = 'approved' WHERE id = ? AND state = 'pending'" (Only i)
  n <- changes c
  if n == 0
    then pure Nothing
    else fmap fromOnly . listToMaybe <$> query c "SELECT dot_id FROM reviews WHERE id = ?" (Only i)

rejectReview :: Store -> Int -> IO Bool
rejectReview s i = withDb s $ \c -> do
  execute c "UPDATE reviews SET state = 'rejected' WHERE id = ? AND state = 'pending'" (Only i)
  (> 0) <$> changes c

takeReview :: Store -> Text -> Int -> IO (Maybe Review)
takeReview s d i = withDb s $ \c -> do
  found <- fmap toReview . listToMaybe <$> query c (reviewSql <> "WHERE reviews.id = ? AND reviews.dot_id = ? AND reviews.state = 'approved'") (i, d)
  mapM_ (\r -> execute c "DELETE FROM reviews WHERE id = ?" (Only (rvId r))) found
  pure found
