{-# LANGUAGE LambdaCase #-}

module ApplicationsSpec (spec) where

import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (bracket)
import Data.Bson (look, (=:))
import Data.Bson qualified as B
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dots.Applications
import Dots.Config (mongoUri)
import Dots.Types (parseIso)
import System.Environment (getEnvironment)
import Test.Hspec

now :: UTCTime
now = fromMaybe (error "bad time") (parseIso "2026-12-13T10:00:00.000Z")

job :: JobRef
job = JobRef "Acme Ltd." "Senior Backend Engineer" (Just "https://acme.comeet.com/jobs/acme/12.345/senior-backend/AB.123") (Just "comeet")

jobKey :: Text
jobKey = "acme|senior backend engineer"

withConn :: (Conn -> IO a) -> IO a
withConn f = do
  uri <- getEnvironment >>= mongoUri >>= maybe (fail "no Mongo URI in env or Keychain") pure
  bracket (connectApps uri "job_agent_integration_test") closeApps f

inCol :: Conn -> (Text -> (Text -> IO AppsDb) -> IO a) -> IO a
inCol c f = withTestCollection c $ \col -> f col (\w -> mongoApps c col w (pure now))

oneDoc :: Conn -> Text -> Text -> IO B.Document
oneDoc c col k = do
  ds <- debugFind c col ["key" =: k]
  case ds of
    [d] -> pure d
    _ -> fail ("expected one doc, got " <> show (length ds))

txt :: Text -> B.Document -> Maybe Text
txt = B.lookup

historyStatuses :: B.Document -> [Text]
historyStatuses d = case look "history" d of
  Just (B.Array hs) -> mapMaybe (\case B.Doc h -> B.lookup "status" h; _ -> Nothing) hs
  _ -> []

isOk :: ClaimResult -> Bool
isOk (ClaimOk _) = True
isOk _ = False

refusal :: ClaimResult -> Text
refusal (ClaimRefused r) = r
refusal (ClaimOk _) = ""

spec :: Spec
spec = describe "Mongo applications" $ aroundAll withConn $ do
  it "claims, finishes and then refuses every later claim" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    b <- mk "vm-b"
    appsCheck a job `shouldReturn` Nothing
    appsClaim a job (Just "cv1") `shouldReturn` ClaimOk jobKey
    busy <- appsClaim b job Nothing
    refusal busy `shouldBe` "Another worker (vm-a) is applying now."
    appsFinish b jobKey FApplied "not mine" Nothing `shouldReturn` False
    appsFinish a jobKey FApplied "Sent via Comeet" Nothing `shouldReturn` True
    appsFinish a jobKey FApplied "twice" Nothing `shouldReturn` False
    saved <- oneDoc c col jobKey
    txt "status" saved `shouldBe` Just "applied"
    txt "cvVersionId" saved `shouldBe` Just "cv1"
    B.lookup "appliedAt" saved `shouldBe` Just now
    historyStatuses saved `shouldBe` ["claimed", "applied"]
    mapM_ (\w -> (refusal <$> appsClaim w job Nothing) `shouldReturn` "Already recorded as applied.") [a, b]

  it "finds the same job on another portal" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    other <- appsCheck a (JobRef "ACME" "senior backend engineer" (Just "https://www.drushim.co.il/job/999/") Nothing)
    fmap apKey other `shouldBe` Just jobKey

  it "finds the same URL under another title" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    found <- appsCheck a (JobRef "Acme" "Sr. Backend Eng" (fmap (<> "/?utm_source=x") (jrUrl job)) Nothing)
    fmap apKey found `shouldBe` Just jobKey

  it "lets a failed job be claimed again under the existing key" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    b <- mk "vm-b"
    _ <- appsClaim a job Nothing
    appsFinish a jobKey FFailed "form broke before submit" Nothing `shouldReturn` True
    appsClaim b job {jrUrl = Just "https://www.alljobs.co.il/job?JobID=7"} Nothing `shouldReturn` ClaimOk jobKey
    saved <- oneDoc c col jobKey
    txt "workerId" saved `shouldBe` Just "vm-b"
    historyStatuses saved `shouldBe` ["claimed", "failed", "claimed"]
    fmap (length . apUrls) <$> appsCheck b job `shouldReturn` Just 2

  it "keeps unsure and skipped final" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    appsFinish a jobKey FUnsure "page froze after submit" Nothing `shouldReturn` True
    refusal <$> appsClaim a job Nothing `shouldReturn` "Already recorded as unsure."
    let j2 = JobRef "Beta" "Dev" (Just "https://beta.example/jobs/2") Nothing
    _ <- appsClaim a j2 Nothing
    appsFinish a "beta|dev" FSkipped "not a fit" Nothing `shouldReturn` True
    refusal <$> appsClaim a j2 Nothing `shouldReturn` "Already recorded as skipped."

  it "needs a valid URL to claim" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    appsClaim a (JobRef "A" "B" Nothing Nothing) Nothing `shouldReturn` ClaimRefused "A valid job URL is required to claim."
    appsClaim a (JobRef "A" "B" (Just "mailto:x@y.z") Nothing) Nothing `shouldReturn` ClaimRefused "A valid job URL is required to claim."

  it "blocks claims after an email hit and keeps applied records" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    hit <- appsMarkEmail a (JobRef "Beta" "Node.js Developer" Nothing Nothing) "Thank you email 2026-11-02"
    apStatus hit `shouldBe` InEmail
    blocked <- appsClaim a (JobRef "Beta Inc" "Node.js developer" (Just "https://beta.example/jobs/1") Nothing) Nothing
    refusal blocked `shouldBe` "Already recorded as in_email."
    _ <- appsClaim a job Nothing
    _ <- appsFinish a jobKey FApplied "" Nothing
    kept <- appsMarkEmail a job "confirmation"
    apStatus kept `shouldBe` Applied

  it "turns a failed record into in_email" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    _ <- appsFinish a jobKey FFailed "" Nothing
    r <- appsMarkEmail a job "got a mail"
    apStatus r `shouldBe` InEmail
    saved <- oneDoc c col jobKey
    historyStatuses saved `shouldBe` ["claimed", "failed", "in_email"]

  it "lets exactly one of 2 workers x 20 threads claim a job" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    b <- mk "vm-b"
    rs <- mapConcurrently (\w -> appsClaim w job Nothing) (concat (replicate 20 [a, b]))
    length (filter isOk rs) `shouldBe` 1
    length <$> debugFind c col [] `shouldReturn` 1

  it "keeps one live record for the same URL under different titles in parallel" $ \c -> inCol c $ \col mk -> do
    ws <- mapM (\i -> mk ("vm-" <> T.pack (show (i :: Int)))) [0 .. 2]
    let titles = ["Senior Backend Engineer", "Backend Engineer (Senior)", "Sr Backend Engineer"]
    rs <- mapConcurrently (\(w, t) -> appsClaim w job {jrTitle = t} Nothing) (zip ws titles)
    length (filter isOk rs) `shouldBe` 1
    docs <- debugFind c col []
    length [d | d <- docs, txt "status" d == Just "claimed"] `shouldBe` 1
    sequence_ [T.isPrefixOf "duplicate of " (fromMaybe "" (txt "note" d)) `shouldBe` True | d <- docs, txt "status" d == Just "skipped"]

  it "keeps one live record when a failed job is claimed in parallel under different titles" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    _ <- appsFinish a jobKey FFailed "" Nothing
    ws <- mapM (\i -> mk ("vm-" <> T.pack (show (i :: Int)))) [0 .. 2]
    let titles = ["Senior Backend Engineer", "Backend Engineer (Senior)", "Sr Backend Engineer"]
    rs <- mapConcurrently (\(w, t) -> appsClaim w job {jrTitle = t} Nothing) (zip ws titles)
    length (filter isOk rs) `shouldBe` 1

  it "adds the final URL to urls and urlKeys" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    appsFinish a jobKey FApplied "done" (Just "https://other.example/jobs/55") `shouldReturn` True
    saved <- oneDoc c col jobKey
    B.lookup "urls" saved `shouldBe` Just [jobUrl, "https://other.example/jobs/55"]
    B.lookup "urlKeys" saved `shouldBe` Just [("acme.comeet.com/jobs/acme/12.345/senior-backend/ab.123" :: Text), "other.example/jobs/55"]
    found <- appsCheck a (JobRef "Other" "Thing" (Just "https://other.example/jobs/55/") Nothing)
    fmap apKey found `shouldBe` Just jobKey

  it "cuts the note to 500 characters" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    _ <- appsFinish a jobKey FUnsure (T.replicate 600 "x") Nothing
    saved <- oneDoc c col jobKey
    T.length <$> txt "note" saved `shouldBe` Just 500

  it "releases only this worker's claims as unsure" $ \c -> inCol c $ \col mk -> do
    a <- mk "vm-a"
    b <- mk "vm-b"
    _ <- appsClaim a job Nothing
    _ <- appsClaim a (JobRef "Beta" "Dev" (Just "https://beta.example/jobs/2") Nothing) Nothing
    _ <- appsClaim b (JobRef "Gamma" "Dev" (Just "https://gamma.example/jobs/3") Nothing) Nothing
    appsReleaseStale a `shouldReturn` 2
    d <- oneDoc c col jobKey
    txt "status" d `shouldBe` Just "unsure"
    txt "note" d `shouldBe` Just "Worker restarted before the result was recorded."
    g <- oneDoc c col "gamma|dev"
    txt "status" g `shouldBe` Just "claimed"
    appsReleaseStale a `shouldReturn` 0

  it "creates key_unique and url_keys on the test collection" $ \c -> inCol c $ \col mk -> do
    _ <- mk "vm-a"
    insertProbe c col "dup"
    indexUsable c col "key_unique" `shouldReturn` True
    indexUsable c col "url_keys" `shouldReturn` True
    indexUsable c col "no_such_index" `shouldReturn` False
    insertProbe c col "dup" `shouldThrow` anyException

  it "works again after the connection is closed" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    killConnection c
    fmap apKey <$> appsCheck a job `shouldReturn` Just jobKey
    killConnection c
    appsClaim a (JobRef "Beta" "Dev" (Just "https://beta.example/jobs/2") Nothing) Nothing `shouldReturn` ClaimOk "beta|dev"

  it "ignores a drop from a stale connection generation" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    g1 <- replGeneration c
    dropRepl c g1
    fmap apKey <$> appsCheck a job `shouldReturn` Just jobKey
    g2 <- replGeneration c
    g2 `shouldBe` g1 + 1
    dropRepl c g1
    fmap apKey <$> appsCheck a job `shouldReturn` Just jobKey
    replGeneration c `shouldReturn` g2
    dropRepl c g2
    fmap apKey <$> appsCheck a job `shouldReturn` Just jobKey
    replGeneration c `shouldReturn` g2 + 1

  it "keeps every parallel operation working when the connection dies under them" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    _ <- appsClaim a job Nothing
    mapM_
      ( \_ -> do
          killConnection c
          rs <- mapConcurrently (\_ -> fmap apKey <$> appsCheck a job) [1 .. 20 :: Int]
          rs `shouldBe` replicate 20 (Just jobKey)
      )
      [1 .. 3 :: Int]

  it "reads the newest IL CV: PDF and plain text" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    cv <- appsLatestCv a "IL"
    case cv of
      Nothing -> expectationFailure "no CV for IL"
      Just v -> do
        BS.take 4 (cvPdf v) `shouldBe` "%PDF"
        T.null (cvPlainText v) `shouldBe` False
        T.null (cvFileName v) `shouldBe` False
    appsLatestCv a "ZZ" `shouldReturn` Nothing

  it "reads the profile with fullName" $ \c -> inCol c $ \_ mk -> do
    a <- mk "vm-a"
    p <- appsProfile a
    lookup "fullName" p `shouldSatisfy` maybe False (not . T.null)

  it "leaves no applications_test_ collection behind" $ \c -> do
    names <- collectionNames c
    filter (T.isPrefixOf "applications_test_") names `shouldBe` []
  where
    jobUrl = "https://acme.comeet.com/jobs/acme/12.345/senior-backend/AB.123" :: Text
