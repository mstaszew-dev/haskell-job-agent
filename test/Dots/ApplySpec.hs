{-# LANGUAGE OverloadedStrings #-}

module Dots.ApplySpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (throwIO)
import Control.Monad (forM_, void)
import Data.Aeson (Value (..), object, (.=))
import Data.Bits ((.&.))
import Data.IORef
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (utc)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import Test.Hspec

import Dots.Agent (Deps (..))
import Dots.Apply
import Dots.Applications
import Dots.Browser (Browser (..), MailResult (..))
import Dots.Config (Config (..))
import Dots.Context (estimate)
import Dots.Fakes (Rig (..), Seen (..), noon, withRig, newDot, say, calls, callOf)
import Dots.Human (gateResume)
import Dots.Keys (companyTitleKey)
import Dots.Llm (ChatMsg (..), LlmError (..), Model (..), Reply (..), Role (..), ToolSpec (..))
import Dots.Profile (digest)
import Dots.Runner (Job (..))
import Dots.Store (approveReview, listInbox, listReviews, listRuns, rejectReview)
import Dots.Tools (Tool (..))
import Dots.Types (Dot (..), InboxItem (..), Review (..), Run (..), RunStatus (..), Step (..), Toolset (..), Trigger (..))

-- One fake model for a whole run. Dispatches on the first System message:
-- finder prompts contain "job finder"; job prompts contain "fill one job application".
data FakeModel = FakeModel
  { fmJobQueue :: IORef [Reply]
  , fmFinderSeen :: IORef [Seen]
  , fmJobSeen :: IORef [Seen]
  , fmJobError :: IORef (Maybe Text)
  }

fakeModel :: [Reply] -> IO (Model, FakeModel)
fakeModel finderRs = do
  fq <- newIORef finderRs
  jq <- newIORef []
  fseen <- newIORef []
  jseen <- newIORef []
  jerr <- newIORef Nothing
  done <- newIORef Set.empty
  let canned input = do
        let key :: Text
            key
              | "Acme" `T.isInfixOf` input = "Acme"
              | "Bravo" `T.isInfixOf` input = "Bravo"
              | otherwise = "other"
        seenDone <- readIORef done
        if Set.member key seenDone
          then pure (say "done")
          else do
            modifyIORef' done (Set.insert key)
            pure (cannedJobReply input)
      chat _ msgs tools = do
        let isJob = case find ((== System) . cmRole) msgs of
              Just s -> "fill one job application" `T.isInfixOf` T.toLower (cmContent s)
              Nothing -> False
        if isJob
          then do
            modifyIORef' jseen (++ [Seen 0 msgs tools])
            err <- readIORef jerr
            case err of
              Just t -> throwIO (LlmError t)
              Nothing -> do
                q <- readIORef jq
                case q of
                  r : rest -> writeIORef jq rest >> pure r
                  [] -> canned (userOf msgs)
          else do
            modifyIORef' fseen (++ [Seen 0 msgs tools])
            q <- readIORef fq
            case q of
              r : rest -> writeIORef fq rest >> pure r
              [] -> throwIO (LlmError "no more finder replies")
  pure (Model "fake" chat (pure 8192) (pure True), FakeModel jq fseen jseen jerr)

userOf :: [ChatMsg] -> Text
userOf msgs = case find ((== User) . cmRole) msgs of
  Just m -> cmContent m
  Nothing -> ""

cannedJobReply :: Text -> Reply
cannedJobReply input
  | "Acme" `T.isInfixOf` input || "Bravo" `T.isInfixOf` input =
      calls
        [ callOf "browser_type" (object ["ref" .= ("f0-2" :: Text), "text" .= ("Test Person" :: Text), "submit" .= False]) "t1"
        , callOf "browser_upload_cv" (object ["ref" .= ("f0-3" :: Text)]) "u1"
        , callOf "browser_click" (object ["ref" .= ("f0-4" :: Text)]) "s1"
        , callOf "application_finish" (object ["status" .= ("applied" :: Text), "note" .= ("Applied on the site" :: Text)]) "fin"
        ]
  | otherwise =
      calls [callOf "application_finish" (object ["status" .= ("skipped" :: Text), "note" .= ("Not a match" :: Text)]) "fin"]

acmeRef :: JobRef
acmeRef = JobRef "Acme" "Backend Developer" (Just "https://acme.example/job/1") (Just "AllJobs")

bravoRef :: JobRef
bravoRef = JobRef "Bravo" "DevOps Engineer" (Just "https://bravo.example/job/2") Nothing

charlieRef :: JobRef
charlieRef = JobRef "Charlie" "Engineer" (Just "https://charlie.example/job/3") Nothing

deltaRef :: JobRef
deltaRef = JobRef "Delta" "Engineer" (Just "https://delta.example/job/4") Nothing

refArgs :: JobRef -> Value
refArgs jr = object
  ( [ "company" .= jrCompany jr, "title" .= jrTitle jr ]
      ++ maybe [] (\u -> ["url" .= u]) (jrUrl jr)
      ++ maybe [] (\s -> ["source" .= s]) (jrSource jr)
  )

refCheckArgs :: JobRef -> Value
refCheckArgs jr = object ["company" .= jrCompany jr, "title" .= jrTitle jr]

finderHappy :: [Reply]
finderHappy =
  [ calls
      [ callOf "email_search" (object ["company" .= ("Acme" :: Text)]) "e1"
      , callOf "email_search" (object ["company" .= ("Bravo" :: Text)]) "e2"
      , callOf "application_check" (refCheckArgs acmeRef) "c1"
      , callOf "job_add" (refArgs acmeRef) "j1"
      , callOf "job_add" (refArgs bravoRef) "j2"
      ]
  , say "Found 2 jobs."
  ]

finderOne :: JobRef -> [Reply]
finderOne jr =
  [ calls
      [ callOf "email_search" (object ["company" .= jrCompany jr]) ("e-" <> jrCompany jr)
      , callOf "job_add" (refArgs jr) "j1"
      ]
  , say "Found 1 job."
  ]

data FakeApps = FakeApps
  { faCheck :: IORef [(JobRef, Maybe Application)]
  , faClaimScript :: IORef [(JobRef, ClaimResult)]
  , faClaimsMade :: IORef [JobRef]
  , faFinishLog :: IORef [(Text, FinishStatus, Text, Maybe Text)]
  }

fakeApps :: IO (AppsDb, FakeApps)
fakeApps = do
  chk <- newIORef []
  script <- newIORef []
  made <- newIORef []
  fin <- newIORef []
  mrk <- newIORef []
  cvr <- newIORef (Just fakeCv)
  prof <- newIORef profileFixtureList
  let db = AppsDb
        { appsCheck = \jr -> (maybe Nothing snd . find ((== jr) . fst)) <$> readIORef chk
        , appsClaim = \jr _ -> do
            modifyIORef' made (++ [jr])
            s <- readIORef script
            pure $ case find ((== jr) . fst) s of
              Just (_, r) -> r
              Nothing -> ClaimOk (companyTitleKey (jrCompany jr) (jrTitle jr))
        , appsFinish = \k s n u -> modifyIORef' fin (++ [(k, s, n, u)]) >> pure True
        , appsMarkEmail = \jr nt -> do
            modifyIORef' mrk (++ [(jr, nt)])
            pure Application
              { apKey = companyTitleKey (jrCompany jr) (jrTitle jr)
              , apCompany = jrCompany jr
              , apTitle = jrTitle jr
              , apStatus = InEmail
              , apWorkerId = "test"
              , apNote = nt
              , apUrls = []
              }
        , appsLatestCv = \_ -> readIORef cvr
        , appsProfile = readIORef prof
        , appsReleaseStale = pure 0
        }
  pure (db, FakeApps chk script made fin)

fakeCv :: Cv
fakeCv = Cv "cv1" "cv.pdf" "%PDF-fake-bytes" cvFixtureValue "Test Person\nBackend Developer\nHaskell TypeScript cover note here"

data FakeBrowser = FakeBrowser
  { fbLog :: IORef [Text]
  , fbFront :: IORef Int
  }

viewFor :: Text -> Text
viewFor u = "URL: " <> u <> "\nTitle: Job page\nForm controls: [f0-2] Name [f0-3] CV [f0-4] Submit\nText part 1 of 1:\nSome page text with a form."

fakeBrowser :: IO (Browser, FakeBrowser)
fakeBrowser = do
  logr <- newIORef []
  view <- newIORef (viewFor "https://acme.example/job/1")
  links <- newIORef ["https://acme.example/job/1", "https://bravo.example/job/2"]
  mail <- newIORef (MailText "No previous applications found.")
  frnt <- newIORef 0
  let br = Browser
        { brOpen = \u -> do
            modifyIORef' logr (++ ["open:" <> u])
            let v = viewFor u
            writeIORef view v
            pure v
        , brRead = \_ -> readIORef view
        , brFind = \w -> modifyIORef' logr (++ ["find:" <> w]) >> pure "Found match"
        , brClick = \r -> modifyIORef' logr (++ ["click:" <> r]) >> pure "Clicked"
        , brType = \r t _ -> modifyIORef' logr (++ ["type:" <> r <> "=" <> t]) >> pure "Typed"
        , brSelect = \r o -> modifyIORef' logr (++ ["select:" <> r <> "=" <> o]) >> pure "Selected"
        , brUpload = \r p -> modifyIORef' logr (++ ["upload:" <> r <> "=" <> T.pack p]) >> pure "Uploaded"
        , brBack = modifyIORef' logr (++ ["back"]) >> readIORef view
        , brLinks = readIORef links
        , brMail = \_ -> readIORef mail
        , brFront = modifyIORef' frnt (+ 1)
        , brClose = pure ()
        }
  pure (br, FakeBrowser logr frnt)

fake403Browser :: Bool -> IO (Browser, IORef [Text])
fake403Browser firstOnly = do
  logr <- newIORef []
  count <- newIORef (0 :: Int)
  let br = Browser
        { brOpen = \u -> do
            modifyIORef' logr (++ [u])
            n <- readIORef count
            writeIORef count (n + 1)
            pure (if firstOnly && n > 0 then viewFor u else "URL: " <> u <> "\nTitle: 403 Forbidden\nForm controls (0 of 0):\nText part 1 of 1:\n403 Forbidden Transaction ID: test")
        , brRead = \_ -> pure ""
        , brFind = \_ -> pure ""
        , brClick = \_ -> pure ""
        , brType = \_ _ _ -> pure ""
        , brSelect = \_ _ -> pure ""
        , brUpload = \_ _ -> pure ""
        , brBack = pure ""
        , brLinks = pure []
        , brMail = \_ -> pure (MailText "")
        , brFront = pure ()
        , brClose = pure ()
        }
  pure (br, logr)

withApplyRig :: (Rig -> Deps -> ApplyDeps -> FakeApps -> FakeBrowser -> Dot -> IO a) -> IO a
withApplyRig act = withRig $ \rig ->
  withSystemTempDirectory "dots-apply-cv" $ \cvDir -> do
    (appsDb, fApps) <- fakeApps
    (browser, fBrowser) <- fakeBrowser
    dot <- newDot rig Nothing ApplyTools
    let applyDeps = ApplyDeps {adApps = pure appsDb, adBrowser = pure browser, adCvDir = cvDir}
    act rig (rigDeps rig) applyDeps fApps fBrowser dot

runRows :: Deps -> Dot -> IO [Run]
runRows deps dot = listRuns (dStore deps) (dotId dot) 20

finderRow :: [Run] -> Run
finderRow rows = case filter (\r -> runInput r == Nothing) rows of
  (r : _) -> r
  [] -> error "no finder row"

jobRows :: [Run] -> [Run]
jobRows rows = filter (\r -> "Apply: " `T.isPrefixOf` fromMaybe "" (runInput r)) rows

stepResultText :: Run -> Text -> Text
stepResultText r name = case find ((== name) . stepTool) (runSteps r) of
  Just s -> stepResult s
  Nothing -> ""

toolByName :: Text -> [Tool] -> Tool
toolByName n tools = case find (\t -> tsName (toolSpec t) == n) tools of
  Just t -> t
  Nothing -> error ("no tool " <> T.unpack n)

emDash :: Text
emDash = "\8212"

approvalJob :: Dot -> Int -> Job
approvalJob dot i = Job (dotId dot) Approval (Just (T.pack (show i)))

approveAll :: Deps -> ApplyDeps -> Dot -> IO ()
approveAll deps applyDeps dot = do
  reviews <- listReviews (dStore deps)
  forM_ reviews $ \r -> do
    void (approveReview (dStore deps) (rvId r))
    runApply deps applyDeps dot (approvalJob dot (rvId r))

inboxText :: Deps -> IO Text
inboxText deps = T.unlines . map inBody <$> listInbox (dStore deps) 20

spec :: Spec
spec = describe "Apply" $ do

  describe "job_add refusals" $ do
    it "refuses bad URL" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, _) <- fakeModel
        [ calls [callOf "job_add" (object ["company" .= ("Bad" :: Text), "title" .= ("Job" :: Text), "url" .= ("not-a-url" :: Text)]) "j1"]
        , say "Done"
        ]
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      stepResultText (finderRow rows) "job_add" `shouldSatisfy` ("valid http(s) job URL" `T.isInfixOf`)
      readIORef (faClaimsMade fApps) >>= (`shouldBe` ([] :: [JobRef]))

    it "refuses LinkedIn URL" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, _) <- fakeModel
        [ calls [callOf "job_add" (object ["company" .= ("LinkedInCo" :: Text), "title" .= ("Job" :: Text), "url" .= ("https://www.linkedin.com/jobs/123" :: Text)]) "j1"]
        , say "Done"
        ]
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      stepResultText (finderRow rows) "job_add" `shouldSatisfy` ("blocked" `T.isInfixOf`)
      readIORef (faClaimsMade fApps) >>= (`shouldBe` ([] :: [JobRef]))

    it "refuses when appsCheck finds it" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      writeIORef (faCheck fApps)
        [ (acmeRef, Just Application
            { apKey = companyTitleKey "Acme" "Backend Developer"
            , apCompany = "Acme"
            , apTitle = "Backend Developer"
            , apStatus = Applied
            , apWorkerId = "other"
            , apNote = ""
            , apUrls = []
            })
        ]
      (model, _) <- fakeModel (finderOne acmeRef)
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      stepResultText (finderRow rows) "job_add" `shouldSatisfy` ("already in the database" `T.isInfixOf`)
      readIORef (faClaimsMade fApps) >>= (`shouldBe` ([] :: [JobRef]))

    it "refuses when email search on and not run for that company" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, _) <- fakeModel
        [ calls [callOf "job_add" (refArgs acmeRef) "j1"]
        , say "Done"
        ]
      runApply deps {dModel = model, dCfg = (dCfg deps) {cfgEmailSearchUrl = Just "https://mail.example/search/{q}"}} applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      stepResultText (finderRow rows) "job_add" `shouldSatisfy` ("call email_search for \"Acme\" first" `T.isInfixOf`)
      readIORef (faClaimsMade fApps) >>= (`shouldBe` ([] :: [JobRef]))

    it "refuses when list full after 3" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      writeIORef (faClaimScript fApps)
        [ (acmeRef, ClaimRefused "Already recorded as applied.")
        , (bravoRef, ClaimRefused "Already recorded as applied.")
        , (charlieRef, ClaimRefused "Already recorded as applied.")
        ]
      (model, _) <- fakeModel
        [ calls
            [ callOf "job_add" (refArgs acmeRef) "j1"
            , callOf "job_add" (refArgs bravoRef) "j2"
            , callOf "job_add" (refArgs charlieRef) "j3"
            , callOf "job_add" (refArgs deltaRef) "j4"
            ]
        , say "Done"
        ]
      let cfg = dCfg deps
          deps' = deps {dModel = model, dCfg = cfg {cfgEmailSearchUrl = Nothing}}
      runApply deps' applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      let results = [stepResult s | s <- runSteps (finderRow rows), stepTool s == "job_add"]
      length results `shouldBe` 4
      last results `shouldBe` "List full. Stop now and report."

  describe "happy path" $ do
    it "finder adds 2 jobs, 2 claims, 2 job rows, fresh context, CV 0600 in 0700 dir, notifies" $ withApplyRig $ \rig deps applyDeps fApps fBrowser dot -> do
      (model, fm) <- fakeModel finderHappy
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      approveAll deps {dModel = model} applyDeps dot
      rows <- runRows deps dot
      length (jobRows rows) `shouldBe` 2
      map runInput (jobRows rows) `shouldSatisfy` (\ins -> Just ("Apply: Acme " <> emDash <> " Backend Developer") `elem` ins && Just ("Apply: Bravo " <> emDash <> " DevOps Engineer") `elem` ins)
      let fr = finderRow rows
      runStatus fr `shouldBe` Done
      fromMaybe "" (runOutput fr) `shouldSatisfy` (("Acme " <> emDash <> " Backend Developer") `T.isInfixOf`)
      results <- inboxText deps
      results `shouldSatisfy` (("applied Acme " <> emDash <> " Backend Developer Applied on the site") `T.isInfixOf`)
      results `shouldSatisfy` (("applied Bravo " <> emDash <> " DevOps Engineer Applied on the site") `T.isInfixOf`)
      listReviews (dStore deps) >>= (`shouldBe` [])
      readIORef (faClaimsMade fApps) >>= (`shouldSatisfy` \made -> acmeRef `elem` made && bravoRef `elem` made)
      fins <- readIORef (faFinishLog fApps)
      length [() | (_, FApplied, _, _) <- fins] `shouldBe` 2
      fins `shouldSatisfy` (any (\(_, s, _, u) -> s == FApplied && u == Just "https://acme.example/job/1"))
      seen <- readIORef (fmJobSeen fm)
      length seen `shouldBe` 4
      let first = fromMaybe (error "no job call") (listToMaybe seen)
      map cmRole (seenMsgs first) `shouldBe` [System, User]
      map tsName (seenTools first) `shouldBe`
        [ "browser_read", "browser_find", "browser_click", "browser_type", "browser_select"
        , "browser_upload_cv", "browser_open", "browser_back", "profile_lookup", "ask_human", "application_finish" ]
      let u0 = case seenMsgs first of
            (_ : u : _) -> cmContent u
            _ -> error "no user message"
      u0 `shouldSatisfy` ("Name: Test Person" `T.isInfixOf`)
      u0 `shouldSatisfy` ("URL: https://acme.example/job/1" `T.isInfixOf`)
      fseen <- readIORef (fmFinderSeen fm)
      map tsName (seenTools (fromMaybe (error "no finder call") (listToMaybe fseen))) `shouldBe`
        [ "web_search", "browser_open", "browser_read", "browser_find", "browser_back"
        , "application_check", "email_search", "application_mark_email", "job_add", "ask_human", "remember" ]
      let cvPath = adCvDir applyDeps </> "cv.pdf"
      exists <- doesFileExist cvPath
      exists `shouldBe` True
      st <- getFileStatus cvPath
      (fileMode st .&. 0o777) `shouldBe` 0o600
      dirst <- getFileStatus (adCvDir applyDeps)
      (fileMode dirst .&. 0o777) `shouldBe` 0o700
      blog <- readIORef (fbLog fBrowser)
      blog `shouldSatisfy` (any ("upload:" `T.isPrefixOf`))
      notified <- readIORef (rigNotified rig)
      length notified `shouldBe` 3

  describe "approval" $ do
    it "a scheduled run only queues jobs; it sends nothing" $ withApplyRig $ \_rig deps applyDeps fApps fBrowser dot -> do
      (model, _) <- fakeModel finderHappy
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Schedule Nothing)
      listReviews (dStore deps) >>= (\r -> map rvCompany r `shouldBe` ["Acme", "Bravo"])
      readIORef (faClaimsMade fApps) >>= (`shouldBe` ([] :: [JobRef]))
      rows <- runRows deps dot
      length (jobRows rows) `shouldBe` 0
      blog <- readIORef (fbLog fBrowser)
      blog `shouldSatisfy` (not . any (\l -> any (`T.isPrefixOf` l) ["click:", "type:", "upload:"]))

    it "a job that is not approved is not applied to" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, _) <- fakeModel (finderOne acmeRef)
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      [r] <- listReviews (dStore deps)
      runApply deps {dModel = model} applyDeps dot (approvalJob dot (rvId r))
      readIORef (faClaimsMade fApps) >>= (`shouldBe` ([] :: [JobRef]))

    it "one approval is used once" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, _) <- fakeModel (finderOne acmeRef)
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      [r] <- listReviews (dStore deps)
      void (approveReview (dStore deps) (rvId r))
      runApply deps {dModel = model} applyDeps dot (approvalJob dot (rvId r))
      runApply deps {dModel = model} applyDeps dot (approvalJob dot (rvId r))
      readIORef (faClaimsMade fApps) >>= (\made -> length made `shouldBe` 1)

    it "a rejected job is not queued again" $ withApplyRig $ \_rig deps applyDeps _ _ dot -> do
      (model, _) <- fakeModel (finderOne acmeRef)
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      [r] <- listReviews (dStore deps)
      void (rejectReview (dStore deps) (rvId r))
      (again, _) <- fakeModel (finderOne acmeRef)
      runApply deps {dModel = again} applyDeps dot (Job (dotId dot) Manual Nothing)
      listReviews (dStore deps) >>= (`shouldBe` [])

  describe "claim refused" $ do
    it "no job run row, report line 'not claimed: Already recorded as applied.'" $ withApplyRig $ \rig deps applyDeps fApps _ dot -> do
      writeIORef (faClaimScript fApps) [(acmeRef, ClaimRefused "Already recorded as applied.")]
      (model, _) <- fakeModel (finderOne acmeRef)
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      approveAll deps {dModel = model} applyDeps dot
      rows <- runRows deps dot
      length (jobRows rows) `shouldBe` 0
      inboxText deps >>= (`shouldSatisfy` (("not claimed: Already recorded as applied. Acme " <> emDash <> " Backend Developer") `T.isInfixOf`))
      readIORef (rigNotified rig) >>= (\n -> map fst n `shouldSatisfy` (not . any ("application sent" `T.isSuffixOf`)))

  describe "job run ends without application_finish" $ do
    it "appsFinish FFailed with Nothing, no retry queued" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, fm) <- fakeModel (finderOne acmeRef)
      writeIORef (fmJobQueue fm) [say "done"]
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      approveAll deps {dModel = model} applyDeps dot
      fins <- readIORef (faFinishLog fApps)
      fins `shouldSatisfy` (any (\(k, s, n, u) -> s == FFailed && n == "Run ended before the result was recorded (step limit or error, no submit recorded). Recorded as failed. No retry unless you approve it again." && u == Nothing && k == companyTitleKey "Acme" "Backend Developer"))
      inboxText deps >>= (`shouldSatisfy` (("failed Acme " <> emDash <> " Backend Developer") `T.isInfixOf`))
      listReviews (dStore deps) >>= (`shouldBe` [])

  describe "job model throws LlmError mid-run" $ do
    it "job row error, claim finished failed, finder row done with report" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      (model, fm) <- fakeModel (finderOne acmeRef)
      writeIORef (fmJobError fm) (Just "Model crashed")
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      approveAll deps {dModel = model} applyDeps dot
      rows <- runRows deps dot
      map runStatus (jobRows rows) `shouldBe` [Errored]
      runStatus (finderRow rows) `shouldBe` Done
      inboxText deps >>= (`shouldSatisfy` (("failed Acme " <> emDash <> " Backend Developer") `T.isInfixOf`))
      fins <- readIORef (faFinishLog fApps)
      fins `shouldSatisfy` (any (\(_, s, n, _) -> s == FFailed && n == "Run ended before the result was recorded (step limit or error, no submit recorded). Recorded as failed. No retry unless you approve it again."))

  describe "report format" $ do
    it "finder answer <=600 + one line per queued candidate" $ withApplyRig $ \_rig deps applyDeps fApps _ dot -> do
      writeIORef (faClaimScript fApps) [(acmeRef, ClaimRefused "Already recorded as applied.")]
      (model, _) <- fakeModel
        [ calls
            [ callOf "email_search" (object ["company" .= ("Acme" :: Text)]) "e1"
            , callOf "job_add" (refArgs acmeRef) "j1"
            ]
        , say (T.replicate 800 "x")
        ]
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      let out = fromMaybe "" (runOutput (finderRow rows))
          parts = T.splitOn "\n\nWaiting for your approval:\n" out
      length parts `shouldBe` 2
      let (firstPart, restPart) = case parts of
            (a : b : _) -> (a, b)
            _ -> ("", "")
      T.length firstPart `shouldBe` 600
      length (T.lines restPart) `shouldBe` 1

  describe "ask_human" $ do
    it "resume returns TS text, fronts browser, notifies" $ withApplyRig $ \rig deps applyDeps _ fBrowser dot -> do
      (model, _) <- fakeModel
        [ calls [callOf "ask_human" (object ["reason" .= ("Please log in to Gmail" :: Text)]) "h1"]
        , say "ok"
        ]
      void $ forkIO $ do
        threadDelay 200000
        void (gateResume (dGate deps) (dotId dot))
      runApply deps {dModel = model} applyDeps dot (Job (dotId dot) Manual Nothing)
      rows <- runRows deps dot
      stepResultText (finderRow rows) "ask_human" `shouldSatisfy` ("The user says it is done. Call browser_read to see the page now." `T.isInfixOf`)
      readIORef (fbFront fBrowser) >>= (`shouldSatisfy` (> 0))
      readIORef (rigNotified rig) >>= (`shouldSatisfy` any (\(t, _) -> t == "Help needed"))

    it "timeout returns TS text" $ withApplyRig $ \_rig deps applyDeps _ _ dot -> do
      let cfg = dCfg deps
          deps' = deps {dCfg = cfg {cfgHumanWaitMin = 0}}
      cands <- newIORef []
      searched <- newIORef Set.empty
      blocked <- newIORef Set.empty
      asked <- newIORef Set.empty
      let tools = finderTools deps' applyDeps dot cands searched blocked asked
      out <- toolRun (toolByName "ask_human" tools) (object ["reason" .= ("help" :: Text)])
      out `shouldSatisfy` ("No answer in 0 minutes. Leave this job. If you claimed it and did not submit, finish it as failed." `T.isInfixOf`)
      inbox <- listInbox (dStore deps') 5
      inbox `shouldSatisfy` any (\i -> inTitle i == "Help needed" && inBody i == "help" && not (inRead i))

    it "403 on first open asks human itself; second open on same host does not open again" $ withApplyRig $ \rig deps applyDeps _ _ dot -> do
      (br403, opens) <- fake403Browser False
      let cfg = dCfg deps
          deps' = deps {dCfg = cfg {cfgHumanWaitMin = 0}}
          applyDeps' = applyDeps {adBrowser = pure br403}
      cands <- newIORef []
      searched <- newIORef Set.empty
      blocked <- newIORef Set.empty
      asked <- newIORef Set.empty
      let tools = finderTools deps' applyDeps' dot cands searched blocked asked
      out1 <- toolRun (toolByName "browser_open" tools) (object ["url" .= ("https://www.blocked.example/jobs" :: Text)])
      out1 `shouldSatisfy` ("403 BLOCKED" `T.isInfixOf`)
      out2 <- toolRun (toolByName "browser_open" tools) (object ["url" .= ("https://blocked.example/other" :: Text)])
      out2 `shouldSatisfy` ("Do not open this site again" `T.isInfixOf`)
      readIORef opens >>= (`shouldBe` ["https://www.blocked.example/jobs"])
      notified <- readIORef (rigNotified rig)
      length [() | (t, _) <- notified, t == "Help needed"] `shouldBe` 1

    it "403 then user resume lets the same URL open once more" $ withApplyRig $ \rig deps applyDeps _ _ dot -> do
      (br403, opens) <- fake403Browser True
      let applyDeps' = applyDeps {adBrowser = pure br403}
      cands <- newIORef []
      searched <- newIORef Set.empty
      blocked <- newIORef Set.empty
      asked <- newIORef Set.empty
      let tools = finderTools deps applyDeps' dot cands searched blocked asked
      void $ forkIO $ do
        threadDelay 200000
        void (gateResume (dGate deps) (dotId dot))
      out1 <- toolRun (toolByName "browser_open" tools) (object ["url" .= ("https://blocked.example/jobs" :: Text)])
      out1 `shouldSatisfy` ("user answered" `T.isInfixOf`)
      out2 <- toolRun (toolByName "browser_open" tools) (object ["url" .= ("https://blocked.example/jobs" :: Text)])
      out2 `shouldSatisfy` ("Title: Job page" `T.isInfixOf`)
      readIORef opens >>= (`shouldSatisfy` ((== 2) . length))
      notified <- readIORef (rigNotified rig)
      length [() | (t, _) <- notified, t == "Help needed"] `shouldBe` 1

  describe "job tool guards" $ do
    it "browser_upload_cv refused when finished; browser_open refused for non-link" $ withApplyRig $ \_rig deps applyDeps _ _ dot -> do
      finRef <- newIORef (Just (FApplied, "done"))
      urlRef <- newIORef ""
      blockedRef <- newIORef Nothing
      let tools = jobTools deps applyDeps dot "key" "/tmp/cv.pdf" finRef urlRef blockedRef
      out1 <- toolRun (toolByName "browser_upload_cv" tools) (object ["ref" .= ("f0-3" :: Text)])
      out1 `shouldSatisfy` ("Not uploaded: claim the job with application_claim first." `T.isInfixOf`)
      finRef2 <- newIORef Nothing
      let tools2 = jobTools deps applyDeps dot "key" "/tmp/cv.pdf" finRef2 urlRef blockedRef
      out2 <- toolRun (toolByName "browser_open" tools2) (object ["url" .= ("https://evil.example/x" :: Text)])
      out2 `shouldSatisfy` ("Not opened" `T.isInfixOf`)

  describe "budget" $ do
    it "job and finder fixed parts < 3000 estimated tokens; descriptions <= 80 chars" $ withApplyRig $ \_rig deps applyDeps _ _ dot -> do
      finRef <- newIORef Nothing
      urlRef <- newIORef ""
      blockedRef <- newIORef Nothing
      let jtools = jobTools deps applyDeps dot "key" "/tmp/cv.pdf" finRef urlRef blockedRef
          jmsgs = [ChatMsg System jobSystemPrompt [] Nothing, ChatMsg User (digest profileFixtureList cvFixtureValue) [] Nothing]
          jest = estimate (map toolSpec jtools) jmsgs + 1000
      (jest < 3000) `shouldBe` True
      all (\t -> T.length (tsDescription (toolSpec t)) <= 80) jtools `shouldBe` True
      cands <- newIORef []
      searched <- newIORef Set.empty
      blocked <- newIORef Set.empty
      asked <- newIORef Set.empty
      let ftools = finderTools deps applyDeps dot cands searched blocked asked
          fmsgs = [ChatMsg System (finderSystemPrompt dot noon utc) [] Nothing, ChatMsg User "Find jobs" [] Nothing]
          fest = estimate (map toolSpec ftools) fmsgs + 1000
      (fest < 3000) `shouldBe` True
      all (\t -> T.length (tsDescription (toolSpec t)) <= 80) ftools `shouldBe` True

profileFixtureList :: [(Text, Text)]
profileFixtureList =
  [ ("fullName", "Test Person")
  , ("email", "test@example.com")
  , ("phoneIl", "+1-555-010-1234")
  , ("locationCity", "Example City")
  , ("residencyNote", "Example citizen")
  , ("linkedin", "https://linkedin.com/in/test")
  , ("github", "https://github.com/test")
  , ("availability", "2 weeks")
  , ("salaryLineIlsMonth", "30000")
  , ("tenureNote", "5 years")
  , ("coverNote", "Cover note text")
  ]

cvFixtureValue :: Value
cvFixtureValue = object
  [ "title" .= ("Backend Developer" :: Text)
  , "status" .= ("Open to work" :: Text)
  , "languages" .= ("English, Hebrew" :: Text)
  , "skills" .= [object ["group" .= ("Languages" :: Text), "items" .= (["Haskell", "TypeScript"] :: [Text])]]
  , "summary" .= ("Experienced developer with backend experience." :: Text)
  ]
