module LiveApplySpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Data.Aeson (Value, object, (.=))
import Data.ByteString qualified as BS
import Data.IORef
import Data.List (find, sort)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Agent (Deps (..))
import Dots.Applications
  ( AppStatus (..)
  , Application (..)
  , AppsDb (..)
  , ClaimResult (..)
  , Cv (..)
  , FinishStatus (..)
  , JobRef (..)
  )
import Dots.Apply (ApplyDeps (..), runApply)
import Dots.Browser (Browser (..), BrowserOpts (..), newBrowser)
import Dots.Config (Config (..), loadConfig)
import Dots.Fakes (Rig (..), withRig)
import Dots.Keys (companyTitleKey, urlKey)
import Dots.Llm (Model (..), lmStudio)
import Dots.Runner (Job (..))
import Dots.Store (createDot, listRuns)
import Dots.Types (Dot (..), DotInput (..), Run (..), RunStatus (..), Step (..), Toolset (..), Trigger (..))
import Network.URI (URI (..), URIAuth (..), parseURI)
import Site (SiteUrls (..), siteSubmissions, withSite)
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

loopbackOnly :: Text -> IO (Either Text URI)
loopbackOnly u = pure $ case parseURI (T.unpack u) of
  Nothing -> Left "Not a valid URL"
  Just uri@(URI {uriAuthority = Just (URIAuth _ host _), uriScheme})
    | uriScheme `elem` ["http:", "https:"] && host `elem` ["127.0.0.1", "localhost"] -> Right uri
    | otherwise -> Left "Blocked: this test browser may only open the local site."
  Just uri -> Right uri

chromeBin :: FilePath
chromeBin = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"

statusWord :: AppStatus -> Text
statusWord Claimed = "claimed"
statusWord Applied = "applied"
statusWord Failed = "failed"
statusWord Unsure = "unsure"
statusWord Skipped = "skipped"
statusWord InEmail = "in_email"

finishWord :: FinishStatus -> AppStatus
finishWord FApplied = Applied
finishWord FFailed = Failed
finishWord FUnsure = Unsure
finishWord FSkipped = Skipped

fakeProfile :: [(Text, Text)]
fakeProfile =
  [ ("fullName", "Dana Levi")
  , ("email", "dana@example.com")
  , ("phoneIl", "5550101234")
  , ("locationCity", "Example City")
  , ("residencyNote", "Authorized to work in this country")
  , ("linkedin", "https://linkedin.com/in/danalevi")
  , ("github", "https://github.com/danalevi")
  , ("availability", "Immediate")
  , ("salaryLineIlsMonth", "30000")
  , ("tenureNote", "5 years")
  , ("coverNote", "I build reliable Haskell services and I want to join your team.")
  ]

fakeCvContent :: Value
fakeCvContent = object
  [ "title" .= ("Senior Haskell Engineer" :: Text)
  , "status" .= ("Open to work" :: Text)
  , "languages" .= ("English, Hebrew" :: Text)
  , "skills" .= [object ["group" .= ("Languages" :: Text), "items" .= (["Haskell", "TypeScript"] :: [Text])]]
  , "summary" .= ("Backend developer with five years of Haskell and TypeScript experience building reliable services." :: Text)
  ]

fakeCv :: Cv
fakeCv = Cv "cv1" "dana-levi-cv.pdf" (BS.pack [37, 80, 68, 70]) fakeCvContent "Dana Levi\ndana@example.com\n5550101234\nBackend developer, Haskell and TypeScript."

fakeApps :: Text -> IO (AppsDb, IORef (M.Map Text Application))
fakeApps me = do
  docs <- newIORef M.empty
  let findDoc jr = do
        m <- readIORef docs
        let key = companyTitleKey (jrCompany jr) (jrTitle jr)
            uk = jrUrl jr >>= urlKey
            hit d = apKey d == key || maybe False (`elem` apUrls d) uk
        pure (key, uk, find hit (M.elems m))
      check jr = do
        (_, _, found) <- findDoc jr
        pure found
      claim jr _note = do
        (key, uk, found) <- findDoc jr
        case uk of
          Nothing -> pure (ClaimRefused "A valid job URL is required to claim.")
          Just u -> case found of
            Just d
              | apStatus d == Claimed && apWorkerId d /= me ->
                  pure (ClaimRefused ("Another worker (" <> apWorkerId d <> ") is applying now."))
              | apStatus d == Claimed -> pure (ClaimOk key)
              | apStatus d == Failed -> do
                  modifyIORef' docs (M.insert key d {apStatus = Claimed, apWorkerId = me, apNote = ""})
                  pure (ClaimOk key)
              | otherwise -> pure (ClaimRefused ("Already recorded as " <> statusWord (apStatus d) <> "."))
            Nothing -> do
              modifyIORef' docs $ \m ->
                let stale = [apKey d | d <- M.elems m, u `elem` apUrls d && apKey d /= key]
                    m' = foldl (\acc k -> M.adjust (\d -> d {apStatus = Skipped}) k acc) m stale
                in M.insert key Application
                     { apKey = key
                     , apCompany = jrCompany jr
                     , apTitle = jrTitle jr
                     , apStatus = Claimed
                     , apWorkerId = me
                     , apNote = ""
                     , apUrls = [u]
                     } m'
              pure (ClaimOk key)
      finish key st note finalUrl = do
        m <- readIORef docs
        case M.lookup key m of
          Just d
            | apStatus d == Claimed && apWorkerId d == me -> do
                let urls = case finalUrl >>= urlKey of
                      Just fu -> if fu `elem` apUrls d then apUrls d else apUrls d ++ [fu]
                      Nothing -> apUrls d
                modifyIORef' docs (M.insert key d {apStatus = finishWord st, apNote = T.take 500 note, apUrls = urls})
                pure True
          _ -> pure False
      markEmail jr note = do
        (key, uk, found) <- findDoc jr
        let urls = maybe [] pure uk
        case found of
          Just d -> do
            let d' = if apStatus d == Failed then d {apStatus = InEmail, apNote = note} else d
            modifyIORef' docs (M.insert (apKey d) d')
            pure d'
          Nothing -> do
            let d = Application
                  { apKey = key
                  , apCompany = jrCompany jr
                  , apTitle = jrTitle jr
                  , apStatus = InEmail
                  , apWorkerId = me
                  , apNote = note
                  , apUrls = urls
                  }
            modifyIORef' docs (M.insert key d)
            pure d
      db = AppsDb
        { appsCheck = check
        , appsClaim = claim
        , appsFinish = finish
        , appsMarkEmail = markEmail
        , appsLatestCv = \_ -> pure (Just fakeCv)
        , appsProfile = pure fakeProfile
        , appsReleaseStale = pure 0
        }
  pure (db, docs)

waitFor :: Int -> IO Bool -> IO Bool
waitFor n check = go n
  where
    go 0 = pure False
    go k = check >>= \ok -> if ok then pure True else threadDelay 200000 >> go (k - 1)

attemptLive :: Config -> Model -> SiteUrls -> IO (Bool, Int, Text)
attemptLive baseCfg realModel site = withRig $ \rig ->
  withSystemTempDirectory "dots-live" $ \tmp -> do
    (db, docsRef) <- fakeApps (cfgWorkerId cfg)
    let profile = tmp </> "profile"
        opts = BrowserOpts
          { boChrome = chromeBin
          , boProfile = profile
          , boHeadless = True
          , boMailHost = Nothing
          , boUrlGuard = loopbackOnly
          }
    bracket (newBrowser opts) brClose $ \browser -> do
      let resultsText = "<html><body><a class=\"result__a\" href=\"" <> suJob site <> "\">Senior Haskell Engineer at ExampleCo</a><a class=\"result__snippet\">ExampleCo is hiring a Senior Haskell Engineer in Example City. Apply here.</a></body></html>"
          deps = (rigDeps rig)
            { dModel = realModel
            , dFetch = \_ -> pure (Right resultsText)
            , dCfg = cfg
            }
          applyDeps = ApplyDeps {adApps = pure db, adBrowser = pure browser, adCvDir = tmp </> "cv"}
      dot <- createDot (rigStore rig) DotInput
        { diName = "Live apply test"
        , diGoal = "Find a senior Haskell engineer job and apply to it."
        , diEveryMinutes = Nothing
        , diEnabled = True
        , diToolset = ApplyTools
        }
      let job = Job {jobDotId = dotId dot, jobTrigger = Manual, jobInput = Nothing}
      _ <- timeout 600000000 (runApply deps applyDeps dot job)
      _ <- waitFor 25 (not . null <$> siteSubmissions)
      subs <- siteSubmissions
      let fields = concat subs
          field k = lookup k fields
          has k v = field k == Just v
          nonEmpty k = maybe False (not . T.null . T.strip) (field k)
      docs <- readIORef docsRef
      let applied = any ((== Applied) . apStatus) (M.elems docs)
      rows <- listRuns (rigStore rig) (dotId dot) 10
      let jobRow = find (\r -> "Apply: " `T.isPrefixOf` fromMaybe "" (runInput r)) rows
          finderRow = find (\r -> runInput r == Nothing) rows
          jobSteps = maybe 0 (length . runSteps) jobRow
          jobDone = maybe False (\r -> runStatus r == Done && runError r == Nothing) jobRow
          finderDone = maybe False (\r -> runStatus r == Done && runError r == Nothing) finderRow
      logs <- readIORef (rigLogs rig)
      let dumpRow label mr = case mr of
            Nothing -> [label <> ": no row"]
            Just r ->
              [ label <> ": status=" <> T.pack (show (runStatus r)) <> " error=" <> maybe "" (T.take 200) (runError r) <> " output=" <> maybe "" (T.take 400) (runOutput r) ]
                ++ [ "  STEP " <> stepTool s <> " args=" <> T.take 250 (stepArgs s) <> " result=" <> T.take 350 (stepResult s) | s <- runSteps r ]
          dumpDocs = [ "DOC " <> apKey d <> " " <> statusWord (apStatus d) <> " note=" <> T.take 150 (apNote d) | d <- M.elems docs ]
          dump = T.unlines (dumpRow "FINDER" finderRow ++ dumpRow "JOB" jobRow ++ dumpDocs ++ ["SUBS " <> T.pack (show subs)])
      hPutStrLn stderr (T.unpack dump)
      let tooLong = any ("still too long for the context" `T.isInfixOf`) logs
          checks =
            [ ("name", nonEmpty "name")
            , ("email", maybe False ("@" `T.isInfixOf`) (field "email"))
            , ("phone", nonEmpty "phone")
            , ("permit-yes", has "permit" "yes")
            , ("terms", has "terms" "on")
            , ("why", nonEmpty "why")
            , ("cv", nonEmpty "cv")
            , ("applied", applied)
            , ("job-done", jobDone)
            , ("finder-done", finderDone)
            , ("steps-le-40", jobRow /= Nothing && jobSteps <= cfgJobMaxSteps cfg)
            , ("no-context-error", not tooLong)
            ]
          failedChecks = [name | (name, ok) <- checks, not ok]
          reasons = T.intercalate "; " (map T.pack failedChecks)
      pure (null failedChecks, jobSteps, if null failedChecks then "pass" else reasons)
  where
    cfg = baseCfg {cfgEmailSearchUrl = Nothing, cfgHumanWaitMin = 0}

spec :: Spec
spec = describe "Live" $ it "live apply to the local site: at least 2 of 3 attempts pass" $ do
  env <- getEnvironment
  baseCfg <- loadConfig env
  realModel <- lmStudio baseCfg
  ok <- modelOk realModel
  if not ok
    then pendingWith "LM Studio is not reachable"
    else do
      nEnv <- lookupEnv "DOTS_LIVE_N"
      let n = maybe 3 (\s -> read s) nEnv
      results <- mapM (\_ -> withSite (\site -> attemptLive baseCfg realModel site)) [1 :: Int .. n]
      let passes = length [() | (p, _, _) <- results, p]
          stepsList = sort [s | (_, s, _) <- results]
          medianSteps = if null stepsList then 0 else stepsList !! (length stepsList `div` 2)
          summary = unwords
            [ "LIVE noThink=" ++ show (cfgNoThink baseCfg)
            , "passes=" ++ show passes ++ "/" ++ show n
            , "medianSteps=" ++ show medianSteps
            , "attempts=" ++ show [(p, s, T.unpack r) | (p, s, r) <- results]
            ]
      hPutStrLn stderr summary
      if passes >= 2 || n < 3 then pure () else expectationFailure summary
