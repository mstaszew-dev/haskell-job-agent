module BrowserSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Browser
import Dots.Net (checkPublicUrl)
import GHC.Clock (getMonotonicTime)
import Network.URI (URI, parseURI)
import Site
import System.Directory (removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (readProcess)
import Test.Hspec

chromeBin :: FilePath
chromeBin = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"

withTemp :: (FilePath -> IO a) -> IO a
withTemp act = do
  tmp <- getCanonicalTemporaryDirectory
  bracket (createTempDirectory tmp "dots-browser") (\d -> removeDirectoryRecursive d `catchAny` pure ()) act

catchAny :: IO a -> IO a -> IO a
catchAny a h = either (\(_ :: SomeException) -> h) pure =<< try a

withBrowserOpts :: (BrowserOpts -> BrowserOpts) -> (Browser -> IO a) -> IO a
withBrowserOpts f act = withTemp $ \dir -> do
  let profile = dir </> "profile"
      opts = f BrowserOpts {boChrome = chromeBin, boProfile = profile, boHeadless = True, boMailHost = Nothing, boUrlGuard = permissive}
  bracket (newBrowser opts) brClose act

withBrowser :: (Browser -> IO a) -> IO a
withBrowser = withBrowserOpts id

permissive :: Text -> IO (Either Text URI)
permissive u = pure (maybe (Left "Not a valid URL") Right (parseURI (T.unpack u)))

refOf :: Text -> Text -> Text
refOf v label = case [l | l <- T.lines v, "[" `T.isPrefixOf` l, ("\"" <> label <> "\"") `T.isInfixOf` l] of
  (l : _) -> T.takeWhile (/= ']') (T.drop 1 l)
  [] -> error ("no control labelled " <> T.unpack label <> " in:\n" <> T.unpack v)

refOfKind :: Text -> Text -> Text
refOfKind v kind = case [l | l <- T.lines v, "[" `T.isPrefixOf` l, (" " <> kind <> " ") `T.isInfixOf` l] of
  (l : _) -> T.takeWhile (/= ']') (T.drop 1 l)
  [] -> error ("no control of kind " <> T.unpack kind <> " in:\n" <> T.unpack v)

waitFor :: Int -> IO Bool -> IO Bool
waitFor n check = go n
  where
    go 0 = pure False
    go k = check >>= \ok -> if ok then pure True else threadDelay 200000 >> go (k - 1)

fillForm :: Browser -> Text -> FilePath -> FilePath -> IO Text
fillForm b v cv1 cv2 = do
  _ <- brType b (refOf v "Full name") "Dana Levi" False
  _ <- brType b (refOf v "Email") "dana@example.com" False
  _ <- brType b (refOf v "Phone") "5550101234" False
  _ <- brType b (refOf v "Why us") "Because Haskell" False
  v1 <- brType b (refOf v "Nickname") "dani" False
  v1 `shouldSatisfy` T.isInfixOf "value=\"dani\""
  _ <- brClick b (refOf v "Full name")
  v2 <- brSelect b (refOf v "Work permit in Israel") "Yes"
  v2 `shouldSatisfy` T.isInfixOf "value=\"Yes\""
  v3 <- brClick b (refOf v "I accept the terms")
  v3 `shouldSatisfy` (\t -> any (\l -> "I accept the terms" `T.isInfixOf` l && " checked" `T.isInfixOf` l) (T.lines t))
  _ <- brClick b (refOfKind v "input type=radio")
  v4 <- brUpload b (refOfKind v "input type=file") cv1
  v4 `shouldSatisfy` T.isInfixOf "file=cv1.pdf"
  v5 <- brUpload b (refOf v "Upload CV") cv2
  v5 `shouldSatisfy` T.isInfixOf "file=cv2.pdf"
  brClick b (refOf v "Submit application")

expectSubmission :: IO ()
expectSubmission = do
  ok <- waitFor 25 (not . null <$> siteSubmissions)
  ok `shouldBe` True
  subs <- siteSubmissions
  let fs = concat subs
  mapM_
    (\p -> fs `shouldSatisfy` elem p)
    [ ("name", "Dana Levi")
    , ("email", "dana@example.com")
    , ("phone", "5550101234")
    , ("permit", "yes")
    , ("terms", "on")
    , ("relocation", "yes")
    , ("why", "Because Haskell")
    , ("reactState", "dani")
    , ("cv", "cv2.pdf")
    ]

withCvs :: (FilePath -> FilePath -> IO a) -> IO a
withCvs act = withTemp $ \d -> do
  let a = d </> "cv1.pdf"
      b = d </> "cv2.pdf"
  writeFile a "%PDF-1.4 one"
  writeFile b "%PDF-1.4 two"
  act a b

blocked :: IO a -> IO (Either BrowserError a)
blocked = try

spec :: Spec
spec = describe "Chrome" $ do
  describe "browser" $ do
    it "applies through a popup form" $ withSite $ \site -> withBrowser $ \b -> withCvs $ \cv1 cv2 -> do
      v0 <- brOpen b (suJob site)
      v0 `shouldSatisfy` T.isInfixOf "Title: Senior Haskell Engineer"
      v0 `shouldSatisfy` T.isInfixOf "Build great things in Example City."
      v1 <- brClick b (refOf v0 "Apply")
      v1 `shouldSatisfy` T.isInfixOf "Title: Application form"
      v2 <- fillForm b v1 cv1 cv2
      v2 `shouldSatisfy` T.isInfixOf "Application received"
      expectSubmission

    it "applies inside a cross-origin iframe" $ withSite $ \site -> withBrowser $ \b -> withCvs $ \cv1 cv2 -> do
      v0 <- brOpen b (suIframeForm site)
      v0 `shouldSatisfy` T.isInfixOf "[f1-"
      v1 <- fillForm b v0 cv1 cv2
      v1 `shouldSatisfy` T.isInfixOf "Application received"
      expectSubmission

    it "goes back" $ withSite $ \site -> withBrowser $ \b -> do
      _ <- brOpen b (suJob site)
      v1 <- brOpen b (suForm site)
      v1 `shouldSatisfy` T.isInfixOf "Application form"
      v2 <- brBack b
      v2 `shouldSatisfy` T.isInfixOf "URL: http://127.0.0.1"
      v2 `shouldSatisfy` T.isInfixOf "/job"
      v2 `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"

    it "flags a captcha page" $ withSite $ \site -> withBrowser $ \b -> do
      v <- brOpen b (suCaptcha site)
      v `shouldSatisfy` T.isInfixOf "CAPTCHA: this page has a human check. Call ask_human and wait. Do not try to solve it."
      v1 <- brOpen b (suJob site)
      v1 `shouldNotSatisfy` T.isInfixOf "CAPTCHA:"

    it "refuses LinkedIn and stays on the work page" $ withSite $ \site -> withBrowser $ \b -> do
      _ <- brOpen b (suJob site)
      r <- blocked (brOpen b "https://www.linkedin.com/jobs")
      case r of
        Left (BrowserError m) -> m `shouldBe` "www.linkedin.com is not allowed for applying"
        Right _ -> expectationFailure "LinkedIn was opened"
      v <- brRead b 1
      v `shouldSatisfy` T.isInfixOf "/job"
      v `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"

    it "refuses the mail host from the work tab" $ withSite $ \site -> withBrowserOpts (\o -> o {boMailHost = Just "localhost"}) $ \b -> do
      _ <- brOpen b (suJob site)
      r <- blocked (brOpen b (suOtherHost site))
      case r of
        Left (BrowserError m) -> m `shouldBe` "localhost is not allowed for applying"
        Right _ -> expectationFailure "mail host was opened"

    it "blocks a redirect into a blocked host with Fetch" $ withSite $ \site -> withBrowserOpts (\o -> o {boMailHost = Just "127.0.0.1"}) $ \b -> do
      r <- blocked (brOpen b (suAway site))
      case r of
        Left (BrowserError m) -> m `shouldSatisfy` T.isInfixOf "not allowed"
        Right _ -> expectationFailure "redirect into the blocked host was followed"
      siteJobHits >>= (`shouldBe` 0)

    it "goes back when an action leaves for a page the guard refuses" $ withSite $ \site -> withCvs $ \cv1 cv2 ->
      withBrowserOpts (\o -> o {boUrlGuard = \u -> if "/thanks" `T.isSuffixOf` u then pure (Left "no thanks") else permissive u}) $ \b -> do
        v <- brOpen b (suForm site)
        r <- blocked (fillForm b v cv1 cv2)
        case r of
          Left (BrowserError m) -> m `shouldSatisfy` T.isInfixOf "Left a page that is not allowed"
          Right _ -> expectationFailure "the refused page was kept"
        v2 <- brRead b 1
        v2 `shouldSatisfy` T.isInfixOf "/form"
        v2 `shouldSatisfy` T.isInfixOf "Submit application"

    it "goes back when a click leaves for a blocked host" $ withSite $ \site -> withBrowserOpts (\o -> o {boMailHost = Just "localhost"}) $ \b -> do
      v <- brOpen b (suHop site)
      r <- blocked (brClick b (refOf v "Go blocked"))
      case r of
        Left (BrowserError m) -> m `shouldSatisfy` T.isInfixOf "Left a page that is not allowed (localhost)"
        Right _ -> expectationFailure "the blocked host was kept"
      v2 <- brRead b 1
      v2 `shouldSatisfy` T.isInfixOf "/hop"
      v2 `shouldSatisfy` T.isInfixOf "Hop page"

    it "goes back when a click lands on a blocked address" $ withSite $ \site ->
      withBrowserOpts (\o -> o {boUrlGuard = \u -> pure (if "http://localhost:" `T.isPrefixOf` u then Left "localhost is not allowed for applying" else maybe (Left "Not a valid URL") Right (parseURI (T.unpack u)))}) $ \b -> do
      v <- brOpen b (suHop site)
      r <- blocked (brClick b (refOf v "Go blocked"))
      case r of
        Left (BrowserError m) -> m `shouldSatisfy` T.isInfixOf "not allowed"
      r <- blocked (brClick b (refOf v "Go blocked"))
      case r of
        Left (BrowserError m) -> m `shouldSatisfy` T.isInfixOf "not allowed"
        Right _ -> expectationFailure "the error page was kept"
      v2 <- brRead b 1
      v2 `shouldSatisfy` T.isInfixOf "Hop page"

    it "keeps the page when there is no earlier page to go back to" $ withSite $ \site -> withBrowser $ \b -> do
      _ <- brOpen b (suJob site)
      r <- blocked (brBack b)
      case r of
        Left (BrowserError m) -> m `shouldBe` "There is no earlier page to go back to."
        Right _ -> expectationFailure "went back from the first page"
      v <- brRead b 1
      v `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"

    it "does not hang on a page that opens alerts on load" $ withSite $ \site -> withBrowser $ \b -> do
      t0 <- getMonotonicTime
      v <- brOpen b (suAlert site)
      v `shouldSatisfy` T.isInfixOf "Alert page"
      v2 <- brOpen b (suJob site)
      v2 `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"
      t1 <- getMonotonicTime
      (t1 - t0) `shouldSatisfy` (< 25)

    it "does not hang when leaving a page with a beforeunload prompt" $ withSite $ \site -> withBrowser $ \b -> do
      v <- brOpen b (suUnload site)
      v `shouldSatisfy` T.isInfixOf "Unload page"
      _ <- brClick b (refOfKind v "input")
      t0 <- getMonotonicTime
      v2 <- brOpen b (suJob site)
      v2 `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"
      t1 <- getMonotonicTime
      (t1 - t0) `shouldSatisfy` (< 25)

    it "refuses a private address with the real guard" $ withSite $ \site -> withBrowserOpts (\o -> o {boUrlGuard = checkPublicUrl}) $ \b -> do
      r <- blocked (brOpen b (suJob site))
      case r of
        Left (BrowserError m) -> m `shouldSatisfy` T.isInfixOf "not allowed"
        Right _ -> expectationFailure "127.0.0.1 was opened"

    it "reports stale and bad refs" $ withSite $ \site -> withBrowser $ \b -> do
      _ <- brOpen b (suJob site)
      r <- blocked (brClick b "f0-12")
      case r of
        Left (BrowserError m) -> m `shouldBe` "No control f0-12 on the page now. Call browser_read again."
        Right _ -> expectationFailure "stale ref clicked"
      r2 <- blocked (brClick b "banana")
      case r2 of
        Left (BrowserError m) -> m `shouldBe` "Bad ref \"banana\". Use a ref like f0-12 from browser_read."
        Right _ -> expectationFailure "bad ref clicked"

    it "keeps a huge page small and finds hidden options" $ withSite $ \site -> withBrowser $ \b -> do
      v <- brOpen b (suHuge site)
      T.length v `shouldSatisfy` (< 3500)
      v `shouldSatisfy` T.isInfixOf "Form controls (40 of "
      v `shouldSatisfy` T.isInfixOf " of 800):"
      v2 <- brRead b 2
      v2 `shouldSatisfy` T.isInfixOf "Text part 2 of "
      f <- brFind b "Option 150"
      f `shouldSatisfy` T.isInfixOf "Option 150"
      ls <- brLinks b
      length ls `shouldSatisfy` (>= 800)

    it "lists links of the page" $ withSite $ \site -> withBrowser $ \b -> do
      _ <- brOpen b (suJob site)
      ls <- brLinks b
      ls `shouldSatisfy` any ("/form" `T.isSuffixOf`)

    it "starts Chrome again after it died" $ withSite $ \site -> withTemp $ \dir -> do
      let profile = dir </> "profile"
          opts = BrowserOpts {boChrome = chromeBin, boProfile = profile, boHeadless = True, boMailHost = Nothing, boUrlGuard = permissive}
      bracket (newBrowser opts) brClose $ \b -> do
        _ <- brOpen b (suJob site)
        ps <- readProcess "ps" ["-axo", "pid,command"] ""
        let mains = [T.takeWhile (/= ' ') (T.stripStart (T.pack l)) | l <- lines ps, T.pack profile `T.isInfixOf` T.pack l, not ("--type=" `T.isInfixOf` T.pack l)]
        mains `shouldSatisfy` (not . null)
        _ <- readProcess "kill" ("-9" : map T.unpack mains) ""
        threadDelay 1500000
        v <- brOpen b (suJob site)
        v `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"

  describe "mail" $ do
    it "reads the mail page text" $ withSite $ \site -> withBrowserOpts (\o -> o {boMailHost = Just "localhost"}) $ \b -> do
      _ <- brOpen b (suJob site)
      r <- brMail b (suOtherHost site)
      case r of
        MailText t -> t `shouldSatisfy` T.isInfixOf "Full name"
        MailNotLoggedIn _ -> expectationFailure "reported not logged in"
      v <- brRead b 1
      v `shouldSatisfy` T.isInfixOf "Senior Haskell Engineer"

    it "reports not logged in when the host changes" $ withSite $ \site -> withBrowserOpts (\o -> o {boMailHost = Just "localhost"}) $ \b -> do
      r <- brMail b (suAway site)
      r `shouldBe` MailNotLoggedIn "127.0.0.1"
