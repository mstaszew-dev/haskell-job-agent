module CdpSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, try)
import Data.Aeson (FromJSON, Value, object, withObject, (.=))
import Data.Aeson.Types (parseMaybe, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Cdp
import Site
import System.Directory (removeDirectoryRecursive)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (readProcess)
import System.Timeout (timeout)
import Test.Hspec

chromeBin :: FilePath
chromeBin = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"

withProfile :: (FilePath -> IO a) -> IO a
withProfile act = do
  tmp <- getCanonicalTemporaryDirectory
  bracket (createTempDirectory tmp "dots-chrome") (\d -> removeDirectoryRecursive d `catchAny` pure ()) act

catchAny :: IO a -> IO a -> IO a
catchAny a h = either (\(_ :: SomeException) -> h) pure =<< try a

withChrome :: (Chrome -> IO a) -> IO a
withChrome act = withProfile $ \p -> bracket (launchChrome chromeBin p True) closeChrome act

evalJs :: Chrome -> Session -> Text -> IO Value
evalJs c s e = send c (Just s) "Runtime.evaluate" (object ["expression" .= e, "returnByValue" .= True, "userGesture" .= True])

waitFor :: Int -> IO Bool -> IO Bool
waitFor n check = go n
  where
    go 0 = pure False
    go k = check >>= \ok -> if ok then pure True else threadDelay 100000 >> go (k - 1)

chromeProcesses :: FilePath -> IO [String]
chromeProcesses profile = filter (profile `isInfixOfS`) . lines <$> readProcess "ps" ["-axo", "command"] ""
  where
    isInfixOfS needle h = T.pack needle `T.isInfixOf` T.pack h

spec :: Spec
spec = describe "Chrome" $ do
  it "evaluates JavaScript in a new page" $ withChrome $ \c -> do
    s <- newTarget c "about:blank"
    r <- evalJs c s "1+1"
    jsValue r `shouldBe` Just (2 :: Int)

  it "attaches the cross-origin iframe as a second session" $ withSite $ \site -> withChrome $ \c -> do
    before <- length <$> attachedSessions c
    _ <- newTarget c (suIframeForm site)
    ok <- waitFor 100 ((>= before + 2) . length <$> attachedSessions c)
    ok `shouldBe` True

  it "reports the opener of a popup" $ withSite $ \site -> withChrome $ \c -> do
    ch <- events c
    s <- newTarget c (suPopup site)
    ok <- waitFor 50 ((== Just True) . jsValue <$> evalJs c s "document.getElementById('apply') !== null")
    ok `shouldBe` True
    _ <- evalJs c s "document.getElementById('apply').click()"
    let loop = do
          (_, m, p) <- atomically (readTChan ch)
          if m == "Target.targetCreated" && hasOpener p then pure p else loop
    r <- timeout 10000000 loop
    fmap hasOpener r `shouldBe` Just True

  it "serves a form whose submission the site records" $ withSite $ \site -> withChrome $ \c -> do
    s <- newTarget c (suForm site)
    _ <- waitFor 50 ((== Just True) . jsValue <$> evalJs c s "document.getElementById('name') !== null")
    let js = "document.getElementById('name').value='Dana';document.getElementById('why').value='Because';\
          \var d=Object.getOwnPropertyDescriptor(HTMLInputElement.prototype,'value');var r=document.getElementById('react');\
          \r.value='direct';r.dispatchEvent(new Event('input',{bubbles:true}));\
          \d.set.call(r,'native');r.dispatchEvent(new Event('input',{bubbles:true}));\
          \document.getElementById('submit').click();true"
    _ <- evalJs c s js
    ok <- waitFor 50 (not . null <$> siteSubmissions)
    ok `shouldBe` True
    subs <- siteSubmissions
    concat subs `shouldSatisfy` (\fs -> ("name", "Dana") `elem` fs && ("reactState", "native") `elem` fs)

  it "serves the huge page" $ withSite $ \site -> withChrome $ \c -> do
    s <- newTarget c (suHuge site)
    ok <- waitFor 100 ((== Just True) . jsValue <$> evalJs c s "document.readyState==='complete'&&location.pathname==='/huge'")
    ok `shouldBe` True
    r <- evalJs c s "[document.querySelectorAll('a').length,document.querySelectorAll('input').length,document.querySelectorAll('option').length,document.body.innerText.length>1000000].join()"
    jsValue r `shouldBe` Just ("800,300,200,true" :: Text)

  it "refuses a profile that is already in use" $ withProfile $ \p ->
    bracket (launchChrome chromeBin p True) closeChrome $ \_ -> do
      r <- try (launchChrome chromeBin p True)
      case r of
        Left (ChromeError m) -> T.unpack m `shouldStartWith` "Chrome is already running with this profile"
        Right c2 -> closeChrome c2 >> expectationFailure "second launch succeeded"

  it "leaves no Chrome process after closeChrome and fails later sends" $ withProfile $ \p -> do
    c <- launchChrome chromeBin p True
    _ <- newTarget c "about:blank"
    closeChrome c
    gone <- waitFor 30 (null <$> chromeProcesses p)
    gone `shouldBe` True
    r <- try (send c Nothing "Browser.getVersion" (object []))
    case r of
      Left (ChromeError _) -> pure ()
      Right _ -> expectationFailure "send on a closed Chrome succeeded"

hasOpener :: Value -> Bool
hasOpener v = maybe False (not . T.null) (parseMaybe (withObject "e" (\o -> (o .: "targetInfo") >>= (.: "openerId"))) v :: Maybe Text)

jsValue :: FromJSON a => Value -> Maybe a
jsValue = parseMaybe (withObject "r" (\v -> (v .: "result") >>= (.: "value")))
