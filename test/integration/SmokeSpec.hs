module SmokeSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (unless, void)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Config (Config (..), loadConfig)
import Dots.Llm (Model (..), lmStudio)
import Network.HTTP.Client (Manager, Request (..), RequestBody (..), defaultManagerSettings, httpLbs, newManager, parseRequest, responseBody, responseStatus)
import Network.HTTP.Types.Status (statusCode)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Hspec

testPort :: Int
testPort = 4748

baseUrl :: String
baseUrl = "http://127.0.0.1:" ++ show testPort

req :: Manager -> String -> BL.ByteString -> IO (Int, BL.ByteString)
req mgr path body = do
  r0 <- parseRequest (baseUrl ++ path)
  let r = r0 {method = if BL.null body then "GET" else "POST", requestBody = requestBodyOf body, requestHeaders = [("Content-Type", "application/json")]}
  resp <- httpLbs r mgr
  pure (statusCode (responseStatus resp), responseBody resp)
  where
    requestBodyOf b = if BL.null b then RequestBodyBS "" else RequestBodyLBS b

getJson :: Manager -> String -> IO (Int, BL.ByteString)
getJson mgr path = req mgr path BL.empty

postJson :: Manager -> String -> Value -> IO (Int, BL.ByteString)
postJson mgr path v = req mgr path (encode v)

waitUp :: Manager -> Int -> IO Bool
waitUp mgr tries = do
  r <- try (getJson mgr "/api/status")
  case r of
    Right _ -> pure True
    Left (_ :: SomeException) -> if tries <= 0 then pure False else threadDelay 500000 >> waitUp mgr (tries - 1)

waitDone :: Manager -> Text -> Int -> IO Bool
waitDone mgr did tries = do
  r <- try (getJson mgr ("/api/dots/" ++ T.unpack did ++ "/runs"))
  case r of
    Right (_, bs) -> do
      let done = case decode bs :: Maybe [Value] of
            Just (v : _) -> fieldText v "status" == Just "done"
            _ -> False
      if done then pure True else again
    Left (_ :: SomeException) -> again
  where
    again = if tries <= 0 then pure False else threadDelay 1000000 >> waitDone mgr did (tries - 1)

fieldText :: Value -> String -> Maybe Text
fieldText (Object o) k = case KM.lookup (K.fromString k) o of
  Just (String s) -> Just s
  Just (Number n) -> Just (T.pack (show n))
  _ -> Nothing
fieldText _ _ = Nothing

spec :: Spec
spec = describe "Live" $
  it "binary serves UI and API, runs a dot to done, exits 0 on SIGTERM" $ do
    env <- getEnvironment
    cfg <- loadConfig env
    model <- lmStudio cfg
    ok <- modelOk model
    unless ok (pendingWith "LM Studio is not reachable")
    cwd <- getCurrentDirectory
    let bin = cwd </> "bin" </> "dots"
    exists <- doesFileExist bin
    unless exists (pendingWith "bin/dots missing; run cabal install exe:dots --installdir=bin --install-method=copy first")
    mgr <- newManager defaultManagerSettings
    withSystemTempDirectory "dots-smoke" $ \tmp -> do
      let childEnv =
            [ ("DOTS_PORT", show testPort)
            , ("DOTS_DATA_DIR", tmp)
            , ("DOTS_EMAIL_SEARCH_URL", "off")
            , ("DOTS_WORKER_ID", "smoke-test")
            , ("DOTS_PUBLIC_DIR", cwd </> "public")
            , ("HOME", tmp)
            , ("PATH", "/usr/bin:/bin:/usr/sbin:/sbin")
            ]
          cp = (proc bin []) {env = Just childEnv, cwd = Just cwd}
      bracket (createProcess cp) cleanup $ \(_hin, _hout, _herr, ph) -> do
        up <- waitUp mgr 30
        up `shouldBe` True
        (rootCode, _rootBody) <- getJson mgr "/"
        rootCode `shouldBe` 200
        (stCode, stBody) <- getJson mgr "/api/status"
        stCode `shouldBe` 200
        let stVal = fromJust (decode stBody :: Maybe Value)
        case stVal of
          Object _ -> fieldText stVal "model" `shouldBe` Just (cfgLmModel cfg)
          _ -> expectationFailure "status is not an object"
        (cCode, cBody) <- postJson mgr "/api/dots" (object ["name" .= ("Say hello" :: Text), "goal" .= ("Say hello and stop." :: Text)])
        cCode `shouldBe` 201
        let dotVal = fromJust (decode cBody :: Maybe Value)
        did <- case fieldText dotVal "id" of
          Just i -> pure i
          Nothing -> fail "created dot has no id"
        (rCode, _rBody) <- postJson mgr ("/api/dots/" ++ T.unpack did ++ "/run") (object [])
        rCode `shouldBe` 202
        done <- waitDone mgr did 120
        done `shouldBe` True
        terminateProcess ph
        mCode <- timeout 10000000 (waitForProcess ph)
        mCode `shouldBe` Just ExitSuccess
  where
    cleanup (_, _, _, ph) = void (try (terminateProcess ph) :: IO (Either SomeException ()))
