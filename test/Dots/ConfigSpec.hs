module Dots.ConfigSpec (spec) where

import Control.Exception (ErrorCall (..))
import Dots.Config
import System.Info (os)
import Test.Hspec

spec :: Spec
spec = describe "Config" $ do
  it "uses the table defaults for an empty env" $ do
    c <- loadConfig [("HOME", "/h")]
    let expectData = if os == "darwin" then "/h/Library/Application Support/dots" else "/h/.local/share/dots"
        expectChrome = if os == "darwin" then "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" else "/usr/bin/google-chrome"
    cfgPort c `shouldBe` 4747
    cfgDataDir c `shouldBe` expectData
    cfgBrowserProfile c `shouldBe` (expectData <> "/browser-profile")
    cfgTickMs c `shouldBe` 15000
    cfgMaxSteps c `shouldBe` 8
    cfgLmUrl c `shouldBe` "http://127.0.0.1:1234"
    cfgLmModel c `shouldBe` ""
    cfgSocks c `shouldBe` "127.0.0.1:1055"
    cfgContextLimit c `shouldBe` Nothing
    cfgMongoDb c `shouldBe` "job_agent"
    cfgChrome c `shouldBe` expectChrome
    cfgEmailSearchUrl c `shouldBe` Nothing
    cfgCvMarket c `shouldBe` ""
    cfgApplyMaxPerRun c `shouldBe` 3
    cfgFinderMaxSteps c `shouldBe` 30
    cfgJobMaxSteps c `shouldBe` 40
    cfgHumanWaitMin c `shouldBe` 15
    cfgNoThink c `shouldBe` True
  it "reads overrides" $ do
    c <- loadConfig [("DOTS_DATA_DIR", "/d"), ("DOTS_WORKER_ID", "w1"), ("DOTS_CONTEXT_LIMIT", "4096"), ("DOTS_PORT", "4748")]
    cfgDataDir c `shouldBe` "/d"
    cfgBrowserProfile c `shouldBe` "/d/browser-profile"
    cfgWorkerId c `shouldBe` "w1"
    cfgContextLimit c `shouldBe` Just 4096
    cfgPort c `shouldBe` 4748
  it "turns the email search off" $ do
    c <- loadConfig [("DOTS_EMAIL_SEARCH_URL", "off")]
    cfgEmailSearchUrl c `shouldBe` Nothing
  it "turns SOCKS5 proxy off" $ do
    a <- loadConfig [("SOCKS5_PROXY", "off")]
    b <- loadConfig [("SOCKS5_PROXY", "none")]
    cfgSocks a `shouldBe` ""
    cfgSocks b `shouldBe` ""
  it "rejects a non-number port" $
    loadConfig [("DOTS_PORT", "abc")] `shouldThrow` (== ErrorCall "DOTS_PORT must be a whole number")
  it "rejects a non-number context limit" $
    loadConfig [("DOTS_CONTEXT_LIMIT", "x")] `shouldThrow` (== ErrorCall "DOTS_CONTEXT_LIMIT must be a whole number")
  it "turns no-think off with 0 or false" $ do
    a <- loadConfig [("DOTS_NO_THINK", "0")]
    b <- loadConfig [("DOTS_NO_THINK", "false")]
    cfgNoThink a `shouldBe` False
    cfgNoThink b `shouldBe` False
  it "takes the mongo uri from the env" $
    mongoUri [("DOTS_MONGODB_URI", "mongodb+srv://u:p@example.net")]
      `shouldReturn` Just "mongodb+srv://u:p@example.net"
