module MongoConnectSpec (spec) where

import Data.Text (Text)
import Dots.Applications
import Dots.Config (mongoUri)
import System.Environment (getEnvironment)
import Test.Hspec

readUri :: IO Text
readUri = getEnvironment >>= mongoUri >>= maybe (fail "no Mongo URI in env or Keychain") pure

spec :: Spec
spec = describe "Mongo" $
  it "connects, reads applications, writes a test collection" $ do
    uri <- readUri
    c <- connectApps uri "job_agent_integration_test"
    n <- countApplications c
    n `shouldSatisfy` (> 2000)
    withTestCollection c $ \col -> do
      insertProbe c col "k1"
      r <- findAndModifyProbe c col "k1"
      r `shouldBe` Just "claimed"
