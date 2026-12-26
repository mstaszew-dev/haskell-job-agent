module Dots.KeysSpec (spec) where

import Control.Exception (ErrorCall, evaluate)
import Data.Text (Text)
import Dots.Keys
import Dots.Types
import Test.Hspec

spec :: Spec
spec = do
  describe "companyTitleKey" $ do
    it "ignores case, punctuation and company suffixes" $ do
      companyTitleKey "Acme Ltd." "Senior  Backend-Engineer" `shouldBe` "acme|senior backend engineer"
      companyTitleKey "ACME inc" "senior backend engineer" `shouldBe` "acme|senior backend engineer"
      companyTitleKey "אקמה בע\"מ" "מפתח/ת Backend" `shouldBe` "אקמה|מפתח ת backend"
      evaluate (companyTitleKey "Ltd" "x") `shouldThrow` (\e -> const True (e :: ErrorCall))
    it "strips the Hebrew company suffix" $
      companyTitleKey "אקמה בע\"מ" "מפתח Node" `shouldBe` companyTitleKey "אקמה" "מפתח node"
  describe "urlKey" $ do
    it "keeps host, path and id params only" $ do
      urlKey "https://www.AllJobs.co.il/Search/UploadSingle.aspx?JobID=123&utm_source=x" `shouldBe` Just "alljobs.co.il/search/uploadsingle.aspx?jobid=123"
      urlKey "https://boards.greenhouse.io/acme/jobs/42/?gh_src=a" `shouldBe` Just "boards.greenhouse.io/acme/jobs/42"
      urlKey "mailto:x@y.z" `shouldBe` Nothing
      urlKey "not a url" `shouldBe` Nothing
    it "needs http(s)" $ urlKey "ftp://x.com/a" `shouldBe` Nothing
    it "percent-encodes non-ASCII and unsafe path characters like JS URL" $ do
      urlKey "https://alljobs.co.il/משרה/Ab c?JobID=1" `shouldBe` Just "alljobs.co.il/%d7%9e%d7%a9%d7%a8%d7%94/ab%20c?jobid=1"
      urlKey "https://x.com/a|b\"c<d>`{}^" `shouldBe` Just "x.com/a|b%22c%3cd%3e%60%7b%7d%5e"
      urlKey "https://x.com/~a'b(c)" `shouldBe` Just "x.com/~a'b(c)"
    it "keeps existing percent escapes" $
      urlKey "https://x.com/a%2Fb/%D7%90" `shouldBe` Just "x.com/a%2fb/%d7%90"
    it "resolves dot segments" $
      urlKey "https://x.com/a/./b/../c/" `shouldBe` Just "x.com/a/c"
    it "treats backslash as slash and strips tab/newline" $ do
      urlKey "https://x.com\\a\\B" `shouldBe` Just "x.com/a/b"
      urlKey "https://x.com/a\tb\nc" `shouldBe` Just "x.com/abc"
    it "keeps bracketed IPv6 hosts" $
      urlKey "http://[::1]:80/P" `shouldBe` Just "[::1]/p"
    it "decodes query values" $
      urlKey "https://x.com/a?id=%D7%90+b" `shouldBe` Just "x.com/a?id=א b"
    it "sorts id params" $
      urlKey "http://x.com/j?req=2&id=1" `shouldBe` Just "x.com/j?id=1&req=2"
  describe "isoTime" $ do
    it "matches JS toISOString" $
      isoTime (read "2026-12-14 10:00:00.5 UTC") `shouldBe` "2026-12-14T10:00:00.500Z"
    it "round-trips" $
      (isoTime <$> parseIso ("2026-12-14T10:00:00.500Z" :: Text)) `shouldBe` Just "2026-12-14T10:00:00.500Z"
