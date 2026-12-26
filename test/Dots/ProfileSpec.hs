module Dots.ProfileSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Profile
import Test.Hspec

profile :: [(Text, Text)]
profile =
  [ ("fullName", "Test Person")
  , ("email", "test@example.com")
  , ("phoneIl", "+1 555 010 0000")
  , ("phonePl", "+48 600 000 000")
  , ("locationCity", "Example City")
  , ("residencyNote", "Citizen, no permit needed")
  , ("linkedin", "linkedin.com/in/test")
  , ("github", "github.com/test")
  , ("availability", "30 days notice")
  , ("salaryLineIlsMonth", "35000")
  , ("salaryLinePlnMonth", "18000")
  , ("hourlyRatePln", "150")
  , ("monthlyGrossPln", "25000")
  , ("plB2bNote", "B2B 250pln/h")
  , ("tenureNote", "Long stays, 4+ years per employer")
  , ("coverNote", "I love building things")
  , ("migrated_at", "2024-01-01")
  , ("source", "manual")
  , ("cvPathLegacy", "/old/cv.pdf")
  ]

cv :: Value
cv =
  object
    [ "title" .= ("Senior Haskell Engineer" :: Text)
    , "status" .= ("Actively looking" :: Text)
    , "languages" .= ("English fluent, Hebrew basic" :: Text)
    , "summary" .= (T.replicate 6000 "long " :: Text)
    , "skills" .= [(object ["group" .= ("Backend" :: Text), "items" .= ["Haskell", "Postgres" :: Text]]), (object ["group" .= ("Ops" :: Text), "items" .= ["Nix" :: Text]])]
    , "salaryLinePlnMonth" .= ("18000 pln" :: Text)
    ]

spec :: Spec
spec = do
  describe "digest" $ do
    it "shows the IL fields" $ do
      let d = digest profile cv
      d `shouldSatisfy` T.isInfixOf "Name: Test Person"
      d `shouldSatisfy` T.isInfixOf "Email: test@example.com"
      d `shouldSatisfy` T.isInfixOf "Phone: +1 555 010 0000"
      d `shouldSatisfy` T.isInfixOf "City: Example City"
      d `shouldSatisfy` T.isInfixOf "Work permit: Citizen, no permit needed"
      d `shouldSatisfy` T.isInfixOf "Notice: 30 days notice"
      d `shouldSatisfy` T.isInfixOf "Salary: 35000"
      d `shouldSatisfy` T.isInfixOf "Title: Senior Haskell Engineer"
      d `shouldSatisfy` T.isInfixOf "Status: Actively looking"
      d `shouldSatisfy` T.isInfixOf "Languages: English fluent, Hebrew basic"
      d `shouldSatisfy` T.isInfixOf "Backend"
      d `shouldSatisfy` T.isInfixOf "Summary: long"
    it "never shows Polish or internal fields" $ do
      let d = digest profile cv
      d `shouldNotSatisfy` T.isInfixOf "18000"
      d `shouldNotSatisfy` T.isInfixOf "150"
      d `shouldNotSatisfy` T.isInfixOf "25000"
      d `shouldNotSatisfy` T.isInfixOf "B2B"
      d `shouldNotSatisfy` T.isInfixOf "+48"
      d `shouldNotSatisfy` T.isInfixOf "/old/cv.pdf"
      d `shouldNotSatisfy` T.isInfixOf "2024-01-01"
      d `shouldNotSatisfy` T.isInfixOf "manual"
    it "leaves out missing fields" $ do
      let d = digest [("fullName", "Only Name")] (object [])
      d `shouldBe` "Name: Only Name\n"
      d `shouldNotSatisfy` T.isInfixOf "Email"
    it "cuts the digest to 2500 chars with a huge summary" $
      T.length (digest profile cv) `shouldSatisfy` (<= 2500)

  describe "lookupProfile" $ do
    it "finds the cover note" $
      lookupProfile profile "" "cover" `shouldSatisfy` T.isInfixOf "coverNote: I love building things"
    it "finds CV text lines by words" $
      lookupProfile [] "line one about nix\nline two about postgre\nunrelated" "postgre"
        `shouldSatisfy` T.isInfixOf "line two about postgre"
    it "finds Hebrew words" $
      lookupProfile [] "יש לי ניסיון בהסקל\nשורה אחרת" "הסקל" `shouldSatisfy` T.isInfixOf "ניסיון"
    it "cuts the result to 1200 chars" $
      let big = [("k" <> T.pack (show (n :: Int)), T.replicate 100 "x") | n <- [1 .. 40]]
       in T.length (lookupProfile big "" "x") `shouldSatisfy` (<= 1200)

  describe "hiddenField" $ do
    it "marks Polish and internal fields" $ do
      hiddenField "phonePl" `shouldBe` True
      hiddenField "salaryLinePlnMonth" `shouldBe` True
      hiddenField "hourlyRatePln" `shouldBe` True
      hiddenField "monthlyGrossPln" `shouldBe` True
      hiddenField "plB2bNote" `shouldBe` True
      hiddenField "cvPathLegacy" `shouldBe` True
      hiddenField "migrated_at" `shouldBe` True
      hiddenField "source" `shouldBe` True
    it "keeps normal fields" $ do
      hiddenField "fullName" `shouldBe` False
      hiddenField "coverNote" `shouldBe` False
      hiddenField "salaryLineIlsMonth" `shouldBe` False
