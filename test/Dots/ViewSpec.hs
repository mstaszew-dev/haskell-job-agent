module Dots.ViewSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dots.View
import Test.Hspec

ctl :: Int -> Text -> Control
ctl n label = Control ("f0-" <> tshow n) "input type=text" label "" True

link :: Int -> Text -> Control
link n label = Control ("f0-" <> tshow n) "a" label ("-> http://example.com/" <> tshow n) False

tshow :: Show a => a -> Text
tshow = T.pack . show

snap :: [Control] -> Text -> Snapshot
snap cs t = Snapshot "http://x/" "Title" False cs t

hugeSnap :: Snapshot
hugeSnap =
  snap
    ([ctl i ("Field " <> tshow i) | i <- [1 .. 300]] <> [link (300 + i) ("Link " <> tshow i) | i <- [1 .. 800]] <> [sel])
    (T.replicate 90000 "lorem ipsum ")
  where
    sel = Control "f0-9999" "select" "Big select" ("value=\"Option 1\" options: " <> T.intercalate " | " ["Option " <> tshow i | i <- [1 .. 200 :: Int]]) True

spec :: Spec
spec = describe "View" $ do
  let ls = T.lines
  it "lists form controls before links with counts" $ do
    let v = renderView (snap [link 1 "Home", ctl 2 "Email"] "hello") 1
        ixOf p = length (takeWhile (not . T.isInfixOf p) (ls v))
    v `shouldSatisfy` T.isInfixOf "URL: http://x/"
    v `shouldSatisfy` T.isInfixOf "Title: Title"
    v `shouldSatisfy` T.isInfixOf "Form controls (1 of 1):"
    v `shouldSatisfy` T.isInfixOf "Links (1 of 1):"
    ixOf "[f0-2]" `shouldSatisfy` (< ixOf "[f0-1]")
    ixOf "Form controls" `shouldSatisfy` (< ixOf "Links (")
    v `shouldSatisfy` T.isInfixOf "[f0-2] input type=text \"Email\""
    v `shouldSatisfy` T.isInfixOf "[f0-1] a \"Home\" -> http://example.com/1"

  it "shows at most 40 form controls and 20 links" $ do
    let v = renderView (snap ([ctl i "A" | i <- [1 .. 50]] <> [link (100 + i) "L" | i <- [1 .. 30]]) "t") 1
    v `shouldSatisfy` T.isInfixOf "Form controls (40 of 50):"
    v `shouldSatisfy` T.isInfixOf "Links (20 of 30):"
    length (filter (T.isPrefixOf "[f0-") (ls v)) `shouldBe` 60

  it "cuts labels to 60 characters" $ do
    let v = renderView (snap [ctl 1 (T.replicate 100 "x")] "t") 1
    v `shouldSatisfy` T.isInfixOf ("\"" <> T.replicate 60 "x" <> "\"")
    v `shouldNotSatisfy` T.isInfixOf (T.replicate 61 "x")

  it "shows ten select options then a more-note" $ do
    let opts n = T.intercalate " | " ["O" <> tshow i | i <- [1 .. n :: Int]]
        mk n = Control "f0-1" "select" "Pick" ("value=\"O1\" required options: " <> opts n) True
        v12 = renderView (snap [mk 12] "t") 1
        v10 = renderView (snap [mk 10] "t") 1
    v12 `shouldSatisfy` T.isInfixOf "O10"
    v12 `shouldNotSatisfy` T.isInfixOf "O11"
    v12 `shouldSatisfy` T.isInfixOf "(+2 more, use browser_find)"
    v12 `shouldSatisfy` T.isInfixOf "required"
    v10 `shouldNotSatisfy` T.isInfixOf "more"

  it "keeps the last option text whole when it ends in a flag word" $ do
    let c = Control "f0-1" "select" "Sponsorship" "value=\"No\" required options: Yes | No | Sponsorship not required" True
        v = renderView (snap [c] "t") 1
    v `shouldSatisfy` T.isInfixOf "required options: Yes | No | Sponsorship not required"
    v `shouldNotSatisfy` T.isInfixOf "Sponsorship not\n"

  it "splits text into parts of 2500 characters" $ do
    let s = snap [] (T.replicate 2500 "a" <> T.replicate 2500 "b" <> T.replicate 10 "c")
        v1 = renderView s 1
        v2 = renderView s 2
        v3 = renderView s 3
    v1 `shouldSatisfy` T.isInfixOf "Text part 1 of 3:"
    v1 `shouldSatisfy` T.isInfixOf (T.replicate 2500 "a")
    v1 `shouldNotSatisfy` T.isInfixOf "b"
    v2 `shouldSatisfy` T.isInfixOf "Text part 2 of 3:"
    v2 `shouldSatisfy` T.isInfixOf (T.replicate 2500 "b")
    v3 `shouldSatisfy` T.isInfixOf (T.replicate 10 "c")
    v3 `shouldNotSatisfy` T.isInfixOf "b"

  it "shows controls only on part 1" $ do
    let s = snap [ctl 1 "Email"] (T.replicate 3000 "a")
    renderView s 1 `shouldSatisfy` T.isInfixOf "Email"
    renderView s 2 `shouldNotSatisfy` T.isInfixOf "Email"
    renderView s 2 `shouldNotSatisfy` T.isInfixOf "Form controls"

  it "answers a part that does not exist" $
    renderView (snap [] "short") 4 `shouldSatisfy` T.isInfixOf "no part 4"

  it "prints CAPTCHA only when flagged" $ do
    let s = snap [] "t"
    renderView s 1 `shouldNotSatisfy` T.isInfixOf "CAPTCHA:"
    renderView s {snCaptcha = True} 1 `shouldSatisfy` T.isInfixOf "CAPTCHA:"
    renderView s {snCaptcha = True} 1 `shouldSatisfy` T.isInfixOf "ask_human"

  it "keeps a huge page under 3500 characters" $ do
    T.length (renderView hugeSnap 1) `shouldSatisfy` (< 3500)
    T.length (renderView hugeSnap 2) `shouldSatisfy` (< 3500)

  it "finds an option that the view does not list" $ do
    renderView hugeSnap 1 `shouldNotSatisfy` T.isInfixOf "Option 150"
    let r = findInView hugeSnap "Option 150"
    r `shouldSatisfy` T.isInfixOf "Option 150"
    r `shouldSatisfy` T.isInfixOf "f0-9999"
    T.length r `shouldSatisfy` (< 3000)

  it "finds links, text lines and caps matches at 25" $ do
    let s = snap [link 1 "Careers page"] "first line\nabout careers here\nlast"
        r = findInView s "careers"
    r `shouldSatisfy` T.isInfixOf "f0-1"
    r `shouldSatisfy` T.isInfixOf "about careers here"
    r `shouldNotSatisfy` T.isInfixOf "last"
    length (filter (T.isPrefixOf "[f0-") (ls (findInView hugeSnap "Field"))) `shouldBe` 25

  it "says when nothing matches" $
    findInView (snap [] "abc") "zzz" `shouldSatisfy` T.isInfixOf "No match"
