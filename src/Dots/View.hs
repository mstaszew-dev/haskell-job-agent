module Dots.View
  ( Control (..)
  , Snapshot (..)
  , renderView
  , findInView
  ) where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Text (Text)
import Data.Text qualified as T

data Control = Control {ctRef, ctKind, ctLabel :: Text, ctDetails :: Text, ctIsForm :: Bool}
  deriving (Eq, Show)

data Snapshot = Snapshot {snUrl, snTitle :: Text, snCaptcha :: Bool, snControls :: [Control], snText :: Text}
  deriving (Eq, Show)

instance FromJSON Control where
  parseJSON = withObject "Control" $ \o ->
    Control <$> o .: "ref" <*> o .: "kind" <*> o .: "label" <*> o .:? "details" .!= "" <*> o .: "isForm"

maxForm, maxLinks, maxLabel, maxOptions, partSize, viewBudget, formBudget, linkBudget, maxMatches, matchWidth :: Int
maxForm = 40
maxLinks = 20
maxLabel = 60
maxOptions = 10
partSize = 2500
viewBudget = 3400
formBudget = 1800
linkBudget = 1000
maxMatches = 25
matchWidth = 160

captchaLine :: Text
captchaLine = "CAPTCHA: this page has a human check. Call ask_human and wait. Do not try to solve it."

splitOptions :: Text -> (Text, [Text])
splitOptions details = case T.breakOn "options: " details of
  (before, rest)
    | T.null rest -> (details, [])
    | otherwise -> (T.strip before, T.splitOn " | " (T.drop 9 rest))

controlLine :: Int -> [Text] -> Control -> Text
controlLine optLimit opts c =
  T.unwords . filter (not . T.null) $
    ["[" <> ctRef c <> "]", ctKind c, "\"" <> T.replace "\"" "'" (T.take maxLabel (ctLabel c)) <> "\"", T.strip rest, optText]
  where
    (rest, _) = splitOptions (ctDetails c)
    shown = take optLimit opts
    extra = length opts - length shown
    optText
      | null opts = ""
      | otherwise = "options: " <> T.intercalate " | " shown <> (if extra > 0 then " (+" <> T.pack (show extra) <> " more, use browser_find)" else "")

viewLine :: Control -> Text
viewLine c = controlLine maxOptions (snd (splitOptions (ctDetails c))) c

budgeted :: Int -> Int -> [Text] -> [Text]
budgeted maxCount budget = go 0 . take maxCount
  where
    go _ [] = []
    go used (l : ls)
      | used + T.length l + 1 > budget = []
      | otherwise = l : go (used + T.length l + 1) ls

renderView :: Snapshot -> Int -> Text
renderView s part0
  | part == 1 = T.intercalate "\n" (headLines <> [textHeader 1 <> "\n" <> chunk1])
  | part > total = "URL: " <> url <> "\nThere is no part " <> tshow part <> ". This page has " <> tshow total <> (if total == 1 then " part." else " parts.")
  | otherwise = "URL: " <> url <> "\n" <> textHeader part <> "\n" <> T.take partSize (T.drop (firstLen + (part - 2) * partSize) txt)
  where
    part = max 1 part0
    url = T.take 300 (snUrl s)
    txt = snText s
    forms = [c | c <- snControls s, ctIsForm c]
    links = [c | c <- snControls s, not (ctIsForm c)]
    formLines = budgeted maxForm formBudget (map viewLine forms)
    linkLines = budgeted maxLinks linkBudget (map viewLine links)
    headLines =
      ["URL: " <> url, "Title: " <> T.take 150 (snTitle s)]
        <> [captchaLine | snCaptcha s]
        <> ["Form controls (" <> tshow (length formLines) <> " of " <> tshow (length forms) <> "):"]
        <> formLines
        <> ["Links (" <> tshow (length linkLines) <> " of " <> tshow (length links) <> "):"]
        <> linkLines
    used = T.length (T.intercalate "\n" headLines) + 1 + T.length "Text part 99 of 99:" + 1
    firstLen = max 0 (min partSize (viewBudget - used))
    chunk1 = T.take firstLen txt
    total = 1 + (max 0 (T.length txt - firstLen) + partSize - 1) `div` partSize
    textHeader k = "Text part " <> tshow k <> " of " <> tshow total <> ":"

findInView :: Snapshot -> Text -> Text
findInView s query
  | null ws = "Give some words to search for."
  | null hits = "No match for \"" <> T.strip query <> "\". Try other words, or browser_read to see the page."
  | otherwise =
      T.intercalate "\n" $
        ["Found " <> tshow (length allHits) <> " matches" <> (if length allHits > maxMatches then " (showing " <> tshow maxMatches <> ")" else "") <> ":"]
          <> hits
  where
    ws = T.words (T.toLower query)
    hasAll t = let l = T.toLower t in all (`T.isInfixOf` l) ws
    ordered = [c | c <- snControls s, ctIsForm c] <> [c | c <- snControls s, not (ctIsForm c)]
    controlHits = concatMap controlHit ordered
    controlHit c =
      let (rest, opts) = splitOptions (ctDetails c)
          matching = filter hasAll opts
       in [ cut (controlLine maxOptions matching c)
          | hasAll (T.unwords [ctKind c, ctLabel c, rest, T.unwords opts])
          ]
    textHits = ["text: " <> cut (T.strip l) | l <- T.lines (snText s), not (T.null (T.strip l)), hasAll l]
    allHits = controlHits <> textHits
    hits = take maxMatches allHits
    cut t = if T.length t > matchWidth then T.take (matchWidth - 3) t <> "..." else t

tshow :: Int -> Text
tshow = T.pack . show
