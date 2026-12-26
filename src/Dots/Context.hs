module Dots.Context
  ( Mode (..)
  , reserve
  , estimate
  , fit
  ) where

import Data.Aeson qualified as A
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dots.Llm

data Mode = ChatTurns | ToolRounds
  deriving (Eq, Show)

reserve :: Int -> Int
reserve limit = max 1024 (limit `div` 4)

textTokens :: Text -> Int
textTokens s = (T.length s + 2) `div` 3

specText :: ToolSpec -> Text
specText s = tsName s <> tsDescription s <> TE.decodeUtf8 (LBS.toStrict (A.encode (tsParams s)))

estimate :: [ToolSpec] -> [ChatMsg] -> Int
estimate tools msgs = sum [30 + textTokens (specText d) | d <- tools] + sum (map msgTokens msgs)
  where
    msgTokens m =
      8
        + textTokens (cmContent m)
        + sum [10 + textTokens (tcName tc <> tcArgs tc) | tc <- cmToolCalls m]

summaryHeader :: Text
summaryHeader = "\n\nSummary of the earlier conversation (older messages were compressed to fit the context):\n"

droppedNote :: Text
droppedNote = "\n\n[Some earlier messages were removed to fit the context.]"

splitSystem :: Text -> (Text, Text)
splitSystem s =
  let (before, after) = T.breakOn summaryHeader s
      base = fst (T.breakOn droppedNote before)
   in (base, if T.null after then "" else T.drop (T.length summaryHeader) after)

splitBefore :: (a -> Bool) -> [a] -> [[a]]
splitBefore _ [] = []
splitBefore p (m : ms) = let (same, rest) = break p ms in (m : same) : splitBefore p rest

isUser, isAssistant :: ChatMsg -> Bool
isUser m = cmRole m == User
isAssistant m = cmRole m == Assistant

-- (fixed prefix, turns, number of newest turns kept whole)
layout :: Mode -> [ChatMsg] -> ([ChatMsg], [[ChatMsg]], Int)
layout ChatTurns rest = ([], splitBefore isUser rest, 1)
layout ToolRounds rest = case rest of
  u : more | isUser u -> ([u], splitBefore isAssistant more, 2)
  _ -> ([], splitBefore isAssistant rest, 2)

cutTo :: Int -> Text -> Text -> Text
cutTo n note s
  | T.length s <= n = s
  | otherwise = T.take n s <> "\n... (" <> note <> ")"

shrinkOld :: ChatMsg -> ChatMsg
shrinkOld m
  | cmRole m == ToolRole = m {cmContent = cutTo 300 "old tool output cut to save context" (cmContent m)}
  | otherwise = m

render :: ChatMsg -> Text
render m = case cmRole m of
  User -> "User: " <> cut (cmContent m)
  Assistant ->
    T.unlines
      ( ["Assistant: " <> cut (cmContent m) | cmContent m /= ""]
          ++ ["Assistant called tool " <> tcName tc <> " " <> tcArgs tc | tc <- cmToolCalls m]
      )
  ToolRole -> "Tool result: " <> cut (cmContent m)
  System -> ""
  where
    cut = cutTo 2000 "cut"

summaryRequest :: Int -> Text -> [ChatMsg] -> [ChatMsg]
summaryRequest limit oldSummary msgs =
  [ ChatMsg System "You compress chat history. Do not think long: think in at most 3 short sentences, then write the summary." [] Nothing
  , ChatMsg
      User
      ( "Summarize the chat below for your own memory. Write at most 8 short bullet points. "
          <> "Keep names, facts, numbers, file paths, urls, decisions and open tasks. "
          <> "Write in the language of the chat. Output only the bullet points.\n\n"
          <> transcript
      )
      []
      Nothing
  ]
  where
    maxChars = (limit `div` 2) * 3
    full =
      (if oldSummary == "" then "" else "Earlier summary:\n" <> oldSummary <> "\n\n")
        <> T.unlines (map render msgs)
    transcript
      | T.length full <= maxChars = full
      | otherwise = "(start cut)\n" <> T.takeEnd maxChars full

shrinkCurrent :: Int -> [ChatMsg] -> [ChatMsg]
shrinkCurrent excess msgs = go excess order msgs
  where
    order = map fst (sortOn (Down . snd) [(i, T.length (cmContent m)) | (i, m) <- zip [0 :: Int ..] msgs, cmRole m == ToolRole])
    go _ [] ms = ms
    go ex (i : is) ms
      | ex <= 0 = ms
      | otherwise =
          let m = ms !! i
              len = T.length (cmContent m)
              keep = max 600 (len - ex * 3)
              saved = (len - keep) `div` 3
              m' = m {cmContent = cutTo keep "tool output cut to fit the context" (cmContent m)}
           in go (ex - saved) is (take i ms ++ [m'] ++ drop (i + 1) ms)

fit ::
  Mode ->
  Int ->
  [ToolSpec] ->
  (Int -> [ChatMsg] -> IO (Either Text Text)) ->
  [ChatMsg] ->
  IO ([ChatMsg], Maybe Text)
fit mode limit tools summarize msgs0 = case msgs0 of
  sys : rest | est msgs0 > budget -> do
    let (prefix, ts, keepN) = layout mode rest
        (oldTs, curTs) = splitAt (length ts - keepN) ts
        step1 = sys : prefix ++ map shrinkOld (concat oldTs) ++ concat curTs
    if est step1 <= budget
      then done step1 ["cut old tool output"]
      else do
        (step2, notes2) <- compress sys prefix (map (map shrinkOld) oldTs) (concat curTs)
        if est step2 <= budget
          then done step2 notes2
          else do
            let step3 = case step2 of
                  s : ms -> s : shrinkCurrent (est step2 - budget) ms
                  [] -> []
                notes3 = notes2 ++ ["cut tool output in this turn"]
            done step3 (notes3 ++ ["still too long for the context" | est step3 > budget])
  _ -> pure (msgs0, Nothing)
  where
    budget = limit - reserve limit
    target = (budget * 2) `div` 3
    est = estimate tools
    before = est msgs0
    done msgs notes =
      pure
        ( msgs
        , Just
            ( "Context: " <> T.intercalate ", " notes <> ". About " <> tshow before <> " -> " <> tshow (est msgs)
                <> " of "
                <> tshow limit
                <> " tokens."
            )
        )
    tshow = T.pack . show
    compress sys prefix oldTs cur
      | null oldTs = pure (sys : prefix ++ cur, ["no older messages to compress"])
      | otherwise = do
          let (base, oldSummary) = splitSystem (cmContent sys)
              n = pickCount sys prefix oldTs cur 1
              (toSum, keep) = splitAt n oldTs
          r <- summarize limit (summaryRequest limit oldSummary (concat toSum))
          pure $ case r of
            Right s ->
              let text = cutTo 1500 "cut" (T.strip s)
               in ( sys {cmContent = base <> summaryHeader <> text} : prefix ++ concat keep ++ cur
                  , ["compressed " <> tshow n <> " old turn(s) into a summary"]
                  )
            Left e ->
              ( sys {cmContent = base <> (if oldSummary == "" then "" else summaryHeader <> oldSummary) <> droppedNote}
                  : prefix ++ concat keep ++ cur
              , ["dropped " <> tshow n <> " old turn(s) (summary failed: " <> e <> ")"]
              )
    pickCount sys prefix oldTs cur n
      | n >= length oldTs = length oldTs
      | est (sys {cmContent = cmContent sys <> T.replicate 1500 " "} : prefix ++ concat (drop n oldTs) ++ cur) <= target = n
      | otherwise = pickCount sys prefix oldTs cur (n + 1 :: Int)
