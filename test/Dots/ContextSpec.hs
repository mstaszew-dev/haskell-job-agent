module Dots.ContextSpec (spec) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KM
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Dots.Context
import Dots.Llm
import Test.Hspec hiding (fit)

msg :: Role -> Text -> ChatMsg
msg r t = ChatMsg r t [] Nothing

asst :: Text -> Text -> ChatMsg
asst t args = ChatMsg Assistant t [ToolCall "c" "tool" args] Nothing

tool :: Text -> ChatMsg
tool t = ChatMsg ToolRole t [] (Just "c")

limit :: Int
limit = 4000

header :: Text
header = "\n\nSummary of the earlier conversation (older messages were compressed to fit the context):\n"

recording :: Either Text Text -> IO (IORef [(Int, [ChatMsg])], Int -> [ChatMsg] -> IO (Either Text Text))
recording r = do
  ref <- newIORef []
  pure (ref, \n ms -> modifyIORef ref (++ [(n, ms)]) >> pure r)

round' :: Int -> [ChatMsg]
round' i = [asst "" (T.pack ("round-" <> show i <> "-") <> T.replicate 900 "a"), tool (T.replicate 500 "r")]

spec :: Spec
spec = describe "Context" $ do
  it "reserve is max 1024 (limit div 4)" $ do
    reserve 4000 `shouldBe` 1024
    reserve 8192 `shouldBe` 2048

  it "estimate follows the harness formula" $ do
    let spec1 = ToolSpec "t" "d" (Object KM.empty)
        calls = ChatMsg Assistant "abcd" [ToolCall "i" "nm" "ar"] Nothing
    estimate [spec1] [] `shouldBe` 32
    estimate [] [msg User "abcd"] `shouldBe` 10
    estimate [] [calls] `shouldBe` 22
    estimate [spec1] [msg User "abcd", calls] `shouldBe` 64

  it "counts code points, so Hebrew is not inflated" $
    estimate [] [msg User (T.replicate 30 "א")] `shouldBe` 8 + 10

  it "leaves a small conversation unchanged" $ do
    (ref, summ) <- recording (Right "x")
    let ms = [msg System "s", msg User "hi"]
    out <- fit ChatTurns limit [] summ ms
    out `shouldBe` (ms, Nothing)
    readIORef ref >>= (`shouldBe` 0) . length

  it "cuts old tool output to 300 chars first, keeps the current turn" $ do
    (ref, summ) <- recording (Right "x")
    let big = T.replicate 9000 "x"
        ms = [msg System "s", msg User "one", asst "" "{}", tool big, msg User "two", asst "" "{}", tool "ok"]
    (out, note) <- fit ChatTurns limit [] summ ms
    T.length (cmContent (out !! 3)) `shouldSatisfy` (\n -> n > 300 && n < 400)
    T.take 300 (cmContent (out !! 3)) `shouldBe` T.replicate 300 "x"
    drop 4 out `shouldBe` drop 4 ms
    note `shouldSatisfy` maybe False (T.isPrefixOf "Context: ")
    readIORef ref >>= (`shouldBe` 0) . length

  it "summarizes old turns after the header, capped at 1500, and passes the limit" $ do
    (ref, summ) <- recording (Right (T.replicate 3000 "s"))
    let old i = [msg User (T.replicate 3000 "u" <> T.pack (show i)), msg Assistant "a"]
        ms = [msg System "base"] ++ concatMap old [1 :: Int .. 4] ++ [msg User "now"]
    (out, note) <- fit ChatTurns limit [] summ ms
    let sysText = T.concat (take 1 (map cmContent out))
        (before, after) = T.breakOn header sysText
    before `shouldBe` "base"
    T.take 1500 (T.drop (T.length header) after) `shouldBe` T.replicate 1500 "s"
    T.length (T.drop (T.length header) after) `shouldSatisfy` (< 1600)
    drop (length out - 1) out `shouldBe` [msg User "now"]
    note `shouldSatisfy` maybe False (T.isInfixOf "into a summary")
    calls <- readIORef ref
    map fst calls `shouldBe` [limit]

  it "drops the turns and adds the removed note when the summarizer returns Left" $ do
    (_, summ) <- recording (Left "boom")
    let old i = [msg User (T.replicate 3000 "u" <> T.pack (show i)), msg Assistant "a"]
        ms = [msg System "base"] ++ concatMap old [1 :: Int .. 4] ++ [msg User "now"]
    (out, note) <- fit ChatTurns limit [] summ ms
    T.concat (take 1 (map cmContent out)) `shouldBe` "base\n\n[Some earlier messages were removed to fit the context.]"
    drop (length out - 1) out `shouldBe` [msg User "now"]
    note `shouldSatisfy` maybe False (T.isInfixOf "dropped")
    T.concat (map cmContent out) `shouldSatisfy` (not . T.isInfixOf "boom")

  it "does not catch exceptions thrown by the summarizer" $ do
    let old i = [msg User (T.replicate 3000 "u" <> T.pack (show i)), msg Assistant "a"]
        ms = [msg System "base"] ++ concatMap old [1 :: Int .. 4] ++ [msg User "now"]
    fit ChatTurns limit [] (\_ _ -> ioError (userError "async")) ms `shouldThrow` anyIOException

  it "cuts current-turn tool output but keeps at least 600 chars" $ do
    (_, summ) <- recording (Right "x")
    let ms = [msg System "s", msg User "q", asst "" "{}", tool (T.replicate 20000 "א")]
    (out, note) <- fit ChatTurns limit [] summ ms
    let c = T.concat (map cmContent (drop (length out - 1) out))
    T.length c `shouldSatisfy` (\n -> n >= 600 && n < 20000)
    T.take 600 c `shouldBe` T.replicate 600 "א"
    estimate [] out `shouldSatisfy` (<= limit)
    note `shouldSatisfy` maybe False (T.isInfixOf "cut tool output in this turn")

  it "never cuts current tool output below 600 chars even if still too big" $ do
    (_, summ) <- recording (Right "x")
    let ms = [msg System "s", msg User (T.replicate 9000 "q"), asst "" "{}", tool (T.replicate 5000 "t")]
    (out, note) <- fit ChatTurns limit [] summ ms
    T.length (T.concat (map cmContent (drop (length out - 1) out))) `shouldSatisfy` (>= 600)
    note `shouldSatisfy` maybe False (T.isInfixOf "still too long")

  it "ToolRounds keeps the newest 2 rounds whole and summarizes older rounds" $ do
    (ref, summ) <- recording (Right "- did things")
    let rounds = concatMap round' [1 .. 12]
        ms = [msg System "base", msg User "task"] ++ rounds
    estimate [] ms `shouldSatisfy` (> limit - reserve limit)
    (out, note) <- fit ToolRounds limit [] summ ms
    take 1 (drop 1 out) `shouldBe` [msg User "task"]
    drop (length out - 4) out `shouldBe` drop (length ms - 4) ms
    T.concat (take 1 (map cmContent out)) `shouldSatisfy` T.isInfixOf "- did things"
    estimate [] out `shouldSatisfy` (<= limit - reserve limit)
    note `shouldSatisfy` maybe False (T.isInfixOf "into a summary")
    calls <- readIORef ref
    length calls `shouldBe` 1
    let req = T.concat [cmContent m | (_, m0) <- calls, m <- m0]
    req `shouldSatisfy` T.isInfixOf "round-9-"
    req `shouldSatisfy` (not . T.isInfixOf "round-12-")
    req `shouldSatisfy` (not . T.isInfixOf "round-11-")
