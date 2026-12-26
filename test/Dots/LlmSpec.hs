module Dots.LlmSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel)
import Control.Exception (try)
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Dots.Llm
import Test.Hspec

content :: Text -> LBS.ByteString
content c = encode (object ["choices" .= [object ["message" .= object ["content" .= c]]]])

sys, usr :: Text -> ChatMsg
sys t = ChatMsg System t [] Nothing
usr t = ChatMsg User t [] Nothing

req :: Bool -> [ChatMsg] -> [ToolSpec] -> Value
req nt ms ts = case decode (encodeRequest "qwen" nt 512 ms ts) of
  Just v -> v
  Nothing -> Null

field :: Text -> Value -> Maybe Value
field k (Object o) = KM.lookup (K.fromText k) o
field _ _ = Nothing

messages :: Value -> [Value]
messages v = case field "messages" v of
  Just (Array a) -> V.toList a
  _ -> []

spec :: Spec
spec = do
  describe "decodeReply" $ do
    it "drops reasoning_content and <think>" $
      decodeReply "{\"choices\":[{\"message\":{\"content\":\"<think>x</think>Hi\",\"reasoning_content\":\"y\"}}]}"
        `shouldBe` Right (Reply "Hi" [])
    it "drops an unclosed <think>" $
      decodeReply (content "Hi<think>never ends") `shouldBe` Right (Reply "Hi" [])
    it "reads OpenAI tool_calls" $
      decodeReply
        "{\"choices\":[{\"message\":{\"content\":null,\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"browser_read\",\"arguments\":\"{\\\"part\\\":1}\"}}]}}]}"
        `shouldBe` Right (Reply "" [ToolCall "c1" "browser_read" "{\"part\":1}"])
    it "falls back to <tool_call> in content" $
      decodeReply (content "<tool_call>{\"name\":\"remember\",\"arguments\":{\"note\":\"a\"}}</tool_call>")
        `shouldBe` Right (Reply "" [ToolCall "call_1" "remember" "{\"note\":\"a\"}"])
    it "numbers several fallback calls and keeps the text" $
      decodeReply
        ( content
            "Ok <tool_call>{\"name\":\"a\",\"arguments\":{}}</tool_call><tool_call>{\"name\":\"b\",\"arguments\":{}}</tool_call>"
        )
        `shouldBe` Right (Reply "Ok" [ToolCall "call_1" "a" "{}", ToolCall "call_2" "b" "{}"])
    it "parses Qwen XML tool_call blocks" $ do
      decodeReply
        ( content
            "<tool_call>\n<function=web_search>\n<parameter=query>\nSenior Backend Israel\n</parameter>\n</function>\n</tool_call>"
        )
        `shouldBe` Right (Reply "" [ToolCall "call_1" "web_search" "{\"query\":\"Senior Backend Israel\"}"])
      decodeReply
        ( content
            "<tool_call>\n<function=google_search>\n<parameter=query>\nNode.js Israel</query>\n</function>\n</tool_call>"
        )
        `shouldBe` Right (Reply "" [ToolCall "call_1" "google_search" "{\"query\":\"Node.js Israel\"}"])
      decodeReply
        ( content
            "<tool_call><function=browser_back></function></tool_call>"
        )
        `shouldBe` Right (Reply "" [ToolCall "call_1" "browser_back" "{}"])
    it "returns the API error message" $
      decodeReply "{\"error\":{\"message\":\"boom\"}}" `shouldBe` Left "boom"
    it "rejects bad JSON" $
      decodeReply "nope" `shouldBe` Left "Bad reply from LM Studio."
  describe "encodeRequest" $ do
    it "adds /no_think to the system message only when on" $ do
      let ct v = [c | m <- messages v, Just (String c) <- [field "content" m]]
      ct (req True [sys "S", usr "U"] []) `shouldBe` ["S\n/no_think", "U"]
      ct (req False [sys "S", usr "U"] []) `shouldBe` ["S", "U"]
    it "sends temperature 0.3 and max_tokens" $ do
      let v = req False [usr "U"] []
      field "temperature" v `shouldBe` Just (Number 0.3)
      field "max_tokens" v `shouldBe` Just (Number 512)
      field "tools" v `shouldBe` Nothing
    it "Hebrew survives encode" $
      TE.decodeUtf8 (LBS.toStrict (encodeRequest "qwen" False 64 [usr "שלום"] []))
        `shouldSatisfy` T.isInfixOf "שלום"
    it "assistant tool_calls and tool messages encode in OpenAI shape" $ do
      let ms =
            [ ChatMsg Assistant "" [ToolCall "c1" "f" "{}"] Nothing
            , ChatMsg ToolRole "done" [] (Just "c1")
            ]
          v = req False ms []
      messages v
        `shouldBe` [ object
                       [ "role" .= ("assistant" :: Text)
                       , "content" .= Null
                       , "tool_calls"
                           .= [ object
                                  [ "id" .= ("c1" :: Text)
                                  , "type" .= ("function" :: Text)
                                  , "function" .= object ["name" .= ("f" :: Text), "arguments" .= ("{}" :: Text)]
                                  ]
                              ]
                       ]
                   , object ["role" .= ("tool" :: Text), "content" .= ("done" :: Text), "tool_call_id" .= ("c1" :: Text)]
                   ]
    it "encodes tool specs" $ do
      let v = req False [usr "U"] [ToolSpec "t" "d" (object ["type" .= ("object" :: Text)])]
      (field "tools" v >>= \t -> case t of Array a -> Just (length a); _ -> Nothing) `shouldBe` Just 1
  describe "models listing" $ do
    let listing = "{\"data\":[{\"id\":\"a\"},{\"id\":\"qwen\",\"loaded_context_length\":32768}]}"
    it "reads the loaded context length" $ do
      loadedLength "qwen" listing `shouldBe` Just 32768
      loadedLength "a" listing `shouldBe` Nothing
      loadedLength "zzz" listing `shouldBe` Nothing
    it "checks that the model is listed" $ do
      listsModel "qwen" listing `shouldBe` True
      listsModel "zzz" listing `shouldBe` False
      listsModel "qwen" "garbage" `shouldBe` False
  describe "withRetries" $ do
    it "sleeps 2, 5, 15 and then fails" $ do
      slept <- newIORef []
      r <- try (withRetries (\s -> modifyIORef slept (s :)) (pure (Retry "x" :: Attempt ())))
      r `shouldBe'` "x"
      readIORef slept >>= (`shouldBe` [15, 5, 2])
    it "stops at the first success" $ do
      n <- newIORef (0 :: Int)
      let act = do
            modifyIORef n (+ 1)
            c <- readIORef n
            pure (if c < 3 then Retry "x" else Done c)
      withRetries (const (pure ())) act `shouldReturn` 3
    it "does not retry a fatal error" $ do
      slept <- newIORef (0 :: Int)
      r <- try (withRetries (const (modifyIORef slept (+ 1))) (pure (Fatal "bad" :: Attempt ())))
      r `shouldBe'` "bad"
      readIORef slept >>= (`shouldBe` 0)
  describe "runProc" $ do
    it "terminates the child when cancelled, and cancels quickly" $
      withSystemTempDirectory "dots-llm" $ \dir -> do
        let pidFile = dir <> "/pid"
        a <- async (runProc "sh" ["-c", "echo $$ > " <> pidFile <> "; exec sleep 30"])
        let waitPid n = do
              r <- try (readFile pidFile) :: IO (Either IOError String)
              case r of
                Right s | (w : _) <- words s -> pure w
                _ | n > (200 :: Int) -> expectationFailure "child did not start" >> pure ""
                _ -> threadDelay 10000 >> waitPid (n + 1)
        pid <- waitPid 0
        t0 <- getCurrentTime
        cancel a
        t1 <- getCurrentTime
        diffUTCTime t1 t0 `shouldSatisfy` (< 5)
        (code, _, _) <- readProcessWithExitCode "kill" ["-0", pid] ""
        code `shouldNotBe` ExitSuccess
        removeFile pidFile
    it "returns the exit status for a failing command" $
      runProc "sh" ["-c", "exit 3"] >>= (`shouldBe` Left "curl failed (exit 3)")
  where
    shouldBe' r msg = case r of
      Left (LlmError e) -> e `shouldBe` msg
      Right () -> expectationFailure "expected LlmError"
