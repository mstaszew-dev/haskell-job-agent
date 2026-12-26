module Dots.ToolsSpec (spec) where

import Control.Exception (bracket)
import Data.Aeson (object, (.=))
import Data.Aeson.Types (Pair)
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime, utc)
import Dots.Llm (ToolSpec (..))
import Dots.Store
import Dots.Tools
import Dots.Types
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

noon :: UTCTime
noon = UTCTime (fromGregorian 2026 12 14) (secondsToDiffTime (12 * 3600))

data Rig = Rig
  { rigTools :: [Tool]
  , rigStore :: Store
  , rigDot :: Dot
  , rigNotified :: IORef [(Text, Text)]
  , rigFetched :: IORef [Text]
  }

withRig :: (Text -> Either Text Text) -> Text -> (Rig -> IO a) -> IO a
withRig fetch memory act = withSystemTempDirectory "dots-tools" $ \d ->
  bracket (openStore (d </> "dots.db")) closeStore $ \store -> do
    dot0 <- createDot store (DotInput "Watcher" "goal" Nothing True Basic)
    mapM_ (\n -> remember store utc (dotId dot0) n noon) (filter (not . T.null) [memory])
    Just dot <- getDot store (dotId dot0)
    notified <- newIORef []
    fetched <- newIORef []
    count <- newIORef 0
    let env = ToolEnv
          { teStore = store, teDot = dot, teNow = pure noon, teTz = utc
          , teNotify = \t b -> modifyIORef notified (++ [(t, b)])
          , teFetch = \u -> modifyIORef fetched (++ [u]) >> pure (fetch u)
          , teNotifyCount = count
          }
    act (Rig (basicTools env) store dot notified fetched)

run :: Rig -> Text -> [Pair] -> IO Text
run rig name args = case [t | t <- rigTools rig, tsName (toolSpec t) == name] of
  (t : _) -> toolRun t (object args)
  [] -> expectationFailure "no such tool" >> pure ""

page :: Text
page = T.replicate 3000 "x" <> T.replicate 3000 "y" <> T.replicate 1000 "z"

ddg :: Text
ddg = "<a class=\"result__a\" href=\"//duckduckgo.com/l/?uddg=https%3A%2F%2Fexample.com%2Fx&rut=1\">Example <b>X</b></a> <a class=\"result__snippet\" href=\"#\">Some snippet</a>"

spec :: Spec
spec = describe "Tools" $ do
  it "has the five tools with descriptions of at most 80 characters" $ withRig Right "" $ \rig -> do
    map (tsName . toolSpec) (rigTools rig) `shouldBe` ["current_time", "web_search", "web_fetch", "remember", "notify"]
    mapM_ (\t -> T.length (tsDescription (toolSpec t)) `shouldSatisfy` (<= 80)) (rigTools rig)

  it "current_time gives UTC and local time" $ withRig Right "" $ \rig ->
    run rig "current_time" [] >>= (`shouldBe` "2026-12-14T12:00:00.000Z (local: 14/12/2026, 12:00:00 UTC)")

  it "web_search fetches DuckDuckGo and formats results" $ withRig (const (Right ddg)) "" $ \rig -> do
    run rig "web_search" ["query" .= ("a b" :: Text)] >>= (`shouldBe` "1. Example X\n   https://example.com/x\n   Some snippet")
    readIORef (rigFetched rig) >>= (`shouldBe` ["https://html.duckduckgo.com/html/?q=a%20b"])
    run rig "web_search" [] >>= (`shouldBe` "Error: Missing argument: query")
  it "web_search says No results. and passes fetch errors on" $ do
    withRig (const (Right "<html></html>")) "" $ \rig -> run rig "web_search" ["query" .= ("q" :: Text)] >>= (`shouldBe` "No results.")
    withRig (const (Left "HTTP 500")) "" $ \rig -> run rig "web_search" ["query" .= ("q" :: Text)] >>= (`shouldBe` "Error: HTTP 500")

  it "web_fetch cuts to 3000 characters and serves further parts" $ withRig (const (Right page)) "" $ \rig -> do
    let url = "https://example.com/p" :: Text
        part n = run rig "web_fetch" ["url" .= url, "part" .= (n :: Int)]
    r1 <- run rig "web_fetch" ["url" .= url]
    r1 `shouldSatisfy` T.isPrefixOf ("Page: " <> url <> "\n\n" <> T.replicate 3000 "x" <> "\n\n[part 1 of 3")
    T.count "y" r1 `shouldBe` 0
    r2 <- part 2
    r2 `shouldSatisfy` T.isInfixOf (T.replicate 3000 "y")
    T.isInfixOf "xxx" r2 `shouldBe` False
    r3 <- part 3
    r3 `shouldSatisfy` T.isInfixOf (T.replicate 1000 "z" <> "\n\n[part 3 of 3]")
    part 4 >>= (`shouldBe` "Error: Part 4 does not exist: the page has 3 parts")
    run rig "web_fetch" [] >>= (`shouldBe` "Error: Missing argument: url")
  it "web_fetch turns HTML into text and keeps Hebrew" $
    withRig (const (Right "<html><body><script>x()</script><p>שלום <b>עולם</b></p></body></html>")) "" $ \rig ->
      run rig "web_fetch" ["url" .= ("https://example.com" :: Text)] >>= (`shouldBe` "Page: https://example.com\n\nשלום עולם")
  it "web_fetch passes fetch errors on" $ withRig (const (Left "Private or local addresses are not allowed")) "" $ \rig ->
    run rig "web_fetch" ["url" .= ("http://10.0.0.1" :: Text)] >>= (`shouldBe` "Error: Private or local addresses are not allowed")

  it "remember saves a note once" $ withRig Right "" $ \rig -> do
    let note n = run rig "remember" ["note" .= (n :: Text)]
    note "Likes tea" >>= (`shouldBe` "Saved.")
    note "  likes   TEA " >>= (`shouldBe` "Already in memory: not new.")
    note "Likes coffee" >>= (`shouldBe` "Saved.")
    Just d <- getDot (rigStore rig) (dotId (rigDot rig))
    dotMemory d `shouldBe` "- 2026-12-14 12:00 Likes tea\n- 2026-12-14 12:00 Likes coffee"
    run rig "remember" ["note" .= ("  " :: Text)] >>= (`shouldBe` "Error: Missing argument: note")
  it "remember cuts notes to 500 characters" $ withRig Right "" $ \rig -> do
    _ <- run rig "remember" ["note" .= T.replicate 600 "n"]
    Just d <- getDot (rigStore rig) (dotId (rigDot rig))
    T.length (dotMemory d) `shouldBe` T.length "- 2026-12-14 12:00 " + 500

  it "notify writes to the inbox and the notifier, at most 3 per run" $ withRig Right "" $ \rig -> do
    let send :: Text -> IO Text
        send n = run rig "notify" ["title" .= ("T" <> n), "message" .= ("M" <> n)]
    mapM send ["1", "2", "3"] >>= (`shouldBe` ["Sent.", "Sent.", "Sent."])
    send "4" >>= (`shouldBe` "Limit reached: no more notifications in this run.")
    readIORef (rigNotified rig) >>= (`shouldBe` [("Watcher: T1", "M1"), ("Watcher: T2", "M2"), ("Watcher: T3", "M3")])
    unreadCount (rigStore rig) >>= (`shouldBe` 3)
  it "notify skips messages whose links were all reported before" $ withRig Right "Seen https://example.com/a." $ \rig -> do
    let send m = run rig "notify" ["title" .= ("T" :: Text), "message" .= (m :: Text)]
    send "New: https://example.com/a" >>= (`shouldBe` "Not sent: all links were reported before.")
    send "New: https://example.com/a and https://example.com/b" >>= (`shouldBe` "Sent.")
    send "no link at all" >>= (`shouldBe` "Sent.")
    length <$> readIORef (rigNotified rig) >>= (`shouldBe` 2)
  it "notify cuts the title and the macOS body" $ withRig Right "" $ \rig -> do
    _ <- run rig "notify" ["title" .= T.replicate 200 "t", "message" .= T.replicate 300 "m"]
    [(t, b)] <- readIORef (rigNotified rig)
    T.length t `shouldBe` T.length "Watcher: " + 120
    T.length b `shouldBe` 200
    run rig "notify" ["message" .= ("m" :: Text)] >>= (`shouldBe` "Error: Missing argument: title")
