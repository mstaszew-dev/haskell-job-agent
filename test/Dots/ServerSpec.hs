module Dots.ServerSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad (void)
import Data.Aeson (Value (..), decode, decodeFileStrict, encode, object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Dots.Human
import Dots.Runner
import Dots.Server
import Dots.Store
import Dots.Types
import Network.HTTP.Client qualified as H
import Network.HTTP.Types
import Network.Wai (Application, Request (..), defaultRequest)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test
import System.Directory (copyFile, createDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

data Fix = Fix { fEnv :: ServerEnv, fDir :: FilePath }

withFix :: Bool -> (Fix -> IO a) -> IO a
withFix ok act = withSystemTempDirectory "dots-server" $ \d -> do
  let pub = d </> "public"
  createDirectory pub
  writeFile (pub </> "index.html") "<h1>dots</h1>"
  writeFile (pub </> "style.css") "body{}"
  bracket (openStore (d </> "dots.db")) closeStore $ \st -> do
    gate <- newGate (pure ())
    runner <- newRunner (\_ -> pure ()) (pure ())
    ch <- newBroadcastTChanIO
    act (Fix (ServerEnv st gate runner ch "qwen-test" (pure ok) pub testPort) d)

testPort :: Int
testPort = 4747

call :: Application -> Method -> BC.ByteString -> BL.ByteString -> IO SResponse
call app m path = callWith app m path [("Host", "127.0.0.1:4747"), (hContentType, "application/json")]

callWith :: Application -> Method -> BC.ByteString -> RequestHeaders -> BL.ByteString -> IO SResponse
callWith app m path hs body = runSession (srequest (SRequest req body)) app
  where req = (setPath defaultRequest path) { requestMethod = m, requestHeaders = hs }

json :: Value -> BL.ByteString
json = encode

body :: SResponse -> Value
body = fromJust . decode . simpleBody

errorOf :: SResponse -> Maybe Value
errorOf r = KM.lookup "error" =<< (case body r of Object o -> Just o; _ -> Nothing)

expectError :: Application -> Method -> BC.ByteString -> BL.ByteString -> Int -> Text -> Expectation
expectError app m p b code msg = do
  r <- call app m p b
  statusCode (simpleStatus r) `shouldBe` code
  errorOf r `shouldBe` Just (String msg)

validDot :: [(Text, Value)] -> Value
validDot extra = Object (KM.fromList ([("name", String "N"), ("goal", String "G")] <> [(K.fromText k, v) | (k, v) <- extra]))

spec :: Spec
spec = describe "Server" $ do
  describe "request checks" $ do
    let json' = (hContentType, "application/json")
        check f m hs = callWith (app (fEnv f)) m "/api/dots" hs (if m == "POST" then json (validDot []) else "")
        refused r msg = do
          statusCode (simpleStatus r) `shouldBe` 403
          errorOf r `shouldBe` Just (String msg)
    it "bad or missing Host gives 403 Bad host" $ withFix True $ \f -> do
      check f "GET" [("Host", "evil.example:4747")] >>= (`refused` "Bad host")
      check f "GET" [("Host", "127.0.0.1:9999")] >>= (`refused` "Bad host")
      check f "GET" [] >>= (`refused` "Bad host")
      check f "POST" [("Host", "evil.example"), json'] >>= (`refused` "Bad host")
    it "allowed hosts pass" $ withFix True $ \f -> do
      r1 <- check f "GET" [("Host", "127.0.0.1:4747")]
      statusCode (simpleStatus r1) `shouldBe` 200
      r2 <- check f "GET" [("Host", "localhost:4747")]
      statusCode (simpleStatus r2) `shouldBe` 200
    it "GET with an Origin header of another site still passes (no Origin check on reads)" $ withFix True $ \f -> do
      r <- check f "GET" [("Host", "localhost:4747"), ("Origin", "http://evil.example")]
      statusCode (simpleStatus r) `shouldBe` 200
    it "bad Origin on a write gives 403 Bad origin" $ withFix True $ \f -> do
      check f "POST" [("Host", "localhost:4747"), ("Origin", "http://evil.example"), json'] >>= (`refused` "Bad origin")
      check f "POST" [("Host", "localhost:4747"), ("Origin", "https://localhost:4747"), json'] >>= (`refused` "Bad origin")
    it "allowed Origin and no Origin pass on a write" $ withFix True $ \f -> do
      r1 <- check f "POST" [("Host", "localhost:4747"), ("Origin", "http://localhost:4747"), json']
      statusCode (simpleStatus r1) `shouldBe` 201
      r2 <- check f "POST" [("Host", "localhost:4747"), json']
      statusCode (simpleStatus r2) `shouldBe` 201
    it "missing or wrong content-type on a write gives 403 JSON only" $ withFix True $ \f -> do
      check f "POST" [("Host", "localhost:4747")] >>= (`refused` "JSON only")
      check f "POST" [("Host", "localhost:4747"), (hContentType, "text/plain")] >>= (`refused` "JSON only")
      check f "DELETE" [("Host", "localhost:4747")] >>= (`refused` "JSON only")
    it "content-type with charset passes" $ withFix True $ \f -> do
      r <- check f "POST" [("Host", "localhost:4747"), (hContentType, "application/json; charset=utf-8")]
      statusCode (simpleStatus r) `shouldBe` 201

  describe "status" $ do
    it "has exactly the TS keys" $ withFix True $ \f -> do
      r <- call (app (fEnv f)) "GET" "/api/status" ""
      statusCode (simpleStatus r) `shouldBe` 200
      let Object o = body r
      KM.keys o `shouldMatchList` ["model", "hasApiKey", "unread", "waiting", "reviews", "running", "queued"]
      KM.lookup "model" o `shouldBe` Just "qwen-test"
      KM.lookup "hasApiKey" o `shouldBe` Just (Bool True)
      KM.lookup "running" o `shouldBe` Just Null
      KM.lookup "waiting" o `shouldBe` Just (Array mempty)
    it "hasApiKey follows seModelOk" $ withFix False $ \f -> do
      r <- call (app (fEnv f)) "GET" "/api/status" ""
      let Object o = body r
      KM.lookup "hasApiKey" o `shouldBe` Just (Bool False)
    it "reports unread and queued" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      void (addInbox (seStore (fEnv f)) (dotId d) "t" "b")
      void (enqueue (seRunner (fEnv f)) (Job (dotId d) Manual Nothing))
      r <- call (app (fEnv f)) "GET" "/api/status" ""
      let Object o = body r
      KM.lookup "unread" o `shouldBe` Just (Number 1)
      KM.lookup "queued" o `shouldBe` Just (Array (pure (String (dotId d))))

  describe "dots" $ do
    it "POST creates with defaults (201) and broadcasts dots" $ withFix True $ \f -> do
      ch <- atomically (dupTChan (seEvents (fEnv f)))
      r <- call (app (fEnv f)) "POST" "/api/dots" (json (validDot [("name", String "  Padded  ")]))
      statusCode (simpleStatus r) `shouldBe` 201
      let Object o = body r
      KM.lookup "name" o `shouldBe` Just "Padded"
      KM.lookup "everyMinutes" o `shouldBe` Just Null
      KM.lookup "enabled" o `shouldBe` Just (Bool True)
      KM.lookup "toolset" o `shouldBe` Just "basic"
      atomically (tryReadTChan ch) >>= (`shouldBe` Just EvDots)
    it "POST accepts every, enabled and toolset" $ withFix True $ \f -> do
      r <- call (app (fEnv f)) "POST" "/api/dots"
        (json (validDot [("everyMinutes", Number 10080), ("enabled", Bool False), ("toolset", "apply")]))
      statusCode (simpleStatus r) `shouldBe` 201
      let Object o = body r
      KM.lookup "everyMinutes" o `shouldBe` Just (Number 10080)
      KM.lookup "enabled" o `shouldBe` Just (Bool False)
      KM.lookup "toolset" o `shouldBe` Just "apply"
    it "GET lists dots" $ withFix True $ \f -> do
      _ <- call (app (fEnv f)) "POST" "/api/dots" (json (validDot []))
      r <- call (app (fEnv f)) "GET" "/api/dots" ""
      statusCode (simpleStatus r) `shouldBe` 200
      let Array a = body r
      length a `shouldSatisfy` (>= 1)
    it "PATCH updates, including memory, and broadcasts dots" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      ch <- atomically (dupTChan (seEvents (fEnv f)))
      r <- call (app (fEnv f)) "PATCH" ("/api/dots/" <> encodeUtf8 (dotId d))
        (json (object ["memory" .= ("m" :: Text), "everyMinutes" .= Number 5, "enabled" .= False]))
      statusCode (simpleStatus r) `shouldBe` 200
      let Object o = body r
      KM.lookup "memory" o `shouldBe` Just "m"
      KM.lookup "everyMinutes" o `shouldBe` Just (Number 5)
      KM.lookup "enabled" o `shouldBe` Just (Bool False)
      atomically (tryReadTChan ch) >>= (`shouldBe` Just EvDots)
    it "PATCH with everyMinutes null clears it" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" (Just 5) True Basic)
      r <- call (app (fEnv f)) "PATCH" ("/api/dots/" <> encodeUtf8 (dotId d)) (json (object ["everyMinutes" .= Null]))
      let Object o = body r
      KM.lookup "everyMinutes" o `shouldBe` Just Null
    it "DELETE returns {deleted:true} and then 404" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      let p = "/api/dots/" <> encodeUtf8 (dotId d)
      r <- call (app (fEnv f)) "DELETE" p ""
      statusCode (simpleStatus r) `shouldBe` 200
      body r `shouldBe` object ["deleted" .= True]
      expectError (app (fEnv f)) "DELETE" p "" 404 "No such dot"
    it "unknown dot is 404 for every dot route" $ withFix True $ \f -> do
      let a = app (fEnv f)
      expectError a "PATCH" "/api/dots/nope" "{}" 404 "No such dot"
      expectError a "POST" "/api/dots/nope/run" "{}" 404 "No such dot"
      expectError a "POST" "/api/dots/nope/resume" "" 404 "No such dot"
      expectError a "GET" "/api/dots/nope/runs" "" 404 "No such dot"
    it "unknown API path is 404 Not found" $ withFix True $ \f -> do
      expectError (app (fEnv f)) "GET" "/api/nothing" "" 404 "Not found"
    it "wrong method on a dot is 404 Not found" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      expectError (app (fEnv f)) "PUT" ("/api/dots/" <> encodeUtf8 (dotId d)) "{}" 404 "Not found"

  describe "validation" $ do
    let post f b = expectError (app (fEnv f)) "POST" "/api/dots" b
    it "Invalid JSON" $ withFix True $ \f -> do
      post f "{nope" 400 "Invalid JSON"
      post f "[1]" 400 "Invalid JSON"
      post f "\"x\"" 400 "Invalid JSON"
    it "empty body is {} so name is required" $ withFix True $ \f ->
      post f "" 400 "name must be text, 1 to 60 characters"
    it "Body too large (413)" $ withFix True $ \f ->
      post f (BL.replicate 64001 32) 413 "Body too large"
    it "body of exactly 64000 bytes is read" $ withFix True $ \f -> do
      let pad = BL.replicate (64000 - 2) 32
      post f ("{" <> pad <> "}") 400 "name must be text, 1 to 60 characters"
    it "name rules" $ withFix True $ \f -> do
      let msg = "name must be text, 1 to 60 characters"
      post f (json (object ["goal" .= ("g" :: Text)])) 400 msg
      post f (json (validDot [("name", String "   ")])) 400 msg
      post f (json (validDot [("name", Number 3)])) 400 msg
      post f (json (validDot [("name", Null)])) 400 msg
      post f (json (validDot [("name", String (T.replicate 61 "a"))])) 400 msg
    it "name of 60 characters is accepted" $ withFix True $ \f -> do
      r <- call (app (fEnv f)) "POST" "/api/dots" (json (validDot [("name", String (T.replicate 60 "a"))]))
      statusCode (simpleStatus r) `shouldBe` 201
    it "goal rules" $ withFix True $ \f -> do
      let msg = "goal must be text, 1 to 4000 characters"
      post f (json (object ["name" .= ("n" :: Text)])) 400 msg
      post f (json (validDot [("goal", String (T.replicate 4001 "a"))])) 400 msg
    it "everyMinutes rules" $ withFix True $ \f -> do
      let msg = "everyMinutes must be null or a whole number from 1 to 10080"
      mapM_ (\v -> post f (json (validDot [("everyMinutes", v)])) 400 msg)
        [Number 0, Number 10081, Number 1.5, String "5", Bool True]
    it "enabled must be boolean" $ withFix True $ \f ->
      post f (json (validDot [("enabled", String "yes")])) 400 "enabled must be true or false"
    it "toolset must be known" $ withFix True $ \f -> do
      let msg = "toolset must be one of basic, apply"
      post f (json (validDot [("toolset", String "root")])) 400 msg
      post f (json (validDot [("toolset", Null)])) 400 msg
    it "memory limits on PATCH" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      let p = "/api/dots/" <> encodeUtf8 (dotId d)
          msg = "memory must be text up to 6000 characters"
      expectError (app (fEnv f)) "PATCH" p (json (object ["memory" .= T.replicate 6001 "a"])) 400 msg
      expectError (app (fEnv f)) "PATCH" p (json (object ["memory" .= Number 1])) 400 msg
      r <- call (app (fEnv f)) "PATCH" p (json (object ["memory" .= T.replicate 6000 "a"]))
      statusCode (simpleStatus r) `shouldBe` 200
    it "PATCH validates the other fields too" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      let p = "/api/dots/" <> encodeUtf8 (dotId d)
      expectError (app (fEnv f)) "PATCH" p (json (object ["name" .= ("" :: Text)])) 400 "name must be text, 1 to 60 characters"
      expectError (app (fEnv f)) "PATCH" p (json (object ["toolset" .= ("x" :: Text)])) 400 "toolset must be one of basic, apply"
    it "length counts UTF-16 units like JavaScript" $ withFix True $ \f -> do
      let emoji = T.replicate 31 "\x1F600"
      post f (json (validDot [("name", String emoji)])) 400 "name must be text, 1 to 60 characters"
    it "message rules on run" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      let p = "/api/dots/" <> encodeUtf8 (dotId d) <> "/run"
          msg = "message must be text, 1 to 4000 characters"
      expectError (app (fEnv f)) "POST" p (json (object ["message" .= T.replicate 4001 "a"])) 400 msg
      expectError (app (fEnv f)) "POST" p (json (object ["message" .= ("  " :: Text)])) 400 msg

  describe "run, resume, runs" $ do
    it "POST /run without message queues a manual job, with message a chat job" $ do
      seen <- newMVar []
      withSystemTempDirectory "dots-server" $ \d -> bracket (openStore (d </> "dots.db")) closeStore $ \st -> do
        gate <- newGate (pure ())
        runner <- newRunner (\j -> modifyMVar_ seen (pure . (j :))) (pure ())
        ch <- newBroadcastTChanIO
        let a = app (ServerEnv st gate runner ch "m" (pure True) d testPort)
        dot <- createDot st (DotInput "A" "g" Nothing True Basic)
        let p = "/api/dots/" <> encodeUtf8 (dotId dot) <> "/run"
        bracket (startRunner runner 3600000000 (pure [])) (const (stopRunner runner)) $ \_ -> do
          r1 <- call a "POST" p ""
          statusCode (simpleStatus r1) `shouldBe` 202
          body r1 `shouldBe` object ["queued" .= True]
          r2 <- call a "POST" p (json (object ["message" .= (" hi " :: Text)]))
          statusCode (simpleStatus r2) `shouldBe` 202
          r <- timeout 3000000 (let loop = readMVar seen >>= \s -> if length s == 2 then pure s else threadDelay 10000 >> loop in loop)
          fmap reverse r `shouldBe` Just
            [ Job (dotId dot) Manual Nothing, Job (dotId dot) Chat (Just "hi") ]
    it "POST /run queues on an idle runner" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      _ <- call (app (fEnv f)) "POST" ("/api/dots/" <> encodeUtf8 (dotId d) <> "/run") ""
      runnerStatus (seRunner (fEnv f)) >>= (`shouldBe` (Nothing, [dotId d]))
    it "resume reports false when nothing waits" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      r <- call (app (fEnv f)) "POST" ("/api/dots/" <> encodeUtf8 (dotId d) <> "/resume") ""
      statusCode (simpleStatus r) `shouldBe` 200
      body r `shouldBe` object ["resumed" .= False]
    it "resume reports true for a waiting dot" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      waiter <- race (gateWait (seGate (fEnv f)) (dotId d) "why" 5000000) $ do
        let loop = gateList (seGate (fEnv f)) >>= \l -> if null l then threadDelay 10000 >> loop else pure ()
        _ <- timeout 2000000 loop
        r <- call (app (fEnv f)) "POST" ("/api/dots/" <> encodeUtf8 (dotId d) <> "/resume") ""
        pure (body r)
      waiter `shouldBe` Right (object ["resumed" .= True])
    it "GET runs returns the dot's runs" $ withFix True $ \f -> do
      d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True Basic)
      _ <- startRun (seStore (fEnv f)) (dotId d) Manual Nothing
      r <- call (app (fEnv f)) "GET" ("/api/dots/" <> encodeUtf8 (dotId d) <> "/runs") ""
      statusCode (simpleStatus r) `shouldBe` 200
      let Array a = body r
      length a `shouldBe` 1

  describe "reviews" $ do
    let queue f = do
          d <- createDot (seStore (fEnv f)) (DotInput "A" "g" Nothing True ApplyTools)
          void (queueReview (seStore (fEnv f)) (dotId d) "k" ("Acme", "Dev", "https://acme.example/1", Nothing) "")
          [r] <- listReviews (seStore (fEnv f))
          pure (d, rvId r, \action -> "/api/reviews/" <> BC.pack (show (rvId r)) <> "/" <> action)
    it "approve queues one apply run and works once" $ withFix True $ \f -> do
      (d, _, path) <- queue f
      r1 <- call (app (fEnv f)) "POST" (path "approve") "{}"
      statusCode (simpleStatus r1) `shouldBe` 200
      r2 <- call (app (fEnv f)) "POST" (path "approve") "{}"
      statusCode (simpleStatus r2) `shouldBe` 404
      runnerStatus (seRunner (fEnv f)) >>= (`shouldBe` (Nothing, [dotId d]))
    it "reject removes the job and queues nothing" $ withFix True $ \f -> do
      (_, _, path) <- queue f
      r <- call (app (fEnv f)) "POST" (path "reject") "{}"
      statusCode (simpleStatus r) `shouldBe` 200
      listReviews (seStore (fEnv f)) >>= (`shouldBe` [])
      runnerStatus (seRunner (fEnv f)) >>= (`shouldBe` (Nothing, []))
    it "an approval not used before a restart must be given again" $ withSystemTempDirectory "dots-reviews" $ \dir -> do
      let open = openStore (dir </> "dots.db")
      bracket open closeStore $ \st -> do
        d <- createDot st (DotInput "A" "g" Nothing True ApplyTools)
        void (queueReview st (dotId d) "k" ("Acme", "Dev", "https://acme.example/1", Nothing) "")
        [r] <- listReviews st
        void (approveReview st (rvId r))
        listReviews st >>= (`shouldBe` [])
      bracket open closeStore $ \st -> listReviews st >>= (\rs -> length rs `shouldBe` 1)

  describe "inbox" $ do
    it "lists, marks one read, marks all read, and broadcasts status" $ withFix True $ \f -> do
      let st = seStore (fEnv f)
      d <- createDot st (DotInput "A" "g" Nothing True Basic)
      i1 <- addInbox st (dotId d) "one" "b"
      _ <- addInbox st (dotId d) "two" "b"
      ch <- atomically (dupTChan (seEvents (fEnv f)))
      r <- call (app (fEnv f)) "GET" "/api/inbox" ""
      let Array a = body r
      length a `shouldBe` 2
      r1 <- call (app (fEnv f)) "POST" ("/api/inbox/" <> BC.pack (show (inId i1)) <> "/read") ""
      statusCode (simpleStatus r1) `shouldBe` 200
      body r1 `shouldBe` object ["ok" .= True]
      unreadCount st >>= (`shouldBe` 1)
      r2 <- call (app (fEnv f)) "POST" "/api/inbox/read" ""
      body r2 `shouldBe` object ["ok" .= True]
      unreadCount st >>= (`shouldBe` 0)
      atomically (tryReadTChan ch) >>= (`shouldBe` Just EvStatus)
      atomically (tryReadTChan ch) >>= (`shouldBe` Just EvStatus)

  describe "inbox bad id" $
    it "POST /api/inbox/abc/read marks nothing and answers ok like TS" $ withFix True $ \f -> do
      let st = seStore (fEnv f)
      d <- createDot st (DotInput "A" "g" Nothing True Basic)
      _ <- addInbox st (dotId d) "one" "b"
      _ <- addInbox st (dotId d) "two" "b"
      r <- call (app (fEnv f)) "POST" "/api/inbox/abc/read" ""
      statusCode (simpleStatus r) `shouldBe` 200
      body r `shouldBe` object ["ok" .= True]
      unreadCount st >>= (`shouldBe` 2)

  describe "static files" $ do
    it "/ serves index.html with security headers" $ withFix True $ \f -> do
      r <- call (app (fEnv f)) "GET" "/" ""
      statusCode (simpleStatus r) `shouldBe` 200
      simpleBody r `shouldBe` "<h1>dots</h1>"
      lookup hContentType (simpleHeaders r) `shouldBe` Just "text/html; charset=utf-8"
      lookup "X-Content-Type-Options" (simpleHeaders r) `shouldBe` Just "nosniff"
      lookup "Cache-Control" (simpleHeaders r) `shouldBe` Just "no-cache"
      lookup "Content-Security-Policy" (simpleHeaders r) `shouldSatisfy` (/= Nothing)
    it "serves css with its type" $ withFix True $ \f -> do
      r <- call (app (fEnv f)) "GET" "/style.css" ""
      lookup hContentType (simpleHeaders r) `shouldBe` Just "text/css; charset=utf-8"
    it "missing file is 404" $ withFix True $ \f ->
      expectError (app (fEnv f)) "GET" "/nope.js" "" 404 "Not found"
    it "does not escape the public dir" $ withFix True $ \f -> do
      expectError (app (fEnv f)) "GET" "/../dots.db" "" 404 "Not found"
      expectError (app (fEnv f)) "GET" "/%2e%2e/x" "" 404 "Not found"
      expectError (app (fEnv f)) "GET" "/%2e%2e/dots.db" "" 404 "Not found"
      expectError (app (fEnv f)) "GET" "/a%2f..%2f..%2fdots.db" "" 404 "Not found"

  describe "SSE" $ do
    it "sends status first, then broadcast events" $ withFix True $ \f ->
      testWithApplication (pure (app (fEnv f))) $ \port -> do
        mgr <- H.newManager H.defaultManagerSettings
        req0 <- H.parseRequest ("http://127.0.0.1:" <> show port <> "/api/events")
        let req = req0 { H.requestHeaders = [("Host", "127.0.0.1:4747")] }
        H.withResponse req mgr $ \resp -> do
          lookup "Content-Type" (H.responseHeaders resp) `shouldBe` Just "text/event-stream"
          lookup "Cache-Control" (H.responseHeaders resp) `shouldBe` Just "no-cache"
          let readUntil needle acc
                | needle `B.isInfixOf` acc = pure acc
                | otherwise = H.brRead (H.responseBody resp) >>= \c -> readUntil needle (acc <> c)
              guarded n = timeout 5000000 . readUntil n
          first <- guarded "\n\n" B.empty
          fmap (B.isPrefixOf "event: status\ndata: {") first `shouldBe` Just True
          fmap (B.isSuffixOf "\n\n") first `shouldBe` Just True
          let run = Run 7 "d1" Manual Nothing Done (Just "out") Nothing [] "2026-12-14T10:00:00.000Z" Nothing
          broadcast (seEvents (fEnv f)) (EvRun run)
          got <- guarded "\n\n" B.empty
          got `shouldBe` Just ("event: run\ndata: " <> BL.toStrict (encode run) <> "\n\n")
          broadcast (seEvents (fEnv f)) EvDots
          guarded "\n\n" B.empty >>= (`shouldBe` Just "event: dots\ndata: null\n\n")
          broadcast (seEvents (fEnv f)) EvStatus
          s <- guarded "\n\n" B.empty
          fmap (B.isPrefixOf "event: status\ndata: {") s `shouldBe` Just True

  describe "API matches the store (seeded data)" $ do
    let withSeeded act = withSystemTempDirectory "dots-seeded" $ \d ->
          bracket (openStore (d </> "dots.db")) closeStore $ \st -> do
            dot <- createDot st DotInput
              { diName = "Example job hunt"
              , diGoal = "Find new backend jobs and report matches."
              , diEveryMinutes = Just 1440
              , diEnabled = False
              , diToolset = Basic
              }
            _ <- addInbox st (dotId dot) "Example notice" "A generic example message."
            r0 <- startRun st (dotId dot) Manual Nothing
            _ <- finishRun st (runId r0) (Finish Done (Just "example output") Nothing [])
            gate <- newGate (pure ())
            runner <- newRunner (\_ -> pure ()) (pure ())
            ch <- newBroadcastTChanIO
            act st dot (app (ServerEnv st gate runner ch "m" (pure True) d testPort))
        same a path want = do
          r <- call a "GET" path ""
          statusCode (simpleStatus r) `shouldBe` 200
          body r `shouldBe` want
    it "GET /api/dots equals the store dots" $ withSeeded $ \st _ a ->
      listDots st >>= \ds -> same a "/api/dots" (fromJust (decode (encode ds)))
    it "GET /api/inbox equals the store inbox" $ withSeeded $ \st _ a ->
      listInbox st 100 >>= \items -> same a "/api/inbox" (fromJust (decode (encode items)))
    it "GET /api/dots/:id/runs equals the store runs" $ withSeeded $ \st dot a ->
      listRuns st (dotId dot) 30 >>= \rs -> same a ("/api/dots/" <> encodeUtf8 (dotId dot) <> "/runs") (fromJust (decode (encode rs)))
