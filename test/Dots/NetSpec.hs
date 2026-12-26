module Dots.NetSpec (spec) where

import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word16, Word8)
import Dots.Net
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (status200, status302, status404)
import Network.Socket
import Network.URI (URI, uriToString)
import Network.Wai (Application, pathInfo, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Hspec

v4 :: (Word8, Word8, Word8, Word8) -> SockAddr
v4 t = SockAddrInet 80 (tupleToHostAddress t)

v6 :: (Word16, Word16, Word16, Word16, Word16, Word16, Word16, Word16) -> SockAddr
v6 t = SockAddrInet6 80 0 (tupleToHostAddress6 t) 0

permissive :: Text -> IO (Either Text URI)
permissive = checkPublicUrlWith (const (pure [v4 (93, 184, 216, 34)]))

app :: Application
app req respond = case pathInfo req of
  ["ok"] -> respond (responseLBS status200 [] "hello")
  ["a"] -> respond (responseLBS status302 [("Location", "/b")] "")
  ["b"] -> respond (responseLBS status302 [("Location", "/ok")] "")
  ["loop"] -> respond (responseLBS status302 [("Location", "/loop")] "")
  ["evil"] -> respond (responseLBS status302 [("Location", "http://10.0.0.1/secret")] "")
  _ -> respond (responseLBS status404 [] "no")

spec :: Spec
spec = describe "Net" $ do
  it "isPublicIp rejects private and local ranges" $ do
    mapM_ (\a -> isPublicIp a `shouldBe` False)
      [ v4 (127, 0, 0, 1), v4 (10, 1, 2, 3), v4 (172, 16, 0, 1), v4 (172, 31, 255, 255), v4 (192, 168, 1, 1)
      , v4 (169, 254, 1, 1), v4 (100, 64, 0, 1), v4 (100, 127, 0, 1), v4 (0, 0, 0, 0), v4 (224, 0, 0, 1)
      , v6 (0, 0, 0, 0, 0, 0, 0, 1), v6 (0, 0, 0, 0, 0, 0, 0, 0), v6 (0xfc00, 0, 0, 0, 0, 0, 0, 1)
      , v6 (0xfd00, 0, 0, 0, 0, 0, 0, 1), v6 (0xfe80, 0, 0, 0, 0, 0, 0, 1), v6 (0, 0, 0, 0, 0, 0xffff, 0x7f00, 1)
      ]
  it "isPublicIp accepts public addresses" $ do
    isPublicIp (v4 (1, 1, 1, 1)) `shouldBe` True
    isPublicIp (v4 (172, 32, 0, 1)) `shouldBe` True
    isPublicIp (v4 (100, 128, 0, 1)) `shouldBe` True
    isPublicIp (v6 (0x2606, 0x4700, 0, 0, 0, 0, 0, 0x1111)) `shouldBe` True

  it "checkPublicUrl gives the TS errors for bad URLs" $ do
    checkPublicUrl "not a url" >>= (`shouldBe` Left "Not a valid URL") . fmap show
    checkPublicUrl "file:///etc/passwd" >>= (`shouldBe` Left "Only http and https URLs are allowed") . fmap show
    checkPublicUrl "http://localhost:4747/" >>= (`shouldBe` Left "Local addresses are not allowed") . fmap show
    checkPublicUrl "http://printer.local/" >>= (`shouldBe` Left "Local addresses are not allowed") . fmap show
    checkPublicUrl "http://[::1]/" >>= (`shouldBe` Left "Private or local addresses are not allowed") . fmap show
    checkPublicUrl "http://10.0.0.5/x" >>= (`shouldBe` Left "Private or local addresses are not allowed") . fmap show
  it "checkPublicUrl accepts a public literal address" $
    fmap (\u -> uriToString id u "") <$> checkPublicUrl "https://93.184.216.34/a" >>= (`shouldBe` Right "https://93.184.216.34/a")
  it "checkPublicUrl rejects when any resolved address is private" $ do
    let mixed = checkPublicUrlWith (const (pure [v4 (93, 184, 216, 34), v4 (10, 0, 0, 5)]))
    fmap show <$> mixed "http://inside.example/" >>= (`shouldBe` Left "Private or local addresses are not allowed")
    fmap show <$> checkPublicUrlWith (const (pure [])) "http://nowhere.example/" >>= (`shouldBe` Left "Could not resolve host")
    fmap show <$> checkPublicUrlWith (const (pure [v4 (93, 184, 216, 34)])) "http://ok.example/" >>= (`shouldSatisfy` either (const False) (const True))

  it "htmlToText drops scripts and tags" $ do
    htmlToText "<head><title>x</title></head><p>Hello &amp; <b>bye</b></p><script>alert(1)</script>" `shouldBe` "Hello & bye"
    htmlToText "<STYLE>a{}</STYLE>one<br/>two<div>three</div>\n\n  four" `shouldBe` "one\ntwo three\nfour"
    htmlToText "<p>שלום &quot;עולם&quot;</p>" `shouldBe` "שלום \"עולם\""
    htmlToText "<header>keep</header> 1 < 2" `shouldBe` "keep 1 < 2"

  it "parseDuckDuckGo decodes links and reads title and snippet" $ do
    let html = "<a rel=\"nofollow\" class=\"result__a\" href=\"//duckduckgo.com/l/?uddg=https%3A%2F%2Fexample.com%2Fx&rut=1\">Example <b>X</b></a> <a class=\"result__snippet\" href=\"#\">Some snippet</a>"
    parseDuckDuckGo html `shouldBe` [("Example X", "https://example.com/x", "Some snippet")]
    parseDuckDuckGo "<html></html>" `shouldBe` []
  it "parseDuckDuckGo returns at most 8 results from a saved page" $ do
    html <- TIO.readFile "test/fixtures-ddg/result.html"
    let rs = parseDuckDuckGo html
    length rs `shouldBe` 8
    take 1 rs `shouldBe` [("Result 1 title", "https://example.com/page/1?q=ש", "Snippet & text 1 with bold")]
    (\(t, _, _) -> t) (rs !! 1) `shouldBe` "תוצאה 2 דוגמה"

  around (\t -> testWithApplication (pure app) t) $ describe "fetchPublic" $ do
    it "follows redirects and re-checks every Location" $ \port -> do
      mgr <- newManager defaultManagerSettings
      seen <- newIORef []
      let check u = modifyIORef seen (++ [u]) >> permissive u
          base = "http://127.0.0.1:" <> T.pack (show port)
      fetchPublic mgr check (base <> "/a") >>= (`shouldBe` Right "hello")
      readIORef seen >>= (`shouldBe` [base <> "/a", base <> "/b", base <> "/ok"])
    it "refuses a redirect to a private address" $ \port -> do
      mgr <- newManager defaultManagerSettings
      let check u = if "10.0.0.1" `T.isInfixOf` u then checkPublicUrlWith (const (pure [v4 (10, 0, 0, 1)])) u else permissive u
      fetchPublic mgr check ("http://127.0.0.1:" <> T.pack (show port) <> "/evil")
        >>= (`shouldBe` Left "Private or local addresses are not allowed")
    it "gives up after 5 redirects" $ \port -> do
      mgr <- newManager defaultManagerSettings
      n <- newIORef (0 :: Int)
      let check u = modifyIORef n (+ 1) >> permissive u
      fetchPublic mgr check ("http://127.0.0.1:" <> T.pack (show port) <> "/loop") >>= (`shouldBe` Left "Too many redirects")
      readIORef n >>= (`shouldBe` 6)
    it "reports HTTP errors" $ \port -> do
      mgr <- newManager defaultManagerSettings
      fetchPublic mgr permissive ("http://127.0.0.1:" <> T.pack (show port) <> "/missing") >>= (`shouldBe` Left "HTTP 404")
