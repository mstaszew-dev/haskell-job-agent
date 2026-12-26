module Site (withSite, SiteUrls (..), siteSubmissions, siteJobHits) where

import Control.Concurrent.Async (withAsync)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Types
import Network.Socket (close)
import Network.Wai
import Network.Wai.Handler.Warp
import Network.Wai.Parse
import System.IO.Unsafe (unsafePerformIO)

data SiteUrls = SiteUrls
  { suJob, suForm, suIframeForm, suPopup, suCaptcha, suHuge, suThanks, suOtherHost, suAway, suAlert, suUnload, suHop :: Text
  }

submissions :: IORef [[(Text, Text)]]
submissions = unsafePerformIO (newIORef [])
{-# NOINLINE submissions #-}

jobHits :: IORef Int
jobHits = unsafePerformIO (newIORef 0)
{-# NOINLINE jobHits #-}

siteJobHits :: IO Int
siteJobHits = readIORef jobHits

siteSubmissions :: IO [[(Text, Text)]]
siteSubmissions = reverse <$> readIORef submissions

withSite :: (SiteUrls -> IO a) -> IO a
withSite act = do
  writeIORef submissions []
  writeIORef jobHits 0
  (p1, s1) <- openFreePort
  (p2, s2) <- openFreePort
  let u1 path = "http://127.0.0.1:" <> T.pack (show p1) <> path
      u2 path = "http://localhost:" <> T.pack (show p2) <> path
      urls =
        SiteUrls
          { suJob = u1 "/job"
          , suForm = u1 "/form"
          , suIframeForm = u1 "/iframe"
          , suPopup = u1 "/popup"
          , suCaptcha = u1 "/captcha"
          , suHuge = u1 "/huge"
          , suThanks = u1 "/thanks"
          , suOtherHost = u2 "/form"
          , suAway = u2 "/away"
          , suAlert = u1 "/alert"
          , suUnload = u1 "/unload"
          , suHop = u1 "/hop"
          }
  withAsync (runSettingsSocket defaultSettings s1 (app (u2 "/form") (u1 "/job"))) $ \_ ->
    withAsync (runSettingsSocket defaultSettings s2 (app (u2 "/form") (u1 "/job"))) $ \_ -> do
      r <- act urls
      close s1
      close s2
      pure r

html :: Text -> Response
html body = responseLBS status200 [(hContentType, "text/html; charset=utf-8")] (LBS.fromStrict (encodeUtf8 body))

page :: Text -> Text -> Text
page title body = "<!doctype html><html><head><meta charset=\"utf-8\"><title>" <> title <> "</title></head><body>" <> body <> "</body></html>"

app :: Text -> Text -> Application
app iframeSrc awayUrl req respond = case (requestMethod req, pathInfo req) of
  ("GET", ["job"]) -> modifyIORef' jobHits (+ 1) >> (respond . html $ page "Senior Haskell Engineer" "<h1>Senior Haskell Engineer</h1><p>Build great things in Example City.</p><a id=\"apply\" href=\"/form\" target=\"_blank\">Apply</a>")
  ("GET", ["alert"]) -> respond . html $ page "Alerting" "<h1>Alert page</h1><script>alert('hello'); confirm('sure?');</script>"
  ("GET", ["unload"]) -> respond . html $ page "Unloading" "<h1>Unload page</h1><input id=\"x\" type=\"text\"><script>window.addEventListener('beforeunload', function (e) { e.preventDefault(); e.returnValue = ''; });</script>"
  ("GET", ["hop"]) -> respond . html $ page "Hop" ("<h1>Hop page</h1><button onclick=\"location.href='" <> iframeSrc <> "'\">Go blocked</button><button onclick=\"location.href='http://127.0.0.1:1/'\">Go dead</button>")
  ("GET", ["popup"]) -> respond . html $ page "Popup" "<a id=\"apply\" href=\"/form\" target=\"_blank\">Apply</a><button id=\"open\" onclick=\"window.open('/form')\">Open</button>"
  ("GET", ["form"]) -> respond (html formPage)
  ("GET", ["iframe"]) -> respond . html $ page "Embedded" ("<h1>Embedded form</h1><iframe id=\"frame\" src=\"" <> iframeSrc <> "\" width=\"700\" height=\"700\"></iframe>")
  ("GET", ["captcha"]) -> respond . html $ page "Captcha" "<div>Verify you are human</div>"
  ("GET", ["away"]) -> respond (responseLBS status302 [(hLocation, encodeUtf8 awayUrl)] "")
  ("GET", ["huge"]) -> respond . html $ hugePage
  ("GET", ["thanks"]) -> respond . html $ page "Thanks" "<h1>Application received</h1>"
  ("POST", ["submit"]) -> do
    (params, files) <- parseRequestBody lbsBackEnd req
    let dec = decodeUtf8With lenientDecode
        fields = [(dec k, dec v) | (k, v) <- params] <> [(dec k, dec (fileName f)) | (k, f) <- files, not (BS.null (fileName f))]
    atomicModifyIORef' submissions (\xs -> (fields : xs, ()))
    respond (responseLBS status303 [(hLocation, "/thanks")] "")
  _ -> respond (responseLBS status404 [] "not found")

formPage :: Text
formPage =
  page "Application form" . T.concat $
    [ "<h1>Apply</h1><form id=\"f\" method=\"post\" action=\"/submit\" enctype=\"multipart/form-data\">"
    , "<label for=\"name\">Full name</label><input type=\"text\" id=\"name\" name=\"name\"><br>"
    , "<label for=\"email\">Email</label><input type=\"email\" id=\"email\" name=\"email\"><br>"
    , "<label for=\"phone\">Phone</label><input type=\"tel\" id=\"phone\" name=\"phone\"><br>"
    , "<label for=\"permit\">Work permit in Israel</label><select id=\"permit\" name=\"permit\"><option value=\"\">Choose</option><option value=\"yes\">Yes</option><option value=\"no\">No</option></select><br>"
    , "<label><input type=\"checkbox\" id=\"terms\" name=\"terms\" value=\"on\"> I accept the terms</label><br>"
    , "<fieldset><legend>Relocation</legend><label><input type=\"radio\" name=\"relocation\" value=\"yes\"> Yes</label><label><input type=\"radio\" name=\"relocation\" value=\"no\"> No</label></fieldset>"
    , "<label for=\"why\">Why us</label><textarea id=\"why\" name=\"why\" required></textarea><br>"
    , "<label for=\"react\">Nickname</label><input type=\"text\" id=\"react\" name=\"react\"><input type=\"hidden\" id=\"reactState\" name=\"reactState\" value=\"\"><span id=\"reactShown\"></span><br>"
    , "<input type=\"file\" id=\"cv\" name=\"cv\" style=\"display:none\"><button type=\"button\" class=\"upload\" onclick=\"document.getElementById('cv').click()\">Upload CV</button><br>"
    , "<button type=\"submit\" id=\"submit\">Submit application</button></form>"
    , "<script>"
    , "(function(){var el=document.getElementById('react');var tracked='';"
    , "var desc=Object.getOwnPropertyDescriptor(HTMLInputElement.prototype,'value');"
    , "Object.defineProperty(el,'value',{configurable:true,get:function(){return desc.get.call(this)},set:function(v){tracked=String(v);desc.set.call(this,v)}});"
    , "el.addEventListener('input',function(){var cur=desc.get.call(el);if(cur===tracked)return;tracked=cur;"
    , "document.getElementById('reactState').value=cur;document.getElementById('reactShown').textContent=cur;});})();"
    , "</script>"
    ]

hugePage :: Text
hugePage =
  page "Huge page" . T.concat $
    [ "<h1>Huge</h1><p>"
    , T.replicate 90000 "lorem ipsum "
    , "</p>"
    , T.concat ["<a href=\"/job?n=" <> n <> "\">Link " <> n <> "</a> " | i <- [1 .. 800 :: Int], let n = T.pack (show i)]
    , T.concat ["<input type=\"text\" name=\"f" <> n <> "\" aria-label=\"Field " <> n <> "\"> " | i <- [1 .. 300 :: Int], let n = T.pack (show i)]
    , "<select name=\"big\" aria-label=\"Big select\">"
    , T.concat ["<option value=\"" <> n <> "\">Option " <> n <> "</option>" | i <- [1 .. 200 :: Int], let n = T.pack (show i)]
    , "</select>"
    ]
