{-# LANGUAGE MultiWayIf #-}
module Dots.Net
  ( isPublicIp
  , checkPublicUrl
  , checkPublicUrlWith
  , htmlToText
  , fetchPublic
  , parseDuckDuckGo
  ) where

import Control.Exception (IOException, try)
import Data.Bits (shiftR, (.&.))
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16, Word8)
import Network.HTTP.Client
import Network.HTTP.Types (hAccept, hLocation, hUserAgent, statusCode)
import Network.Socket
import Network.URI

maxBytes, maxRedirects :: Int
maxBytes = 1000000
maxRedirects = 5

isPublicIp :: SockAddr -> Bool
isPublicIp (SockAddrInet _ w) = publicV4 (hostAddressToTuple w)
isPublicIp (SockAddrInet6 _ _ w _) = publicV6 (hostAddress6ToTuple w)
isPublicIp _ = False

publicV4 :: (Word8, Word8, Word8, Word8) -> Bool
publicV4 (a, b, _, _) =
  not $ a == 0 || a == 10 || a == 127
    || (a == 169 && b == 254)
    || (a == 172 && b >= 16 && b <= 31)
    || (a == 192 && b == 168)
    || (a == 100 && b >= 64 && b <= 127)
    || a >= 224

publicV6 :: (Word16, Word16, Word16, Word16, Word16, Word16, Word16, Word16) -> Bool
publicV6 (w0, w1, w2, w3, w4, w5, w6, w7)
  | all (== 0) [w0, w1, w2, w3, w4, w5] = publicV4 (embedded w6 w7)
  | all (== 0) [w0, w1, w2, w3, w4] && w5 == 0xffff = publicV4 (embedded w6 w7)
  | w0 == 0x64 && w1 == 0xff9b && all (== 0) [w2, w3, w4, w5] = publicV4 (embedded w6 w7)
  | w0 .&. 0xfe00 == 0xfc00 = False
  | w0 .&. 0xffc0 == 0xfe80 = False
  | w0 `shiftR` 8 == 0xff = False
  | otherwise = True
  where
    embedded hi lo = (fromIntegral (hi `shiftR` 8), fromIntegral (hi .&. 0xff), fromIntegral (lo `shiftR` 8), fromIntegral (lo .&. 0xff))

resolveHost :: Text -> IO [SockAddr]
resolveHost host = do
  r <- try (getAddrInfo (Just defaultHints {addrSocketType = Stream}) (Just (T.unpack host)) Nothing)
  pure $ case r of
    Left (_ :: IOException) -> []
    Right infos -> map addrAddress infos

checkPublicUrl :: Text -> IO (Either Text URI)
checkPublicUrl = checkPublicUrlWith resolveHost

checkPublicUrlWith :: (Text -> IO [SockAddr]) -> Text -> IO (Either Text URI)
checkPublicUrlWith resolve raw = case parseURI (escapeURIString (\c -> isUnescapedInURI c || c == '%') (T.unpack (T.strip raw))) of
  Nothing -> pure (Left "Not a valid URL")
  Just uri
    | map toLowerAscii (uriScheme uri) `notElem` ["http:", "https:"] -> pure (Left "Only http and https URLs are allowed")
    | otherwise -> case uriAuthority uri of
        Nothing -> pure (Left "Not a valid URL")
        Just auth -> do
          let host = T.toLower (T.dropWhileEnd (== ']') (T.dropWhile (== '[') (T.pack (uriRegName auth))))
          if
            | T.null host -> pure (Left "Not a valid URL")
            | host == "localhost" || any (`T.isSuffixOf` host) [".localhost", ".local", ".internal"] ->
                pure (Left "Local addresses are not allowed")
            | otherwise -> do
                addrs <- resolve host
                pure $
                  if null addrs
                    then Left "Could not resolve host"
                    else
                      if all isPublicIp addrs then Right uri else Left "Private or local addresses are not allowed"
  where
    toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

fetchPublic :: Manager -> (Text -> IO (Either Text URI)) -> Text -> IO (Either Text Text)
fetchPublic mgr check = go (0 :: Int)
  where
    go hop raw = do
      checked <- check raw
      case checked of
        Left e -> pure (Left e)
        Right uri -> do
          r <- try (fetchOnce uri)
          case r of
            Left (e :: HttpException) -> pure (Left ("Fetch failed: " <> shortHttp e))
            Right (Left (_, Just loc))
              | hop >= maxRedirects -> pure (Left "Too many redirects")
              | otherwise -> go (hop + 1) (T.pack (uriToString id (loc `relativeTo` uri) ""))
            Right (Left (code, Nothing)) -> pure (Left ("HTTP " <> T.pack (show code)))
            Right (Right body) -> pure (Right body)
    fetchOnce uri = do
      req0 <- requestFromURI uri
      let req = req0
            { redirectCount = 0
            , responseTimeout = responseTimeoutMicro 20000000
            , requestHeaders =
                [ (hUserAgent, "Mozilla/5.0 (Macintosh) dots-agent/0.1")
                , (hAccept, "text/html,text/plain,application/json;q=0.9,*/*;q=0.5")
                ]
            }
      withResponse req mgr $ \res -> do
        let code = statusCode (responseStatus res)
            loc = lookup hLocation (responseHeaders res) >>= parseURIReference . T.unpack . decodeUtf8With lenientDecode
        if code >= 300 && code < 400 && loc /= Nothing
          then pure (Left (code, loc))
          else
            if code < 200 || code >= 300
              then pure (Left (code, Nothing))
              else Right . decodeUtf8With lenientDecode . LBS.toStrict <$> brReadSome (responseBody res) maxBytes

shortHttp :: HttpException -> Text
shortHttp (HttpExceptionRequest _ c) = T.takeWhile (/= ' ') (T.pack (show c))
shortHttp (InvalidUrlException _ why) = T.pack why

htmlToText :: Text -> Text
htmlToText = T.strip . T.intercalate "\n" . filter (not . T.null) . map T.strip . T.splitOn "\n" . collapse . decode . tags . blocks
  where
    decode =
      T.replace "&#39;" "'" . T.replace "&quot;" "\"" . T.replace "&gt;" ">" . T.replace "&lt;" "<" . T.replace "&amp;" "&" . T.replace "&nbsp;" " "
    collapse = T.pack . squeeze . T.unpack
    squeeze (c : cs) | c == ' ' || c == '\t' = ' ' : squeeze (dropWhile (\x -> x == ' ' || x == '\t') cs)
    squeeze (c : cs) = c : squeeze cs
    squeeze [] = []

blocks :: Text -> Text
blocks t = case T.break (== '<') t of
  (a, r)
    | T.null r -> a
    | otherwise -> case firstJust (map (skipBlock r) ["script", "style", "noscript", "svg", "head"]) of
        Just rest -> a <> " " <> blocks rest
        Nothing -> a <> "<" <> blocks (T.drop 1 r)

skipBlock :: Text -> Text -> Maybe Text
skipBlock r name
  | ciPrefix open r && maybe True (not . isAlphaNum . fst) (T.uncons (T.drop (T.length open) r)) =
      T.drop (T.length close) <$> findCi close (T.drop (T.length open) r)
  | otherwise = Nothing
  where
    open = "<" <> name
    close = "</" <> name <> ">"

ciPrefix :: Text -> Text -> Bool
ciPrefix p t = T.toLower (T.take (T.length p) t) == p

findCi :: Text -> Text -> Maybe Text
findCi p t = case T.break (== '<') t of
  (_, r)
    | T.null r -> Nothing
    | ciPrefix p r -> Just r
    | otherwise -> findCi p (T.drop 1 r)

firstJust :: [Maybe a] -> Maybe a
firstJust xs = case [x | Just x <- xs] of
  (x : _) -> Just x
  [] -> Nothing

tags :: Text -> Text
tags t = case T.break (== '<') t of
  (a, r)
    | T.null r -> a
    | Just rest <- lineBreakTag r -> a <> "\n" <> tags rest
    | (inner, rest) <- T.break (== '>') (T.drop 1 r), not (T.null inner), not (T.null rest) -> a <> " " <> tags (T.drop 1 rest)
    | otherwise -> a <> "<" <> tags (T.drop 1 r)

lineBreakTag :: Text -> Maybe Text
lineBreakTag r
  | ciPrefix "<br" r =
      let s = T.dropWhile isSpace (T.drop 3 r)
          s' = if "/" `T.isPrefixOf` s then T.drop 1 s else s
       in if ">" `T.isPrefixOf` s' then Just (T.drop 1 s') else Nothing
  | otherwise = firstJust [T.drop (T.length p) r <$ guardPrefix p | p <- closers]
  where
    guardPrefix p = if ciPrefix p r then Just () else Nothing
    closers = ["</" <> n <> ">" | n <- ["p", "div", "li", "h1", "h2", "h3", "h4", "h5", "h6", "tr"]]

parseDuckDuckGo :: Text -> [(Text, Text, Text)]
parseDuckDuckGo html = take 8 (concatMap result (drop 1 (T.splitOn "class=\"result__a\"" html)))
  where
    result chunk =
      let (attrs, afterAttrs) = T.break (== '>') chunk
       in case attrValue "href" attrs of
            Nothing -> []
            Just href0 ->
              let (title, _) = T.breakOn "</a>" (T.drop 1 afterAttrs)
                  snippet = case T.breakOn "class=\"result__snippet\"" chunk of
                    (_, r) | T.null r -> ""
                    (_, r) -> fst (firstEnd (T.drop 1 (T.dropWhile (/= '>') r)))
               in [(htmlToText title, decodeLink href0, htmlToText snippet)]
    firstEnd s = minimumOn [T.breakOn e s | e <- ["</a>", "</div>", "</td>"]]
    minimumOn = foldr1 (\a b -> if T.length (fst a) <= T.length (fst b) then a else b)
    attrValue name attrs = case T.breakOn (name <> "=\"") attrs of
      (_, r) | T.null r -> Nothing
      (_, r) -> Just (T.takeWhile (/= '"') (T.drop (T.length name + 2) r))
    decodeLink href = case T.breakOn "uddg=" href of
      (pre, r)
        | not (T.null r), T.takeEnd 1 pre `elem` ["?", "&"] ->
            T.pack (unEscapeString (T.unpack (T.takeWhile (/= '&') (T.drop 5 r))))
      _ -> href
