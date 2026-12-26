module Dots.Keys (companyTitleKey, urlKey) where

import Data.ByteString qualified as B
import Data.Char (isAlphaNum, isHexDigit, digitToInt)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Normalize (NormalizationMode (NFKC), normalize)
import Data.Word (Word8)

companySuffixes :: [Text]
companySuffixes = ["ltd", "limited", "inc", "incorporated", "llc", "corp", "corporation", "co", "gmbh", "plc", "bv", "sa"]

clean :: Text -> Text
clean = T.unwords . T.words . T.map (\c -> if isAlphaNum c then c else ' ') . T.toLower . normalize NFKC

companyTitleKey :: Text -> Text -> Text
companyTitleKey company title
  | T.null c || T.null t = error "company and title are required"
  | otherwise = c <> "|" <> t
  where
    stripped = T.replace "בע\"מ" " " . T.replace "בעמ" " " . T.toLower . normalize NFKC $ company
    c = clean . T.unwords . filter (`notElem` companySuffixes) . T.words . T.map (\x -> if isAlphaNum x then x else ' ') $ stripped
    t = clean title

idParams :: [Text]
idParams = ["id", "jobid", "job_id", "job", "gh_jid", "position", "positionid", "jid", "req", "requisition", "vacancy", "code"]

urlKey :: Text -> Maybe Text
urlKey raw = do
  let (scheme, rest) = T.breakOn "://" (T.filter (`notElem` ['\t', '\n', '\r']) (T.dropAround (<= ' ') raw))
  if T.toLower scheme `elem` ["http", "https"] && not (T.null rest) then Just () else Nothing
  let afterScheme = T.drop 3 rest
      noFrag = T.takeWhile (/= '#') afterScheme
      (beforeQuery0, query) = T.break (== '?') noFrag
      beforeQuery = T.map (\c -> if c == '\\' then '/' else c) beforeQuery0
      (authority, path) = T.break (== '/') beforeQuery
      hostPort = snd (T.breakOnEnd "@" authority)
      host = T.toLower $
        if "[" `T.isPrefixOf` hostPort
          then fst (T.breakOn "]" hostPort) <> "]"
          else T.takeWhile (/= ':') hostPort
  if T.null host || T.any (`elem` [' ', '\t', '\n']) host then Nothing else Just ()
  let host' = maybe host id (T.stripPrefix "www." host)
      path' = T.toLower (T.dropWhileEnd (== '/') (encodePath (normalizeDots path)))
      pairs = [(T.toLower k, v) | p <- T.splitOn "&" (T.drop 1 query), not (T.null p), let (k0, v0) = T.breakOn "=" p, let k = formUrlDecode k0, let v = formUrlDecode (T.drop 1 v0), T.toLower k `elem` idParams]
      params = sort [k <> "=" <> v | (k, v) <- pairs]
  pure $ host' <> path' <> if null params then "" else "?" <> T.intercalate "&" params

formUrlDecode :: Text -> Text
formUrlDecode = decodeUtf8With lenientDecode . B.pack . go . B.unpack . encodeUtf8
  where
    go :: [Word8] -> [Word8]
    go (37 : a : b : rest)
      | isHex a && isHex b = fromIntegral (digitToInt (w2c a) * 16 + digitToInt (w2c b)) : go rest
    go (43 : rest) = 32 : go rest
    go (x : rest) = x : go rest
    go [] = []
    isHex = isHexDigit . w2c
    w2c = toEnum . fromIntegral

normalizeDots :: Text -> Text
normalizeDots p
  | T.null p = p
  | otherwise = "/" <> T.intercalate "/" (reverse (go [] (drop 1 (T.splitOn "/" p))))
  where
    isDot s = T.toLower s `elem` [".", "%2e"]
    isDotDot s = T.toLower s `elem` ["..", ".%2e", "%2e.", "%2e%2e"]
    go acc [] = acc
    go acc [s]
      | isDot s = "" : acc
      | isDotDot s = "" : drop 1 acc
    go acc (s : rest)
      | isDot s = go acc rest
      | isDotDot s = go (drop 1 acc) rest
      | otherwise = go (s : acc) rest

encodePath :: Text -> Text
encodePath = T.concatMap enc
  where
    enc c
      | c > '~' || c <= ' ' || c `elem` ("\"<>`{}^" :: String) = T.concat [T.pack ('%' : hex b) | b <- B.unpack (encodeUtf8 (T.singleton c))]
      | otherwise = T.singleton c
    hex b = [hexDigit (b `div` 16), hexDigit (b `mod` 16)]
    hexDigit n = "0123456789ABCDEF" !! fromIntegral n
