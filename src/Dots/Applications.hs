{-# LANGUAGE LambdaCase #-}

module Dots.Applications
  ( Conn
  , AppsError (..)
  , JobRef (..)
  , AppStatus (..)
  , FinishStatus (..)
  , Application (..)
  , ClaimResult (..)
  , Cv (..)
  , AppsDb (..)
  , mongoApps
  , openApps
  , connectApps
  , closeApps
  , withTestCollection
  , countApplications
  , insertProbe
  , findAndModifyProbe
  , debugFind
  , indexUsable
  , collectionNames
  , killConnection
  , replGeneration
  , dropRepl
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar, withMVar)
import Control.Exception
  ( Exception (..), IOException, SomeAsyncException (..), SomeException (..), bracket, evaluate
  , throwIO, tryJust, try, ErrorCall (..) )
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Bson (look, (=:))
import Data.Bson qualified as B
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Scientific (fromFloatDigits)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Typeable (typeOf)
import Data.UUID qualified as UUID
import Data.UUID.V4 (nextRandom)
import Data.Vector qualified as V
import Database.MongoDB qualified as M
import Dots.Config (Config (..), mongoUri)
import Dots.Keys (companyTitleKey, urlKey)
import Dots.Types (isoTime)
import Network.HTTP.Types.URI (urlDecode)
import System.Environment (getEnvironment)

newtype AppsError = AppsError Text

instance Show AppsError where
  show (AppsError t) = T.unpack t

instance Exception AppsError

data JobRef = JobRef {jrCompany, jrTitle :: Text, jrUrl, jrSource :: Maybe Text}
  deriving (Eq, Show)

data AppStatus = Claimed | Applied | Failed | Unsure | Skipped | InEmail
  deriving (Eq, Show)

data FinishStatus = FApplied | FFailed | FUnsure | FSkipped
  deriving (Eq, Show)

data Application = Application
  { apKey :: Text
  , apCompany, apTitle :: Text
  , apStatus :: AppStatus
  , apWorkerId :: Text
  , apNote :: Text
  , apUrls :: [Text]
  }
  deriving (Eq, Show)

data ClaimResult = ClaimOk Text | ClaimRefused Text
  deriving (Eq, Show)

data Cv = Cv
  { cvId, cvFileName :: Text
  , cvPdf :: ByteString
  , cvContent :: Value
  , cvPlainText :: Text
  }
  deriving (Eq, Show)

data AppsDb = AppsDb
  { appsCheck :: JobRef -> IO (Maybe Application)
  , appsClaim :: JobRef -> Maybe Text -> IO ClaimResult
  , appsFinish :: Text -> FinishStatus -> Text -> Maybe Text -> IO Bool
  , appsMarkEmail :: JobRef -> Text -> IO Application
  , appsLatestCv :: Text -> IO (Maybe Cv)
  , appsProfile :: IO [(Text, Text)]
  , appsReleaseStale :: IO Int
  }

data Conn = Conn
  { cRepl :: MVar (Int, Maybe M.ReplicaSet)
  , cHost :: Text
  , cUser :: Text
  , cPass :: Text
  , cDb :: Text
  , cAuth :: MVar ()
  }

data Parsed = Parsed {pUser :: Text, pPass :: Text, pHost :: Text}

parseUri :: Text -> Maybe Parsed
parseUri uri = do
  rest <- T.stripPrefix "mongodb+srv://" uri
  let (auth, hostPart) = T.breakOnEnd "@" (T.takeWhile (/= '/') rest)
  creds <- T.stripSuffix "@" auth
  let (u, p) = T.breakOn ":" creds
      host = T.takeWhile (/= '?') hostPart
  u' <- dec u
  p' <- dec (T.drop 1 p)
  if T.null u' || T.null host then Nothing else Just (Parsed u' p' host)
  where
    dec = either (const Nothing) Just . TE.decodeUtf8' . urlDecode False . TE.encodeUtf8

data Fault = Network | AuthBad | Other Text

data AuthRejected = AuthRejected deriving (Show)

instance Exception AuthRejected

tryAsync :: IO a -> IO (Either SomeException a)
tryAsync = tryJust (\e -> if isJust (fromException e :: Maybe SomeAsyncException) then Nothing else Just e)

classify :: SomeException -> Fault
classify e
  | Just (_ :: IOException) <- fromException e = Network
  | Just (M.ConnectionFailure _) <- fromException e = Network
  | Just AuthRejected <- fromException e = AuthBad
  | Just (f :: M.Failure) <- fromException e = Other ("database error " <> failureKind f)
  | SomeException x <- e = Other ("unexpected " <> T.pack (show (typeOf x)))

failureKind :: M.Failure -> Text
failureKind = \case
  M.ConnectionFailure _ -> "connection"
  M.CursorNotFoundFailure _ -> "cursor"
  M.QueryFailure c _ -> "query " <> T.pack (show c)
  M.WriteFailure _ c _ -> "write " <> T.pack (show c)
  M.WriteConcernFailure _ _ -> "write concern"
  M.DocNotFound _ -> "document not found"
  M.AggregateFailure _ -> "aggregate"
  M.CompoundFailure _ -> "compound"
  M.ProtocolFailure _ _ -> "protocol"

faultError :: Fault -> AppsError
faultError = \case
  Network -> AppsError "Cannot reach the applications database: network error"
  AuthBad -> AppsError "Cannot reach the applications database: authentication failed"
  Other t -> AppsError ("Cannot reach the applications database: " <> t)

connectApps :: Text -> Text -> IO Conn
connectApps uri db = case parseUri uri of
  Nothing -> throwIO (AppsError "Cannot reach the applications database: not a mongodb+srv URI")
  Just p -> do
    var <- newMVar (0, Nothing)
    lock <- newMVar ()
    let c = Conn var (pHost p) (pUser p) (pPass p) db lock
    r <- tryAsync (run c (pure ()))
    case r of
      Right () -> pure c
      Left e -> closeApps c >> throwIO e

closeApps :: Conn -> IO ()
closeApps c = modifyMVar_ (cRepl c) $ \(g, m) -> do
  mapM_ (tryAsync . M.closeReplicaSet) m
  pure (g, Nothing)

dropRepl :: Conn -> Int -> IO ()
dropRepl c gen = modifyMVar_ (cRepl c) $ \(g, m) ->
  if g /= gen
    then pure (g, m)
    else do
      mapM_ (tryAsync . M.closeReplicaSet) m
      pure (g, Nothing)

killConnection :: Conn -> IO ()
killConnection c = do
  (_, m) <- modifyMVar (cRepl c) (\x -> pure (x, x))
  mapM_ M.closeReplicaSet m

replGeneration :: Conn -> IO Int
replGeneration c = fst <$> readMVar (cRepl c)

getRepl :: Conn -> IO (Int, M.ReplicaSet)
getRepl c = modifyMVar (cRepl c) $ \case
  (g, Just rs) -> pure ((g, Just rs), (g, rs))
  (g, Nothing) -> do
    rs <- M.openReplicaSetSRV' (T.unpack (cHost c))
    pure ((g + 1, Just rs), (g + 1, rs))

attempt :: Conn -> M.Action IO a -> IO (Either Fault a)
attempt c act = do
  g0 <- tryAsync (getRepl c)
  case g0 of
    Left e -> pure (Left (classify e))
    Right (gen, rs) -> do
      r <- tryAsync $ do
        pipe <- M.primary rs
        ok <- withMVar (cAuth c) (\_ -> M.access pipe M.master "admin" (M.auth (cUser c) (cPass c)))
        unless ok (throwIO AuthRejected)
        M.access pipe M.master (cDb c) act
      case r of
        Right a -> pure (Right a)
        Left e -> do
          let f = classify e
          case f of
            Network -> dropRepl c gen
            _ -> pure ()
          pure (Left f)

runR :: Conn -> M.Action IO a -> IO (a, Bool)
runR c act = do
  r <- attempt c act
  case r of
    Right a -> pure (a, False)
    Left Network -> do
      r2 <- attempt c act
      either (throwIO . faultError) (\a -> pure (a, True)) r2
    Left f -> throwIO (faultError f)

run :: Conn -> M.Action IO a -> IO a
run c act = fst <$> runR c act

msTime :: UTCTime -> UTCTime
msTime t = posixSecondsToUTCTime (fromIntegral (floor (utcTimeToPOSIXSeconds t * 1000) :: Integer) / 1000)

countApplications :: Conn -> IO Int
countApplications c = run c (M.count (M.select [] "applications"))

withTestCollection :: Conn -> (Text -> IO a) -> IO a
withTestCollection c f = do
  u <- nextRandom
  let col = "applications_test_" <> T.take 8 (T.filter (/= '-') (UUID.toText u))
  bracket (pure col) (\n -> run c (M.dropCollection n)) f

insertProbe :: Conn -> Text -> Text -> IO ()
insertProbe c col k = run c (M.insert_ col ["key" =: k, "status" =: ("new" :: Text)])

findAndModifyProbe :: Conn -> Text -> Text -> IO (Maybe Text)
findAndModifyProbe c col k = do
  doc <- run c $ M.runCommand
    [ "findAndModify" =: col
    , "query" =: ["key" =: k, "status" =: ("new" :: Text)]
    , "update" =: ["$set" =: ["status" =: ("claimed" :: Text)]]
    , "new" =: True
    ]
  pure $ do
    v <- look "value" doc
    case v of
      B.Doc d -> B.lookup "status" d
      _ -> Nothing

debugFind :: Conn -> Text -> M.Selector -> IO [B.Document]
debugFind c col sel = run c (M.rest =<< M.find (M.select sel col))

indexUsable :: Conn -> Text -> Text -> IO Bool
indexUsable c col name = do
  r <- run c (M.runCommand ["count" =: col, "query" =: ([] :: B.Document), "hint" =: name])
  pure (maybe False (\(v :: Double) -> v == 1) (B.lookup "ok" r))

collectionNames :: Conn -> IO [Text]
collectionNames c = run c M.allCollections

parseStatus :: Text -> AppStatus
parseStatus = \case
  "claimed" -> Claimed
  "applied" -> Applied
  "failed" -> Failed
  "skipped" -> Skipped
  "in_email" -> InEmail
  _ -> Unsure

finishText :: FinishStatus -> Text
finishText = \case
  FApplied -> "applied"
  FFailed -> "failed"
  FUnsure -> "unsure"
  FSkipped -> "skipped"

toApp :: B.Document -> Application
toApp d = Application
  { apKey = str "key"
  , apCompany = str "company"
  , apTitle = str "title"
  , apStatus = parseStatus (str "status")
  , apWorkerId = str "workerId"
  , apNote = str "note"
  , apUrls = fromMaybe [] (B.lookup "urls" d)
  }
  where
    str l = fromMaybe "" (B.lookup l d)

str :: Text -> B.Document -> Text
str l d = fromMaybe "" (B.lookup l d)

keyOf :: JobRef -> IO Text
keyOf j = do
  r <- try (evaluate (companyTitleKey (jrCompany j) (jrTitle j)))
  case r of
    Right k -> pure k
    Left (ErrorCall m) -> throwIO (AppsError (T.pack m))

matchSel :: Text -> Maybe Text -> M.Selector
matchSel key = \case
  Just u -> ["$or" =: ([["key" =: key], ["urlKeys" =: u]] :: [B.Document])]
  Nothing -> ["key" =: key]

historyEntry :: UTCTime -> Text -> Text -> Text -> B.Document
historyEntry at st w note = ["at" =: at, "status" =: st, "workerId" =: w, "note" =: note]

updateCmd :: Text -> B.Document -> B.Document -> Bool -> M.Action IO Int
updateCmd col q u multi = do
  r <- M.runCommand ["update" =: col, "updates" =: ([["q" =: q, "u" =: u, "multi" =: multi]] :: [B.Document])]
  case writeErrors r of
    (e : _) -> liftIO (throwIO (M.WriteFailure 0 (fromMaybe 0 (B.lookup "code" e)) "write error"))
    [] -> pure (fromMaybe 0 (B.lookup "nModified" r))

writeErrors :: B.Document -> [B.Document]
writeErrors r = fromMaybe [] (B.lookup "writeErrors" r)

insertCmd :: Text -> B.Document -> M.Action IO Bool
insertCmd col doc = do
  r <- M.runCommand ["insert" =: col, "documents" =: [doc]]
  case writeErrors r of
    [] -> pure True
    es | all (\e -> B.lookup "code" e == Just (11000 :: Int)) es -> pure False
    (e : _) -> liftIO (throwIO (M.WriteFailure 0 (fromMaybe 0 (B.lookup "code" e)) "write error"))

findOneIn :: Text -> M.Selector -> M.Action IO (Maybe B.Document)
findOneIn col sel = M.findOne (M.select sel col)

data Inserted = Inserted | Duplicate

insertOnce :: Conn -> Text -> Text -> Text -> UTCTime -> B.Document -> IO Inserted
insertOnce c col me key now doc = do
  r <- attempt c (insertCmd col doc)
  case r of
    Right ok -> pure (if ok then Inserted else Duplicate)
    Left Network -> do
      existing <- run c (findOneIn col ["key" =: key])
      case existing of
        Just d -> pure (if B.lookup "workerId" d == Just me && B.lookup "createdAt" d == Just now then Inserted else Duplicate)
        Nothing -> do
          r2 <- attempt c (insertCmd col doc)
          either (throwIO . faultError) (pure . \ok -> if ok then Inserted else Duplicate) r2
    Left f -> throwIO (faultError f)

mongoApps :: Conn -> Text -> Text -> IO UTCTime -> IO AppsDb
mongoApps c col me clock = do
  run c $ do
    _ <- M.runCommand
      [ "createIndexes" =: col
      , "indexes" =: ([ ["key" =: ["key" =: (1 :: Int)], "name" =: ("key_unique" :: Text), "unique" =: True]
                      , ["key" =: ["urlKeys" =: (1 :: Int)], "name" =: ("url_keys" :: Text)]
                      ] :: [B.Document])
      ]
    pure ()
  pure AppsDb
    { appsCheck = \j -> do
        key <- keyOf j
        fmap toApp <$> run c (findOneIn col (matchSel key (jrUrl j >>= urlKey)))
    , appsClaim = claim c col me (msTime <$> clock)
    , appsFinish = finish c col me (msTime <$> clock)
    , appsMarkEmail = markEmail c col me (msTime <$> clock)
    , appsLatestCv = latestCv c
    , appsProfile = profile c
    , appsReleaseStale = do
        now <- msTime <$> clock
        run c $ updateCmd col ["status" =: ("claimed" :: Text), "workerId" =: me]
          [ "$set" =: (["status" =: ("unsure" :: Text), "note" =: staleNote, "updatedAt" =: now] :: B.Document)
          , "$push" =: ["history" =: historyEntry now "unsure" me staleNote]
          ] True
    }

staleNote :: Text
staleNote = "Worker restarted before the result was recorded."

refusalFor :: Text -> B.Document -> Text
refusalFor me d
  | status == "claimed" && str "workerId" d /= me = "Another worker (" <> str "workerId" d <> ") is applying now."
  | otherwise = "Already recorded as " <> status <> "."
  where
    status = str "status" d

claim :: Conn -> Text -> Text -> IO UTCTime -> JobRef -> Maybe Text -> IO ClaimResult
claim c col me clock j cv = case jrUrl j >>= \u -> (,) u <$> urlKey u of
  Nothing -> pure (ClaimRefused "A valid job URL is required to claim.")
  Just (url, u) -> do
    key <- keyOf j
    now <- clock
    existing <- run c (findOneIn col (matchSel key (Just u)))
    case existing of
      Just d -> claimExisting d url u now
      Nothing -> claimNew key url u now
  where
    entry now = historyEntry now "claimed" me ""
    claimExisting d url u now
      | str "status" d == "failed" = do
          let sel = ["_id" =: look' "_id" d, "status" =: ("failed" :: Text), "updatedAt" =: look' "updatedAt" d]
              upd =
                [ "$set" =: (["status" =: ("claimed" :: Text), "workerId" =: me, "cvVersionId" =: cv, "updatedAt" =: now, "note" =: ("" :: Text)] :: B.Document)
                , "$addToSet" =: (["urls" =: url, "urlKeys" =: u] :: B.Document)
                , "$push" =: ["history" =: entry now]
                ]
          (n, retried) <- runR c (updateCmd col sel upd False)
          ok <- if n == 1 then pure True else if retried then mineNow (str "key" d) now else pure False
          pure (if ok then ClaimOk (str "key" d) else ClaimRefused "The record changed at the same moment. Check again.")
      | otherwise = pure (ClaimRefused (refusalFor me d))
    mineNow key now = do
      d <- run c (findOneIn col ["key" =: key, "status" =: ("claimed" :: Text), "workerId" =: me, "updatedAt" =: now])
      pure (isJust d)
    claimNew key url u now = do
      let doc =
            [ "key" =: key
            , "urlKeys" =: [u]
            , "company" =: T.strip (jrCompany j)
            , "title" =: T.strip (jrTitle j)
            , "urls" =: [url]
            , "source" =: maybe "" T.strip (jrSource j)
            , "status" =: ("claimed" :: Text)
            , "workerId" =: me
            , "cvVersionId" =: cv
            , "note" =: ("" :: Text)
            , "history" =: [entry now]
            , "createdAt" =: now
            , "updatedAt" =: now
            , "appliedAt" =: B.Null
            ]
      ins <- insertOnce c col me key now doc
      case ins of
        Duplicate -> pure (ClaimRefused "Another worker claimed this job at the same moment.")
        Inserted -> do
          older <- olderDuplicate key u
          case older of
            Nothing -> pure (ClaimOk key)
            Just d -> do
              _ <- finish c col me (pure now) key FSkipped ("duplicate of " <> str "key" d) Nothing
              pure (ClaimRefused (refusalFor me d))
    olderDuplicate key u = do
      docs <- run c (M.rest =<< M.find (M.select ["urlKeys" =: u] col))
      pure $ do
        ours <- lookupKey key docs
        let rank d = (B.lookup "createdAt" d :: Maybe UTCTime, B.lookup "_id" d :: Maybe B.ObjectId)
            blocking d = str "key" d /= key && str "status" d /= "failed"
            older = [d | d <- docs, blocking d, rank d < rank ours]
        case sortOn rank older of
          d : _ -> Just d
          [] -> Nothing
    lookupKey key docs = case filter ((== key) . str "key") docs of
      d : _ -> Just d
      [] -> Nothing
    look' l d = fromMaybe B.Null (look l d)

finish :: Conn -> Text -> Text -> IO UTCTime -> Text -> FinishStatus -> Text -> Maybe Text -> IO Bool
finish c col me clock key st note0 finalUrl = do
  now <- clock
  let note = T.take 500 note0
      s = finishText st
      applied = if st == FApplied then ["appliedAt" =: now] else []
      urlAdd = case finalUrl of
        Just u | Just k <- urlKey u -> ["$addToSet" =: (["urls" =: u, "urlKeys" =: k] :: B.Document)]
        _ -> []
      upd =
        [ "$set" =: (["status" =: s, "note" =: note, "updatedAt" =: now] ++ applied :: B.Document)
        , "$push" =: ["history" =: historyEntry now s me note]
        ] ++ urlAdd
  (n, retried) <- runR c (updateCmd col ["key" =: key, "status" =: ("claimed" :: Text), "workerId" =: me] upd False)
  if n == 1
    then pure True
    else
      if retried
        then isJust <$> run c (findOneIn col ["key" =: key, "status" =: s, "workerId" =: me, "updatedAt" =: now, "note" =: note])
        else pure False

markEmail :: Conn -> Text -> Text -> IO UTCTime -> JobRef -> Text -> IO Application
markEmail c col me clock j note0 = do
  key <- keyOf j
  now <- clock
  let u = jrUrl j >>= urlKey
      note = T.take 500 note0
  existing <- run c (findOneIn col (matchSel key u))
  case existing of
    Just d
      | str "status" d == "failed" -> do
          _ <- run c $ updateCmd col ["_id" =: fromMaybe B.Null (look "_id" d), "status" =: ("failed" :: Text)]
            [ "$set" =: (["status" =: ("in_email" :: Text), "note" =: note, "updatedAt" =: now] :: B.Document)
            , "$push" =: ["history" =: historyEntry now "in_email" me note]
            ] False
          pure ((toApp d) {apStatus = InEmail, apNote = note})
      | otherwise -> pure (toApp d)
    Nothing -> do
      let doc =
            [ "key" =: key
            , "urlKeys" =: maybe [] pure u
            , "company" =: T.strip (jrCompany j)
            , "title" =: T.strip (jrTitle j)
            , "urls" =: maybe [] pure (jrUrl j)
            , "source" =: maybe "email" T.strip (jrSource j)
            , "status" =: ("in_email" :: Text)
            , "workerId" =: me
            , "cvVersionId" =: B.Null
            , "note" =: note
            , "history" =: [historyEntry now "in_email" me note]
            , "createdAt" =: now
            , "updatedAt" =: now
            , "appliedAt" =: B.Null
            ]
      ins <- insertOnce c col me key now doc
      case ins of
        Inserted -> pure (toApp doc)
        Duplicate -> do
          again <- run c (findOneIn col ["key" =: key])
          maybe (throwIO (AppsError "Cannot reach the applications database: record vanished")) (pure . toApp) again

latestCv :: Conn -> Text -> IO (Maybe Cv)
latestCv c market = do
  md <- run c (M.findOne (M.select ["market" =: market] "cv_versions") {M.sort = ["createdAt" =: (-1 :: Int)]})
  pure $ do
    d <- md
    pdf <- B.lookup "pdf" d :: Maybe B.Document
    B.Binary bytes <- B.lookup "data" pdf
    let content = maybe (maybe Null bsonToJson (look "plainText" d)) bsonToJson (look "content" d)
        plain = case B.lookup "plainText" d of
          Just t -> t
          Nothing -> T.intercalate "\n" (leaves content)
        name = T.map (\ch -> if isAlphaNum ch || ch `elem` ("_.-" :: String) then ch else '_') (fromMaybe "cv.pdf" (B.lookup "fileName" pdf))
    pure Cv
      { cvId = maybe "" (\case B.ObjId o -> T.pack (show o); _ -> "") (look "_id" d)
      , cvFileName = name
      , cvPdf = bytes
      , cvContent = content
      , cvPlainText = plain
      }

leaves :: Value -> [Text]
leaves = \case
  String t -> [t]
  Array xs -> concatMap leaves (V.toList xs)
  Object o -> concatMap leaves (KM.elems o)
  _ -> []

bsonToJson :: B.Value -> Value
bsonToJson = \case
  B.Float d -> Number (fromFloatDigits d)
  B.Int32 i -> Number (fromIntegral i)
  B.Int64 i -> Number (fromIntegral i)
  B.String t -> String t
  B.Bool b -> Bool b
  B.UTC t -> String (isoTime t)
  B.ObjId o -> String (T.pack (show o))
  B.Doc d -> Object (KM.fromList [(K.fromText l, bsonToJson v) | l B.:= v <- d])
  B.Array xs -> Array (V.fromList (map bsonToJson xs))
  _ -> Null

profile :: Conn -> IO [(Text, Text)]
profile c = do
  md <- run c (M.findOne (M.select [] "applicant_profile") {M.project = ["_id" =: (0 :: Int)]})
  pure (mapMaybe (\case l B.:= B.String t -> Just (l, t); _ -> Nothing) (fromMaybe [] md))

openApps :: Config -> IO (Maybe AppsDb)
openApps cfg = do
  muri <- getEnvironment >>= mongoUri
  case muri of
    Nothing -> pure Nothing
    Just uri -> do
      var <- newMVar Nothing
      let get = modifyMVar var $ \case
            Just a -> pure (Just a, a)
            Nothing -> do
              conn <- connectApps uri (cfgMongoDb cfg)
              a <- mongoApps conn "applications" (cfgWorkerId cfg) getCurrentTime
              pure (Just a, a)
      pure $ Just AppsDb
        { appsCheck = \j -> get >>= \a -> appsCheck a j
        , appsClaim = \j cv -> get >>= \a -> appsClaim a j cv
        , appsFinish = \k s n u -> get >>= \a -> appsFinish a k s n u
        , appsMarkEmail = \j n -> get >>= \a -> appsMarkEmail a j n
        , appsLatestCv = \m -> get >>= \a -> appsLatestCv a m
        , appsProfile = get >>= appsProfile
        , appsReleaseStale = get >>= appsReleaseStale
        }
