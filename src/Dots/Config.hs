module Dots.Config
  ( Config (..)
  , loadConfig
  , mongoUri
  ) where

import Control.Exception (ErrorCall (..), SomeException, throwIO, try)
import Data.Char (toLower)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist, getCurrentDirectory)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Info (os)
import System.Process (readProcess, readProcessWithExitCode)
import Text.Read (readMaybe)

data Config = Config
  { cfgPort :: Int
  , cfgDataDir :: FilePath
  , cfgPublicDir :: FilePath
  , cfgTickMs :: Int
  , cfgMaxSteps :: Int
  , cfgLmUrl :: Text
  , cfgLmModel :: Text
  , cfgSocks :: Text
  , cfgContextLimit :: Maybe Int
  , cfgMongoDb :: Text
  , cfgWorkerId :: Text
  , cfgBrowserProfile :: FilePath
  , cfgChrome :: FilePath
  , cfgEmailSearchUrl :: Maybe Text
  , cfgCvMarket :: Text
  , cfgApplyMaxPerRun :: Int
  , cfgFinderMaxSteps :: Int
  , cfgJobMaxSteps :: Int
  , cfgHumanWaitMin :: Int
  , cfgNoThink :: Bool
  }

type Env = [(String, String)]

envText :: Env -> String -> Text -> Text
envText env k d = maybe d T.pack (nonEmpty env k)

nonEmpty :: Env -> String -> Maybe String
nonEmpty env k = case lookup k env of
  Just v | not (null v) -> Just v
  _ -> Nothing

envInt :: Env -> String -> Int -> IO Int
envInt env k d = case nonEmpty env k of
  Nothing -> pure d
  Just v -> maybe (throwIO (ErrorCall (k <> " must be a whole number"))) pure (readMaybe v)

loadConfig :: Env -> IO Config
loadConfig env = do
  home <- maybe (maybe "" id <$> lookupEnv "HOME") pure (nonEmpty env "HOME")
  let isMac = os == "darwin"
      defaultData = if isMac then home </> "Library" </> "Application Support" </> "dots" else home </> ".local" </> "share" </> "dots"
      defaultChrome = if isMac then "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" else "/usr/bin/google-chrome"
      dataDir = maybe defaultData id (nonEmpty env "DOTS_DATA_DIR")
  port <- envInt env "DOTS_PORT" 4747
  tick <- envInt env "DOTS_TICK_MS" 15000
  maxSteps <- envInt env "DOTS_MAX_STEPS" 8
  ctx <- case nonEmpty env "DOTS_CONTEXT_LIMIT" of
    Nothing -> pure Nothing
    Just _ -> Just <$> envInt env "DOTS_CONTEXT_LIMIT" 0
  perRun <- envInt env "DOTS_APPLY_MAX_PER_RUN" 3
  finder <- envInt env "DOTS_FINDER_MAX_STEPS" 30
  job <- envInt env "DOTS_JOB_MAX_STEPS" 40
  wait <- envInt env "DOTS_HUMAN_WAIT_MIN" 15
  pub <- maybe defaultPublicDir pure (nonEmpty env "DOTS_PUBLIC_DIR")
  worker <- maybe hostName (pure . T.pack) (nonEmpty env "DOTS_WORKER_ID")
  let email = envText env "DOTS_EMAIL_SEARCH_URL" "off"
      rawSocks = envText env "SOCKS5_PROXY" "127.0.0.1:1055"
      socks = if T.toLower rawSocks `elem` ["off", "none"] then "" else rawSocks
      noThink = maybe True (\v -> map toLower v `notElem` ["0", "false"]) (nonEmpty env "DOTS_NO_THINK")
  pure
    Config
      { cfgPort = port
      , cfgDataDir = dataDir
      , cfgPublicDir = pub
      , cfgTickMs = tick
      , cfgMaxSteps = maxSteps
      , cfgLmUrl = envText env "LMSTUDIO_URL" "http://127.0.0.1:1234"
      , cfgLmModel = envText env "LMSTUDIO_MODEL" ""
      , cfgSocks = socks
      , cfgContextLimit = ctx
      , cfgMongoDb = envText env "DOTS_MONGODB_DB" "job_agent"
      , cfgWorkerId = worker
      , cfgBrowserProfile = maybe (dataDir </> "browser-profile") id (nonEmpty env "DOTS_BROWSER_PROFILE")
      , cfgChrome = maybe defaultChrome id (nonEmpty env "DOTS_CHROME")
      , cfgEmailSearchUrl = if T.toLower email == "off" then Nothing else Just email
      , cfgCvMarket = envText env "DOTS_CV_MARKET" ""
      , cfgApplyMaxPerRun = perRun
      , cfgFinderMaxSteps = finder
      , cfgJobMaxSteps = job
      , cfgHumanWaitMin = wait
      , cfgNoThink = noThink
      }

hostName :: IO Text
hostName = T.strip . T.pack <$> readProcess "hostname" [] ""

defaultPublicDir :: IO FilePath
defaultPublicDir = do
  exe <- getExecutablePath
  let beside = takeDirectory (takeDirectory exe) </> "public"
  ok <- doesDirectoryExist beside
  if ok then pure beside else (</> "public") <$> getCurrentDirectory

mongoUri :: Env -> IO (Maybe Text)
mongoUri env = case nonEmpty env "DOTS_MONGODB_URI" of
  Just u -> pure (Just (T.pack u))
  Nothing -> do
    user <- maybe "" id <$> lookupEnv "USER"
    r <- try (readProcessWithExitCode "security" ["find-generic-password", "-a", user, "-s", "job-agent-mongodb-uri", "-w"] "")
    pure $ case r :: Either SomeException (ExitCode, String, String) of
      Right (ExitSuccess, out, _) | not (T.null (T.strip (T.pack out))) -> Just (T.strip (T.pack out))
      _ -> Nothing
