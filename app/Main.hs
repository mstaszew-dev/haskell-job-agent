module Main (main) where

import Control.Concurrent.Async (async, cancel, wait)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (modifyMVar, newMVar, readMVar)
import Control.Concurrent.STM.TChan (newBroadcastTChanIO)
import Control.Exception (ErrorCall (..), SomeException, throwIO, try)
import Control.Monad (void, when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getCurrentTimeZone)
import Dots.Agent (Deps (..), runJob)
import Dots.Applications (AppsDb (..), openApps)
import Dots.Apply (ApplyDeps (..), runApply)
import Dots.Browser (Browser (..), BrowserOpts (..), newBrowser)
import Dots.Config (Config (..), loadConfig)
import Dots.Human (newGate)
import Dots.Llm (Model (..), lmStudio)
import Dots.Net (checkPublicUrl, fetchPublic)
import Dots.Runner (newRunner, startRunner, stopRunner)
import Dots.Server (ServerEnv (..), app, broadcast)
import Dots.Store (closeStore, createDot, listDots, openStore)
import Dots.Tools (macNotify)
import Dots.Types (DotInput (..), Event (..), Toolset (..))
import Network.HTTP.Client.TLS (newTlsManager)
import Network.URI (URI (..), URIAuth (..), parseURI)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnvironment)
import System.Exit (exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Signals (Handler (..), installHandler, sigINT, sigTERM)
import System.Timeout (timeout)

logLine :: Text -> IO ()
logLine = hPutStrLn stderr . T.unpack

main :: IO ()
main = do
  env <- getEnvironment
  cfg <- loadConfig env
  let dataDir = cfgDataDir cfg
      cvDir = dataDir </> "cv"
  createDirectoryIfMissing True dataDir
  setFileMode dataDir 0o700
  createDirectoryIfMissing True cvDir
  setFileMode cvDir 0o700
  store <- openStore (dataDir </> "dots.db")
  dots0 <- listDots store
  when (null dots0) $
    void $ createDot store DotInput
      { diName = "Example: AI news"
      , diGoal = "Find the 3 most important AI model releases from the last day. Remember what you already reported, so you do not repeat it. Notify me only when there is something new."
      , diEveryMinutes = Just 360
      , diEnabled = False
      , diToolset = Basic
      }
  model <- lmStudio cfg
  mApps <- openApps cfg
  let appsIO = maybe (throwIO (ErrorCall "Cannot reach the applications database: no MongoDB URI configured.")) pure mApps
  browserVar <- newMVar Nothing
  let getBrowser = modifyMVar browserVar $ \mb -> case mb of
        Just b -> pure (Just b, b)
        Nothing -> do
          b <- newBrowser BrowserOpts
            { boChrome = cfgChrome cfg
            , boProfile = cfgBrowserProfile cfg
            , boHeadless = False
            , boMailHost = hostOfText (cfgEmailSearchUrl cfg)
            , boUrlGuard = checkPublicUrl
            }
          pure (Just b, b)
      applyDeps = ApplyDeps {adApps = appsIO, adBrowser = getBrowser, adCvDir = cvDir}
  mgr <- newTlsManager
  ch <- newBroadcastTChanIO
  gate <- newGate (broadcast ch EvStatus)
  tz <- getCurrentTimeZone
  let deps = Deps
        { dStore = store
        , dModel = model
        , dGate = gate
        , dEvents = broadcast ch
        , dNotify = macNotify
        , dNow = getCurrentTime
        , dTz = tz
        , dFetch = fetchPublic mgr checkPublicUrl
        , dLog = logLine
        , dCfg = cfg
        , dApplyRun = runApply deps applyDeps
        }
  runner <- newRunner (\job -> runJob deps job) (broadcast ch EvStatus)
  runnerA <- startRunner runner (cfgTickMs cfg * 1000) (listDots store)
  _ <- async $ do
    r <- try (appsIO >>= appsReleaseStale) :: IO (Either SomeException Int)
    case r of
      Right n -> logLine ("released " <> T.pack (show n) <> " stale application claim(s)")
      Left e -> logLine ("stale claim release failed: " <> T.pack (show e))
  let serverEnv = ServerEnv
        { seStore = store
        , seGate = gate
        , seRunner = runner
        , seEvents = ch
        , seModelName = cfgLmModel cfg
        , seModelOk = modelOk model
        , sePublicDir = cfgPublicDir cfg
        , sePort = cfgPort cfg
        }
  serverA <- async $ runSettings (setHost "127.0.0.1" (setPort (cfgPort cfg) defaultSettings)) (app serverEnv)
  ctx <- case cfgContextLimit cfg of
    Just n -> pure n
    Nothing -> do
      r <- try (modelLimit model) :: IO (Either SomeException Int)
      pure (either (const 8192) id r)
  logLine ("dots on :" <> T.pack (show (cfgPort cfg)) <> ", model " <> cfgLmModel cfg <> ", context " <> T.pack (show ctx) <> ", worker " <> cfgWorkerId cfg)
  sigChan <- newChan
  _ <- installHandler sigTERM (Catch (void (writeChan sigChan ()))) Nothing
  _ <- installHandler sigINT (Catch (void (writeChan sigChan ()))) Nothing
  _ <- readChan sigChan
  logLine "shutting down"
  stopRunner runner
  _ <- timeout 5000000 (try (wait runnerA) :: IO (Either SomeException ()))
  cancel serverA
  mb <- readMVar browserVar
  case mb of
    Just b -> void (try (brClose b) :: IO (Either SomeException ()))
    Nothing -> pure ()
  closeStore store
  exitSuccess

hostOfText :: Maybe Text -> Maybe Text
hostOfText Nothing = Nothing
hostOfText (Just u) = case parseURI (T.unpack u) of
  Just uri -> case uriAuthority uri of
    Just auth -> let h = T.toLower (T.pack (uriRegName auth)) in if T.null h then Nothing else Just h
    Nothing -> Nothing
  Nothing -> Nothing
