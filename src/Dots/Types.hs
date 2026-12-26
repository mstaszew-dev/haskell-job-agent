module Dots.Types
  ( isoTime, parseIso
  , Toolset (..), Trigger (..), RunStatus (..)
  , Dot (..), Step (..), Run (..), InboxItem (..), Review (..)
  , DotInput (..), DotPatch (..), Finish (..), Event (..)
  , toolsetText, triggerText, statusText
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)

isoTime :: UTCTime -> Text
isoTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%3QZ"

parseIso :: Text -> Maybe UTCTime
parseIso = iso8601ParseM . T.unpack

data Toolset = Basic | ApplyTools deriving (Eq, Show)
data Trigger = Schedule | Manual | Chat | Approval deriving (Eq, Show)
data RunStatus = Running | Done | Errored deriving (Eq, Show)

toolsetText :: Toolset -> Text
toolsetText Basic = "basic"
toolsetText ApplyTools = "apply"

triggerText :: Trigger -> Text
triggerText Schedule = "schedule"
triggerText Manual = "manual"
triggerText Chat = "chat"
triggerText Approval = "approval"

statusText :: RunStatus -> Text
statusText Running = "running"
statusText Done = "done"
statusText Errored = "error"

instance ToJSON Toolset where toJSON = toJSON . toolsetText
instance ToJSON Trigger where toJSON = toJSON . triggerText
instance ToJSON RunStatus where toJSON = toJSON . statusText

instance FromJSON Toolset where
  parseJSON v = parseJSON v >>= \t -> case (t :: Text) of
    "basic" -> pure Basic
    "apply" -> pure ApplyTools
    _ -> fail "bad toolset"

data Dot = Dot
  { dotId, dotName, dotGoal :: Text
  , dotEveryMinutes :: Maybe Int
  , dotEnabled :: Bool
  , dotToolset :: Toolset
  , dotMemory :: Text
  , dotCreatedAt :: Text
  , dotLastRunAt :: Maybe Text
  } deriving (Eq, Show)

instance ToJSON Dot where
  toJSON d = object
    [ "id" .= dotId d, "name" .= dotName d, "goal" .= dotGoal d
    , "everyMinutes" .= dotEveryMinutes d, "enabled" .= dotEnabled d
    , "toolset" .= dotToolset d, "memory" .= dotMemory d
    , "createdAt" .= dotCreatedAt d, "lastRunAt" .= dotLastRunAt d ]

data Step = Step { stepTool, stepArgs, stepResult :: Text } deriving (Eq, Show)

instance ToJSON Step where
  toJSON s = object ["tool" .= stepTool s, "args" .= stepArgs s, "result" .= stepResult s]

instance FromJSON Step where
  parseJSON = withObject "Step" $ \o -> Step <$> o .: "tool" <*> o .: "args" <*> o .: "result"

data Run = Run
  { runId :: Int
  , runDotId :: Text
  , runTrigger :: Trigger
  , runInput :: Maybe Text
  , runStatus :: RunStatus
  , runOutput, runError :: Maybe Text
  , runSteps :: [Step]
  , runStartedAt :: Text
  , runFinishedAt :: Maybe Text
  } deriving (Eq, Show)

instance ToJSON Run where
  toJSON r = object
    [ "id" .= runId r, "dotId" .= runDotId r, "trigger" .= runTrigger r
    , "input" .= runInput r, "status" .= runStatus r, "output" .= runOutput r
    , "error" .= runError r, "steps" .= runSteps r
    , "startedAt" .= runStartedAt r, "finishedAt" .= runFinishedAt r ]

data Review = Review
  { rvId :: Int
  , rvDotId, rvDotName, rvCompany, rvTitle, rvUrl :: Text
  , rvSource :: Maybe Text
  , rvNote, rvCreatedAt :: Text
  } deriving (Eq, Show)

instance ToJSON Review where
  toJSON r = object
    [ "id" .= rvId r, "dotId" .= rvDotId r, "dotName" .= rvDotName r
    , "company" .= rvCompany r, "title" .= rvTitle r, "url" .= rvUrl r
    , "note" .= rvNote r, "createdAt" .= rvCreatedAt r ]

data InboxItem = InboxItem
  { inId :: Int
  , inDotId, inDotName, inTitle, inBody, inCreatedAt :: Text
  , inRead :: Bool
  } deriving (Eq, Show)

instance ToJSON InboxItem where
  toJSON i = object
    [ "id" .= inId i, "dotId" .= inDotId i, "dotName" .= inDotName i
    , "title" .= inTitle i, "body" .= inBody i
    , "createdAt" .= inCreatedAt i, "read" .= inRead i ]

data DotInput = DotInput
  { diName, diGoal :: Text
  , diEveryMinutes :: Maybe Int
  , diEnabled :: Bool
  , diToolset :: Toolset
  } deriving (Eq, Show)

data DotPatch = DotPatch
  { dpName, dpGoal :: Maybe Text
  , dpEveryMinutes :: Maybe (Maybe Int)
  , dpEnabled :: Maybe Bool
  , dpToolset :: Maybe Toolset
  , dpMemory :: Maybe Text
  } deriving (Eq, Show)

data Finish = Finish
  { fStatus :: RunStatus
  , fOutput, fError :: Maybe Text
  , fSteps :: [Step]
  } deriving (Eq, Show)

data Event = EvStatus | EvRun Run | EvDots deriving (Eq, Show)
