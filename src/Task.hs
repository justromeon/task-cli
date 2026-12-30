{-# LANGUAGE NoFieldSelectors #-}

module Task (
  Task (id, description, status, createdAt, updatedAt),
  Status (..),
  Description,
  mkStatus,
  statusToText,
  mkDescription,
  unDescription,
  newTask,
  setStatus,
) where

import Data.Aeson
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import Prelude hiding (id)

data Task = Task
  { id :: Natural
  , description :: Description
  , status :: Status
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  }
  deriving (Eq, Show, Generic)

instance FromJSON Task
instance ToJSON Task

newTask :: Natural -> Description -> UTCTime -> Task
newTask tId desc now = Task tId desc Todo now now

setStatus :: Status -> UTCTime -> Task -> Task
setStatus s now t = t{status = s, updatedAt = max t.createdAt now}

newtype Description = Description Text
  deriving (Eq, Show)

instance FromJSON Description where
  parseJSON = withText "Description" (either fail pure . mkDescription)

instance ToJSON Description where
  toJSON (Description t) = toJSON t

mkDescription :: Text -> Either String Description
mkDescription raw
  | T.null trimmed = Left "description cannot be empty"
  | otherwise = Right (Description trimmed)
 where
  trimmed = T.strip raw

unDescription :: Description -> Text
unDescription (Description t) = t

data Status
  = Todo
  | InProgress
  | Done
  deriving (Eq, Show)

instance FromJSON Status where
  parseJSON = withText "Status" (either fail pure . mkStatus)

instance ToJSON Status where
  toJSON = toJSON . statusToText

mkStatus :: Text -> Either String Status
mkStatus = \case
  "todo" -> Right Todo
  "in-progress" -> Right InProgress
  "done" -> Right Done
  _ -> Left "expected: todo, in-progress, done"

statusToText :: Status -> Text
statusToText = \case
  Todo -> "todo"
  InProgress -> "in-progress"
  Done -> "done"
