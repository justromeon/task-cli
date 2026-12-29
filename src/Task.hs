module Task (
  Task (..),
  Status (..),
  mkStatus,
) where

import Data.Aeson
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)

data Task = Task
  { id :: Natural
  , description :: Text
  , status :: Status
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  }
  deriving (Eq, Show, Generic)

instance FromJSON Task
instance ToJSON Task

data Status
  = Todo
  | InProgress
  | Done
  deriving (Eq, Show)

instance FromJSON Status where
  parseJSON =
    withText "Status" $
      either fail pure . mkStatus . T.unpack

instance ToJSON Status where
  toJSON = \case
    Todo -> "todo"
    InProgress -> "in-progress"
    Done -> "done"

mkStatus :: String -> Either String Status
mkStatus = \case
  "todo" -> Right Todo
  "in-progress" -> Right InProgress
  "done" -> Right Done
  _ -> Left "expected: todo, in-progress, done"
