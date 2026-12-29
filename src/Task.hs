module Task (Task, Status (..), mkStatus) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

data Task = Task
  { id :: Natural
  , description :: Text
  , status :: Status
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  }
  deriving (Eq, Show)

data Status
  = Todo
  | InProgress
  | Done
  deriving (Eq, Show)

mkStatus :: String -> Either String Status
mkStatus = \case
  "todo" -> Right Todo
  "in-progress" -> Right InProgress
  "done" -> Right Done
  _ -> Left "expected: todo, in-progress, done"
