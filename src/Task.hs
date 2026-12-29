module Task (
  Task (..),
  Status (..),
  Description,
  mkStatus,
  mkDescription,
  unDescription,
) where

import Data.Aeson
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)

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

newtype Description = Description Text
  deriving (Eq, Show)

instance FromJSON Description where
  parseJSON = fmap Description . parseJSON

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
