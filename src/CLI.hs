module CLI where

import Data.Text (Text)
import Numeric.Natural (Natural)
import Options.Applicative
import Task

data Command
  = Add Text
  | Mark Natural Status
  | List (Maybe Status)
  deriving (Eq, Show)

statusParser :: Parser Status
statusParser = argument (eitherReader mkStatus) (metavar "STATUS")

add :: Parser Command
add = Add <$> strArgument (metavar "TASK")

mark :: Parser Command
mark = Mark <$> argument auto (metavar "ID") <*> statusParser

list :: Parser Command
list = List <$> optional statusParser

commandParser :: Parser Command
commandParser =
  hsubparser $
    (command "add" $ info add $ progDesc "Add a task")
      <> (command "mark" $ info mark $ progDesc "Change status of a task")
      <> (command "list" $ info list $ progDesc "List all tasks or by status")
