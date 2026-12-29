module CLI where

import Data.Text qualified as T
import Numeric.Natural (Natural)
import Options.Applicative

import Task

data Command
  = Add Description
  | Mark Natural Status
  | List (Maybe Status)
  deriving (Eq, Show)

statusParser :: Parser Status
statusParser = argument (eitherReader (mkStatus . T.pack)) (metavar "STATUS")

descriptionParser :: Parser Description
descriptionParser = argument (eitherReader (mkDescription . T.pack)) (metavar "TASK")

add :: Parser Command
add = Add <$> descriptionParser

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
