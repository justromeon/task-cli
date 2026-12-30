module CLI (
  Command (..),
  cliParserInfo,
  parseCommand,
) where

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

addParser :: Parser Command
addParser = Add <$> descriptionParser

markParser :: Parser Command
markParser = Mark <$> argument auto (metavar "ID") <*> statusParser

listParser :: Parser Command
listParser = List <$> optional statusParser

commandParser :: Parser Command
commandParser =
  hsubparser $
    mconcat
      [ command "add" (info addParser (progDesc "Add a task"))
      , command "mark" (info markParser (progDesc "Change status of a task"))
      , command "list" (info listParser (progDesc "List all tasks or by status"))
      ]

cliParserInfo :: ParserInfo Command
cliParserInfo =
  info
    (commandParser <**> helper)
    (progDesc "Manage tasks from the command line")

parseCommand :: IO Command
parseCommand = execParser cliParserInfo
