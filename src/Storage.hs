module Storage where

import Control.Exception (throwIO, try)
import Data.Aeson (decodeFileStrict, encodeFile)
import Data.List (delete, find)
import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import System.IO.Error (isDoesNotExistError)
import Task

fetchTasks :: FilePath -> IO [Task]
fetchTasks = fetchTasksBy (const True)

fetchTasksBy :: (Task -> Bool) -> FilePath -> IO [Task]
fetchTasksBy cond path = do
  res <- try (decodeFileStrict path)
  case res of
    Left err
      | isDoesNotExistError err -> pure []
      | otherwise -> throwIO err
    Right Nothing -> fail ("Failed to parse JSON in " <> path)
    Right (Just tasks) -> pure $ filter cond tasks

saveTask :: FilePath -> Text -> UTCTime -> IO Natural
saveTask path desc now = do
  tasks <- fetchTasks path
  let newId = succ $ foldr (\t currentMax -> max t.id currentMax) 0 tasks
  encodeFile path (Task newId desc Todo now now : tasks)
  pure newId

markTask :: FilePath -> Natural -> Status -> UTCTime -> IO ()
markTask path tId s now = do
  tasks <- fetchTasks path
  case find (\t -> t.id == tId) tasks of
    Nothing -> pure ()
    Just task -> encodeFile path $ task{status = s, updatedAt = now} : (delete task tasks)
