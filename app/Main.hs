module Main (main) where

import CLI
import Data.Time (getCurrentTime)
import Options.Applicative
import Storage
import Task

defaultStorePath :: FilePath
defaultStorePath = "./tasks.json"

main :: IO ()
main = do
  cmd <- execParser $ info (commandParser <**> helper) (progDesc "Manage tasks from the command line")
  now <- getCurrentTime
  case cmd of
    Add desc -> saveTask defaultStorePath desc now
    Mark tId s -> markTask defaultStorePath tId s now
    List Nothing -> (fetchTasks defaultStorePath) >>= mapM_ print
    List (Just s) -> fetchTasksBy (\t -> t.status == s) defaultStorePath >>= mapM_ print
