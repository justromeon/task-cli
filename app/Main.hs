module Main (main) where

import Control.Monad (forM_)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Options.Applicative
import Text.Printf (printf)

import CLI
import Storage
import Task

defaultStorePath :: FilePath
defaultStorePath = "./tasks.json"

pretty :: [Task] -> IO ()
pretty tasks = do
  putStrLn "\n\nTASKS"
  if null tasks
    then putStrLn "No tasks found."
    else forM_ tasks $ \t ->
      printf
        "#%-4d %-12s %s\n"
        t.id
        (T.unpack $ statusToText t.status)
        (T.unpack $ unDescription t.description)

main :: IO ()
main = do
  cmd <- execParser $ info (commandParser <**> helper) (progDesc "Manage tasks from the command line")
  now <- getCurrentTime
  case cmd of
    Add desc -> saveTask defaultStorePath desc now >>= (\n -> putStrLn $ "Task added successfully (ID: " <> show n <> ")")
    Mark tId s -> markTask defaultStorePath tId s now >> (putStrLn $ "Task " <> show tId <> " is now " <> T.unpack (statusToText s))
    List Nothing -> fetchTasks defaultStorePath >>= pretty
    List (Just s) -> fetchTasksBy (\t -> t.status == s) defaultStorePath >>= pretty
