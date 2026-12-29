module Main (main) where

import CLI (commandParser)
import Options.Applicative

main :: IO ()
main = do
  cmd <- execParser $ info (commandParser <**> helper) (progDesc "Manage tasks from the command line")
  print cmd
