module Main (main) where

import CLISpec qualified
import StorageSpec qualified
import TaskSpec qualified
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Task" TaskSpec.spec
  describe "CLI" CLISpec.spec
  describe "Storage" StorageSpec.spec
