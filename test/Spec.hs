module Main (main) where

import Test.Hspec

import CLISpec qualified
import StorageSpec qualified
import TaskSpec qualified

main :: IO ()
main = hspec $ do
  describe "Task" TaskSpec.spec
  describe "CLI" CLISpec.spec
  describe "Storage" StorageSpec.spec
