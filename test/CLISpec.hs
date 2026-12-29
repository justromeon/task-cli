module CLISpec (spec) where

import CLI
import Data.Text (Text)
import Options.Applicative
import Task
import Test.Hspec

parse :: [String] -> Maybe Command
parse args = case execParserPure defaultPrefs (info commandParser mempty) args of
  Success cmd -> Just cmd
  _ -> Nothing

mustDesc :: Text -> Description
mustDesc = either error Prelude.id . mkDescription

spec :: Spec
spec = do
  describe "add" $ do
    it "parses a task description" $ do
      parse ["add", "Buy milk"] `shouldBe` Just (Add (mustDesc "Buy milk"))
      parse ["add", "  Buy milk  "] `shouldBe` Just (Add (mustDesc "Buy milk"))
      parse ["add", "--", "-flag"] `shouldBe` Just (Add (mustDesc "-flag"))

    it "rejects empty or whitespace-only descriptions" $ do
      parse ["add", ""] `shouldBe` Nothing
      parse ["add", "   "] `shouldBe` Nothing

    it "rejects missing or extra arguments" $ do
      parse ["add"] `shouldBe` Nothing
      parse ["add", "one", "two"] `shouldBe` Nothing

  describe "mark" $ do
    it "parses task id and status" $ do
      parse ["mark", "1", "todo"] `shouldBe` Just (Mark 1 Todo)
      parse ["mark", "2", "in-progress"] `shouldBe` Just (Mark 2 InProgress)
      parse ["mark", "3", "done"] `shouldBe` Just (Mark 3 Done)

    it "rejects invalid ids or statuses" $ do
      parse ["mark", "-1", "done"] `shouldBe` Nothing
      parse ["mark", "abc", "done"] `shouldBe` Nothing
      parse ["mark", "1", "invalid"] `shouldBe` Nothing

    it "rejects missing or extra arguments" $ do
      parse ["mark"] `shouldBe` Nothing
      parse ["mark", "1"] `shouldBe` Nothing
      parse ["mark", "1", "done", "extra"] `shouldBe` Nothing

  describe "list" $ do
    it "parses with or without a status filter" $ do
      parse ["list"] `shouldBe` Just (List Nothing)
      parse ["list", "todo"] `shouldBe` Just (List (Just Todo))
      parse ["list", "in-progress"] `shouldBe` Just (List (Just InProgress))
      parse ["list", "done"] `shouldBe` Just (List (Just Done))

    it "rejects invalid status or extra arguments" $ do
      parse ["list", "invalid"] `shouldBe` Nothing
      parse ["list", "todo", "extra"] `shouldBe` Nothing

  describe "unknown commands" $ do
    it "rejects empty input and unknown subcommands" $ do
      parse [] `shouldBe` Nothing
      parse ["delete", "1"] `shouldBe` Nothing
