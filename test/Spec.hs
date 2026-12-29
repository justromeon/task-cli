module Main (main) where

import CLI (Command (..), commandParser)
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Numeric.Natural (Natural)
import Options.Applicative (
  ParserResult (..),
  defaultPrefs,
  execParserPure,
  info,
 )
import Task (Status (..), mkStatus)
import Test.Hspec (Spec, describe, hspec, it, shouldBe)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (
  Gen,
  Negative (..),
  NonNegative (..),
  arbitrary,
  elements,
  forAll,
  oneof,
  suchThat,
  (.&&.),
  (===),
 )
import Text.Read (readMaybe)

main :: IO ()
main = hspec spec

parseCommand :: [String] -> Maybe Command
parseCommand args =
  case execParserPure defaultPrefs (info commandParser mempty) args of
    Success cmd -> Just cmd
    Failure _ -> Nothing
    CompletionInvoked _ -> Nothing

renderStatus :: Status -> String
renderStatus = \case
  Todo -> "todo"
  InProgress -> "in-progress"
  Done -> "done"

renderCommand :: Command -> [String]
renderCommand = \case
  Add desc ->
    case T.unpack desc of
      s@('-' : _) -> ["add", "--", s]
      s -> ["add", s]
  Mark tid st -> ["mark", show tid, renderStatus st]
  List Nothing -> ["list"]
  List (Just st) -> ["list", renderStatus st]

genStatus :: Gen Status
genStatus = elements [Todo, InProgress, Done]

genNatural :: Gen Natural
genNatural = fromInteger . getNonNegative <$> arbitrary

genCommand :: Gen Command
genCommand =
  oneof
    [ Add . T.pack <$> arbitrary
    , Mark <$> genNatural <*> genStatus
    , List <$> oneof [pure Nothing, Just <$> genStatus]
    ]

genInvalidStatus :: Gen String
genInvalidStatus =
  oneof
    [ arbitrary `suchThat` (`notElem` ["todo", "in-progress", "done"])
    , elements ["", "TODO", "In-Progress", "DONE", "in_progress", " todo", "done "]
    ]

genInvalidId :: Gen String
genInvalidId =
  oneof
    [ show . getNegative <$> (arbitrary :: Gen (Negative Integer))
    , arbitrary `suchThat` (\s -> isNothing (readMaybe s :: Maybe Natural))
    ]

spec :: Spec
spec = do
  describe "Task.mkStatus" $ do
    it "parses all valid statuses" $ do
      mkStatus "todo" `shouldBe` Right Todo
      mkStatus "in-progress" `shouldBe` Right InProgress
      mkStatus "done" `shouldBe` Right Done

    prop "rejects all other strings" $
      forAll genInvalidStatus $ \s ->
        isLeft (mkStatus s)

  describe "CLI.commandParser" $ do
    prop "round-trips valid commands" $
      forAll genCommand $ \cmd ->
        parseCommand (renderCommand cmd) === Just cmd

    prop "rejects invalid statuses in mark and list" $
      forAll ((,) <$> genNatural <*> genInvalidStatus) $ \(tid, bad) ->
        parseCommand ["mark", show tid, "--", bad]
          === Nothing
          .&&. parseCommand ["list", "--", bad]
          === Nothing

    prop "rejects negative and non-natural IDs in mark" $
      forAll ((,) <$> genInvalidId <*> genStatus) $ \(badId, st) ->
        parseCommand ["mark", "--", badId, renderStatus st] === Nothing

    prop "rejects unknown subcommands" $
      forAll (arbitrary `suchThat` (`notElem` ["add", "mark", "list"])) $ \cmd (args :: [String]) ->
        parseCommand (cmd : args) === Nothing

    it "rejects missing or extra arguments" $ do
      parseCommand [] `shouldBe` Nothing
      parseCommand ["add"] `shouldBe` Nothing
      parseCommand ["add", "a", "b"] `shouldBe` Nothing
      parseCommand ["mark"] `shouldBe` Nothing
      parseCommand ["mark", "1"] `shouldBe` Nothing
      parseCommand ["mark", "1", "done", "extra"] `shouldBe` Nothing
      parseCommand ["list", "todo", "extra"] `shouldBe` Nothing
