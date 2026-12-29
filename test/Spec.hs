module Main (main) where

import CLI (Command (..), commandParser)
import Control.Exception (bracket)
import Data.Either (isLeft)
import Data.List (mapAccumL, sortOn)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day (..), UTCTime (..), picosecondsToDiffTime)
import Numeric.Natural (Natural)
import Options.Applicative (
  ParserResult (..),
  defaultPrefs,
  execParserPure,
  info,
 )
import Storage (fetchTasks, fetchTasksBy, markTask, saveTask)
import System.Directory (getTemporaryDirectory, removePathForcibly)
import System.IO (hClose, openTempFile)
import Task (Status (..), Task (..), mkStatus)
import Test.Hspec (Spec, anyIOException, describe, hspec, it, shouldBe, shouldReturn, shouldThrow)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (
  Gen,
  Negative (..),
  NonNegative (..),
  arbitrary,
  chooseInt,
  chooseInteger,
  elements,
  forAll,
  ioProperty,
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

data StorageOp
  = OpSave Text UTCTime
  | OpMark Natural Status UTCTime
  deriving (Show)

genUTCTime :: Gen UTCTime
genUTCTime = do
  day <- ModifiedJulianDay <$> chooseInteger (40587, 100000)
  picos <- chooseInteger (0, 86_399_999_999_999_999)
  pure $ UTCTime day (picosecondsToDiffTime picos)

genStorageOps :: Gen [StorageOp]
genStorageOps = do
  n <- chooseInt (0, 12)
  go n 0
  where
    go :: Int -> Natural -> Gen [StorageOp]
    go 0 _ = pure []
    go remaining maxId = do
      op <-
        oneof
          [ OpSave . T.pack <$> arbitrary <*> genUTCTime
          , OpMark <$> genTargetId maxId <*> genStatus <*> genUTCTime
          ]
      let nextMax = case op of
            OpSave _ _ -> maxId + 1
            OpMark{} -> maxId
      (op :) <$> go (remaining - 1) nextMax

    genTargetId :: Natural -> Gen Natural
    genTargetId 0 = genNatural
    genTargetId maxId =
      oneof
        [ fromInteger <$> chooseInteger (1, toInteger maxId)
        , pure 0
        , pure (maxId + 1)
        ]

withTempTaskFile :: (FilePath -> IO a) -> IO a
withTempTaskFile action = do
  tmpDir <- getTemporaryDirectory
  bracket
    (openTempFile tmpDir "task-cli-test-.json")
    (\(path, _) -> removePathForcibly path)
    (\(path, h) -> hClose h >> removePathForcibly path >> action path)

runOp :: FilePath -> StorageOp -> IO (Maybe Natural)
runOp path = \case
  OpSave desc now -> Just <$> saveTask path desc now
  OpMark tid st now -> Nothing <$ markTask path tid st now

stepModel :: [Task] -> StorageOp -> ([Task], Maybe Natural)
stepModel tasks = \case
  OpSave desc now ->
    let newId = succ $ foldr (\t acc -> max t.id acc) 0 tasks
     in (tasks <> [Task newId desc Todo now now], Just newId)
  OpMark tid st now ->
    ( map (\t -> if t.id == tid then t{status = st, updatedAt = now} else t) tasks
    , Nothing
    )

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

  describe "Storage" $ do
    it "returns [] when the storage file does not exist" $
      withTempTaskFile $ \path ->
        fetchTasks path `shouldReturn` []

    it "fails on malformed JSON or invalid task data" $ do
      withTempTaskFile $ \path -> do
        writeFile path "{not valid json"
        fetchTasks path `shouldThrow` anyIOException

      withTempTaskFile $ \path -> do
        writeFile path "[{\"id\":1,\"description\":\"x\",\"status\":\"bogus\",\"createdAt\":\"2026-01-01T00:00:00Z\",\"updatedAt\":\"2026-01-01T00:00:00Z\"}]"
        fetchTasks path `shouldThrow` anyIOException

    it "rethrows non-missing IO errors" $ do
      tmpDir <- getTemporaryDirectory
      fetchTasks tmpDir `shouldThrow` anyIOException

    prop "matches reference model for save, mark, and filtered fetch" $
      forAll genStorageOps $ \ops -> ioProperty $
        withTempTaskFile $ \path -> do
          returnedIds <- traverse (runOp path) ops
          let (expectedTasks, expectedIds) = mapAccumL stepModel [] ops
              expected = sortOn (.id) expectedTasks
          actual <- sortOn (.id) <$> fetchTasks path
          filtered <-
            traverse
              (\st -> do ts <- fetchTasksBy (\t -> t.status == st) path; pure (st, sortOn (.id) ts))
              [Todo, InProgress, Done]
          let expectedFiltered =
                [(st, filter (\t -> t.status == st) expected) | st <- [Todo, InProgress, Done]]
          pure $
            returnedIds === expectedIds
              .&&. actual === expected
              .&&. filtered === expectedFiltered
