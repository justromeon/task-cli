module StorageSpec (spec) where

import Control.Exception (bracket)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import System.Directory (getTemporaryDirectory, removePathForcibly)
import System.IO (hClose, openTempFile)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (NonNegative (..), ioProperty)

import Storage
import Task

t1, t2 :: UTCTime
t1 = UTCTime (fromGregorian 2026 1 1) 0
t2 = UTCTime (fromGregorian 2026 1 1) 60

mustDesc :: Text -> Description
mustDesc = either error id . mkDescription

withTempFile :: (FilePath -> IO a) -> IO a
withTempFile action = do
  dir <- getTemporaryDirectory
  bracket
    (openTempFile dir "task-cli-test-.json")
    (\(path, _) -> removePathForcibly path)
    (\(path, h) -> hClose h >> removePathForcibly path >> action path)

spec :: Spec
spec = do
  around withTempFile $ do
    describe "fetchTasks" $ do
      it "returns [] when the file does not exist" $ \path ->
        fetchTasks path `shouldReturn` []

      it "fails on invalid JSON" $ \path -> do
        writeFile path "{not valid json"
        fetchTasks path `shouldThrow` anyIOException

      it "fails on invalid task data" $ \path -> do
        writeFile path "[{\"id\":1,\"description\":\"x\",\"status\":\"bogus\",\"createdAt\":\"2026-01-01T00:00:00Z\",\"updatedAt\":\"2026-01-01T00:00:00Z\"}]"
        fetchTasks path `shouldThrow` anyIOException

      it "rethrows other IO errors" $ \_ -> do
        dir <- getTemporaryDirectory
        fetchTasks dir `shouldThrow` anyIOException

    describe "saveTask" $ do
      it "saves tasks with incrementing IDs" $ \path -> do
        id1 <- saveTask path (mustDesc "First") t1
        id2 <- saveTask path (mustDesc "Second") t2
        id1 `shouldBe` 1
        id2 `shouldBe` 2
        tasks <- fetchTasks path
        tasks
          `shouldMatchList` [ newTask 1 (mustDesc "First") t1
                            , newTask 2 (mustDesc "Second") t2
                            ]

    describe "markTask" $ do
      it "updates the task status and updatedAt" $ \path -> do
        tid <- saveTask path (mustDesc "Buy milk") t1
        markTask path tid Done t2
        fetchTasks path
          `shouldReturn` [setStatus Done t2 (newTask 1 (mustDesc "Buy milk") t1)]

      it "leaves other tasks unchanged" $ \path -> do
        id1 <- saveTask path (mustDesc "First") t1
        _ <- saveTask path (mustDesc "Second") t1
        markTask path id1 InProgress t2
        tasks <- fetchTasks path
        tasks
          `shouldMatchList` [ setStatus InProgress t2 (newTask 1 (mustDesc "First") t1)
                            , newTask 2 (mustDesc "Second") t1
                            ]

      it "does nothing when the task ID does not exist" $ \path -> do
        _ <- saveTask path (mustDesc "First") t1
        markTask path 99 Done t2
        fetchTasks path
          `shouldReturn` [newTask 1 (mustDesc "First") t1]

      it "clamps updatedAt to createdAt when marked with an earlier timestamp" $ \path -> do
        tid <- saveTask path (mustDesc "First") t2
        markTask path tid Done t1
        fetchTasks path
          `shouldReturn` [setStatus Done t2 (newTask 1 (mustDesc "First") t2)]

    describe "fetchTasksBy" $ do
      it "filters tasks by predicate" $ \path -> do
        id1 <- saveTask path (mustDesc "Todo task") t1
        id2 <- saveTask path (mustDesc "Done task") t1
        markTask path id2 Done t2
        fetchTasksBy (\t -> t.status == Todo) path
          `shouldReturn` [newTask id1 (mustDesc "Todo task") t1]
        fetchTasksBy (\t -> t.status == Done) path
          `shouldReturn` [setStatus Done t2 (newTask id2 (mustDesc "Done task") t1)]

  describe "properties" $ do
    prop "no two tasks have the same ID" $ \(descriptions :: [String]) -> ioProperty $
      withTempFile $ \path -> do
        let validDescs = take 10 $ mapMaybe (either (const Nothing) Just . mkDescription . T.pack) descriptions
        ids <- mapM (\desc -> saveTask path desc t1) validDescs
        mapM_ (\tid -> markTask path tid Done t2) (take 1 ids)
        tasks <- fetchTasks path
        let storedIds = map (.id) tasks
        pure (nub storedIds == storedIds)

    prop "no task has updatedAt earlier than createdAt" $ \(NonNegative (dt1 :: Int)) (NonNegative (dt2 :: Int)) -> ioProperty $
      withTempFile $ \path -> do
        let tCreated = addUTCTime (fromIntegral dt1) t1
            tUpdated = addUTCTime (fromIntegral dt2) tCreated
        tid <- saveTask path (mustDesc "task") tCreated
        markTask path tid InProgress tUpdated
        tasks <- fetchTasks path
        pure $ all (\t -> t.updatedAt >= t.createdAt) tasks
