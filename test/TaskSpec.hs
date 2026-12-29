module TaskSpec (spec) where

import Data.Either (isLeft)
import Data.Time (UTCTime (..), fromGregorian)
import Test.Hspec

import Task

t1, t2 :: UTCTime
t1 = UTCTime (fromGregorian 2026 1 1) 0
t2 = UTCTime (fromGregorian 2026 1 1) 60

spec :: Spec
spec = do
  describe "mkStatus" $ do
    it "parses valid statuses" $ do
      mkStatus "todo" `shouldBe` Right Todo
      mkStatus "in-progress" `shouldBe` Right InProgress
      mkStatus "done" `shouldBe` Right Done

    it "rejects invalid statuses" $ do
      mkStatus "" `shouldSatisfy` isLeft
      mkStatus "TODO" `shouldSatisfy` isLeft
      mkStatus "in_progress" `shouldSatisfy` isLeft
      mkStatus "done " `shouldSatisfy` isLeft
      mkStatus "unknown" `shouldSatisfy` isLeft

  describe "statusToText" $ do
    it "renders statuses to their text representation" $ do
      statusToText Todo `shouldBe` "todo"
      statusToText InProgress `shouldBe` "in-progress"
      statusToText Done `shouldBe` "done"

    it "round-trips with mkStatus" $ do
      mapM_ (\s -> mkStatus (statusToText s) `shouldBe` Right s) [Todo, InProgress, Done]

  describe "mkDescription" $ do
    it "parses non-empty descriptions and trims whitespace" $ do
      fmap unDescription (mkDescription "Buy milk") `shouldBe` Right "Buy milk"
      fmap unDescription (mkDescription "  Buy milk \n") `shouldBe` Right "Buy milk"

    it "rejects empty or whitespace-only descriptions" $ do
      mkDescription "" `shouldSatisfy` isLeft
      mkDescription "   " `shouldSatisfy` isLeft
      mkDescription "\t\n" `shouldSatisfy` isLeft

  describe "newTask" $ do
    it "creates a Todo task with matching createdAt and updatedAt" $ do
      let desc = either error id (mkDescription "Buy milk")
          task = newTask 1 desc t1
      task.id `shouldBe` 1
      task.description `shouldBe` desc
      task.status `shouldBe` Todo
      task.createdAt `shouldBe` t1
      task.updatedAt `shouldBe` t1

  describe "setStatus" $ do
    it "updates status and updatedAt when timestamp is >= createdAt" $ do
      let desc = either error id (mkDescription "Buy milk")
          task = newTask 1 desc t1
          updated = setStatus Done t2 task
      updated.status `shouldBe` Done
      updated.createdAt `shouldBe` t1
      updated.updatedAt `shouldBe` t2

    it "clamps updatedAt to createdAt when timestamp is earlier than createdAt" $ do
      let desc = either error id (mkDescription "Buy milk")
          task = newTask 1 desc t2
          updated = setStatus Done t1 task
      updated.status `shouldBe` Done
      updated.createdAt `shouldBe` t2
      updated.updatedAt `shouldBe` t2
