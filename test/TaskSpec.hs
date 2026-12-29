module TaskSpec (spec) where

import Data.Either (isLeft)
import Task
import Test.Hspec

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
