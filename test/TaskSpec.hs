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

  describe "mkDescription" $ do
    it "parses non-empty descriptions and trims whitespace" $ do
      fmap unDescription (mkDescription "Buy milk") `shouldBe` Right "Buy milk"
      fmap unDescription (mkDescription "  Buy milk \n") `shouldBe` Right "Buy milk"

    it "rejects empty or whitespace-only descriptions" $ do
      mkDescription "" `shouldSatisfy` isLeft
      mkDescription "   " `shouldSatisfy` isLeft
      mkDescription "\t\n" `shouldSatisfy` isLeft
