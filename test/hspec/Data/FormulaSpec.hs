module Data.FormulaSpec (spec) where

import Prelude
import Test.Hspec
import Data.Either (isLeft)
import qualified Data.Map as Map
import System.Random (mkStdGen)

import Data.Formula (evalFormula, parse')

eval :: Map.Map String Int -> String -> Either String Int
eval env expr = fst $ evalFormula env (parse' expr) (mkStdGen 42)

spec :: Spec
spec = describe "Data.Formula.evalFormula" $ do
  describe "division and modulo safety" $ do
    it "evaluates normal division and modulo accurately" $ do
      eval Map.empty "17 / 5" `shouldBe` Right 3
      eval Map.empty "17 % 5" `shouldBe` Right 2

    it "returns Left instead of throwing on literal division by zero" $
      eval Map.empty "10 / 0" `shouldSatisfy` isLeft

    it "returns Left instead of throwing on dynamic division by zero" $
      eval (Map.fromList [("x", 3)]) "10 / (x - 3)" `shouldSatisfy` isLeft

    it "returns Left instead of throwing on modulo by zero" $
      eval (Map.fromList [("x", 0)]) "10 % x" `shouldSatisfy` isLeft

  describe "dice evaluation safety" $ do
    it "returns 0 for 0 dice (both literal and dynamic expressions)" $ do
      eval Map.empty "0d6" `shouldBe` Right 0
      eval (Map.fromList [("lv", 1)]) "(lv - 1)d6" `shouldBe` Right 0

    it "returns n for Nd1 when n >= 0" $ do
      eval Map.empty "5d1" `shouldBe` Right 5
      eval (Map.fromList [("lv", 3)]) "(lv)d1" `shouldBe` Right 3

    it "evaluates normal dice within [n, n * faces]" $ do
      let res = eval Map.empty "4d6"
      case res of
        Right v -> v `shouldSatisfy` (\x -> x >= 4 && x <= 24)
        Left e  -> expectationFailure ("unexpected error: " ++ e)

    it "returns Left instead of looping infinitely when dice count is negative" $ do
      eval Map.empty "(-1)d6" `shouldSatisfy` isLeft
      eval (Map.fromList [("lv", 1)]) "(lv - 5)d6" `shouldSatisfy` isLeft
      eval Map.empty "(-2)d1" `shouldSatisfy` isLeft

    it "returns Left when dice faces are zero or negative (Nd0, Nd(-k))" $ do
      eval Map.empty "2d0" `shouldSatisfy` isLeft
      eval Map.empty "0d0" `shouldSatisfy` isLeft
      eval (Map.fromList [("pie", 4)]) "1d(pie / 5)" `shouldSatisfy` isLeft
      eval Map.empty "2d(-3)" `shouldSatisfy` isLeft

  describe "undefined variables" $ do
    it "returns Left when referencing an undefined variable" $
      eval Map.empty "unknown_var + 1" `shouldSatisfy` isLeft
