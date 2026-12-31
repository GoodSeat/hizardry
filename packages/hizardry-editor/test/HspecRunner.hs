module Main (main) where

import Prelude
import Test.Hspec
import qualified Data.ScenarioEditorSpec

main :: IO ()
main = hspec $ do
  Data.ScenarioEditorSpec.spec
