module Main (main) where

import Prelude
import Test.Hspec
import qualified Spec
import qualified Data.SaveDataSpec
import qualified Engine.CharacterActionSpec
import qualified Engine.ModularCoreSpec

main :: IO ()
main = hspec $ do
    Spec.spec
    Data.SaveDataSpec.spec
    Engine.CharacterActionSpec.spec
    Engine.ModularCoreSpec.spec
