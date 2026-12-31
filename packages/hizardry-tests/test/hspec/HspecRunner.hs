module Main (main) where

import Prelude
import Control.Monad (unless, when)
import System.Directory (doesDirectoryExist, setCurrentDirectory)
import Test.Hspec
import qualified Spec
import qualified Data.FormulaSpec
import qualified Data.SaveDataSpec
import qualified Data.ScenarioLoaderSpec
import qualified Engine.AiNpcSpec
import qualified Engine.CharacterActionSpec
import qualified Engine.GameAutoSpec
import qualified Engine.InBattleSpec
import qualified Engine.InCastleSpec
import qualified Engine.InTreasureChestSpec
import qualified Engine.ModularCoreSpec
import qualified UI.BridgeSpec

ensureRepoRoot :: IO ()
ensureRepoRoot = do
  hasLocal <- doesDirectoryExist "scenarios"
  unless hasLocal $ do
    hasParent <- doesDirectoryExist "../../scenarios"
    when hasParent (setCurrentDirectory "../..")

main :: IO ()
main = do
  ensureRepoRoot
  hspec $ do
    Spec.spec
    Data.FormulaSpec.spec
    Data.SaveDataSpec.spec
    Data.ScenarioLoaderSpec.spec
    Engine.AiNpcSpec.spec
    Engine.CharacterActionSpec.spec
    Engine.GameAutoSpec.spec
    Engine.InBattleSpec.spec
    Engine.InCastleSpec.spec
    Engine.InTreasureChestSpec.spec
    Engine.ModularCoreSpec.spec
    UI.BridgeSpec.spec
