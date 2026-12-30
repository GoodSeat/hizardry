module Main (main) where

import Prelude
import Test.Hspec
import qualified Spec
import qualified Data.FormulaSpec
import qualified Data.SaveDataSpec
import qualified Data.ScenarioEditorSpec
import qualified Data.ScenarioLoaderSpec
import qualified Engine.AiNpcSpec
import qualified Engine.CharacterActionSpec
import qualified Engine.GameAutoSpec
import qualified Engine.InBattleSpec
import qualified Engine.InCastleSpec
import qualified Engine.InTreasureChestSpec
import qualified Engine.ModularCoreSpec
import qualified MCP.LiveLogSpec
import qualified UI.BridgeSpec

main :: IO ()
main = hspec $ do
    Spec.spec
    Data.FormulaSpec.spec
    Data.SaveDataSpec.spec
    Data.ScenarioEditorSpec.spec
    Data.ScenarioLoaderSpec.spec
    Engine.AiNpcSpec.spec
    Engine.CharacterActionSpec.spec
    Engine.GameAutoSpec.spec
    Engine.InBattleSpec.spec
    Engine.InCastleSpec.spec
    Engine.InTreasureChestSpec.spec
    Engine.ModularCoreSpec.spec
    MCP.LiveLogSpec.spec
    UI.BridgeSpec.spec
