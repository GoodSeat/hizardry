module Main (main) where

import Prelude
import Test.Hspec
import qualified Spec
import qualified Data.SaveDataSpec
import qualified Data.ScenarioLoaderSpec
import qualified Engine.CharacterActionSpec
import qualified Engine.ModularCoreSpec
import qualified MCP.LiveLogSpec
import qualified UI.BridgeSpec

main :: IO ()
main = hspec $ do
    Spec.spec
    Data.SaveDataSpec.spec
    Data.ScenarioLoaderSpec.spec
    Engine.CharacterActionSpec.spec
    Engine.ModularCoreSpec.spec
    MCP.LiveLogSpec.spec
    UI.BridgeSpec.spec
