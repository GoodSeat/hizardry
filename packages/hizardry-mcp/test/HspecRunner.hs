module Main (main) where

import Prelude
import Control.Monad (unless, when)
import System.Directory (doesDirectoryExist, setCurrentDirectory)
import Test.Hspec
import qualified MCP.LiveLogSpec
import qualified MCP.ResourcesSpec

main :: IO ()
main = do
  hasLocal <- doesDirectoryExist "scenarios"
  unless hasLocal $ do
    hasParent <- doesDirectoryExist "../../scenarios"
    when hasParent (setCurrentDirectory "../..")
  hspec $ do
    MCP.LiveLogSpec.spec
    MCP.ResourcesSpec.spec
