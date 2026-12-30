module Main (main) where

import Prelude
import Control.Monad (unless, when)
import System.Directory (doesFileExist, setCurrentDirectory)
import Test.DocTest

main :: IO ()
main = do
  hasLocal <- doesFileExist "src/Data/Formula.hs"
  unless hasLocal $ do
    hasParent <- doesFileExist "../../src/Data/Formula.hs"
    when hasParent (setCurrentDirectory "../..")
  doctest ["src/Data/RomajiToHiragana.hs", "src/Data/Formula.hs"]
