module Main (main) where

import PreludeL
import System.Environment (getArgs)
import UI.CuiApp (runCuiCli)

main :: IO ()
main = getArgs >>= runCuiCli
