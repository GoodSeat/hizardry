module Main (main) where

import PreludeL
import UI.EditorBridge (runEditorBridge)

main :: IO ()
main = runEditorBridge
