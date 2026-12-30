{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioEditorSpec (spec) where

import PreludeL
import Control.Exception (bracket_)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (toList)
import Data.List (find)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, removeDirectoryRecursive)
import Test.Hspec

import Data.ScenarioEditor
import Data.ScenarioPack (defaultPackKey, openHizpackStore, packDirectoryToHizpack, packListFiles)
import MCP.Json (JValue(..), jLookupInt, jLookupObj)
import qualified MCP.Json as MJ
import UI.EditorBridge (handleEditorRpc)

tmpRoot :: FilePath
tmpRoot = ".hizardry-editor/test-tmp"

withTmpRoot :: IO a -> IO a
withTmpRoot = bracket_
  (do ex <- doesDirectoryExist tmpRoot
      if ex then removeDirectoryRecursive tmpRoot else return ()
      createDirectoryIfMissing True tmpRoot)
  (do ex <- doesDirectoryExist tmpRoot
      if ex then removeDirectoryRecursive tmpRoot else return ())

lookupStr :: String -> Aeson.Value -> Maybe String
lookupStr k (Aeson.Object o) = case KM.lookup (fromStringKey k) o of
  Just (Aeson.String t) -> Just (T.unpack t)
  _                     -> Nothing
lookupStr _ _ = Nothing

lookupVal :: String -> Aeson.Value -> Maybe Aeson.Value
lookupVal k (Aeson.Object o) = KM.lookup (fromStringKey k) o
lookupVal _ _ = Nothing

fromStringKey :: String -> Key.Key
fromStringKey = Key.fromString

spec :: Spec
spec = describe "ScenarioEditor shared sync core & EditorBridge" $ do
  it "computes deterministic revision hashes" $ do
    let r1 = computeRevision (BS8.pack "{\"a\":1}")
        r2 = computeRevision (BS8.pack "{\"a\":1}")
        r3 = computeRevision (BS8.pack "{\"a\":2}")
    length r1 `shouldBe` 32
    r1 `shouldBe` r2
    r1 `shouldNotBe` r3

  it "creates a scenario from mini_crypt, patches maze edges/notices/resize, enforces ETag conflicts, and rolls back" $
    withTmpRoot $ do
      -- 1. Create scenario from mini_crypt template
      eCreated <- createScenarioFromTemplate tmpRoot "test_crypt" (Just "TestCrypt") (Just "Test Crypt") (Just "scenarios/mini_crypt")
      case eCreated of
        Left err -> expectationFailure ("createScenarioFromTemplate failed: " ++ show err)
        Right _  -> return ()

      let scDir = tmpRoot ++ "/test_crypt"

      -- 2. Read editable maze
      eMaze0 <- getEditableMaze scDir "mazes/b1f.json"
      rev0 <- case eMaze0 of
        Left err -> expectationFailure ("getEditableMaze failed: " ++ show err) >> return ""
        Right m0 -> do
          lookupStr "file" m0 `shouldBe` Just "mazes/b1f.json"
          case lookupVal "cells" m0 of
            Just (Aeson.Array arr) -> length (toList arr) `shouldBe` 16
            _ -> expectationFailure "Expected 16 cells in 4x4 mini_crypt b1f"
          return (maybe "" id (lookupStr "revision" m0))

      rev0 `shouldNotBe` ""

      -- 3. Patch maze as AI: add bidirectional secret door, one-way passage, dark notice, and resize to 5x4
      let patchObj = Aeson.object
            [ "setEdges" .=
                [ Aeson.object ["x" .= (0 :: Int), "y" .= (0 :: Int), "dir" .= ("E" :: String), "face" .= ("SecretDoor" :: String)]
                , Aeson.object ["x" .= (1 :: Int), "y" .= (1 :: Int), "dir" .= ("E" :: String), "face" .= ("Passage" :: String), "oneWay" .= True]
                ]
            , "setNotices" .=
                [ Aeson.object ["x" .= (2 :: Int), "y" .= (1 :: Int), "notices" .= (["Dark"] :: [String])]
                ]
            , "resize" .= Aeson.object ["origin" .= ([0, 0] :: [Int]), "size" .= ([5, 4] :: [Int])]
            ]
      ePatched <- patchMazeFloor scDir "mazes/b1f.json" (Just rev0) "ai" "AI add secret door + one-way + resize" patchObj
      (rev1, hid1) <- case ePatched of
        Left err -> expectationFailure ("patchMazeFloor failed: " ++ show err) >> return ("", "")
        Right res -> do
          let r1 = maybe "" id (lookupStr "revision" res)
              h1 = maybe "" id (lookupStr "historyId" res)
          r1 `shouldNotBe` rev0
          -- Verify decoded cells reflect the edits
          case lookupVal "maze" res >>= lookupVal "cells" of
            Just (Aeson.Array arr) -> do
              let cells = toList arr
              length cells `shouldBe` 20
              let findCell tx ty = find (\v ->
                    lookupVal "x" v == Just (Aeson.toJSON tx) &&
                    lookupVal "y" v == Just (Aeson.toJSON ty)) cells
              -- Bidirectional secret door between (0,0)E and (1,0)W
              (findCell (0 :: Int) (0 :: Int) >>= lookupStr "e") `shouldBe` Just "SecretDoor"
              (findCell (1 :: Int) (0 :: Int) >>= lookupStr "w") `shouldBe` Just "SecretDoor"
              -- One-way passage from (1,1)E -> (2,1)W is Wall
              (findCell (1 :: Int) (1 :: Int) >>= lookupStr "e") `shouldBe` Just "Passage"
              (findCell (2 :: Int) (1 :: Int) >>= lookupStr "w") `shouldBe` Just "Wall"
              -- Dark notice on (2,1)
              (findCell (2 :: Int) (1 :: Int) >>= lookupVal "notices") `shouldBe` Just (Aeson.toJSON (["Dark"] :: [String]))
            _ -> expectationFailure "Missing cells in patch result"
          return (r1, h1)

      -- 4. Stale expectedRevision (rev0) must trigger ErrConflict!
      eConflict <- patchMazeFloor scDir "mazes/b1f.json" (Just rev0) "human" "Stale human edit" (Aeson.object [])
      case eConflict of
        Left (ErrConflict _ expR actR) -> do
          expR `shouldBe` rev0
          actR `shouldBe` rev1
        other -> expectationFailure ("Expected ErrConflict, got: " ++ show other)

      -- 5. Verify EditorBridge RPC returns JSON-RPC error -32009 on conflict
      rpcResp <- handleEditorRpc $ JObj
        [ "jsonrpc" MJ..= JStr "2.0"
        , "id"      MJ..= JInt 42
        , "method"  MJ..= JStr "editor/patch_maze"
        , "params"  MJ..= JObj
            [ "scenarioPath"     MJ..= JStr scDir
            , "file"             MJ..= JStr "mazes/b1f.json"
            , "expectedRevision" MJ..= JStr rev0
            , "actor"            MJ..= JStr "human"
            , "patch"            MJ..= JObj []
            ]
        ]
      (jLookupObj "error" rpcResp >>= jLookupInt "code") `shouldBe` Just (-32009)

      -- 6. Rollback restores exact rev0 and 4x4 grid!
      eRb <- rollbackEdit scDir hid1 "human"
      case eRb of
        Left err -> expectationFailure ("rollbackEdit failed: " ++ show err)
        Right rb -> lookupStr "revision" rb `shouldBe` Just rev0

      eAfter <- getEditableMaze scDir "mazes/b1f.json"
      case eAfter of
        Left err -> expectationFailure ("getEditableMaze after rollback failed: " ++ show err)
        Right mAfter -> do
          lookupStr "revision" mAfter `shouldBe` Just rev0
          case lookupVal "cells" mAfter of
            Just (Aeson.Array arr) -> length (toList arr) `shouldBe` 16
            _ -> expectationFailure "Expected 16 cells after rollback"

      -- 7. Packing to .hizpack ignores .hizardry-editor metadata!
      let packOut = tmpRoot ++ "/test_crypt.hizpack"
      ePack <- packDirectoryToHizpack defaultPackKey scDir packOut
      case ePack of
        Left err -> expectationFailure ("packDirectoryToHizpack failed: " ++ err)
        Right _ -> do
          eSt <- openHizpackStore defaultPackKey packOut
          case eSt of
            Left err -> expectationFailure ("openHizpackStore failed: " ++ err)
            Right st -> do
              files <- packListFiles st ""
              any (\f -> ".hizardry-editor" `isPrefixOfStr` f) files `shouldBe` False
  where
    isPrefixOfStr pre s = take (length pre) s == pre
