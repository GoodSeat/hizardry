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
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, removeDirectoryRecursive)
import Test.Hspec

import Data.ScenarioAiAssistant (applyAiOperations, parseAiAssistantReply)
import Data.ScenarioEditor
import Data.ScenarioPack (defaultPackKey, openHizpackStore, packDirectoryToHizpack, packListFiles)
import MCP.Json (JValue(..), jLookupInt, jLookupObj)
import qualified MCP.Json as MJ
import UI.EditorBridge (handleEditorRpc)

tmpRoot :: FilePath
tmpRoot = ".hizardry-editor/test-tmp"

resolveMiniCryptPath :: IO FilePath
resolveMiniCryptPath = do
  exLocal <- doesDirectoryExist "scenarios/mini_crypt"
  return (if exLocal then "scenarios/mini_crypt" else "../../scenarios/mini_crypt")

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
      miniCrypt <- resolveMiniCryptPath
      eCreated <- createScenarioFromTemplate tmpRoot "test_crypt" (Just "TestCrypt") (Just "Test Crypt") (Just miniCrypt)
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

  it "upserts & deletes DB entities with ETag conflict protection, evaluates formulas, and lists/uploads assets" $
    withTmpRoot $ do
      miniCrypt <- resolveMiniCryptPath
      eCreated <- createScenarioFromTemplate tmpRoot "test_db" (Just "TestDB") Nothing (Just miniCrypt)
      case eCreated of
        Left err -> expectationFailure ("createScenarioFromTemplate failed: " ++ show err)
        Right _  -> return ()

      let scDir = tmpRoot ++ "/test_db"

      -- 1. Read enemies DB
      eDb0 <- getDbCategory scDir "enemies"
      rev0 <- case eDb0 of
        Left err -> expectationFailure ("getDbCategory failed: " ++ show err) >> return ""
        Right db0 -> do
          lookupVal "count" db0 `shouldBe` Just (Aeson.toJSON (4 :: Int))
          return (maybe "" id (lookupStr "revision" db0))

      -- 2. Upsert a brand new enemy #50
      let newEnemy = Aeson.object
            [ "id" .= (50 :: Int)
            , "name" .= Aeson.object ["en" .= ("Test Imp" :: String), "jp" .= ("テスト小鬼" :: String)]
            , "nameUndetermined" .= Aeson.object ["en" .= ("IMP?" :: String), "jp" .= ("小鬼?" :: String)]
            , "pic" .= (1001 :: Int)
            , "picUndetermined" .= (2129 :: Int)
            , "lv" .= (2 :: Int)
            , "hpFormula" .= ("2d6+2" :: String)
            , "ac" .= (8 :: Int)
            , "exp" .= (180 :: Int)
            , "numOfOccurrences" .= ("1d2" :: String)
            , "actions" .= [Aeson.object ["kind" .= ("Fight" :: String), "count" .= (1 :: Int), "damage" .= ("1d4" :: String), "target" .= ("1d3" :: String)]]
            , "dropGold" .= ("2d10" :: String)
            , "attrLabels" .= (["demon"] :: [String])
            ]
      eUp <- upsertDbEntity scDir "enemies" newEnemy (Just rev0) "ai" Nothing
      rev1 <- case eUp of
        Left err -> expectationFailure ("upsertDbEntity failed: " ++ show err) >> return ""
        Right r -> do
          lookupVal "created" r `shouldBe` Just (Aeson.toJSON True)
          return (maybe "" id (lookupStr "revision" r))

      -- 3. Stale rev0 must conflict on deleteDbEntity
      eDelConflict <- deleteDbEntity scDir "enemies" (Aeson.toJSON (50 :: Int)) (Just rev0) "human" Nothing
      case eDelConflict of
        Left ErrConflict{} -> return ()
        other -> expectationFailure ("Expected ErrConflict on deleteDbEntity, got: " ++ show other)

      -- 4. Delete with latest rev1 succeeds
      eDel <- deleteDbEntity scDir "enemies" (Aeson.toJSON (50 :: Int)) (Just rev1) "human" Nothing
      case eDel of
        Left err -> expectationFailure ("deleteDbEntity failed: " ++ show err)
        Right _  -> return ()

      eDbAfter <- getDbCategory scDir "enemies"
      case eDbAfter of
        Left err -> expectationFailure ("getDbCategory after delete failed: " ++ show err)
        Right dbA -> lookupVal "count" dbA `shouldBe` Just (Aeson.toJSON (4 :: Int))

      -- 5. Formula preview evaluation (exact theoretical bounds, hasDice, usedVars, rare dice)
      let fOk = evalFormulaPreview "3d6+2" Map.empty
      lookupVal "valid" fOk `shouldBe` Just (Aeson.toJSON True)
      lookupVal "hasDice" fOk `shouldBe` Just (Aeson.toJSON True)
      lookupVal "min" fOk `shouldBe` Just (Aeson.toJSON (5 :: Int))
      lookupVal "max" fOk `shouldBe` Just (Aeson.toJSON (20 :: Int))

      let fVar = evalFormulaPreview "(lv)d8+vit" (Map.fromList [("lv", 3), ("vit", 10)])
      lookupVal "valid" fVar `shouldBe` Just (Aeson.toJSON True)
      lookupVal "min" fVar `shouldBe` Just (Aeson.toJSON (13 :: Int))
      lookupVal "max" fVar `shouldBe` Just (Aeson.toJSON (34 :: Int))

      let fBonus = evalFormulaPreview
            "min(60,((((4+(1)d(5))+(max(0,((1)d(10)-9))*10))+(max(0,((1)d(100)-99))*20))+(max(0,((1)d(1000)-999))*30)))"
            Map.empty
      lookupVal "valid" fBonus `shouldBe` Just (Aeson.toJSON True)
      lookupVal "min" fBonus `shouldBe` Just (Aeson.toJSON (5 :: Int))
      lookupVal "max" fBonus `shouldBe` Just (Aeson.toJSON (60 :: Int))

      let fConst = evalFormulaPreview "lv*2+1" (Map.fromList [("lv", 7)])
      lookupVal "valid" fConst `shouldBe` Just (Aeson.toJSON True)
      lookupVal "hasDice" fConst `shouldBe` Just (Aeson.toJSON False)
      lookupVal "min" fConst `shouldBe` Just (Aeson.toJSON (15 :: Int))
      lookupVal "max" fConst `shouldBe` Just (Aeson.toJSON (15 :: Int))

      let fBadSyntax = evalFormulaPreview "(3d6 + 2" Map.empty
      lookupVal "valid" fBadSyntax `shouldBe` Just (Aeson.toJSON False)
      let fDivZero = evalFormulaPreview "10 / 0" Map.empty
      lookupVal "valid" fDivZero `shouldBe` Just (Aeson.toJSON False)

      -- 6. Upload custom picture asset (1x1 transparent PNG base64) and verify it appears in listScenarioAssets
      let tinyPngB64 = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII="
      eUpl <- uploadScenarioAsset scDir "picture" "9999.png" tinyPngB64 Nothing
      case eUpl of
        Left err -> expectationFailure ("uploadScenarioAsset failed: " ++ show err)
        Right u  -> lookupStr "relPath" u `shouldBe` Just "pictures/9999.png"

      eAssets <- listScenarioAssets scDir
      case eAssets of
        Left err -> expectationFailure ("listScenarioAssets failed: " ++ show err)
        Right a -> case lookupVal "pictures" a of
          Just (Aeson.Array arr) ->
            any (\p -> lookupStr "slot" p == Just "9999") (toList arr) `shouldBe` True
          _ -> expectationFailure "Expected pictures array in listScenarioAssets"

      -- 7. Delete uploaded custom picture asset and verify it disappears
      eDelAsset <- deleteScenarioAsset scDir "picture" "9999" Nothing Nothing
      case eDelAsset of
        Left err -> expectationFailure ("deleteScenarioAsset failed: " ++ show err)
        Right d  -> lookupVal "deletedCount" d `shouldBe` Just (Aeson.toJSON (1 :: Int))

      eAssetsAfter <- listScenarioAssets scDir
      case eAssetsAfter of
        Left err -> expectationFailure ("listScenarioAssets after delete failed: " ++ show err)
        Right a -> case lookupVal "pictures" a of
          Just (Aeson.Array arr) ->
            any (\p -> lookupStr "slot" p == Just "9999") (toList arr) `shouldBe` False
          _ -> expectationFailure "Expected pictures array in listScenarioAssets"

  it "upserts & deletes events, updates event hooks, cleans hooks on delete, and enforces ETag conflicts" $
    withTmpRoot $ do
      miniCrypt <- resolveMiniCryptPath
      eCreated <- createScenarioFromTemplate tmpRoot "test_ev" (Just "TestEv") Nothing (Just miniCrypt)
      case eCreated of
        Left err -> expectationFailure ("createScenarioFromTemplate failed: " ++ show err)
        Right _  -> return ()

      let scDir = tmpRoot ++ "/test_ev"

      -- 1. Read events.json
      eEv0 <- getEventsData scDir
      rev0 <- case eEv0 of
        Left err -> expectationFailure ("getEventsData failed: " ++ show err) >> return ""
        Right ev0 -> do
          case lookupVal "events" ev0 of
            Just (Aeson.Array arr) -> length (toList arr) `shouldBe` 5
            _ -> expectationFailure "Expected 5 events in mini_crypt"
          return (maybe "" id (lookupStr "revision" ev0))

      -- 2. Upsert event #99 as AI
      let body99 = Aeson.object
            [ "kind" .= ("Message" :: String)
            , "text" .= Aeson.object ["en" .= ("Hello" :: String), "jp" .= ("こんにちは" :: String)]
            ]
      eUp <- upsertEventDef scDir 99 body99 (Just rev0) "ai" Nothing
      rev1 <- case eUp of
        Left err -> expectationFailure ("upsertEventDef failed: " ++ show err) >> return ""
        Right r -> do
          lookupVal "created" r `shouldBe` Just (Aeson.toJSON True)
          return (maybe "" id (lookupStr "revision" r))

      -- 3. Stale rev0 must conflict on setEventHooks
      let hookPatch = Aeson.object
            [ "eventMap" .=
                [ Aeson.object ["coord" .= ([0, 0, 0] :: [Int]), "eventId" .= (1 :: Int)]
                , Aeson.object ["coord" .= ([2, 1, 0] :: [Int]), "eventId" .= (99 :: Int)]
                ]
            ]
      eHookConf <- setEventHooks scDir hookPatch (Just rev0) "human" Nothing
      case eHookConf of
        Left ErrConflict{} -> return ()
        other -> expectationFailure ("Expected ErrConflict on setEventHooks, got: " ++ show other)

      -- 4. Update hooks with latest rev1
      eHookOk <- setEventHooks scDir hookPatch (Just rev1) "human" Nothing
      rev2 <- case eHookOk of
        Left err -> expectationFailure ("setEventHooks failed: " ++ show err) >> return ""
        Right r  -> return (maybe "" id (lookupStr "revision" r))

      -- 5. Delete event #99 with cleanHooks=True -> removes hook too!
      eDel <- deleteEventDef scDir 99 True (Just rev2) "human" Nothing
      case eDel of
        Left err -> expectationFailure ("deleteEventDef failed: " ++ show err)
        Right r  -> lookupVal "removedHooks" r `shouldBe` Just (Aeson.toJSON (1 :: Int))

  it "renders authentic CUI ASCII preview respecting light/lomilwa and secret doors" $
    withTmpRoot $ do
      miniCrypt <- resolveMiniCryptPath
      eCreated <- createScenarioFromTemplate tmpRoot "test_cui" (Just "TestCui") Nothing (Just miniCrypt)
      case eCreated of
        Left err -> expectationFailure ("createScenarioFromTemplate failed: " ++ show err)
        Right _  -> return ()

      let scDir = tmpRoot ++ "/test_cui"
      -- Add a secret door directly in front (North) of (0,0)
      _ <- patchMazeFloor scDir "mazes/b1f.json" Nothing "ai" "Add secret door" $ Aeson.object
        [ "setEdges" .= [Aeson.object ["x" .= (0 :: Int), "y" .= (0 :: Int), "dir" .= ("N" :: String), "face" .= ("SecretDoor" :: String)]] ]

      eOff <- renderMazeCuiPreview scDir "mazes/b1f.json" 0 0 "N" False False Map.empty "JPN"
      eMil <- renderMazeCuiPreview scDir "mazes/b1f.json" 0 0 "N" True  False Map.empty "JPN"
      eLom <- renderMazeCuiPreview scDir "mazes/b1f.json" 0 0 "N" True  True  Map.empty "JPN"
      case (eOff, eMil, eLom) of
        (Right rOff, Right rMil, Right rLom) -> do
          let aOff = maybe "" id (lookupStr "ascii" rOff)
              aMil = maybe "" id (lookupStr "ascii" rMil)
              aLom = maybe "" id (lookupStr "ascii" rLom)
          length aOff `shouldSatisfy` (> 100)
          -- With Lomilwa, secret door renders as Door (different from Wall in Milwa/Off!)
          aLom `shouldNotBe` aMil
        other -> expectationFailure ("renderMazeCuiPreview failed: " ++ show other)

  it "parses AI assistant JSON plans and applies multi-file edit operations with undoable AI history" $
    withTmpRoot $ do
      -- 1. Pure parser test (including markdown fenced JSON)
      let rawJson = "```json\n{\"reply\":\"修正しました\",\"operations\":[{\"op\":\"patch_maze_floor\",\"file\":\"mazes/b1f.json\",\"patch\":{\"setNotices\":[{\"x\":1,\"y\":0,\"notices\":[\"Dark\"]}]}}]}\n```"
          (replyTxt, parsedOps) = parseAiAssistantReply rawJson
      replyTxt `shouldBe` "修正しました"
      length parsedOps `shouldBe` 1

      -- 2. Apply operations end-to-end on temp scenario
      miniCrypt <- resolveMiniCryptPath
      eCreated <- createScenarioFromTemplate tmpRoot "test_ai_ops" (Just "TestAiOps") Nothing (Just miniCrypt)
      case eCreated of
        Left err -> expectationFailure ("createScenarioFromTemplate failed: " ++ show err)
        Right _  -> return ()

      let scDir = tmpRoot ++ "/test_ai_ops"
          ops = parsedOps ++
            [ Aeson.object
                [ "op"      .= ("upsert_event" :: String)
                , "id"      .= (77 :: Int)
                , "summary" .= ("AI add greeting event" :: String)
                , "body"    .= Aeson.object
                    [ "kind" .= ("Message" :: String)
                    , "text" .= Aeson.object ["en" .= ("Hi" :: String), "jp" .= ("やあ" :: String)]
                    ]
                ]
            , Aeson.object
                [ "op"       .= ("patch_db_entity" :: String)
                , "category" .= ("enemies" :: String)
                , "all"      .= True
                , "summary"  .= ("Set friendlyProb to 25% on all enemies" :: String)
                , "patch"    .= Aeson.object ["friendlyProb" .= (25 :: Int)]
                ]
            , Aeson.object
                [ "op"      .= ("patch_scenario_meta" :: String)
                , "summary" .= ("Set changeAlignmentProb to 20" :: String)
                , "patch"   .= Aeson.object ["formulas" .= Aeson.object ["changeAlignmentProb" .= ("20" :: String)]]
                ]
            ]
      eApp <- applyAiOperations scDir ops
      case eApp of
        Left err -> expectationFailure ("applyAiOperations failed: " ++ show err)
        Right r  -> do
          lookupVal "ok" r `shouldBe` Just (Aeson.toJSON True)
          lookupVal "appliedCount" r `shouldBe` Just (Aeson.toJSON (4 :: Int))
          lookupVal "failedCount" r `shouldBe` Just (Aeson.toJSON (0 :: Int))

      -- Verify friendlyProb was patched on enemies without erasing their names!
      eEn <- getDbCategory scDir "enemies"
      case eEn of
        Left err -> expectationFailure ("getDbCategory failed: " ++ show err)
        Right db -> case lookupVal "entries" db of
          Just (Aeson.Array arr) -> do
            let es = toList arr
            length es `shouldBe` 4
            all (\e -> lookupVal "friendlyProb" e == Just (Aeson.toJSON (25 :: Int))) es `shouldBe` True
            all (\e -> lookupVal "name" e /= Nothing) es `shouldBe` True
          _ -> expectationFailure "Expected enemies entries"

      -- Verify scenario.json kept initialCharacters while updating formulas.changeAlignmentProb!
      eMeta <- readScenarioJson scDir "scenario.json"
      case eMeta of
        Left err -> expectationFailure ("readScenarioJson failed: " ++ show err)
        Right m  -> case lookupVal "content" m of
          Just c -> do
            (lookupVal "formulas" c >>= lookupStr "changeAlignmentProb") `shouldBe` Just "20"
            (lookupVal "initialCharacters" c /= Nothing) `shouldBe` True
          _ -> expectationFailure "Expected scenario.json content"

      -- Verify edits appear in history with actor="ai"
      eHist <- listEditHistory scDir 10
      case eHist of
        Left err -> expectationFailure ("listEditHistory failed: " ++ show err)
        Right h  -> case lookupVal "entries" h of
          Just (Aeson.Array arr) -> do
            let xs = toList arr
            length xs `shouldSatisfy` (>= 4)
            all (\e -> lookupStr "actor" e == Just "ai") (take 4 xs) `shouldBe` True
          _ -> expectationFailure "Expected history entries array"
  where
    isPrefixOfStr pre s = take (length pre) s == pre
