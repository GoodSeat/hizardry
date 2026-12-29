{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioLoaderSpec (spec) where

import PreludeL
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import Test.Hspec

import Data.Maybe (fromMaybe)
import Data.List (isInfixOf)
import Data.Formula (parse')
import Data.Primitive
import Data.Maze
import Data.World
import Data.Manifest
import Data.PlayEvent (Event(..), Display(..), Input(..))
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.GameEvent as GE
import qualified Data.Items as Item
import qualified Data.Spells as Spell
import Data.SaveSlot (ScenarioEntry(..), discoverScenarios)
import Data.ScenarioExporter (encodePrettyJson)
import Data.ScenarioPack
import Data.ScenarioLoader
import Data.SpellAliases (loadSpellAliasesFromDir, parseSpellAliasText, scenarioDirStem)
import Engine.GameAuto
import Engine.InCastle (inCastle)
import Engine.Utils (resolveSpellByNameWithPrefix, spellByName)
import MCP.Json (JValue (..), encodeJson)
import MCP.Resources (getPromptContent, mcpInstructions, promptDefinitions, readResourceContent, readResourceContentIO, resourceDefinitions)
import MCP.Serialize (serializeDatabase, serializeMazeInfo)
import MCP.ToolDefs (toolDefinitions)

spec :: Spec
spec = describe "Phase 3 External Scenario Loader & Encrypted .hizpack" $ do
  describe "HIZPACK1 encrypted archive codec" $ do
    it "encrypts plaintext secrets, round-trips UTF-8 files, and detects tampering or wrong key" $ do
      let files = Map.fromList
            [ ("scenario.json", T.pack "{\"secret\":\"TOMORROW_DAWN\"}")
            , ("mazes/b1f.json", T.pack "{\"jp\":\"試練の小霊廟\"}")
            ]
          blob = encodeHizpack "my-secret-key" 0x123456789abcdef0 files
      -- Magic header present & secret plaintext NOT visible in encrypted archive!
      BS.take 8 blob `shouldBe` BS8.pack "HIZPACK1"
      BS8.pack "TOMORROW_DAWN" `BS.isInfixOf` blob `shouldBe` False
      -- Valid key decrypts identically
      decodeHizpack "my-secret-key" blob `shouldBe` Right files
      -- Wrong key fails integrity MAC check
      case decodeHizpack "wrong-key" blob of
        Left err -> err `shouldContain` "integrity"
        Right _  -> expectationFailure "Expected failure for wrong key"
      -- 1-byte flip tampers MAC and fails cleanly
      let tampered = BS.take (BS.length blob - 1) blob <> BS.singleton (BS.last blob + 1)
      case decodeHizpack "my-secret-key" tampered of
        Left err -> err `shouldContain` "integrity"
        Right _  -> expectationFailure "Expected failure for tampered archive"

  describe "Loading scenarios/mini_crypt/ (plain directory & encrypted .hizpack)" $ do
    it "loads scenario metadata, capabilities, finite flag-patched B1F, and infinite B2F" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              iw = loadedInitWorld ls
              w0 = initWorld iw 42 False
          scenarioName s `shouldBe` "MiniCrypt"
          loadedWarnings ls `shouldBe` []
          let mfsMini = loadedMazeSummaries ls
          mfsMini `shouldSatisfy` all (\m -> mfsValidRoomBattles m == mfsRoomBattleCount m)
          mfsMini `shouldSatisfy` any (\m -> mfsZ m == 0 && mfsValidRoomBattles m == 1 && mfsRoomGroupCount m == 1)
          supportedUIModes (scenarioCapabilities (scenarioOption s)) `shouldBe` [UICui, UIGui2D, UIGui3D]
          Map.size (enemies s) `shouldBe` 4
          Map.size (initAllCharacters iw) `shouldBe` 3

          -- Verify dynamic flag_patches on B1F (1,1) N wall: Wall before evf.1=1, Door after!
          case runGameState s w0 (mazes s 0) of
            (Right (Just (_, Just _, mz0)), _) -> faceOf (mz0 (1, 1)) N `shouldBe` Wall
            _ -> expectationFailure "Unexpected B1F maze before flag"

          let wFlag1 = setEventFlag 1 1 w0
          case runGameState s wFlag1 (mazes s 0) of
            (Right (Just (_, Just _, mz1)), _) -> do
              faceOf (mz1 (1, 1)) N `shouldBe` Door
              faceOf (mz1 (1, 2)) S `shouldBe` Door
            _ -> expectationFailure "Unexpected B1F maze after flag"

          -- Verify infinite procedural B2F (size = Nothing, periodic pillars at multiples of 5, override at (5,5))
          case runGameState s w0 (mazes s 1) of
            (Right (Just (_, Nothing, mz2)), _) -> do
              let Grid _ nts10 = mz2 (10, -15)
                  Grid (fn5, _, _, _) nts5 = mz2 (5, 5)
                  Grid _ nts1 = mz2 (1, 2)
              nts10 `shouldBe` [Up]
              fn5   `shouldBe` Wall
              nts5  `shouldBe` [Down]
              nts1  `shouldBe` []
            _ -> expectationFailure "Unexpected infinite B2F maze"

          -- Verify theme & encounter zone resolution
          dtFogColor <$> resolveDungeonTheme (loadedAssetManifest ls) emptyAssetManifest 1 `shouldBe` Just "#e8eef5"
          encountMap s (1, 1, 0) `shouldBe` Just (4, [EnemyID 1])
          encountMap s (3, 3, 0) `shouldBe` Just (5, [EnemyID 1, EnemyID 2])

    it "packs scenarios/mini_crypt into an encrypted .hizpack and loads it identically" $ do
      let tmpPack = "mini_crypt.spec.hizpack"
      pkRes <- packDirectoryToHizpack defaultPackKey "scenarios/mini_crypt" tmpPack
      case pkRes of
        Left err -> expectationFailure err
        Right cnt -> cnt `shouldSatisfy` (>= 10)
      rawBlob <- BS.readFile tmpPack
      -- Plaintext Japanese title / spoiler text should NOT appear in .hizpack!
      BS8.pack "MiniCrypt" `BS.isInfixOf` rawBlob `shouldBe` False
      loadRes <- loadScenarioFromPath inCastle defaultPackKey tmpPack
      ex <- doesFileExist tmpPack
      if ex then removeFile tmpPack else return ()
      case loadRes of
        Left err -> expectationFailure err
        Right ls -> do
          scenarioName (loadedScenario ls) `shouldBe` "MiniCrypt"
          loadedWarnings ls `shouldBe` []
          Map.size (enemies (loadedScenario ls)) `shouldBe` 4

    it "round-trips binary assets (PNG/JPG) losslessly inside encrypted .hizpack via base64" $ do
      let sampleBytes = BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0xff, 0xfe, 0x42]
          encoded = encodeBase64 sampleBytes
      decodeBase64 encoded `shouldBe` Right sampleBytes
      let files = Map.fromList [("pictures/1306.png", T.pack ("__HIZ_B64__:" ++ encoded))]
          blob = encodeHizpack defaultPackKey 0x9988776655443322 files
          tmpPack = "binary_asset.spec.hizpack"
      BS.writeFile tmpPack blob
      stRes <- openHizpackStore defaultPackKey tmpPack
      ex <- doesFileExist tmpPack
      if ex then removeFile tmpPack else return ()
      case stRes of
        Left err -> expectationFailure err
        Right st -> do
          r <- packReadFile st "pictures/1306.png"
          r `shouldBe` Right sampleBytes

  describe "Phase 5 Externalized Scenario 1 (scenarios/echoes_of_the_endless/)" $ do
    it "loads all 7 floors, 115 enemies, B1F dynamic gates, B3F 50x30, and infinite B6F solid pillars" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/echoes_of_the_endless"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              iw = loadedInitWorld ls
              w0 = initWorld iw 7 False
          scenarioName s `shouldBe` "EchoesOfTheEndless"
          loadedWarnings ls `shouldBe` []
          let mfsEchoes = loadedMazeSummaries ls
          mfsEchoes `shouldSatisfy` all (\m -> mfsValidRoomBattles m == mfsRoomBattleCount m)
          -- Every finite floor (B1F-B5F, B7F -> z in [0,1,2,3,4,6]) has valid enclosed room battles
          mapM_ (\fz -> mfsEchoes `shouldSatisfy` any (\m -> mfsZ m == fz && mfsValidRoomBattles m > 0 && mfsRoomGroupCount m > 0)) [0, 1, 2, 3, 4, 6]
          supportedUIModes (scenarioCapabilities (scenarioOption s)) `shouldBe` [UICui, UIGui2D, UIGui3D]
          Map.size (enemies s) `shouldBe` 115
          Map.size (initAllCharacters iw) `shouldBe` 6

          -- B1F Gareth gate (14,15) N wall opens when evf.1 >= 1
          case runGameState s w0 (mazes s 0) of
            (Right (Just (_, Just ((-10, -2), (28, 22)), mz0)), _) ->
              faceOf (mz0 (14, 15)) N `shouldBe` Wall
            _ -> expectationFailure "Unexpected B1F maze"
          let wGareth = setEventFlag 1 1 w0
          case runGameState s wGareth (mazes s 0) of
            (Right (Just (_, _, mz1)), _) -> do
              faceOf (mz1 (14, 15)) N `shouldBe` Door
              faceOf (mz1 (14, 16)) S `shouldBe` Door
            _ -> expectationFailure "Unexpected B1F maze with evf.1=1"

          -- B3F Grand 50x30 maze bounds
          case runGameState s w0 (mazes s 2) of
            (Right (Just (_, Just ((-20, -15), (50, 30)), _)), _) -> return ()
            _ -> expectationFailure "Expected B3F 50x30 bounds"

          -- B6F Infinite Boundless Field of Memory (periodic solid Stone pillars + landmarks)
          case runGameState s w0 (mazes s 5) of
            (Right (Just (_, Nothing, mz6)), _) -> do
              let Grid _ ntsPillar = mz6 (5, 5)
                  Grid _ ntsOrigin = mz6 (0, 0)
                  Grid _ ntsGate   = mz6 (12, -7)
              ntsPillar `shouldBe` [Stone]
              ntsOrigin `shouldBe` [Up]
              ntsGate   `shouldBe` [Down]
            _ -> expectationFailure "Unexpected infinite B6F maze"

          -- B6F ethereal mist theme
          dtFogColor <$> resolveDungeonTheme (loadedAssetManifest ls) emptyAssetManifest 5
            `shouldBe` Just "#dde5ef"

          -- Castle return ending hook present and triggers cleanly on Item 227 / 228
          castleReturnEvent s `shouldBe` Just (GameEventID 101100)
          let evMsg (General d) = fromMaybe "" (messageBox d)
              evMsg _           = ""
              stepUntilMsg sc w gm =
                let (ev, w1, nxt) = stepGame sc w gm
                in case ev of
                     SaveGame _ _ -> stepUntilMsg sc w1 (nxt Clock)
                     _            -> (ev, w1, nxt)
              c1 = initAllCharacters iw Map.! CharacterID 1
              withPartyItem iid wBase =
                let cur = allCharacters wBase Map.! CharacterID 1
                in wBase
                  { party = [CharacterID 1]
                  , allCharacters = Map.insert (CharacterID 1)
                      (cur { Chara.items = Chara.items cur ++ [ItemInf (ItemID iid) True] })
                      (allCharacters wBase)
                  }
          -- Without clear item: lands directly on Castle menu without ending
          let (evPlain, _, _) = stepUntilMsg s (w0 { party = [CharacterID 1] }) inCastle
          evMsg evPlain `shouldContain` "ギルガメッシュ"
          -- With Dawn Crest (227): triggers Normal Ending ceremony, sets evf.40 = 1, bestows title
          let finishEnding sc w gm = go (0 :: Int) w gm
                where
                  go n wc g
                    | n > 30 = wc
                    | otherwise =
                        let (ev, w1, nxt) = stepUntilMsg sc wc g
                        in if "ギルガメッシュ" `elem` words (evMsg ev) || "ギルガメッシュの酒場" `T.isInfixOf` T.pack (evMsg ev)
                             then w1
                             else go (n + 1) w1 (nxt (Key " "))
          let (evNorm, wNorm0, _) = stepUntilMsg s (withPartyItem 227 w0) inCastle
          evMsg evNorm `shouldContain` "夜明けの証"
          getEventFlag 40 wNorm0 `shouldBe` 1
          let wNorm = finishEnding s (withPartyItem 227 w0) inCastle
          Chara.titles (allCharacters wNorm Map.! CharacterID 1) `shouldBe` ["夜明けの守護者"]
          -- With Astral Chime (228) even after evf.40=1: triggers True Ending, sets evf.40 = 2, bestows title
          let (evTrue, wTrue0, _) = stepUntilMsg s (withPartyItem 228 wNorm) inCastle
          evMsg evTrue `shouldContain` "星鐘の響き"
          getEventFlag 40 wTrue0 `shouldBe` 2
          let wTrue = finishEnding s (withPartyItem 228 wNorm) inCastle
          Chara.titles (allCharacters wTrue Map.! CharacterID 1) `shouldBe` ["夜明けの守護者", "星鐘の解放者"]
          -- Subsequent castle entry with evf.40=2: does NOT re-trigger ending
          let (evAfter, _, _) = stepUntilMsg s wTrue inCastle
          evMsg evAfter `shouldContain` "ギルガメッシュ"

    it "packs scenarios/echoes_of_the_endless into an encrypted .hizpack and reloads cleanly" $ do
      let tmpPack = "echoes.spec.hizpack"
      pkRes <- packDirectoryToHizpack defaultPackKey "scenarios/echoes_of_the_endless" tmpPack
      case pkRes of
        Left err -> expectationFailure err
        Right cnt -> cnt `shouldSatisfy` (>= 16)
      loadRes <- loadScenarioFromPath inCastle defaultPackKey tmpPack
      ex <- doesFileExist tmpPack
      if ex then removeFile tmpPack else return ()
      case loadRes of
        Left err -> expectationFailure err
        Right ls -> do
          scenarioName (loadedScenario ls) `shouldBe` "EchoesOfTheEndless"
          loadedWarnings ls `shouldBe` []
          Map.size (enemies (loadedScenario ls)) `shouldBe` 115

  describe "Enhanced Scenario Validator (formulas, spell constraints, all ID refs)" $ do
    it "accepts unified 'luk' variable and detects unknown variables (e.g. 'luc') and out-of-range evf in ScenarioFormulas" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s0 = loadedScenario ls
              iw = loadedInitWorld ls
              sGood = s0
                { scenarioFormulas = (scenarioFormulas s0)
                    { invokeTrapDisarmProb = parse' "max(5, 70 - agi * 2 - luk)"
                    }
                }
          validateScenarioData sGood iw `shouldBe` []
          let sBad = s0
                { scenarioFormulas = (scenarioFormulas s0)
                    { invokeTrapDisarmProb = parse' "max(5, 70 - agi * 2 - luc)"
                    , fleeSucceedProb = parse' "evf.100 * 10"
                    }
                }
              ws = validateScenarioData sBad iw
          ws `shouldSatisfy` any ("luc" `isInfixOf`)
          ws `shouldSatisfy` any ("evf.100" `isInfixOf`)

    it "detects invalid spell level, effect x target mismatches, InCamp incompatibility, and missing event ref" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s0 = loadedScenario ls
              iw = loadedInitWorld ls
              badSpells = Map.fromList
                [ (SpellID 901, Spell.Define "badDmgTgt" Spell.M 1 [] Spell.AllySingle (Spell.Damage (parse' "1d6")) [Spell.InBattle] (EnJp "" ""))
                , (SpellID 902, Spell.Define "badDmgCamp" Spell.M 8 [] Spell.OpponentSingle (Spell.Damage (parse' "1d6")) [Spell.InCamp] (EnJp "" ""))
                , (SpellID 903, Spell.Define "badCureTgt" Spell.P 1 [] Spell.OpponentGroup (Spell.Cure (parse' "1d6") []) [Spell.InBattle] (EnJp "" ""))
                , (SpellID 904, Spell.Define "badStatusTgt" Spell.M 1 [] Spell.AllyAll (Spell.AddStatusError [(Sleep, parse' "50", EnJp "" "")]) [Spell.InBattle] (EnJp "" ""))
                , (SpellID 905, Spell.Define "badTrapCamp" Spell.P 1 [] Spell.Party (Spell.IdentifyTrap (parse' "50")) [Spell.InCamp] (EnJp "" ""))
                , (SpellID 906, Spell.Define "badEvRef" Spell.M 1 [] Spell.Party (Spell.Event (GameEventID 99999)) [Spell.InBattle] (EnJp "" ""))
                ]
              sBad = s0 { Engine.GameAuto.spells = Map.union badSpells (Engine.GameAuto.spells s0) }
              ws = validateScenarioData sBad iw
          ws `shouldSatisfy` any (\w -> "901" `isInfixOf` w && "non-opponent" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "902" `isInfixOf` w && "invalid level" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "902" `isInfixOf` w && "InCamp" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "903" `isInfixOf` w && "opponent target" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "904" `isInfixOf` w && "non-opponent" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "905" `isInfixOf` w && "InCamp" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "906" `isInfixOf` w && "99999" `isInfixOf` w)

    it "detects broken ID references in enemies, items, and nested events" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s0 = loadedScenario ls
              iw = loadedInitWorld ls
              badEnemy = Enemy.emptyDefine
                { Enemy.actions = [Enemy.Spelling (parse' "9991")]
                , Enemy.dropItem = [(50, parse' "9992")]
                }
              badItem = Item.Define
                { Item.name = EnJp "Broken" "壊れた品"
                , Item.nameUndetermined = EnJp "?" "?"
                , Item.itemType = Item.Misc
                , Item.usingEffect = Just (Item.EqSpell (SpellID 9993), (10, Item.ChangeTo (ItemInf (ItemID 9994) True)))
                , Item.spEffect = Just (Item.Happens (GameEventID 9995), (100, Item.Lost))
                , Item.attributes = []
                , Item.equipType = Nothing
                , Item.valueInShop = 10
                , Item.enableToEquip = Item.Only ["NonExistentJob"]
                , Item.enableToUse = Item.All
                , Item.itemLv = 1
                , Item.itemInformation = (EnJp "" "", Null)
                }
              badEvent = GE.Switch
                [ ( GE.PartyHasItem (ItemID 9996) True
                  , GE.Events
                      [ GE.Reference (GameEventID 9997)
                      , GE.StartBattle (parse' "9998") GE.End GE.End
                      , GE.ChangeJob GE.Leader "GhostJob"
                      ]
                  )
                , ( GE.FormulaCheckLeader (parse' "typo_var * 100")
                  , GE.AsSpell (SpellID 9999)
                  )
                ]
              sBad = s0
                { enemies    = Map.insert (EnemyID 900) badEnemy (enemies s0)
                , Engine.GameAuto.items = Map.insert (ItemID 900) badItem (Engine.GameAuto.items s0)
                , mazeEvents = Map.insert (GameEventID 900) badEvent (mazeEvents s0)
                }
              ws = validateScenarioData sBad iw
          ws `shouldSatisfy` any ("9991" `isInfixOf`)
          ws `shouldSatisfy` any ("9992" `isInfixOf`)
          ws `shouldSatisfy` any ("9993" `isInfixOf`)
          ws `shouldSatisfy` any ("9994" `isInfixOf`)
          ws `shouldSatisfy` any ("9995" `isInfixOf`)
          ws `shouldSatisfy` any ("NonExistentJob" `isInfixOf`)
          ws `shouldSatisfy` any ("9996" `isInfixOf`)
          ws `shouldSatisfy` any ("9997" `isInfixOf`)
          ws `shouldSatisfy` any ("9998" `isInfixOf`)
          ws `shouldSatisfy` any ("GhostJob" `isInfixOf`)
          ws `shouldSatisfy` any ("typo_var" `isInfixOf`)
          ws `shouldSatisfy` any ("9999" `isInfixOf`)

    it "rejects malformed JSON formulas cleanly at load time and validates maze encounter EnemyIDs" $ do
      eStore <- openDirectoryStore "scenarios/mini_crypt"
      baseStore <- case eStore of
        Left err -> expectationFailure err >> error "unreachable"
        Right st -> return st
      -- 1) Malformed formula in enemies.json returns Left instead of crashing
      let badFormulaStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "enemies.json"
                  then return (Right (BS8.pack "[{\"id\":1,\"name\":{\"en\":\"Bug\",\"jp\":\"バグ\"},\"hpFormula\":\"3d8+\"}]"))
                  else packReadFile baseStore p
            }
      badRes <- loadScenarioFromStore inCastle badFormulaStore
      case badRes of
        Left err -> err `shouldContain` "Invalid formula"
        Right _  -> expectationFailure "Expected Left for malformed formula"

      -- 1b) Malformed ScenarioFormulas in scenario.json is rejected at load time (pre-parsed)
      let badScenarioFormulaStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "scenario.json"
                  then return (Right (BS8.pack "{\"id\":\"BadF\",\"formulas\":{\"invokeTrapInspectProb\":\"10 +\"}}"))
                  else packReadFile baseStore p
            }
      badSfRes <- loadScenarioFromStore inCastle badScenarioFormulaStore
      case badSfRes of
        Left err -> err `shouldContain` "Invalid formula"
        Right _  -> expectationFailure "Expected Left for malformed ScenarioFormulas"

      -- 2) Maze encounter referencing missing EnemyID produces a validation warning
      let badMazeStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "mazes/b2f.json"
                  then return (Right (BS8.pack "{\"z\":1,\"name\":{\"en\":\"B2F\",\"jp\":\"B2F\"},\"infinite\":true,\"encounters\":[{\"prob\":5,\"enemies\":[7777]}]}"))
                  else packReadFile baseStore p
            }
      mazeRes <- loadScenarioFromStore inCastle badMazeStore
      case mazeRes of
        Left err -> expectationFailure err
        Right ls -> loadedWarnings ls `shouldSatisfy` any ("7777" `isInfixOf`)

    it "loads custom temple/surprise/initiative formulas and innPlans from scenario.json and validates initiative vars" $ do
      eStore <- openDirectoryStore "scenarios/mini_crypt"
      baseStore <- case eStore of
        Left err -> expectationFailure err >> error "unreachable"
        Right st -> return st
      let customScenarioJson = TE.encodeUtf8 $ T.pack $
            "{\"id\":\"CustomRules\","
            ++ "\"formulas\":{\"templeResurrectDeadProb\":\"50+3*vit\",\"hideSucceedProb\":\"40+agi*2\",\"initiativeFormula\":\"20-agi\"},"
            ++ "\"innPlans\":[{\"key\":\"a\",\"name\":{\"en\":\"Campfire\",\"jp\":\"焚き火\"},\"healPerWeek\":5,\"costPerWeek\":0,\"daysPerTick\":1}]}"
          customStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "scenario.json"
                  then return (Right customScenarioJson)
                  else packReadFile baseStore p
            }
      res <- loadScenarioFromStore inCastle customStore
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let sf = scenarioFormulas (loadedScenario ls)
          show (templeResurrectDeadProb sf) `shouldBe` "(50+(3*vit))"
          show (hideSucceedProb sf) `shouldBe` "(40+(agi*2))"
          length (innPlans sf) `shouldBe` 1
          innPlanHealPerWeek (head (innPlans sf)) `shouldBe` 5
          -- Validator rejects PC-only variable 'age' in initiativeFormula (which runs on enemies too)
          let sBadInit = (loadedScenario ls) { scenarioFormulas = sf { initiativeFormula = parse' "age + 1" } }
          validateScenarioData sBadInit (loadedInitWorld ls) `shouldSatisfy` any ("age" `isInfixOf`)

    it "loads custom townNames from scenario.json and renders them in Castle menu, falling back to generic defaults" $ do
      eStore <- openDirectoryStore "scenarios/mini_crypt"
      baseStore <- case eStore of
        Left err -> expectationFailure err >> error "unreachable"
        Right st -> return st
      -- Default mini_crypt omits townNames -> uses trademark-free engine defaults
      resDef <- loadScenarioFromStore inCastle baseStore
      case resDef of
        Left err -> expectationFailure err
        Right ls -> do
          let tn = scenarioTownNames (scenarioOption (loadedScenario ls))
          townTavern tn `shouldBe` EnJp "Guild Tavern" "冒険者の酒場"
          townTemple tn `shouldBe` EnJp "Temple" "寺院"
      -- Custom townNames override facility labels in scenario.json and Castle menu
      let customJson = TE.encodeUtf8 $ T.pack $
            "{\"id\":\"CustomTown\",\"townNames\":{\"tavern\":{\"en\":\"Rusty Flagon\",\"jp\":\"錆びたジョッキ亭\"},\"temple\":{\"en\":\"Sun Shrine\",\"jp\":\"太陽の聖堂\"}}}"
          customStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "scenario.json"
                  then return (Right customJson)
                  else packReadFile baseStore p
            }
      resCustom <- loadScenarioFromStore inCastle customStore
      case resCustom of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = initWorld (loadedInitWorld ls) 1 False
              stepUntilMsg w gm =
                let (ev, w1, nxt) = stepGame s w gm
                in case ev of
                     SaveGame _ _ -> stepUntilMsg w1 (nxt Clock)
                     General d    -> fromMaybe "" (messageBox d)
                     _            -> ""
              msg = stepUntilMsg w0 inCastle
          msg `shouldContain` "錆びたジョッキ亭"
          msg `shouldContain` "太陽の聖堂"
          -- Unspecified entries fall back to generic defaults
          msg `shouldContain` "商店"

  describe "Scenario discovery & pretty JSON export (P2-3)" $ do
    it "discovers scenarios/echoes_of_the_endless first with no duplicate built-in entry" $ do
      entries <- discoverScenarios "scenarios"
      map sePath entries `shouldSatisfy` (not . null)
      sePath (head entries) `shouldBe` defaultScenarioPath
      length (filter (\e -> sePath e == defaultScenarioPath) entries) `shouldBe` 1

    it "pretty-prints JSON with 2-space indentation, UTF-8 Japanese, and lossless round-trip" $ do
      let val = Aeson.object
            [ "title"   .= ("忘却の星鐘" :: T.Text)
            , "version" .= ([0, 1, 0, 0] :: [Int])
            , "nested"  .= Aeson.object ["a" .= True, "b" .= (42 :: Int)]
            ]
          encoded = encodePrettyJson val
          txt     = TE.decodeUtf8 (LBS.toStrict encoded)
      T.lines txt `shouldSatisfy` ((>= 6) . length)
      T.unpack txt `shouldContain` "忘却の星鐘"
      T.unpack txt `shouldContain` "[0, 1, 0, 0]"
      Aeson.decode encoded `shouldBe` Just val

  describe "Spell input alias table (Data.SpellAliases)" $ do
    it "parses Option B format (official = alias1, alias2) with BOM, comments, empty templates, and kana normalization" $ do
      let txt = "\xFEFF# comment\r\n// slash comment\r\n"
             ++ "heal = h, ヒール、かいふく\r\n"
             ++ "fire = f, ファイア\n"
             ++ "sleep = \n"
             ++ "malformed_line_without_equals\n"
          m = parseSpellAliasText txt
      Map.lookup "h" m `shouldBe` Just "heal"
      Map.lookup "ひーる" m `shouldBe` Just "heal"
      Map.lookup "かいふく" m `shouldBe` Just "heal"
      Map.lookup "f" m `shouldBe` Just "fire"
      Map.lookup "ふぁいあ" m `shouldBe` Just "fire"
      Map.size m `shouldBe` 5
      scenarioDirStem "scenarios/my_dungeon.hizpack" `shouldBe` "my_dungeon"
      scenarioDirStem "scenarios/mini_crypt/" `shouldBe` "mini_crypt"

    it "loads global aliases and overrides them with scenario-specific subfolder aliases" $ do
      let tmpRoot = "spell_aliases.spec.tmp"
      ex0 <- doesDirectoryExist tmpRoot
      if ex0 then removeDirectoryRecursive tmpRoot else return ()
      createDirectoryIfMissing True (tmpRoot ++ "/mini_crypt")
      BS.writeFile (tmpRoot ++ "/global.txt") $ TE.encodeUtf8 $ T.pack $
        "heal = alt_h, shared_key\nfire = alt_f\n"
      BS.writeFile (tmpRoot ++ "/mini_crypt/override.txt") $ TE.encodeUtf8 $ T.pack $
        "spark = shared_key, ｓｐ\n"
      m <- loadSpellAliasesFromDir tmpRoot "MiniCrypt" (Just "scenarios/mini_crypt")
      removeDirectoryRecursive tmpRoot
      Map.lookup "alt_h" m `shouldBe` Just "heal"
      Map.lookup "alt_f" m `shouldBe` Just "fire"
      Map.lookup "shared_key" m `shouldBe` Just "spark"

    it "resolves spells via official name first, then alias, including CursorMenu alphabetic prefix jump" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s0 = loadedScenario ls
              -- Official spell #111 in mini_crypt is "DIOS" (or whatever spell 111 is); add a synthetic "heal" spell
              healDef = Spell.Define "heal" Spell.P 1 [] Spell.AllySingle (Spell.Cure (parse' "1d8") []) [Spell.InBattle, Spell.InCamp] (EnJp "Heal" "回復")
              aliases = parseSpellAliasText "heal = remedy, れめでぃ, h\n"
              s1 = s0
                { Engine.GameAuto.spells = Map.insert (SpellID 999) healDef (Engine.GameAuto.spells s0)
                , spellAliases           = aliases
                }
              w0 = initWorld (loadedInitWorld ls) 1 False
          -- Direct official name
          fmap Spell.name <$> fst (runGameState s1 w0 (spellByName "heal")) `shouldBe` Right (Just "heal")
          -- Case-insensitive English alias
          fmap Spell.name <$> fst (runGameState s1 w0 (spellByName "REMEDY")) `shouldBe` Right (Just "heal")
          -- Katakana input matches hiragana-normalized alias
          fmap Spell.name <$> fst (runGameState s1 w0 (spellByName "レメディ")) `shouldBe` Right (Just "heal")
          -- CursorMenu alphabetic jump: press 'r' then type "emedy" -> resolves "remedy" -> "heal"
          fmap Spell.name <$> fst (runGameState s1 w0 (resolveSpellByNameWithPrefix "r" "emedy")) `shouldBe` Right (Just "heal")
          -- Unknown alias returns Nothing
          fmap Spell.name <$> fst (runGameState s1 w0 (spellByName "no_such_spell")) `shouldBe` Right Nothing

  describe "Maze rooms & roomBattle validator + floor summaries (Step A)" $ do
    it "parses rooms (explicit coords & rectangles) into roomDefine and validates door-adjacent vs dead roomBattles" $ do
      eStore <- openDirectoryStore "scenarios/mini_crypt"
      baseStore <- case eStore of
        Left err -> expectationFailure err >> error "unreachable"
        Right st -> return st
      -- Valid 3x3 enclosed room (x=1..2, y=1..2) with Door on S of (1,1) and E of (2,1), plus a dead roomBattle at (0,3)
      let testMazeJson = TE.encodeUtf8 $ T.pack $ unlines
            [ "{"
            , "  \"z\": 0,"
            , "  \"name\": {\"en\": \"Test B1F\", \"jp\": \"テストB1F\"},"
            , "  \"origin\": [0, 0],"
            , "  \"size\": [4, 4],"
            , "  \"lines\": ["
            , "    \"+--+--+--+--+\","
            , "    \"|           |\","
            , "    \"+  +--+--+  +\","
            , "    \"|  |     |  |\","
            , "    \"+  +  +  +  +\","
            , "    \"|  |     =  |\","
            , "    \"+  +++---+  +\","
            , "    \"|~          |\","
            , "    \"+--+--+--+--+\""
            , "  ],"
            , "  \"rooms\": ["
            , "    {\"x\": 1, \"y\": 1, \"w\": 2, \"h\": 2}"
            , "  ],"
            , "  \"roomBattles\": ["
            , "    {\"x\": 1, \"y\": 1, \"prob\": 75, \"enemies\": [1]},"
            , "    {\"x\": 2, \"y\": 1, \"prob\": 75, \"enemies\": [1]},"
            , "    {\"x\": 0, \"y\": 3, \"prob\": 75, \"enemies\": [1]}"
            , "  ]"
            , "}"
            ]
          customStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "mazes/b1f.json"
                  then return (Right testMazeJson)
                  else packReadFile baseStore p
            }
      res <- loadScenarioFromStore inCastle customStore
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          -- Rectangle room expands to all 4 tiles on z=0 in roomDefine
          roomDefine (loadedScenario ls) `shouldBe`
            [[(1, 1, 0), (2, 1, 0), (1, 2, 0), (2, 2, 0)]]
          -- (1,1) [Door on S] and (2,1) [Door on E] are valid; (0,3) has no door -> exactly 1 warning!
          length (loadedWarnings ls) `shouldBe` 1
          head (loadedWarnings ls) `shouldContain` "(0,3)"
          head (loadedWarnings ls) `shouldContain` "not adjacent to any enterable Door"
          -- Maze summary reports exact counts for z=0
          let mfs0 = head (loadedMazeSummaries ls)
          mfsZ mfs0 `shouldBe` 0
          mfsDoorCount mfs0 `shouldBe` 2
          -- On a 4x4 (16-tile) maze, both the 2x2 room (4 tiles) and the surrounding corridor (12 tiles) are <=25 tiles
          mfsEnclosedRooms mfs0 `shouldBe` 2
          mfsRoomBattleCount mfs0 `shouldBe` 3
          mfsValidRoomBattles mfs0 `shouldBe` 2
          mfsRoomGroupCount mfs0 `shouldBe` 1
          mfsUnreachableTiles mfs0 `shouldBe` 0

    it "detects malformed maze line dimensions and BFS-unreachable stairs, events, roomBattles, and sealed pockets" $ do
      eStore <- openDirectoryStore "scenarios/mini_crypt"
      baseStore <- case eStore of
        Left err -> expectationFailure err >> error "unreachable"
        Right st -> return st
      -- Sealed-off top-right pocket (2,2)-(3,3) with NO door, unreachable Down stairs at (3,3),
      -- and an extra truncated line length on row 0.
      let sealedMazeJson = TE.encodeUtf8 $ T.pack $ unlines
            [ "{"
            , "  \"z\": 0,"
            , "  \"name\": {\"en\": \"Sealed B1F\", \"jp\": \"封鎖B1F\"},"
            , "  \"origin\": [0, 0],"
            , "  \"size\": [4, 4],"
            , "  \"lines\": ["
            , "    \"+--+--+--+--\","
            , "    \"|     |    _|\","
            , "    \"+  +  +  +  +\","
            , "    \"|     |     |\","
            , "    \"+  +  +--+--+\","
            , "    \"|           |\","
            , "    \"+  +  +  +  +\","
            , "    \"|~          |\","
            , "    \"+--+--+--+--+\""
            , "  ],"
            , "  \"roomBattles\": ["
            , "    {\"x\": 2, \"y\": 2, \"prob\": 75, \"enemies\": [1]}"
            , "  ]"
            , "}"
            ]
          sealedStore = baseStore
            { packReadFile = \p ->
                if normalizeRelPath p == "mazes/b1f.json"
                  then return (Right sealedMazeJson)
                  else packReadFile baseStore p
            }
      res <- loadScenarioFromStore inCastle sealedStore
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let ws = loadedWarnings ls
          ws `shouldSatisfy` any (\w -> "line #0" `isInfixOf` w && "expected 13" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "Down stairs at (3,3)" `isInfixOf` w && "unreachable" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "roomBattle at (2,2)" `isInfixOf` w && "unreachable" `isInfixOf` w)
          ws `shouldSatisfy` any (\w -> "4 unreachable walkable tile(s)" `isInfixOf` w)
          mfsUnreachableTiles (head (loadedMazeSummaries ls)) `shouldBe` 4
      -- Disconnected pocket reachable via a MoveTo teleporter event has 0 unreachable warnings
      let teleMazeJson = TE.encodeUtf8 $ T.pack $ unlines
            [ "{"
            , "  \"z\": 0,"
            , "  \"name\": {\"en\": \"Tele B1F\", \"jp\": \"転移B1F\"},"
            , "  \"origin\": [0, 0],"
            , "  \"size\": [4, 4],"
            , "  \"lines\": ["
            , "    \"+--+--+--+--+\","
            , "    \"|     |     |\","
            , "    \"+  +  +  +  +\","
            , "    \"|     |     |\","
            , "    \"+  +  +--+--+\","
            , "    \"|           |\","
            , "    \"+  +  +  +  +\","
            , "    \"|~          |\","
            , "    \"+--+--+--+--+\""
            , "  ]"
            , "}"
            ]
          teleEventsJson = TE.encodeUtf8 $ T.pack $ unlines
            [ "{"
            , "  \"events\": ["
            , "    {\"id\": 1, \"body\": {\"kind\": \"MoveTo\", \"coord\": [2, 2, 0]}}"
            , "  ],"
            , "  \"eventMap\": ["
            , "    {\"coord\": [1, 1, 0], \"eventId\": 1}"
            , "  ]"
            , "}"
            ]
          teleStore = baseStore
            { packReadFile = \p -> case normalizeRelPath p of
                "mazes/b1f.json" -> return (Right teleMazeJson)
                "events.json"    -> return (Right teleEventsJson)
                _                -> packReadFile baseStore p
            }
      resTele <- loadScenarioFromStore inCastle teleStore
      case resTele of
        Left err -> expectationFailure err
        Right lsTele -> do
          loadedWarnings lsTele `shouldBe` []
          mfsUnreachableTiles (head (loadedMazeSummaries lsTele)) `shouldBe` 0

    it "exposes MCP authoring resources (dungeon-design & scenario-spec) and initialize instructions" $ do
      mcpInstructions `shouldContain` "hizardry://docs/dungeon-design"
      mcpInstructions `shouldContain` "validate_scenario"
      case readResourceContent "hizardry://docs/dungeon-design" of
        Just ("text/markdown", body) -> do
          body `shouldContain` "roomBattles"
          body `shouldContain` "B /= Passage"
        other -> expectationFailure ("Unexpected dungeon-design resource: " ++ show other)
      case readResourceContent "hizardry://docs/scenario-spec" of
        Just ("text/markdown", body) -> do
          body `shouldContain` "luk"
          body `shouldContain` "townNames"
        other -> expectationFailure ("Unexpected scenario-spec resource: " ++ show other)
      readResourceContent "hizardry://docs/nonexistent" `shouldBe` Nothing
      show resourceDefinitions `shouldContain` "hizardry://docs/dungeon-design"
      show resourceDefinitions `shouldContain` "hizardry://docs/events-and-traps"
      show resourceDefinitions `shouldContain` "hizardry://examples/mini-crypt"
      case readResourceContent "hizardry://docs/events-and-traps" of
        Just ("text/markdown", body) -> do
          body `shouldContain` "FormulaCheckParty"
          body `shouldContain` "ChangeEventFlag"
          body `shouldContain` "PoisonNeedle"
        other -> expectationFailure ("Unexpected events-and-traps resource: " ++ show other)
      exRes <- readResourceContentIO "hizardry://examples/mini-crypt"
      case exRes of
        Just ("text/markdown", body) -> do
          body `shouldContain` "## `scenario.json`"
          body `shouldContain` "## `events.json`"
          body `shouldContain` "## `mazes/b1f.json`"
          body `shouldContain` "\"roomBattles\""
          body `shouldContain` "\"rooms\""
        other -> expectationFailure ("Unexpected mini-crypt example resource: " ++ show other)

    it "exposes MCP prompts (prompts/list & prompts/get) and tool annotations" $ do
      let pList = encodeJson promptDefinitions
          tList = encodeJson toolDefinitions
      pList `shouldContain` "create_scenario"
      pList `shouldContain` "design_maze_floor"
      pList `shouldContain` "playtest_scenario"
      case getPromptContent "create_scenario" (JObj [("scenarioName", JStr "test_crypt")]) of
        Just j -> do
          let s = encodeJson j
          s `shouldContain` "scenarios/test_crypt/"
          s `shouldContain` "validate_scenario"
        Nothing -> expectationFailure "Expected create_scenario prompt"
      getPromptContent "nonexistent_prompt" (JObj []) `shouldBe` Nothing
      tList `shouldContain` "\"annotations\":"
      tList `shouldContain` "\"readOnlyHint\":true"
      tList `shouldContain` "\"destructiveHint\":true"

    it "serializes rooms & roomBattled in get_maze_info and events & traps in inspect_database" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = (initWorld (loadedInitWorld ls) 1 False) { roomBattled = [(2, 2, 0)] }
              mazeJ = encodeJson (serializeMazeInfo s w0 (Just 0))
              evsJ  = encodeJson (serializeDatabase s w0 "events" Nothing)
              ev2J  = encodeJson (serializeDatabase s w0 "events" (Just 2))
              trpJ  = encodeJson (serializeDatabase s w0 "traps" Nothing)
              sumJ  = encodeJson (serializeDatabase s w0 "summary" Nothing)
          mazeJ `shouldContain` "\"rooms\":"
          mazeJ `shouldContain` "\"roomBattled\":[{\"x\":2,\"y\":2}]"
          evsJ  `shouldContain` "\"eventId\":2"
          evsJ  `shouldContain` "\"kind\":\"Switch\""
          ev2J  `shouldContain` "\"body\":"
          ev2J  `shouldContain` "ChangeEventFlag"
          trpJ  `shouldContain` "\"PoisonNeedle\""
          trpJ  `shouldContain` "\"Alarm\""
          sumJ  `shouldContain` "\"eventCount\":5"
          sumJ  `shouldContain` "\"roomGroupCount\":1"
