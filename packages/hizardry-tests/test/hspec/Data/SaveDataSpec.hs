{-# LANGUAGE OverloadedStrings #-}
module Data.SaveDataSpec (spec) where

import PreludeL
import Control.Exception (bracket_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import qualified Data.Map as Map
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import Test.Hspec

import Data.PlayEvent (AiNpcResponse(..), Input(..))
import Data.Primitive
import Data.Maze
import qualified Data.Characters as Chara
import qualified Data.Items as Item
import qualified Data.Spells as Spell
import Data.World
import Data.SaveData
import Data.SaveSlot (appendRtsdInput, loadRtsdInputs, resetRtsdLog, rtsdMagic, rtsdPath)
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath)
import Data.ScenarioPack (defaultPackKey)
import Engine.GameAuto (Scenario(..))
import Engine.InCastle (inCastle)

sampleRace :: Chara.Race
sampleRace = Chara.Race
  { Chara.raceID       = "Human"
  , Chara.raceName     = EnJp "Human" "人間"
  , Chara.initialParam = Parameter 10 10 10 10 10 10
  , Chara.maxParam     = Parameter 18 18 18 18 18 18
  , Chara.initialBonus = read "1d6"
  }

sampleJob :: [Int] -> Chara.Job
sampleJob exps = Chara.Job
  { Chara.jobID                = "Fighter"
  , Chara.jobName              = EnJp "Fighter" "戦士"
  , Chara.enableAlignments     = [Chara.G, Chara.N, Chara.E]
  , Chara.enableBattleCommands = [Chara.Fight, Chara.Parry, Chara.Run]
  , Chara.inspectTrapAbility   = read "agi"
  , Chara.disarmTrapAbility    = read "agi"
  , Chara.needParameter        = Parameter 11 0 0 0 0 0
  , Chara.baseWeaponAttr       = Item.WeaponAttr [L1, L2] [] (read "1d4") [] [] [] (EnJp [] []) Item.ToSingle
  , Chara.fightTryCount        = read "1"
  , Chara.fightHitBonus        = read "2"
  , Chara.baseAC               = read "10"
  , Chara.identifyItemChance   = Nothing
  , Chara.lvupExps             = exps
  , Chara.hpFormula            = read "(lv)d10"
  , Chara.mpFormula            = ([], [])
  , Chara.learningSpells       = []
  }

sampleCtx :: [Int] -> SaveContext
sampleCtx exps = SaveContext
  { saveScenarioName    = "TestScenario"
  , saveScenarioVersion = [0, 1, 0, 0]
  , saveRaces           = [sampleRace]
  , saveJobs            = [sampleJob exps]
  , saveValidItemIds    = Set.fromList [ItemID 10, ItemID 13, ItemID 52]
  , saveValidSpellIds   = Set.fromList [SpellID 11, SpellID 112]
  }

sampleCharacter :: Chara.Job -> Chara.Character
sampleCharacter jb = Chara.Character
  { Chara.name         = "勇者アストリア"
  , Chara.race         = sampleRace
  , Chara.age          = 20
  , Chara.days         = 120
  , Chara.lv           = 5
  , Chara.exp          = 12345
  , Chara.gold         = 9876
  , Chara.job          = jb
  , Chara.alignment    = Chara.G
  , Chara.hp           = 42
  , Chara.maxhp        = 55
  , Chara.param        = Parameter 17 11 10 15 13 12
  , Chara.marks        = 34
  , Chara.rips         = 1
  , Chara.statusErrors = [Poison 2]
  , Chara.paramDelta   = [(TillPastTime 5, ParamChange emptyParam (-2) "MATU")]
  , Chara.items        = [ItemInf (ItemID 13) True, ItemInf (ItemID 52) False]
  , Chara.equips       = [ItemInf (ItemID 13) True]
  , Chara.spells       = [SpellID 11, SpellID 112]
  , Chara.mp           = ([3, 1, 0, 0, 0, 0, 0], [2, 0, 0, 0, 0, 0, 0])
  , Chara.maxmp        = ([5, 2, 0, 0, 0, 0, 0], [4, 0, 0, 0, 0, 0, 0])
  , Chara.titles       = ["Dawn Hero", "星鐘の解放者"]
  }

sampleWorld :: Chara.Job -> World
sampleWorld jb =
  let ch = sampleCharacter jb
      iw = InitWorld
        { initGuideOn         = True
        , initStatusOn        = False
        , initWorldOption     = defaultWorldOption { language = ENG, waitTimeInBattle = 250 }
        , initParty           = [CharacterID 1]
        , initPlace           = InEdgeOfTown
        , initRoomBattled     = [(-5, 9, 0)]
        , initPartyLight      = 12
        , initPartyLight'     = 0
        , initPartyParamDelta = [(OnlyInMaze, ParamChange emptyParam (-1) "Light")]
        , initInTavernMember  = []
        , initInMazeMember    = [(CharacterID 2, Position E 3 (-2) 1)]
        , initShopItems       = Map.fromList [(ItemID 10, 5), (ItemID 13, 2)]
        , initAllCharacters   = Map.fromList [(CharacterID 1, ch)]
        }
      w0 = initWorld iw 42 False
      wFlags = setEventFlag 1 2 . setEventFlag 15 1 . setEventFlag 500 7 $ w0
  in wFlags
    { visitHistory    = Map.fromList [((0, 0, 0), True), ((1, 2, 0), True)]
    , globalTime      = 999
    , itemCompendium  = Map.fromList [(ItemID 13, (True, 3)), (ItemID 52, (False, 1))]
    , enemyCompendium = Map.fromList [(EnemyID 201, (True, 2, 1))]
    }

spec :: Spec
spec = describe "Data.SaveData (JSON save format)" $ do
  it "round-trips a full World with UTF-8 names, sparse eventFlags, and compendiums" $ do
    let ctx = sampleCtx [1000, 2000]
        w0  = sampleWorld (sampleJob [1000, 2000])
        bs  = encodeWorldJson ctx 777 (Just "2026-12-26T10:00:00Z") w0
    -- Sparse eventFlags should keep payload tiny (nowhere near 200KB of zeros)
    LBS.length bs `shouldSatisfy` (< 4096)
    case decodeWorldJson ctx bs of
      Left err -> expectationFailure err
      Right (w1, seed) -> do
        seed `shouldBe` 777
        guideOn w1 `shouldBe` True
        statusOn w1 `shouldBe` False
        worldOption w1 `shouldBe` worldOption w0
        party w1 `shouldBe` [CharacterID 1]
        place w1 `shouldBe` InEdgeOfTown
        roomBattled w1 `shouldBe` [(-5, 9, 0)]
        partyLight w1 `shouldBe` 12
        inMazeMember w1 `shouldBe` [(CharacterID 2, Position E 3 (-2) 1)]
        visitHistory w1 `shouldBe` Map.fromList [((0, 0, 0), True), ((1, 2, 0), True)]
        shopItems w1 `shouldBe` Map.fromList [(ItemID 10, 5), (ItemID 13, 2)]
        globalTime w1 `shouldBe` 999
        itemCompendium w1 `shouldBe` Map.fromList [(ItemID 13, (True, 3)), (ItemID 52, (False, 1))]
        enemyCompendium w1 `shouldBe` Map.fromList [(EnemyID 201, (True, 2, 1))]
        getEventFlag 0 w1 `shouldBe` 0
        getEventFlag 1 w1 `shouldBe` 2
        getEventFlag 15 w1 `shouldBe` 1
        getEventFlag 500 w1 `shouldBe` 7
        getEventFlag 9999 w1 `shouldBe` 0
        Map.lookup (CharacterID 1) (allCharacters w1) `shouldBe` Map.lookup (CharacterID 1) (allCharacters w0)

  it "resolves Character Race/Job dynamically from current Scenario master data" $ do
    let oldCtx = sampleCtx [1000, 2000]
        newCtx = sampleCtx [5000, 9000]
        w0     = sampleWorld (sampleJob [1000, 2000])
        bs     = encodeWorldJson oldCtx 123 Nothing w0
    case decodeWorldJson newCtx bs of
      Left err -> expectationFailure err
      Right (w1, _) -> do
        let Just ch = Map.lookup (CharacterID 1) (allCharacters w1)
        Chara.lvupExps (Chara.job ch) `shouldBe` [5000, 9000]

  it "gracefully ignores missing optional fields, unknown extra fields, and removed item/spell IDs" $ do
    let ctx = sampleCtx [1000]
        minimalJson = LBS8.pack $ unlines
          [ "{"
          , "  \"schemaVersion\": 1,"
          , "  \"futureRootField\": \"ignored\","
          , "  \"world\": {"
          , "    \"randomSeed\": 55,"
          , "    \"worldOption\": { \"language\": \"ENG\", \"preferredUI\": \"gui3d\" },"
          , "    \"characters\": [{"
          , "      \"id\": 1, \"name\": \"MIN\", \"raceId\": \"Human\", \"jobId\": \"Fighter\","
          , "      \"items\": [{ \"itemId\": 13, \"identified\": true }, { \"itemId\": 9999, \"identified\": true }],"
          , "      \"equipIndices\": [0, 1],"
          , "      \"spells\": [11, 8888]"
          , "    }]"
          , "  }"
          , "}"
          ]
    case decodeWorldJson ctx minimalJson of
      Left err -> expectationFailure err
      Right (w1, seed) -> do
        seed `shouldBe` 55
        language (worldOption w1) `shouldBe` ENG
        waitTimeInBattle (worldOption w1) `shouldBe` waitTimeInBattle defaultWorldOption
        itemCompendium w1 `shouldBe` Map.empty
        enemyCompendium w1 `shouldBe` Map.empty
        let Just ch = Map.lookup (CharacterID 1) (allCharacters w1)
        Chara.items ch `shouldBe` [ItemInf (ItemID 13) True]
        Chara.equips ch `shouldBe` [ItemInf (ItemID 13) True]
        Chara.spells ch `shouldBe` [SpellID 11]

  it "rejects saves with a future unsupported schemaVersion" $ do
    let ctx = sampleCtx [1000]
        futureJson = LBS8.pack "{\"schemaVersion\": 99, \"world\": {}}"
    case decodeWorldJson ctx futureJson of
      Left err -> err `shouldContain` "newer than supported version"
      Right _  -> expectationFailure "Expected failure for schemaVersion 99"

  it "supports standalone Character JSON transfer round-trip" $ do
    let ctx = sampleCtx [1000]
        ch0 = sampleCharacter (sampleJob [1000])
        bs  = encodeCharacterJson (CharacterID 7) ch0
    case decodeCharacterJson ctx bs of
      Left err -> expectationFailure err
      Right (cid, ch1) -> do
        cid `shouldBe` CharacterID 7
        ch1 `shouldBe` ch0

  it "performs atomic JSON file save and reload without leaving .tmp files" $ do
    let ctx     = sampleCtx [1000]
        w0      = sampleWorld (sampleJob [1000])
        tmpJson = "world.json.spec.tmp"
    (_, savedSeed) <- saveWorldJson ctx w0 tmpJson
    tmpLeftover <- doesFileExist (tmpJson ++ ".tmp")
    tmpLeftover `shouldBe` False
    res <- loadWorldJson ctx tmpJson
    exists <- doesFileExist tmpJson
    if exists then removeFile tmpJson else return ()
    case res of
      Left err -> expectationFailure err
      Right (w1, loadedSeed) -> do
        loadedSeed `shouldBe` savedSeed
        party w1 `shouldBe` [CharacterID 1]
        getEventFlag 15 w1 `shouldBe` 1

  it "keeps eventFlags sparse in IntMap (including large indices and clearing to 0) and caps debugMessage" $ do
    let w0 = sampleWorld (sampleJob [1000])
        w1 = setEventFlag 15 0 (setEventFlag 250000 9 w0)
    getEventFlag 250000 w1 `shouldBe` 9
    getEventFlag 15 w1 `shouldBe` 0
    IntMap.member 15 (eventFlags w1) `shouldBe` False
    getEventFlag 1 w1 `shouldBe` 2
    -- debugMessage is bounded at maxDebugMessages with newest entry first
    let wLogged = foldl (\acc i -> appendDebugMessage ("msg-" ++ show i) acc) w0 [1 .. (maxDebugMessages + 50)]
    length (debugMessage wLogged) `shouldBe` maxDebugMessages
    head (debugMessage wLogged) `shouldBe` ("msg-" ++ show (maxDebugMessages + 50))

  it "encrypts JSON saves with HIZSAV1 when encKey is non-empty, detects tampering/wrong key, and reads legacy plain JSON" $ do
    let ctx    = sampleCtx [1000]
        w0     = sampleWorld (sampleJob [1000])
        jsonBs = encodeWorldJson ctx 321 (Just "2026-12-30T00:00:00Z") w0
        key    = "hizardry-secret-key"
        plainB = encodeSaveBytes "" 12345 jsonBs
        encB   = encodeSaveBytes key 12345 jsonBs
    -- Empty key -> plain UTF-8 JSON
    BS8.take 1 plainB `shouldBe` "{"
    -- Non-empty key -> HIZSAV1 header, plaintext hidden
    saveMagic `BS.isPrefixOf` encB `shouldBe` True
    BS.isInfixOf (BS8.pack "schemaVersion") encB `shouldBe` False
    -- Decrypt with right key round-trips losslessly
    case decodeSaveBytes key encB >>= decodeWorldJson ctx of
      Left err -> expectationFailure err
      Right (w1, sed) -> do
        sed `shouldBe` 321
        party w1 `shouldBe` [CharacterID 1]
    -- Wrong key or tampered byte fails integrity check
    case decodeSaveBytes "wrong-key" encB of
      Left err -> err `shouldContain` "integrity"
      Right _  -> expectationFailure "Expected failure on wrong key"
    let tampered = BS.init encB <> BS.singleton (BS.last encB + 1)
    case decodeSaveBytes key tampered of
      Left err -> err `shouldContain` "integrity"
      Right _  -> expectationFailure "Expected failure on tampered save"
    -- Backward compatibility: scenario with encKey still loads legacy plain JSON saves!
    case decodeSaveBytes key plainB >>= decodeWorldJson ctx of
      Left err -> expectationFailure err
      Right (_, sed) -> sed `shouldBe` 321

  it "encrypts rtsd_<Scenario>.iks append-only logs with HIZRTS1 (UTF-8 safe) and reads legacy plain logs" $ do
    res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
    case res of
      Left err -> expectationFailure err
      Right ls -> do
        let sEnc   = (loadedScenario ls) { encKey = "hizardry-secret-key" }
            tmpDir = "savedata_rtsd_enc_spec_tmp"
            appVer = [0, 1, 0, 0]
            cleanup = do
              ex <- doesDirectoryExist tmpDir
              if ex then removeDirectoryRecursive tmpDir else return ()
        bracket_ (createDirectoryIfMissing True tmpDir) cleanup $ do
          resetRtsdLog tmpDir appVer sEnc 777
          let inps =
                [ Key "w"
                , Key "こんにちは"
                , AiReply (AiNpcResponse "ほう、若い冒険者じゃな。" Nothing "" False False)
                , Key "x"
                , Abort -- cancels Key "x"
                , Key "d"
                ]
          mapM_ (appendRtsdInput tmpDir sEnc) inps
          raw <- BS.readFile (rtsdPath tmpDir sEnc)
          rtsdMagic `BS.isPrefixOf` raw `shouldBe` True
          BS.isInfixOf (BS8.pack "AiReply") raw `shouldBe` False
          -- Decrypt and verify exact input sequence (with Abort collapsed!)
          mLoaded <- loadRtsdInputs tmpDir appVer sEnc 777
          mLoaded `shouldBe` Just
            [ Key "w"
            , Key "こんにちは"
            , AiReply (AiNpcResponse "ほう、若い冒険者じゃな。" Nothing "" False False)
            , Key "d"
            ]
          -- Wrong key fails cleanly
          mWrong <- loadRtsdInputs tmpDir appVer (sEnc { encKey = "bad-key" }) 777
          mWrong `shouldBe` Nothing
          -- Backward compatibility: legacy plain-text rtsd file still loads even when encKey is set!
          let sPlain = sEnc { encKey = "" }
          resetRtsdLog tmpDir appVer sPlain 888
          appendRtsdInput tmpDir sPlain (Key "w")
          appendRtsdInput tmpDir sPlain (Key "a")
          mLegacy <- loadRtsdInputs tmpDir appVer sEnc 888
          mLegacy `shouldBe` Just [Key "w", Key "a"]
