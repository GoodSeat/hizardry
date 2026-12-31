{-# LANGUAGE OverloadedStrings #-}
module Engine.InCastleSpec (spec) where

import Prelude
import Test.Hspec
import qualified Data.Map as Map
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromJust)
import Data.String (IsString(..))
import System.Random (mkStdGen)

import Engine.GameAuto
  ( Scenario(..)
  , ScenarioFormulas(..)
  , ScenarioOption(..)
  , InitScenario(..)
  , initScenario
  , GameMachine
  , Event(None)
  , defaultFormulas
  , defaultCapabilities
  , defaultTownNames
  , defaultScenarioPictures
  , runGameState
  , stepGame
  )
import Engine.InCastle (tryCureCharacter, templeCureFee, toSellGreet)
import Data.World
import Data.Primitive
import Data.Formula (parse')
import qualified Data.Characters as Chara
import qualified Data.Items as Item

testRace :: Chara.Race
testRace = Chara.Race
  { Chara.raceID       = "Human"
  , Chara.raceName     = fromString "Human"
  , Chara.initialParam = Parameter 8 8 8 8 8 8
  , Chara.maxParam     = Parameter 18 18 18 18 18 18
  , Chara.initialBonus = parse' "6"
  }

testJob :: Chara.Job
testJob = Chara.Job
  { Chara.jobID                = "Fighter"
  , Chara.jobName              = fromString "Fighter"
  , Chara.enableAlignments     = [Chara.G, Chara.N, Chara.E]
  , Chara.enableBattleCommands = [Chara.Fight, Chara.Parry, Chara.UseItem, Chara.Run]
  , Chara.inspectTrapAbility   = parse' "0"
  , Chara.disarmTrapAbility    = parse' "0"
  , Chara.needParameter        = Parameter 11 0 0 0 0 0
  , Chara.baseWeaponAttr       = Item.WeaponAttr
      { Item.targetF         = []
      , Item.targetB         = []
      , Item.damage          = parse' "1d4"
      , Item.doubleLabels    = []
      , Item.attrLabels      = []
      , Item.addStatusErrors = []
      , Item.attackMessages  = EnJp [] []
      , Item.targetRange     = Item.ToSingle
      }
  , Chara.fightTryCount        = parse' "1"
  , Chara.fightHitBonus        = parse' "2"
  , Chara.baseAC               = parse' "10"
  , Chara.identifyItemChance   = Nothing
  , Chara.lvupExps             = [1000]
  , Chara.hpFormula            = parse' "1d8"
  , Chara.mpFormula            = ([], [])
  , Chara.learningSpells       = []
  }

mockGameMachine :: GameMachine
mockGameMachine = pure None

testScenario :: Scenario
testScenario = initScenario InitScenario
  { initScenarioName        = "TestScenario"
  , initScenarioVersion     = [1, 0, 0, 0]
  , initScenarioOption      = ScenarioOption [] [] True True defaultCapabilities defaultTownNames defaultScenarioPictures
  , initEnteringMazeMessage = ""
  , initRaces               = [testRace]
  , initJobs                = [testJob]
  , initMazes               = []
  , initEncountMap          = Map.empty
  , initRoomBattleMap       = Map.empty
  , initRoomDefine          = []
  , initEventMap            = Map.empty
  , initEventMapDir         = Map.empty
  , initEventInspect        = Map.empty
  , initCastleReturnEvent   = Nothing
  , initMazeEvents          = Map.empty
  , initEnemies             = Map.empty
  , initSpells              = Map.empty
  , initItems               = Map.empty
  , initScenarioFormulas    = defaultFormulas
  , initEncKey              = ""
  } mockGameMachine

mkChara :: String -> Int -> Int -> Int -> [StatusError] -> Chara.Character
mkChara nm ageVal vitVal hpVal errs = Chara.Character
  { Chara.name         = nm
  , Chara.race         = testRace
  , Chara.job          = testJob
  , Chara.age          = ageVal
  , Chara.days         = 0
  , Chara.alignment    = Chara.G
  , Chara.param        = Parameter 10 10 10 vitVal 10 10
  , Chara.lv           = 3
  , Chara.exp          = 3000
  , Chara.gold         = 10000
  , Chara.hp           = hpVal
  , Chara.maxhp        = 30
  , Chara.statusErrors = errs
  , Chara.mp           = ([0,0,0,0,0,0,0], [0,0,0,0,0,0,0])
  , Chara.maxmp        = ([0,0,0,0,0,0,0], [0,0,0,0,0,0,0])
  , Chara.paramDelta   = []
  , Chara.items        = []
  , Chara.equips       = []
  , Chara.spells       = []
  , Chara.marks        = 0
  , Chara.rips         = 0
  , Chara.titles       = []
  }

mkWorld :: Chara.Character -> Chara.Character -> World
mkWorld payer target = World
  { randomGen       = mkStdGen 12345
  , guideOn         = False
  , statusOn        = False
  , worldOption     = defaultWorldOption { language = ENG }
  , allCharacters   = Map.fromList [(CharacterID 1, payer), (CharacterID 2, target)]
  , party           = [CharacterID 1]
  , place           = Temple
  , roomBattled     = []
  , partyLight      = 0
  , partyLight'     = 0
  , partyParamDelta = []
  , visitHistory    = Map.empty
  , inTavernMember  = [CharacterID 2]
  , inMazeMember    = []
  , shopItems       = Map.empty
  , eventFlags      = IntMap.empty
  , npcMemories     = Map.empty
  , debugMode       = False
  , debugMessage    = []
  , globalTime      = 0
  , itemCompendium  = Map.empty
  , enemyCompendium = Map.empty
  , backUpSlotInfo  = []
  }

spec :: Spec
spec = describe "Engine.InCastle.tryCureCharacter" $ do
  it "uses the target's VIT and age (not the payer's) to succeed resurrecting a Dead character" $ do
    -- Payer: age=90, vit=1 => 60 - 90 + 3 = -27% (always fails if payer were used)
    -- Target: age=18, vit=20 => 60 - 18 + 60 = 102% (always succeeds when target is used)
    let payer  = mkChara "OldPayer" 90 1 30 []
        target = mkChara "YoungTarget" 18 20 0 [Dead]
        w0     = mkWorld payer target
        (_, w1, _) = stepGame testScenario w0 (tryCureCharacter (CharacterID 1) (CharacterID 2))
        targetAfter = fromJust $ Map.lookup (CharacterID 2) (allCharacters w1)
    Chara.statusErrors targetAfter `shouldBe` []
    Chara.hp targetAfter `shouldBe` Chara.maxhp target
    Chara.age targetAfter `shouldBe` 19

  it "uses the target's VIT and age (not the payer's) when failing to resurrect a Dead character into Ash" $ do
    -- Payer: age=18, vit=20 => 60 - 18 + 60 = 102% (always succeeds if payer were used)
    -- Target: age=90, vit=1 => 60 - 90 + 3 = -27% (always fails when target is used)
    let payer  = mkChara "YoungPayer" 18 20 30 []
        target = mkChara "OldTarget" 90 1 0 [Dead]
        w0     = mkWorld payer target
        (_, w1, _) = stepGame testScenario w0 (tryCureCharacter (CharacterID 1) (CharacterID 2))
        targetAfter = fromJust $ Map.lookup (CharacterID 2) (allCharacters w1)
    Chara.statusErrors targetAfter `shouldBe` [Ash]
    Chara.hp targetAfter `shouldBe` 0

  it "uses the target's VIT and age when resurrecting an Ash character (succeed and fail -> Lost)" $ do
    -- Succeed: Ash formula is 50 - age + 3*vit; Target age=18, vit=25 => 107%
    let oldPayer   = mkChara "OldPayer" 90 1 30 []
        toughAsh   = mkChara "ToughAsh" 18 25 0 [Ash]
        (_, wOk, _) = stepGame testScenario (mkWorld oldPayer toughAsh) (tryCureCharacter (CharacterID 1) (CharacterID 2))
        ashOkAfter  = fromJust $ Map.lookup (CharacterID 2) (allCharacters wOk)
    Chara.statusErrors ashOkAfter `shouldBe` []
    Chara.hp ashOkAfter `shouldBe` Chara.maxhp toughAsh

    -- Fail: Payer age=18, vit=25 => 107%, Target age=90, vit=1 => -37% -> Lost & removed from tavern
    let youngPayer = mkChara "YoungPayer" 18 25 30 []
        frailAsh   = mkChara "FrailAsh" 90 1 0 [Ash]
        (_, wLost, _) = stepGame testScenario (mkWorld youngPayer frailAsh) (tryCureCharacter (CharacterID 1) (CharacterID 2))
        ashLostAfter  = fromJust $ Map.lookup (CharacterID 2) (allCharacters wLost)
    Chara.statusErrors ashLostAfter `shouldBe` [Lost]
    inTavernMember wLost `shouldNotContain` [CharacterID 2]

  it "honors custom ScenarioFormulas for temple resurrection probability and cure fees" $ do
    let payer  = mkChara "Payer" 20 10 30 []
        target = mkChara "OldTarget" 90 1 0 [Dead]
        -- Default formula would give 60 - 90 + 3 = -27% (fail), but custom formula sets 100% and 777 * lv fee
        customSc = testScenario
          { scenarioFormulas = defaultFormulas
              { templeResurrectDeadProb = parse' "100"
              , templeFeeDead = parse' "777 * lv"
              }
          }
        w0 = mkWorld payer target
        (feeRes, _) = runGameState customSc w0 (templeCureFee target)
        (_, w1, _)  = stepGame customSc w0 (tryCureCharacter (CharacterID 1) (CharacterID 2))
        targetAfter = fromJust $ Map.lookup (CharacterID 2) (allCharacters w1)
    feeRes `shouldBe` Right (777 * 3)
    Chara.statusErrors targetAfter `shouldBe` []
    Chara.hp targetAfter `shouldBe` Chara.maxhp target

  describe "Engine.InCastle.toSellGreet" $ do
    it "marks equipped items with '*', identified unequippable items with '#', and leaves others unmarked" $ do
      let mkItem nm unidNm itype enEq val = Item.Define
            { Item.name             = EnJp nm nm
            , Item.nameUndetermined = EnJp unidNm unidNm
            , Item.itemType         = itype
            , Item.usingEffect      = Nothing
            , Item.spEffect         = Nothing
            , Item.attributes       = []
            , Item.equipType        = Nothing
            , Item.valueInShop      = val
            , Item.enableToEquip    = enEq
            , Item.enableToUse      = Item.All
            , Item.itemLv           = 1
            , Item.itemInformation  = (EnJp "" "", Single (PictureID 1))
            }
          swordDef = mkItem "LONG SWORD" "?SWORD" Item.Equip (Item.Only ["Fighter"]) 100
          staffDef = mkItem "MAGE STAFF" "?STAFF" Item.Equip (Item.Only ["Mage"])    200
          herbDef  = mkItem "HERB"       "?HERB"  Item.Misc  Item.All               40
          scWithItems = testScenario
            { Engine.GameAuto.items = Map.fromList
                [ (ItemID 1, swordDef)
                , (ItemID 2, staffDef)
                , (ItemID 3, herbDef)
                ]
            }
          seller = (mkChara "Fighter1" 20 12 30 [])
            { Chara.items =
                [ ItemInf (ItemID 1) True   -- A: equipped sword -> '*'
                , ItemInf (ItemID 1) True   -- B: duplicate unequipped sword -> ' '
                , ItemInf (ItemID 2) True   -- C: identified Mage-only staff -> '#'
                , ItemInf (ItemID 2) False  -- D: unidentified Mage-only staff -> ' ' (no spoiler!)
                , ItemInf (ItemID 3) True   -- E: Misc herb (not equippable) -> '#'
                ]
            , Chara.equips = [ItemInf (ItemID 1) True]
            }
          w0 = mkWorld seller (mkChara "Other" 20 10 30 [])
      case runGameState scWithItems w0 (toSellGreet (CharacterID 1)) of
        (Left errMsg, _) -> expectationFailure errMsg
        (Right txt, _)   -> do
          txt `shouldContain` "A)*LONG SWORD"
          txt `shouldContain` "B) LONG SWORD"
          txt `shouldContain` "C)#MAGE STAFF"
          txt `shouldContain` "D) ?STAFF"
          txt `shouldContain` "E)#HERB"
