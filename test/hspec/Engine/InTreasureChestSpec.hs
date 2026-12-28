{-# LANGUAGE OverloadedStrings #-}
module Engine.InTreasureChestSpec (spec) where

import Prelude
import Test.Hspec
import qualified Data.Map as Map
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromJust)
import Data.String (IsString(..))
import System.Random (mkStdGen)

import Engine.GameAuto
  ( Scenario(..)
  , ScenarioOption(..)
  , InitScenario(..)
  , initScenario
  , GameMachine
  , Event(None)
  , defaultFormulas
  , defaultCapabilities
  , runGameState
  )
import Engine.InTreasureChest (distributeTreasureGold, divideItems)
import Data.World
import Data.Primitive
import Data.Formula (parse')
import Data.Maze (Direction(..), Position(..))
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
      , Item.atackMessages   = EnJp [] []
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

testItem :: Item.Define
testItem = Item.Define
  { Item.name             = fromString "Short Sword"
  , Item.nameUndetermined = fromString "Sword?"
  , Item.itemType         = Item.Misc
  , Item.usingEffect      = Nothing
  , Item.spEffect         = Nothing
  , Item.attributes       = []
  , Item.equipType        = Nothing
  , Item.valueInShop      = 100
  , Item.enableToEquip    = Item.All
  , Item.enableToUse      = Item.All
  , Item.itemLv           = 1
  , Item.itemInformation  = (fromString "", Null)
  }

mockGameMachine :: GameMachine
mockGameMachine = pure None

testScenario :: Scenario
testScenario = initScenario InitScenario
  { initScenarioName        = "TestScenario"
  , initScenarioVersion     = [1, 0, 0, 0]
  , initScenarioOption      = ScenarioOption [] [] True True defaultCapabilities
  , initEnteringMazeMessage = ""
  , initRacies              = [testRace]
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
  , initItems               = Map.fromList [(ItemID 1, testItem)]
  , initScenarioFormulas    = defaultFormulas
  , initEncKey              = ""
  } mockGameMachine

mkMember :: String -> Int -> [StatusError] -> [ItemInf] -> Chara.Character
mkMember nm hpVal errs inv = Chara.Character
  { Chara.name         = nm
  , Chara.race         = testRace
  , Chara.job          = testJob
  , Chara.age          = 20
  , Chara.days         = 0
  , Chara.alignment    = Chara.G
  , Chara.param        = Parameter 10 10 10 10 10 10
  , Chara.lv           = 1
  , Chara.exp          = 0
  , Chara.gold         = 0
  , Chara.hp           = hpVal
  , Chara.maxhp        = 20
  , Chara.statusErrors = errs
  , Chara.mp           = ([0,0,0,0,0,0,0], [0,0,0,0,0,0,0])
  , Chara.maxmp        = ([0,0,0,0,0,0,0], [0,0,0,0,0,0,0])
  , Chara.paramDelta   = []
  , Chara.items        = inv
  , Chara.equips       = []
  , Chara.spells       = []
  , Chara.marks        = 0
  , Chara.rips         = 0
  , Chara.titles       = []
  }

mkChestWorld :: [(Int, Chara.Character)] -> World
mkChestWorld members = World
  { randomGen       = mkStdGen 42
  , guideOn         = False
  , statusOn        = False
  , worldOption     = defaultWorldOption { language = ENG }
  , allCharacters   = Map.fromList [(CharacterID i, c) | (i, c) <- members]
  , party           = [CharacterID i | (i, _) <- members]
  , place           = FindTreasureChest (Position N 0 0 0) False
  , roomBattled     = []
  , partyLight      = 0
  , partyLight'     = 0
  , partyParamDelta = []
  , visitHitory     = Map.empty
  , inTavernMember  = []
  , inMazeMember    = []
  , shopItems       = Map.empty
  , sceneTrans      = id
  , enemyTrans      = id
  , frameTrans      = id
  , eventFlags      = IntMap.empty
  , debugMode       = False
  , debugMessage    = []
  , globalTime      = 0
  , itemCompendium  = Map.empty
  , enemyCompendium = Map.empty
  , backUpSlotInfo  = []
  }

goldOf :: Int -> World -> Int
goldOf i w = Chara.gold . fromJust $ Map.lookup (CharacterID i) (allCharacters w)

itemsOf :: Int -> World -> [ItemInf]
itemsOf i w = Chara.items . fromJust $ Map.lookup (CharacterID i) (allCharacters w)

spec :: Spec
spec = describe "Engine.InTreasureChest" $ do
  describe "distributeTreasureGold" $ do
    it "divides gold only among survivors and excludes Dead, Ash, Paralyzed, and Stoned members" $ do
      let w0 = mkChestWorld
            [ (1, mkMember "Healthy"  20 []           [])
            , (2, mkMember "Poisoned" 10 [Poison 1]   [])
            , (3, mkMember "Dead1"    0  [Dead]       [])
            , (4, mkMember "Paralyz"  20 [Paralysis]  [])
            , (5, mkMember "Stoned"   20 [Stoned]     [])
            ]
          (res, w1) = runGameState testScenario w0 (distributeTreasureGold 600)
      res `shouldBe` Right 300
      goldOf 1 w1 `shouldBe` 300
      goldOf 2 w1 `shouldBe` 300
      goldOf 3 w1 `shouldBe` 0
      goldOf 4 w1 `shouldBe` 0
      goldOf 5 w1 `shouldBe` 0

    it "returns 0 safely without dividing by zero when there are no survivors" $ do
      let w0 = mkChestWorld
            [ (1, mkMember "Dead1"  0  [Dead]      [])
            , (2, mkMember "Ash1"   0  [Ash]       [])
            ]
          (res, w1) = runGameState testScenario w0 (distributeTreasureGold 600)
      res `shouldBe` Right 0
      goldOf 1 w1 `shouldBe` 0
      goldOf 2 w1 `shouldBe` 0

  describe "divideItems" $ do
    it "hands dropped items only to surviving members with free inventory slots" $ do
      let fullInv = replicate 10 (ItemInf (ItemID 1) True)
          w0 = mkChestWorld
            [ (1, mkMember "FullSurvivor" 20 []     fullInv)
            , (2, mkMember "DeadMember"   0  [Dead] [])
            , (3, mkMember "OpenSurvivor" 20 []     [])
            ]
          (res, w1) = runGameState testScenario w0 (divideItems [1])
      res `shouldBe` Right [EnJp "OpenSurvivor got Sword?." "OpenSurvivor は Sword? を手に入れた。"]
      itemsOf 2 w1 `shouldBe` []
      itemsOf 3 w1 `shouldBe` [ItemInf (ItemID 1) False]
