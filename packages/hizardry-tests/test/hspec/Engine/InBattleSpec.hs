{-# LANGUAGE OverloadedStrings #-}
module Engine.InBattleSpec (spec) where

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
  )
import Engine.InBattle (distributeBattleExp, rollInitiative)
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

mkMember :: String -> Int -> [StatusError] -> Chara.Character
mkMember nm hpVal errs = Chara.Character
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
  , Chara.items        = []
  , Chara.equips       = []
  , Chara.spells       = []
  , Chara.marks        = 0
  , Chara.rips         = 0
  , Chara.titles       = []
  }

mkBattleWorld :: [(Int, Chara.Character)] -> World
mkBattleWorld members = World
  { randomGen       = mkStdGen 42
  , guideOn         = False
  , statusOn        = False
  , worldOption     = defaultWorldOption { language = ENG }
  , allCharacters   = Map.fromList [(CharacterID i, c) | (i, c) <- members]
  , party           = [CharacterID i | (i, _) <- members]
  , place           = InBattle (Position N 0 0 0) []
  , roomBattled     = []
  , partyLight      = 0
  , partyLight'     = 0
  , partyParamDelta = []
  , visitHistory    = Map.empty
  , inTavernMember  = []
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

expOf :: Int -> World -> Int
expOf i w = Chara.exp . fromJust $ Map.lookup (CharacterID i) (allCharacters w)

spec :: Spec
spec = describe "Engine.InBattle.distributeBattleExp" $ do
  it "divides experience equally when all party members survive" $ do
    let w0 = mkBattleWorld
          [ (1, mkMember "A" 20 [])
          , (2, mkMember "B" 20 [])
          , (3, mkMember "C" 20 [])
          , (4, mkMember "D" 20 [])
          ]
        (res, w1) = runGameState testScenario w0 (distributeBattleExp 1000)
    res `shouldBe` Right 250
    map (`expOf` w1) [1, 2, 3, 4] `shouldBe` [250, 250, 250, 250]

  it "divides experience only among survivors and awards 0 to Dead and Ash members" $ do
    let w0 = mkBattleWorld
          [ (1, mkMember "Alive1" 20 [])
          , (2, mkMember "Alive2" 15 [])
          , (3, mkMember "Dead1"  0  [Dead])
          , (4, mkMember "Ash1"   0  [Ash])
          ]
        (res, w1) = runGameState testScenario w0 (distributeBattleExp 1000)
    res `shouldBe` Right 500
    expOf 1 w1 `shouldBe` 500
    expOf 2 w1 `shouldBe` 500
    expOf 3 w1 `shouldBe` 0
    expOf 4 w1 `shouldBe` 0

  it "excludes Paralyzed and Stoned members while still awarding experience to Poisoned and Asleep survivors" $ do
    let w0 = mkBattleWorld
          [ (1, mkMember "Healthy"  20 [])
          , (2, mkMember "Poisoned" 10 [Poison 1])
          , (3, mkMember "Asleep"   10 [Sleep])
          , (4, mkMember "Paralyz"  20 [Paralysis])
          , (5, mkMember "Stoned"   20 [Stoned])
          ]
        (res, w1) = runGameState testScenario w0 (distributeBattleExp 900)
    res `shouldBe` Right 300
    expOf 1 w1 `shouldBe` 300
    expOf 2 w1 `shouldBe` 300
    expOf 3 w1 `shouldBe` 300
    expOf 4 w1 `shouldBe` 0
    expOf 5 w1 `shouldBe` 0

  it "returns 0 safely without dividing by zero when there are no survivors" $ do
    let w0 = mkBattleWorld
          [ (1, mkMember "Dead1" 0 [Dead])
          , (2, mkMember "Stoned1" 20 [Stoned])
          ]
        (res, w1) = runGameState testScenario w0 (distributeBattleExp 1000)
    res `shouldBe` Right 0
    expOf 1 w1 `shouldBe` 0
    expOf 2 w1 `shouldBe` 0

  describe "rollInitiative" $ do
    it "keeps default initiative within classic [2, 10] range and respects custom initiativeFormula" $ do
      let c = mkMember "Fast" 20 []
          w0 = mkBattleWorld [(1, c)]
          (defRes, _) = runGameState testScenario w0 (rollInitiative (Left c))
          customSc = testScenario
            { scenarioFormulas = defaultFormulas { initiativeFormula = parse' "20 - agi" } }
          (custRes, _) = runGameState customSc w0 (rollInitiative (Left c))
      case defRes of
        Right v -> v `shouldSatisfy` (\x -> x >= 2 && x <= 10)
        Left e  -> expectationFailure e
      custRes `shouldBe` Right 10
