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
  , Event(..)
  , Display(..)
  , Input(..)
  , MenuOption(..)
  , defaultFormulas
  , defaultCapabilities
  , defaultTownNames
  , defaultScenarioPictures
  , runGameState
  , stepGame
  , battleCommand
  , spellCommand
  , message
  )
import Engine.CharacterAction (inputSpell)
import Engine.InTreasureChest
  ( TreasureCondition(..)
  , disarmTrap
  , distributeTreasureGold
  , divideItems
  , spellToTreasureChestBy
  )
import Data.World
import Data.Primitive
import Data.Formula (parse')
import Data.Maze (Direction(..), Position(..))
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Items as Item
import qualified Data.Spells as Spell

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
  , Chara.disarmTrapAbility    = parse' "100"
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
  , initSpells              = Map.fromList
      [ (SpellID 1, Spell.Define "HALITO" Spell.M 1 [] Spell.OpponentSingle (Spell.Damage (parse' "1d8")) [Spell.InBattle] (EnJp "Fireball" "火の玉"))
      , (SpellID 2, Spell.Define "KATINO" Spell.M 1 [] Spell.OpponentGroup  (Spell.AddStatusError [])      [Spell.InBattle] (EnJp "Sleep"    "眠り"))
      , (SpellID 3, Spell.Define "CALFO"  Spell.P 2 [] Spell.Party          (Spell.IdentifyTrap (parse' "100")) [Spell.InCamp] (EnJp "Identify trap" "罠識別"))
      , (SpellID 4, Spell.Define "DIOS"   Spell.P 1 [] Spell.AllySingle     (Spell.Cure (parse' "1d8") []) [Spell.InBattle, Spell.InCamp] (EnJp "Heal" "回復"))
      ]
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

  describe "CursorMenu paginated trap & hierarchical spell selection with direct-key typing" $ do
    let mkCursorWorld members =
          let w = mkChestWorld members
          in w { worldOption = (worldOption w) { preferredInput = CursorMenu } }
        conPoison = TreasureCondition
          { afterChest = pure None
          , dropGold   = 0
          , dropItems  = []
          , trap       = Enemy.PoisonNeedle
          , whenAlarm  = const (pure None)
          }
        evMsg (General d) = fromMaybe "" (messageBox d)
        evMsg _           = ""
        evCmd (General d) = fromMaybe "" (commandBox d)
        evCmd _           = ""
        evOpts (General d) = menuOptions d
        evOpts _           = []
        evNeedPhrase (General d) = needPhrase d
        evNeedPhrase _           = False
        evPrefill (General d) = phrasePrefill d
        evPrefill _           = Nothing
        fromMaybe def = maybe def id

    it "keeps classic direct text input for disarmTrap in DirectKey mode" $ do
      let w0 = mkChestWorld [(1, mkMember "Thief" 20 [] [])]
          (_, w1, nxt1) = stepGame testScenario w0 (disarmTrap conPoison (pure None))
          (evAsk, _, _) = stepGame testScenario w1 (nxt1 (Key "1"))
      evNeedPhrase evAsk `shouldBe` True
      evPrefill evAsk `shouldBe` Nothing

    it "shows paginated traps in CursorMenu mode, flips pages with 0/9, and disarms selected trap" $ do
      let w0 = mkCursorWorld [(1, mkMember "Thief" 20 [] [])]
          (_, w1, nxt1)   = stepGame testScenario w0 (disarmTrap conPoison (pure None))
          (evP1, w2, nxt2) = stepGame testScenario w1 (nxt1 (Key "1"))
      evNeedPhrase evP1 `shouldBe` False
      evMsg evP1 `shouldContain` "(1/2)"
      evMsg evP1 `shouldContain` "^1)Poison Needle"
      map optKey (evOpts evP1) `shouldBe` ["1", "2", "3", "4", "5", "6", "7", "8", "9", "0", "/", "-"]
      -- Flip to page 2 with '0'
      let (evP2, w3, nxt3) = stepGame testScenario w2 (nxt2 (Key "0"))
      evMsg evP2 `shouldContain` "(2/2)"
      evMsg evP2 `shouldContain` "^1)Alarm"
      evMsg evP2 `shouldContain` "^2)No traps"
      -- Flip back to page 1 with '9' and disarm Poison Needle ('1')
      let (_, w4, nxt4)   = stepGame testScenario w3 (nxt3 (Key "9"))
          (evOk, _, _)    = stepGame testScenario w4 (nxt4 (Key "1"))
      evMsg evOk `shouldContain` "Trap successfully disarmed!"

    it "jumps to prefilled direct trap input when pressing an alphabetic key in CursorMenu mode" $ do
      let w0 = mkCursorWorld [(1, mkMember "Thief" 20 [] [])]
          (_, w1, nxt1)     = stepGame testScenario w0 (disarmTrap conPoison (pure None))
          (_, w2, nxt2)     = stepGame testScenario w1 (nxt1 (Key "1"))
          -- Press 'p' directly on the trap menu -> enters phrase input with prefill "p"
          (evDir, w3, nxt3) = stepGame testScenario w2 (nxt2 (Key "p"))
      evNeedPhrase evDir `shouldBe` True
      evPrefill evDir `shouldBe` Just "p"
      -- Completing the remaining letters "oison needle" resolves via prefix fallback to Poison Needle!
      let (evOk, _, _) = stepGame testScenario w3 (nxt3 (Key "oison needle"))
      evMsg evOk `shouldContain` "Trap successfully disarmed!"

    it "lists IdentifyTrap spells in CursorMenu mode for chests and supports alphabetic jump" $ do
      let priest0 = (mkMember "Priest" 20 [] [])
            { Chara.spells = [SpellID 3, SpellID 4]
            , Chara.mp     = ([0,0,0,0,0,0,0], [2,2,0,0,0,0,0])
            , Chara.maxmp  = ([0,0,0,0,0,0,0], [2,2,0,0,0,0,0])
            }
          w0 = mkCursorWorld [(1, priest0)]
          (evMenu, w1, nxt1) = stepGame testScenario w0 (spellToTreasureChestBy F1 [] conPoison)
      evNeedPhrase evMenu `shouldBe` False
      evMsg evMenu `shouldContain` "^1)CALFO"
      -- Selecting '1' casts CALFO directly and identifies Poison Needle
      let (evCast, _, _) = stepGame testScenario w1 (nxt1 (Key "1"))
      evMsg evCast `shouldContain` "Poison Needle"
      -- Pressing 'c' jumps to direct input prefilled with "c", and "alfo" resolves to CALFO
      let (evDir, w2, nxt2) = stepGame testScenario w1 (nxt1 (Key "c"))
      evNeedPhrase evDir `shouldBe` True
      evPrefill evDir `shouldBe` Just "c"
      let (evCast2, _, _) = stepGame testScenario w2 (nxt2 (Key "alfo"))
      evMsg evCast2 `shouldContain` "Poison Needle"

    it "auto-skips Kind for single-school casters, shows Kind for dual-school casters, and jumps to direct spell input on letters" $ do
      let mage0 = (mkMember "Mage" 20 [] [])
            { Chara.spells = [SpellID 1, SpellID 2]
            , Chara.mp     = ([3,0,0,0,0,0,0], [0,0,0,0,0,0,0])
            , Chara.maxmp  = ([3,0,0,0,0,0,0], [0,0,0,0,0,0,0])
            }
          bishop0 = mage0
            { Chara.name   = "Bishop"
            , Chara.spells = [SpellID 1, SpellID 4]
            , Chara.mp     = ([3,0,0,0,0,0,0], [2,0,0,0,0,0,0])
            , Chara.maxmp  = ([3,0,0,0,0,0,0], [2,0,0,0,0,0,0])
            }
          doneWith nm _ = pure (message ("CAST:" ++ nm))
          wMage = (mkCursorWorld [(1, mage0)]) { place = InBattle (Position N 0 0 0) [] }
          -- Single-school Mage auto-skips Kind -> straight to LV selection
          (evLv, wM1, nxtM1) = stepGame testScenario wMage
            (inputSpell Spell.InBattle Nothing mage0 spellCommand battleCommand doneWith (pure None))
      evCmd evLv `shouldContain` "^1)LV1 (3/3)"
      -- Select LV1 -> shows HALITO & KATINO
      let (evSp, wM2, nxtM2) = stepGame testScenario wM1 (nxtM1 (Key "1"))
      evCmd evSp `shouldContain` "^1)HALITO"
      evCmd evSp `shouldContain` "^2)KATINO"
      -- Select '1' -> casts HALITO
      let (evDone, _, _) = stepGame testScenario wM2 (nxtM2 (Key "1"))
      evMsg evDone `shouldBe` "CAST:HALITO"
      -- Alphabetic jump from LV menu: press 'h' -> prefill "h" -> submit "alito" -> casts HALITO
      let (evDir, wM3, nxtM3) = stepGame testScenario wM1 (nxtM1 (Key "h"))
      evNeedPhrase evDir `shouldBe` True
      evPrefill evDir `shouldBe` Just "h"
      let (evDone2, _, _) = stepGame testScenario wM3 (nxtM3 (Key "alito"))
      evMsg evDone2 `shouldBe` "CAST:HALITO"
      -- Dual-school Bishop shows Kind selection (^1)Mage / ^2)Priest)
      let wBishop = (mkCursorWorld [(1, bishop0)]) { place = InBattle (Position N 0 0 0) [] }
          (evKind, wB1, nxtB1) = stepGame testScenario wBishop
            (inputSpell Spell.InBattle Nothing bishop0 spellCommand battleCommand doneWith (pure None))
      evCmd evKind `shouldContain` "^1)Mage Spells"
      evCmd evKind `shouldContain` "^2)Priest Spells"
      let (evPLv, _, _) = stepGame testScenario wB1 (nxtB1 (Key "2"))
      evCmd evPLv `shouldContain` "^1)LV1 (2/2)"
