module Scenario1.Home where

import PreludeL
import Engine.GameAuto
import Engine.InCastle
import Engine.Utils
import Data.Primitive
import Data.World
import Data.Maze
import Data.Formula
import Data.Manifest
import Data.ScenarioExporter
import Control.CUI
import UI.CuiRender
import UI.SoundControl

import qualified Data.Map as Map

import qualified Data.Characters as Character
import qualified Data.Spells     as Spell

import qualified Scenario1.Spells  as SampleSpells
import qualified Scenario1.Items   as SampleItems
import qualified Scenario1.Enemies as SampleEnemies
import qualified Scenario1.Events  as SampleEvents
import qualified Scenario1.Jobs    as SampleJobs
import qualified Scenario1.Racies  as SampleRacies
import qualified Scenario1.Maze    as SampleMaze
import qualified Scenario1.PicturesOfPrimitives          as SamplePicturesOfPrimitives
import qualified Scenario1.PicturesOfEnemies             as SamplePicturesOfEnemies
import qualified Scenario1.PicturesOfEnemiesUnidentified as SamplePicturesOfEnemiesUnidentified


initScenario :: IO (InitScenario, InitWorld)
initScenario = return (s, w)
  where
    w = InitWorld {
          initGuideOn         = True
        , initStatusOn        = True
        , initWorldOption     = defaultWorldOption
        , initParty           = []
        , initPlace           = InCastle
        , initRoomBattled     = []
        , initPartyLight      = 0
        , initPartyLight'     = 0
        , initPartyParamDelta = []

        , initInTavernMember = [
              CharacterID 1, CharacterID 2, CharacterID 3, CharacterID 4, CharacterID 5, CharacterID 6
            ]
        , initInMazeMember    = []
        , initShopItems       = Map.fromList [
              (ItemID 1, 10), (ItemID 2, 5), (ItemID 3, 5)
            , (ItemID 10, 10), (ItemID 11, 10), (ItemID 12, 5), (ItemID 13, 5), (ItemID 14, 5), (ItemID 15, 3)
            , (ItemID 18, 1)  -- KATANA
            , (ItemID 20, 1)  -- SWORD OF SLICING
            , (ItemID 50, 10), (ItemID 51, 5), (ItemID 52, 3), (ItemID 54, 1)
            , (ItemID 70, 5), (ItemID 71, 2)
            , (ItemID 80, 5), (ItemID 90, 5)
            ]
        , initAllCharacters   = Map.fromList [
              (CharacterID 1, testChara1)
            , (CharacterID 2, testChara2)
            , (CharacterID 3, testChara3)
            , (CharacterID 4, testChara4)
            , (CharacterID 5, testChara5)
            , (CharacterID 6, testChara6)
            ]
        }
    option = ScenarioOption {
          enableEffectDumapic   = [Spell.OnlyCoord, Spell.ViewMap]
        , enableMinimapType     = [Disable, Normal, AlwaysN]
        , enableItemCompendium  = True
        , enableEnemyCompendium = True
        , scenarioCapabilities  = ScenarioCapabilities
            { supportedUIModes    = [UICui, UIGui2D, UIGui3D]
            , defaultUIMode       = UICui
            , supportedInputModes = [DirectKey, CursorMenu]
            , defaultInputMode    = DirectKey
            }
        }
    s = InitScenario {
          initScenarioName     = "EchoesOfTheEndless"
        , initScenarioVersion  = [0,1,0,0]
        , initScenarioOption   = option
        , initEnteringMazeMessage = "\n\n  *** 忘却の星鐘 ― Echoes of the Endless *** \n\n\n"
        , initRacies           = SampleRacies.racies
        , initJobs             = SampleJobs.jobs
        , initMazes            = [
              ("B1F: 灰の霊廟",         Just ((-10, -2),  (28, 22)), SampleMaze.maze1F)
            , ("B2F: 時計仕掛けの書庫", Just ((-4,  -4),  (34, 20)), SampleMaze.maze2F)
            , ("B3F: 沈黙の市場と水路", Just ((-20, -15), (50, 30)), SampleMaze.maze3F)
            , ("B4F: 逆さの鐘楼",       Just ((-9,  -18), (18, 36)), SampleMaze.maze4F)
            , ("B5F: 忘れられた戦場",   Just ((-12, -10), (32, 26)), SampleMaze.maze5F)
            , ("B6F: 無辺の記憶野",     Nothing,                     SampleMaze.maze6F)
            , ("B7F: 星鐘の聖域",       Just ((-6,  -7),  (13, 15)), SampleMaze.maze7F)
            ]
        , initEncountMap       = Map.fromList []
        , initRoomBattleMap    = Map.fromList [
              -- B1F (28x22)
              ((-5,   9, 0), (75, [EnemyID 2, EnemyID 3, EnemyID 8, EnemyID 9]))
            , ((8,    3, 0), (75, [EnemyID 4, EnemyID 5, EnemyID 7, EnemyID 11]))
            , ((13,  11, 0), (75, [EnemyID 4, EnemyID 8, EnemyID 10, EnemyID 11]))
            , ((2,   13, 0), (75, [EnemyID 5, EnemyID 7, EnemyID 9, EnemyID 10]))
            , ((10,  13, 0), (75, [EnemyID 4, EnemyID 5, EnemyID 10, EnemyID 11]))
              -- B2F (34x20)
            , ((16,   2, 1), (75, [EnemyID 21, EnemyID 22, EnemyID 23, EnemyID 28, EnemyID 29]))
            , ((18,   9, 1), (75, [EnemyID 24, EnemyID 25, EnemyID 30, EnemyID 31, EnemyID 32]))
            , ((22,   3, 1), (75, [EnemyID 24, EnemyID 25, EnemyID 27, EnemyID 30, EnemyID 32]))
            , ((16,  -2, 1), (75, [EnemyID 22, EnemyID 23, EnemyID 30, EnemyID 31, EnemyID 32]))
            , ((24,   2, 1), (75, [EnemyID 24, EnemyID 25, EnemyID 31, EnemyID 32]))
              -- B3F (50x30 Grand City!)
            , ((-12,  8, 2), (75, [EnemyID 33, EnemyID 35, EnemyID 36, EnemyID 40]))
            , ((2,   11, 2), (75, [EnemyID 33, EnemyID 34, EnemyID 37, EnemyID 41]))
            , ((-15, -7, 2), (75, [EnemyID 35, EnemyID 36, EnemyID 40, EnemyID 41, EnemyID 42]))
            , ((-10,-12, 2), (75, [EnemyID 34, EnemyID 37, EnemyID 38, EnemyID 42]))
            , ((12,   8, 2), (75, [EnemyID 34, EnemyID 37, EnemyID 38, EnemyID 47]))
            , ((20,   4, 2), (75, [EnemyID 38, EnemyID 39, EnemyID 41, EnemyID 42, EnemyID 47]))
            , ((24,   6, 2), (75, [EnemyID 38, EnemyID 39, EnemyID 41, EnemyID 47]))
              -- B4F (18x36 Inverted Bell!)
            , ((-3,  -6, 3), (75, [EnemyID 45, EnemyID 46, EnemyID 49, EnemyID 55, EnemyID 56]))
            , ((3,   -6, 3), (75, [EnemyID 43, EnemyID 44, EnemyID 48, EnemyID 50, EnemyID 51]))
            , ((-5,  10, 3), (75, [EnemyID 48, EnemyID 50, EnemyID 51, EnemyID 52, EnemyID 53]))
            , ((5,   10, 3), (75, [EnemyID 52, EnemyID 53, EnemyID 54, EnemyID 202]))
            , ((5,    3, 3), (80, [EnemyID 52, EnemyID 53, EnemyID 54, EnemyID 202]))
              -- B5F (32x26 Battlefield!)
            , ((-3,  -6, 4), (75, [EnemyID 57, EnemyID 58, EnemyID 60, EnemyID 65, EnemyID 77, EnemyID 95]))
            , ((6,   -6, 4), (75, [EnemyID 59, EnemyID 62, EnemyID 64, EnemyID 66, EnemyID 78, EnemyID 92]))
            , ((-5,   3, 4), (75, [EnemyID 61, EnemyID 63, EnemyID 67, EnemyID 68, EnemyID 79, EnemyID 80]))
            , ((11,   9, 4), (75, [EnemyID 61, EnemyID 63, EnemyID 67, EnemyID 68, EnemyID 80, EnemyID 92]))
              -- B7F (13x15 Cathedral)
            , ((-4,   0, 6), (80, [EnemyID 82, EnemyID 84, EnemyID 87, EnemyID 93, EnemyID 94]))
            , ((4,    0, 6), (80, [EnemyID 86, EnemyID 88, EnemyID 89, EnemyID 82, EnemyID 84]))
            ]
        , initRoomDefine       = []
        , initMazeEvents       = SampleEvents.mazeEvents
        , initEventMap         = SampleEvents.eventMap
        , initEventMapDir      = SampleEvents.eventMapDir
        , initEventInspect     = SampleEvents.eventInspect
        , initCastleReturnEvent = Just (GameEventID 101100)
        , initEnemies          = SampleEnemies.enemies
        , initSpells           = SampleSpells.spells
        , initItems            = SampleItems.items
        , initScenarioFormulas = defaultFormulas
        , initEncKey           = "hizardry-secret-key"
        }
    paramFig1 = Parameter { strength = 17, iq = 9,  piety = 8,  vitality = 15, agility = 11, luck = 10 }
    paramFig2 = Parameter { strength = 16, iq = 9,  piety = 9,  vitality = 14, agility = 12, luck = 10 }
    paramSam1 = Parameter { strength = 16, iq = 11, piety = 10, vitality = 14, agility = 12, luck = 10 }
    paramPri1 = Parameter { strength = 10, iq = 11, piety = 16, vitality = 12, agility = 11, luck = 10 }
    paramThi1 = Parameter { strength = 11, iq = 10, piety = 8,  vitality = 11, agility = 16, luck = 14 }
    paramMag1 = Parameter { strength = 8,  iq = 16, piety = 9,  vitality = 10, agility = 12, luck = 11 }
    testChara1 = Character.Character {
          Character.name     = "FIG1"
        , Character.race     = SampleRacies.human
        , Character.age      = 18
        , Character.days     = 0

        , Character.lv       = 1
        , Character.exp      = 0
        , Character.gold     = 1000

        , Character.job      = SampleJobs.fighter
        , Character.alignment= Character.G

        , Character.hp       = 12
        , Character.maxhp    = 12
        , Character.param    = paramFig1
        , Character.marks    = 0
        , Character.rips     = 0
        , Character.statusErrors = []
        , Character.paramDelta = []

        , Character.items    = [ItemInf (ItemID 13) True  -- LONG SWORD
                               ,ItemInf (ItemID 52) True  -- CHAIN MAIL
                               ,ItemInf (ItemID 70) True  -- SMALL SHIELD
                               ,ItemInf (ItemID 1) True   -- POTION OF DIOS (identified)
                               ]
        , Character.equips   = [ItemInf (ItemID 13) True
                               ,ItemInf (ItemID 52) True
                               ,ItemInf (ItemID 70) True
                               ]

        , Character.spells   = []
        , Character.mp       = (replicate 7 0, replicate 7 0)
        , Character.maxmp    = (replicate 7 0, replicate 7 0)
        , Character.titles   = []
        }
    testChara2 = testChara1 {
          Character.name     = "FIG2"
        , Character.hp       = 11
        , Character.maxhp    = 11
        , Character.lv       = 1
        , Character.param    = paramFig2
        , Character.items    = [ItemInf (ItemID 12) True  -- SHORT SWORD
                               ,ItemInf (ItemID 51) True  -- LEATHER ARMOR
                               ]
        , Character.equips   = [ItemInf (ItemID 12) True
                               ,ItemInf (ItemID 51) True
                               ]
        }
    testChara3 = testChara1 {
          Character.name     = "SAM1"
        , Character.race     = SampleRacies.human
        , Character.hp       = 11
        , Character.maxhp    = 11
        , Character.lv       = 1
        , Character.job      = SampleJobs.samurai
        , Character.alignment= Character.N
        , Character.param    = paramSam1
        , Character.items    = [ItemInf (ItemID 18) True  -- KATANA
                               ,ItemInf (ItemID 51) True  -- LEATHER ARMOR
                               ]
        , Character.equips   = [ItemInf (ItemID 18) True
                               ,ItemInf (ItemID 51) True
                               ]
        , Character.spells   = []
        , Character.mp       = (replicate 7 0, replicate 7 0)
        , Character.maxmp    = (replicate 7 0, replicate 7 0)
        , Character.titles   = []
        }
    testChara4 = testChara1 {
          Character.name     = "PRI1"
        , Character.race     = SampleRacies.elf
        , Character.hp       = 9
        , Character.maxhp    = 9
        , Character.lv       = 1
        , Character.job      = SampleJobs.priest
        , Character.alignment= Character.N
        , Character.param    = paramPri1
        , Character.items    = [ItemInf (ItemID 14) True  -- MACE
                               ,ItemInf (ItemID 51) True  -- LEATHER ARMOR
                               ,ItemInf (ItemID 1) True   -- POTION OF DIOS (identified)
                               ]
        , Character.equips   = [ItemInf (ItemID 14) True
                               ,ItemInf (ItemID 51) True
                               ]
        , Character.spells   = [SpellID 111, SpellID 112] -- KALKI, DIOS
        , Character.mp       = ([0,0,0,0,0,0,0], [2,0,0,0,0,0,0])
        , Character.maxmp    = ([0,0,0,0,0,0,0], [2,0,0,0,0,0,0])
        }
    testChara5 = testChara1 {
          Character.name     = "THI1"
        , Character.hp       = 7
        , Character.maxhp    = 7
        , Character.lv       = 1
        , Character.job      = SampleJobs.thief
        , Character.alignment= Character.N
        , Character.param    = paramThi1
        , Character.items    = [ItemInf (ItemID 10) True  -- DAGGER
                               ,ItemInf (ItemID 51) True  -- LEATHER ARMOR
                               ]
        , Character.equips   = [ItemInf (ItemID 10) True
                               ,ItemInf (ItemID 51) True
                               ]
        }
    testChara6 = testChara1 {
          Character.name     = "MAG1"
        , Character.hp       = 5
        , Character.maxhp    = 5
        , Character.lv       = 1
        , Character.job      = SampleJobs.mage
        , Character.alignment= Character.N
        , Character.param    = paramMag1
        , Character.items    = [ItemInf (ItemID 11) True  -- STAFF
                               ,ItemInf (ItemID 50) True  -- ROBES
                               ]
        , Character.equips   = [ItemInf (ItemID 11) True
                               ,ItemInf (ItemID 50) True
                               ]
        , Character.spells   = [SpellID 11, SpellID 13, SpellID 14] -- HALITO, KATINO, DUMAPIC
        , Character.mp       = ([2,0,0,0,0,0,0], [0,0,0,0,0,0,0])
        , Character.maxmp    = ([2,0,0,0,0,0,0], [0,0,0,0,0,0,0])
        }

modScenario :: Scenario -> Scenario
modScenario s = s {
      mazes = \z -> do
       flg1  <- evFlag 1
       flg3  <- evFlag 3
       flg9  <- evFlag 9
       flg11 <- evFlag 11
       flg12 <- evFlag 12
       flg18 <- evFlag 18
       flg23 <- evFlag 23
       flg26 <- evFlag 26
       flg28 <- evFlag 28
       flg29 <- evFlag 29
       flg31 <- evFlag 31
       flg36 <- evFlag 36
       let floorName 0 = EnJp "B1F: Ashen Mausoleum"         "B1F: 灰の霊廟"
           floorName 1 = EnJp "B2F: Clockwork Archive"       "B2F: 時計仕掛けの書庫"
           floorName 2 = EnJp "B3F: Silent Bazaar & Canals"  "B3F: 沈黙の市場と水路"
           floorName 3 = EnJp "B4F: Inverted Belfry"         "B4F: 逆さの鐘楼"
           floorName 4 = EnJp "B5F: Forgotten Battlefield"   "B5F: 忘れられた戦場"
           floorName 5 = EnJp "B6F: Boundless Field"         "B6F: 無辺の記憶野"
           floorName 6 = EnJp "B7F: Sanctum of the Bell"     "B7F: 星鐘の聖域"
           floorName n = EnJp ("B" ++ show (n + 1) ++ "F")   ("B" ++ show (n + 1) ++ "F")
       fn <- switchL (floorName z)
       if      z == 0 && (flg1 >= 1 || flg23 >= 1)
         then return $ Just (fn, Just ((-10, -2), (28, 22)), SampleMaze.maze1FWith (flg1 >= 1) (flg23 >= 1))
       else if z == 1 && (flg3 >= 1 || flg26 >= 1)
         then return $ Just (fn, Just ((-4, -4), (34, 20)), SampleMaze.maze2FWith (flg3 >= 1) (flg26 >= 1))
       else if z == 2 && (flg28 >= 1 || flg29 >= 1)
         then return $ Just (fn, Just ((-20, -15), (50, 30)), SampleMaze.maze3FWith (flg28 >= 1) (flg29 >= 1))
       else if z == 3 && (flg9 >= 1 || flg11 >= 1 || flg31 >= 1)
         then return $ Just (fn, Just ((-9, -18), (18, 36)), SampleMaze.maze4FWith (flg9 >= 1) (flg11 >= 1) (flg31 >= 1))
       else if z == 4 && (flg12 >= 1 || flg18 >= 1 || flg36 >= 1)
         then return $ Just (fn, Just ((-12, -10), (32, 26)), SampleMaze.maze5FWith (flg12 >= 1) (flg18 >= 1) (flg36 >= 1))
       else do
         m <- orgMazes z
         return $ fmap (\(_, sz, mz) -> (fn, sz, mz)) m
    , encountMap = \c -> case thd3 c of
        0 -> if      abs (fst3 c) + abs (snd3 c) < 8  then Just (4, [EnemyID x | x <- [1..4]])
             else if abs (fst3 c) + abs (snd3 c) < 16 then Just (5, [EnemyID x | x <- [1..8]])
             else                                          Just (5, [EnemyID x | x <- [4..11]])
        1 -> if fst3 c < 13 then Just (4, [EnemyID x | x <- [21..29]])
                            else Just (5, [EnemyID x | x <- [21..32]])
        2 -> if      fst3 c < -7  then Just (4, [EnemyID x | x <- [33..36] ++ [40]])
             else if fst3 c < 8   then Just (4, [EnemyID x | x <- [33..41]])
             else if snd3 c >= 0  then Just (5, [EnemyID x | x <- [34..42] ++ [47]])
             else                      Just (5, [EnemyID x | x <- [37..42] ++ [47]])
        3 -> if snd3 c < 0  then Just (4, [EnemyID x | x <- [45, 46, 49, 55, 56]])
                            else Just (5, [EnemyID x | x <- [43, 44, 48, 50, 51, 52, 53, 54, 202]])
        4 -> if snd3 c < 2  then Just (4, [EnemyID x | x <- [57, 58, 59, 60, 65, 66, 77, 78, 95]])
                            else Just (5, [EnemyID x | x <- [61, 62, 63, 64, 67, 68, 79, 80, 92]])
        5 -> if abs (fst3 c) + abs (snd3 c) < 12
               then Just (4, [EnemyID x | x <- [69, 70, 71, 72, 75, 76, 90]])
               else Just (5, [EnemyID x | x <- [73, 74, 81, 83, 85, 91, 93, 94]])
        6 -> Just (6, [EnemyID x | x <- [81, 82, 83, 84, 85, 86, 87, 88, 89, 93, 94]])
        _ -> orgEncountMap c
    }
  where
    orgMazes      = mazes s
    orgEncountMap = encountMap s


-- ==========================================================================

pic :: PictureInf -> Craphic
pic Null = mempty
pic (Single (PictureID id))
    |    0 <= id && id < 1000 = SamplePicturesOfPrimitives.picOfPrimitive id
    | 1001 <= id && id < 2000 = SamplePicturesOfEnemies.picOfEnemies id
    | 2001 <= id && id < 3000 = SamplePicturesOfEnemiesUnidentified.picOfEnemiesUnidentified id
    | otherwise               = mempty
pic (Trans dx dy pi) = translate (dx, dy) $ pic pi
pic (Xor  p1 p2)     = xor  (pic p1) (pic p2)
pic (Clip p1 p2)     = clip (pic p1) (pic p2)
pic (Diff p1 p2)     = diff (pic p1) (pic p2)
pic (List [])        = mempty
pic (List (pi:pis))  = pic pi <> pic (List pis)


seOf :: SETypeToFilePath
seOf Walk            = Just "res/walk.mp3"
seOf TurnLeftOrRight = Just "res/walk.mp3"
seOf HitWall         = Just "res/hit1.mp3"
seOf KickDoor        = Just "res/kickDoor.mp3"
seOf Spelled         = Just "res/spell1.mp3"
seOf FightHitToP     = Just "res/hit1.mp3"
seOf FightHitToE     = Just "res/hit2.mp3"
seOf SpellHitToP     = Just "res/hit1.mp3"
seOf SpellHitToE     = Just "res/hit2.mp3"
seOf (EventSE s)     = Just ("res/" ++ s ++ ".mp3")
seOf _               = Nothing

bgmOf :: BGMTypeToFilePath
bgmOf (op, otitle) np typeBGM = 
    case typeBGM of
      TurnOff          -> Just $ Left ""
      Encounter        -> Just $ Left "res/encounter.mp3"
      WinBattle        -> Just $ Left "res/fanfare1.mp3"
      LevelUp          -> Just $ Left "res/lvup.mp3"
      AllDead          -> Just $ Right "res/annihilation.mp3"
      (EventBGM s)     -> Just $ Right ("res/" ++ s ++ ".mp3")
      (EventBGMOnce s) -> Just $ Left  ("res/" ++ s ++ ".mp3")
      _         -> case np of
          InCastle              -> Just $ Right "res/inCastle.mp3"
          Gilgamesh'sTavern     -> Just $ Right "res/inTavern.mp3"
          Adventure'sInn        -> Just $ Right "res/inAdventuresInn.mp3"
          Boltac'sTradingPost   -> Just $ Right "res/inPost.mp3"
          TempleOfCant          -> Just $ Right "res/inTemple.mp3"
          InEdgeOfTown          -> Just $ Right "res/inEdgeOfTown.mp3"
          TrainingGrounds       -> Just $ Right "res/inEdgeOfTown.mp3"
          EnteringMaze          -> Just $ Left ""
          InMaze _              -> Just $ Right "res/inMaze1.mp3"
          InBattle _ _          -> Just $ Right "res/inBattle1.mp3"
          FindTreasureChest _ _ -> Just $ Right ""
          Camping _ t           -> if t == "" then Just $ Right "res/inCamp.mp3" else Nothing
          _                     -> Nothing

-- ==========================================================================
-- Phase 5: Multi-UI Floor Themes & External Scenario Export Spec
-- ==========================================================================

scenario1AssetManifest :: AssetManifest
scenario1AssetManifest = defaultAssetManifest
  { amDungeonThemes = Map.fromList
      [ ("ashen_mausoleum",       emptyDungeonTheme "#0e0f14" 1.4 5.8)
      , ("clockwork_archive",     emptyDungeonTheme "#15120d" 1.5 6.0)
      , ("silent_bazaar_canals",  emptyDungeonTheme "#0b141a" 1.4 6.2)
      , ("inverted_belfry",       emptyDungeonTheme "#140e1d" 1.3 5.8)
      , ("forgotten_battlefield", emptyDungeonTheme "#1c1010" 1.4 6.0)
      , ("boundless_memory",      emptyDungeonTheme "#dde5ef" 1.2 7.5)
      , ("astral_sanctum",        emptyDungeonTheme "#0d1124" 1.6 7.0)
      ]
  , amFloorThemes = Map.fromList
      [ (0, "ashen_mausoleum")
      , (1, "clockwork_archive")
      , (2, "silent_bazaar_canals")
      , (3, "inverted_belfry")
      , (4, "forgotten_battlefield")
      , (5, "boundless_memory")
      , (6, "astral_sanctum")
      ]
  }

scenario1AudioManifest :: AudioManifest
scenario1AudioManifest = defaultAudioManifest
  { audBgmMazeFloors = Map.fromList
      [ (5, BgmSpec "res/inMaze2.mp3" True 500)
      , (6, BgmSpec "res/inMaze2.mp3" True 500)
      ]
  }

scenario1ExportMazeSpecs :: InitScenario -> [ExportMazeSpec]
scenario1ExportMazeSpecs is =
  let rbFor zt = [ ((rx, ry), v) | ((rx, ry, rz), v) <- Map.toAscList (initRoomBattleMap is), rz == zt ]
      doorNS fi (tx, ty) =
        [ ExportFlagPatch fi 1 tx ty       [(N, Door)]
        , ExportFlagPatch fi 1 tx (ty + 1) [(S, Door)]
        ]
      doorEW fi (tx, ty) =
        [ ExportFlagPatch fi 1 tx ty       [(E, Door)]
        , ExportFlagPatch fi 1 (tx + 1) ty [(W, Door)]
        ]
  in
    [ ExportMazeSpec "b1f.json" 0
        (EnJp "B1F: Ashen Mausoleum" "B1F: 灰の霊廟")
        (Just "ashen_mausoleum")
        (ExportFiniteMaze (-10, -2) (28, 22) SampleMaze.maze1F)
        (doorNS 1 (14, 15) ++ doorNS 23 (-4, 14))
        [ ExportEncounterRule (Just 8)  Nothing Nothing Nothing Nothing 4 [EnemyID x | x <- [1..4]]
        , ExportEncounterRule (Just 16) Nothing Nothing Nothing Nothing 5 [EnemyID x | x <- [1..8]]
        , ExportEncounterRule Nothing   Nothing Nothing Nothing Nothing 5 [EnemyID x | x <- [4..11]]
        ]
        (rbFor 0)
    , ExportMazeSpec "b2f.json" 1
        (EnJp "B2F: Clockwork Archive" "B2F: 時計仕掛けの書庫")
        (Just "clockwork_archive")
        (ExportFiniteMaze (-4, -4) (34, 20) SampleMaze.maze2F)
        (doorEW 3 (26, 6) ++ doorNS 26 (16, 11))
        [ ExportEncounterRule Nothing Nothing (Just 12) Nothing Nothing 4 [EnemyID x | x <- [21..29]]
        , ExportEncounterRule Nothing Nothing Nothing   Nothing Nothing 5 [EnemyID x | x <- [21..32]]
        ]
        (rbFor 1)
    , ExportMazeSpec "b3f.json" 2
        (EnJp "B3F: Silent Bazaar & Canals" "B3F: 沈黙の市場と水路")
        (Just "silent_bazaar_canals")
        (ExportFiniteMaze (-20, -15) (50, 30) SampleMaze.maze3F)
        (doorEW 28 (6, 7) ++ doorEW 29 (22, -4))
        [ ExportEncounterRule Nothing Nothing (Just (-8)) Nothing  Nothing 4 ([EnemyID x | x <- [33..36]] ++ [EnemyID 40])
        , ExportEncounterRule Nothing Nothing (Just 7)    Nothing  Nothing 4 [EnemyID x | x <- [33..41]]
        , ExportEncounterRule Nothing Nothing Nothing     (Just 0) Nothing 5 ([EnemyID x | x <- [34..42]] ++ [EnemyID 47])
        , ExportEncounterRule Nothing Nothing Nothing     Nothing  Nothing 5 ([EnemyID x | x <- [37..42]] ++ [EnemyID 47])
        ]
        (rbFor 2)
    , ExportMazeSpec "b4f.json" 3
        (EnJp "B4F: Inverted Belfry" "B4F: 逆さの鐘楼")
        (Just "inverted_belfry")
        (ExportFiniteMaze (-9, -18) (18, 36) SampleMaze.maze4F)
        (doorNS 9 (0, 10) ++ doorNS 11 (4, -2) ++ doorEW 31 (-5, 3))
        [ ExportEncounterRule Nothing Nothing Nothing Nothing (Just (-1)) 4 [EnemyID x | x <- [45, 46, 49, 55, 56]]
        , ExportEncounterRule Nothing Nothing Nothing Nothing Nothing     5 [EnemyID x | x <- [43, 44, 48, 50, 51, 52, 53, 54, 202]]
        ]
        (rbFor 3)
    , ExportMazeSpec "b5f.json" 4
        (EnJp "B5F: Forgotten Battlefield" "B5F: 忘れられた戦場")
        (Just "forgotten_battlefield")
        (ExportFiniteMaze (-12, -10) (32, 26) SampleMaze.maze5F)
        (doorNS 12 (3, 9) ++ doorEW 18 (13, 3) ++ doorNS 36 (11, -2))
        [ ExportEncounterRule Nothing Nothing Nothing Nothing (Just 1) 4 [EnemyID x | x <- [57, 58, 59, 60, 65, 66, 77, 78, 95]]
        , ExportEncounterRule Nothing Nothing Nothing Nothing Nothing  5 [EnemyID x | x <- [61, 62, 63, 64, 67, 68, 79, 80, 92]]
        ]
        (rbFor 4)
    , ExportMazeSpec "b6f.json" 5
        (EnJp "B6F: Boundless Field" "B6F: 無辺の記憶野")
        (Just "boundless_memory")
        (ExportSolidPillars 5 5 [(0, 0), (0, 5), (5, 0), (-15, -10)] [((0, 0), [Up]), ((12, -7), [Down])])
        []
        [ ExportEncounterRule (Just 12) Nothing Nothing Nothing Nothing 4 [EnemyID x | x <- [69, 70, 71, 72, 75, 76, 90]]
        , ExportEncounterRule Nothing   Nothing Nothing Nothing Nothing 5 [EnemyID x | x <- [73, 74, 81, 83, 85, 91, 93, 94]]
        ]
        (rbFor 5)
    , ExportMazeSpec "b7f.json" 6
        (EnJp "B7F: Sanctum of the Bell" "B7F: 星鐘の聖域")
        (Just "astral_sanctum")
        (ExportFiniteMaze (-6, -7) (13, 15) SampleMaze.maze7F)
        []
        [ ExportEncounterRule Nothing Nothing Nothing Nothing Nothing 6 [EnemyID x | x <- [81, 82, 83, 84, 85, 86, 87, 88, 89, 93, 94]] ]
        (rbFor 6)
    ]
