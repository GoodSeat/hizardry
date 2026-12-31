module Data.Manifest
  ( VisualAssetId(..)
  , VisualAssetEntry(..)
  , DungeonTheme(..)
  , AssetManifest(..)
  , BgmSpec(..)
  , AudioManifest(..)
  , emptyAssetManifest
  , defaultAssetManifest
  , defaultAudioManifest
  , resolveVisualAsset
  , bgPictureId
  , resolveDungeonTheme
  , resolveDungeonThemeName
  , emptyDungeonTheme
  , resolveAudioBgm
  , resolveAudioSe
  , lookupScenarioTitleBgm
  , resolveTitleBgm
  ) where

import PreludeL
import Control.Applicative ((<|>))
import Data.List (isInfixOf)
import qualified Data.Map as Map

import Data.Primitive (EnemyID(..))
import Data.Maze (Position(..))
import Data.PlayEvent (BGMType(..), SEType(..))
import Data.World (Place(..))
import qualified Data.Enemies as Enemy
import UI.SoundControl (BGMTypeToFilePath, SETypeToFilePath)

-- ==========================================================================
-- Visual Asset Manifest (CUI / 2D GUI / 3D GUI unified logical IDs)
-- ==========================================================================

data VisualAssetId
  = BgCastle
  | BgTavern
  | BgInn
  | BgTradingPost
  | BgTemple
  | BgEdgeOfTown
  | BgTrainingGrounds
  | BgAnnihilation
  | EnemyPicAsset EnemyID
  | EnemyUnidPicAsset EnemyID
  | CustomVisualAsset String
  deriving (Show, Eq, Ord)

data VisualAssetEntry = VisualAssetEntry
  { vaCuiPath   :: !(Maybe FilePath)
  , vaImagePath :: !(Maybe FilePath)
  , vaLayers    :: ![FilePath]
  } deriving (Show, Eq)

data DungeonTheme = DungeonTheme
  { dtWall       :: !FilePath
  , dtFloor      :: !FilePath
  , dtCeiling    :: !FilePath
  , dtDoor       :: !FilePath
  , dtSecretDoor :: !FilePath
  , dtStairsUp   :: !FilePath
  , dtStairsDown :: !FilePath
  , dtFogColor   :: !String
  , dtFogNear    :: !Double
  , dtFogFar     :: !Double
  } deriving (Show, Eq)

emptyDungeonTheme :: String -> Double -> Double -> DungeonTheme
emptyDungeonTheme fogCol fogNear fogFar = DungeonTheme
  { dtWall       = ""
  , dtFloor      = ""
  , dtCeiling    = ""
  , dtDoor       = ""
  , dtSecretDoor = ""
  , dtStairsUp   = ""
  , dtStairsDown = ""
  , dtFogColor   = fogCol
  , dtFogNear    = fogNear
  , dtFogFar     = fogFar
  }

data AssetManifest = AssetManifest
  { amVisuals       :: !(Map.Map VisualAssetId VisualAssetEntry)
  , amDungeonThemes :: !(Map.Map String DungeonTheme)
  , amFloorThemes   :: !(Map.Map Int String)
  } deriving (Show, Eq)

emptyAssetManifest :: AssetManifest
emptyAssetManifest = AssetManifest Map.empty Map.empty Map.empty

-- | Engine default RTP visual asset manifest matching res/pictures/101..108.jpg.
defaultAssetManifest :: AssetManifest
defaultAssetManifest = AssetManifest
  { amVisuals = Map.fromList
      [ (BgCastle,          VisualAssetEntry Nothing (Just "res/pictures/101.jpg") [])
      , (BgTavern,          VisualAssetEntry Nothing (Just "res/pictures/102.jpg") [])
      , (BgInn,             VisualAssetEntry Nothing (Just "res/pictures/103.jpg") [])
      , (BgTradingPost,     VisualAssetEntry Nothing (Just "res/pictures/104.jpg") [])
      , (BgTemple,          VisualAssetEntry Nothing (Just "res/pictures/105.jpg") [])
      , (BgEdgeOfTown,      VisualAssetEntry Nothing (Just "res/pictures/106.jpg") [])
      , (BgTrainingGrounds, VisualAssetEntry Nothing (Just "res/pictures/107.jpg") [])
      , (BgAnnihilation,    VisualAssetEntry Nothing (Just "res/pictures/108.jpg") [])
      ]
  , amDungeonThemes = Map.fromList
      [ ("default", emptyDungeonTheme "#0b0d13" 1.2 5.5) ]
  , amFloorThemes = Map.empty
  }

-- | Standard PictureID mapping for town/facility backgrounds (101..108).
bgPictureId :: VisualAssetId -> Maybe Int
bgPictureId BgCastle          = Just 101
bgPictureId BgTavern          = Just 102
bgPictureId BgInn             = Just 103
bgPictureId BgTradingPost     = Just 104
bgPictureId BgTemple          = Just 105
bgPictureId BgEdgeOfTown      = Just 106
bgPictureId BgTrainingGrounds = Just 107
bgPictureId BgAnnihilation    = Just 108
bgPictureId _                 = Nothing

-- | Resolve a visual asset using Scenario manifest first, falling back to Engine RTP.
resolveVisualAsset :: AssetManifest -> AssetManifest -> VisualAssetId -> Maybe VisualAssetEntry
resolveVisualAsset scenarioM rtpM aid =
  case Map.lookup aid (amVisuals scenarioM) of
    Just entry -> Just entry
    Nothing    -> Map.lookup aid (amVisuals rtpM)

-- | Resolve logical dungeon theme name for floor Z (defaults to "default").
resolveDungeonThemeName :: AssetManifest -> AssetManifest -> Int -> String
resolveDungeonThemeName scenarioM rtpM floorZ =
  case Map.lookup floorZ (amFloorThemes scenarioM) of
    Just name -> name
    Nothing   -> case Map.lookup floorZ (amFloorThemes rtpM) of
                   Just name -> name
                   Nothing   -> "default"

-- | Resolve dungeon theme for floor Z (Scenario manifest -> Engine RTP).
resolveDungeonTheme :: AssetManifest -> AssetManifest -> Int -> Maybe DungeonTheme
resolveDungeonTheme scenarioM rtpM floorZ =
  let lookupTheme m = do
        tName <- Map.lookup floorZ (amFloorThemes m)
        Map.lookup tName (amDungeonThemes m)
  in case lookupTheme scenarioM of
       Just t  -> Just t
       Nothing -> lookupTheme rtpM

-- ==========================================================================
-- Audio Manifest (Logical BGM / SE IDs + Floor/Boss Overrides + RTP Fallback)
-- ==========================================================================

data BgmSpec = BgmSpec
  { bgmFile   :: !FilePath
  , bgmLoop   :: !Bool
  , bgmFadeMs :: !Int
  } deriving (Show, Eq)

data AudioManifest = AudioManifest
  { audBgmDefaults   :: !(Map.Map String BgmSpec)
  , audBgmMazeFloors :: !(Map.Map Int BgmSpec)
  , audBgmBattleBoss :: !(Map.Map EnemyID BgmSpec)
  , audBgmEvents     :: !(Map.Map String BgmSpec)
  , audSeMap         :: !(Map.Map String FilePath)
  } deriving (Show, Eq)

-- | Engine default RTP audio manifest matching existing res/ assets.
defaultAudioManifest :: AudioManifest
defaultAudioManifest = AudioManifest
  { audBgmDefaults = Map.fromList
      [ ("title",        BgmSpec "res/bgm/openingTitle.mp3"    True  300)
      , ("castle",       BgmSpec "res/bgm/inCastle.mp3"        True  300)
      , ("tavern",       BgmSpec "res/bgm/inTavern.mp3"        True  300)
      , ("inn",          BgmSpec "res/bgm/inAdventuresInn.mp3" True  300)
      , ("shop",         BgmSpec "res/bgm/inPost.mp3"          True  300)
      , ("temple",       BgmSpec "res/bgm/inTemple.mp3"        True  300)
      , ("edge_of_town", BgmSpec "res/bgm/inEdgeOfTown.mp3"    True  300)
      , ("training",     BgmSpec "res/bgm/inEdgeOfTown.mp3"    True  300)
      , ("maze",         BgmSpec "res/bgm/inMaze1.mp3"         True  400)
      , ("battle",       BgmSpec "res/bgm/inBattle1.mp3"       True  150)
      , ("camp",         BgmSpec "res/bgm/inCamp.mp3"          True  200)
      , ("encounter",    BgmSpec "res/se/encounter.wav"        False 0)
      , ("win_battle",   BgmSpec "res/se/fanfare1.wav"         False 0)
      , ("level_up",     BgmSpec "res/se/lvup.wav"             False 0)
      , ("annihilation", BgmSpec "res/bgm/annihilation.mp3"    True  200)
      ]
  , audBgmMazeFloors = Map.empty
  , audBgmBattleBoss = Map.empty
  , audBgmEvents     = Map.fromList
      [ ("title",        BgmSpec "res/bgm/openingTitle.mp3"    True  300)
      , ("openingTitle", BgmSpec "res/bgm/openingTitle.mp3"    True  300)
      , ("event_calm",   BgmSpec "res/bgm/eventCalm.mp3"       True  300)
      , ("eventCalm",    BgmSpec "res/bgm/eventCalm.mp3"       True  300)
      , ("getItem",      BgmSpec "res/se/getItem.wav"          False 0)
      , ("fanfare1",     BgmSpec "res/se/fanfare1.wav"         False 0)
      , ("fanfare2",     BgmSpec "res/se/fanfare2.wav"         False 0)
      , ("inMaze1",      BgmSpec "res/bgm/inMaze1.mp3"         True  400)
      , ("inMaze2",      BgmSpec "res/bgm/inMaze2.mp3"         True  400)
      , ("inBattle1",    BgmSpec "res/bgm/inBattle1.mp3"       True  150)
      ]
  , audSeMap = Map.fromList
      [ ("walk",        "res/se/walk.wav")
      , ("turn",        "res/se/walk.wav")
      , ("hit_wall",    "res/se/hit1.wav")
      , ("kick_door",   "res/se/kickDoor.wav")
      , ("spelled",     "res/se/spell1.wav")
      , ("spell2",      "res/se/spell2.wav")
      , ("getItem",     "res/se/getItem.wav")
      , ("fight_hit_p", "res/se/hit1.wav")
      , ("fight_hit_e", "res/se/hit2.wav")
      , ("spell_hit_p", "res/se/hit1.wav")
      , ("spell_hit_e", "res/se/hit2.wav")
      ]
  }

-- | Explicit scenario-defined title BGM override (if any).
lookupScenarioTitleBgm :: AudioManifest -> Maybe FilePath
lookupScenarioTitleBgm scM =
  bgmFile <$> (Map.lookup "title" (audBgmDefaults scM)
               <|> Map.lookup "title" (audBgmEvents scM))

-- | Resolve title BGM path from scenario manifest with Engine RTP fallback.
resolveTitleBgm :: AudioManifest -> AudioManifest -> FilePath
resolveTitleBgm scM rtpM =
  case lookupScenarioTitleBgm scM of
    Just fp -> fp
    Nothing -> maybe "res/bgm/openingTitle.mp3" bgmFile (Map.lookup "title" (audBgmDefaults rtpM))

-- | Resolve BGM using Scenario AudioManifest with Engine RTP fallback.
--   Supports both logical EventBGM IDs (e.g. "chime") and legacy filenames (e.g. "foo.mp3").
resolveAudioBgm :: AudioManifest -> AudioManifest -> BGMTypeToFilePath
resolveAudioBgm scM rtpM _ np typ =
  case typ of
    TurnOff          -> Just (Left "")
    Encounter        -> toEither <$> lookupDefault "encounter"
    WinBattle        -> toEither <$> lookupDefault "win_battle"
    LevelUp          -> toEither <$> lookupDefault "level_up"
    AllDead          -> toEither <$> lookupDefault "annihilation"
    EventBGM key     -> Just (Right (resolveEventPath True key))
    EventBGMOnce key -> Just (Left  (resolveEventPath False key))
    Ambient          -> case np of
      InCastle              -> toEither <$> lookupDefault "castle"
      Tavern                -> toEither <$> lookupDefault "tavern"
      Inn                   -> toEither <$> lookupDefault "inn"
      TradingPost           -> toEither <$> lookupDefault "shop"
      Temple                -> toEither <$> lookupDefault "temple"
      InEdgeOfTown          -> toEither <$> lookupDefault "edge_of_town"
      TrainingGrounds       -> toEither <$> lookupDefault "training"
      EnteringMaze          -> Just (Left "")
      InMaze pos            -> toEither <$> lookupMazeFloor (z pos)
      InBattle _ ess        -> toEither <$> lookupBattleBgm ess
      FindTreasureChest _ _ -> Just (Right "")
      Camping _ ""          -> toEither <$> lookupDefault "camp"
      Camping _ _           -> Nothing
      TotalAnnihilation     -> toEither <$> lookupDefault "annihilation"
  where
    toEither spec = if bgmLoop spec then Right (bgmFile spec) else Left (bgmFile spec)
    lookupDefault k =
      case Map.lookup k (audBgmDefaults scM) of
        Just sp -> Just sp
        Nothing -> Map.lookup k (audBgmDefaults rtpM)
    lookupMazeFloor fz =
      case Map.lookup fz (audBgmMazeFloors scM) of
        Just sp -> Just sp
        Nothing -> case Map.lookup fz (audBgmMazeFloors rtpM) of
                     Just sp -> Just sp
                     Nothing -> lookupDefault "maze"
    lookupBattleBgm ess =
      let mLeadId = case ess of
                      ((e:_):_) -> Just (Enemy.id e)
                      _         -> Nothing
      in case mLeadId >>= (\eid -> Map.lookup eid (audBgmBattleBoss scM)) of
           Just sp -> Just sp
           Nothing -> case mLeadId >>= (\eid -> Map.lookup eid (audBgmBattleBoss rtpM)) of
                        Just sp -> Just sp
                        Nothing -> lookupDefault "battle"
    resolveEventPath _ key =
      case Map.lookup key (audBgmEvents scM)
           <|> Map.lookup key (audBgmDefaults scM)
           <|> Map.lookup key (audBgmEvents rtpM)
           <|> Map.lookup key (audBgmDefaults rtpM) of
        Just sp -> bgmFile sp
        Nothing -> if "/" `isInfixOf` key then key else "res/bgm/" ++ key

-- | Resolve SE using Scenario AudioManifest with Engine RTP fallback.
resolveAudioSe :: AudioManifest -> AudioManifest -> SETypeToFilePath
resolveAudioSe scM rtpM se = case se of
  NoSE            -> Nothing
  Walk            -> lookupSe "walk"
  TurnLeftOrRight -> lookupSe "turn"
  HitWall         -> lookupSe "hit_wall"
  KickDoor        -> lookupSe "kick_door"
  Spelled         -> lookupSe "spelled"
  FightHitToP     -> lookupSe "fight_hit_p"
  FightHitToE     -> lookupSe "fight_hit_e"
  SpellHitToP     -> lookupSe "spell_hit_p"
  SpellHitToE     -> lookupSe "spell_hit_e"
  EventSE key     -> case lookupSe key of
                       Just fp -> Just fp
                       Nothing -> Just (if "/" `isInfixOf` key then key else "res/se/" ++ key)
  where
    lookupSe k =
      case Map.lookup k (audSeMap scM) of
        Just fp -> Just fp
        Nothing -> Map.lookup k (audSeMap rtpM)
