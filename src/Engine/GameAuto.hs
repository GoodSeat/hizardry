{-# LANGUAGE TupleSections #-}
module Engine.GameAuto (
      module Data.PlayEvent
    , module Engine.GameAuto
    ) where

import PreludeL
import Control.Monad.Except
import Control.Monad.State
import Control.Monad.Reader
import Data.Char (toLower)
import Data.List (nub)
import Data.Maybe (isJust, fromJust, catMaybes)
import qualified Data.Map as Map
import qualified Data.SaveData as SaveData

import Data.Primitive
import Data.Formula (Formula, parse')
import Data.PlayEvent
import Data.World
import Data.Maze
import Data.Characters
import qualified Data.GameEvent as GameEvent
import qualified Data.Enemies as Enemy
import qualified Data.Spells as Spell
import qualified Data.Items as Item
import qualified Data.RomajiToHiragana as R2H

-- ==========================================================================

data ScenarioCapabilities = ScenarioCapabilities {
      supportedUIModes    :: ![UIMode]
    , defaultUIMode       :: !UIMode
    , supportedInputModes :: ![InputMode]
    , defaultInputMode    :: !InputMode
    } deriving (Show, Eq)

defaultCapabilities :: ScenarioCapabilities
defaultCapabilities = ScenarioCapabilities {
      supportedUIModes    = [UICui]
    , defaultUIMode       = UICui
    , supportedInputModes = [DirectKey, CursorMenu]
    , defaultInputMode    = DirectKey
    }

resolveUIMode :: ScenarioCapabilities -> [UIMode] -> UIMode -> UIMode
resolveUIMode caps frontendModes pref =
  let allowed = filter (`elem` frontendModes) (supportedUIModes caps)
  in if pref `elem` allowed then pref
     else if defaultUIMode caps `elem` allowed then defaultUIMode caps
     else case allowed of
            (m:_) -> m
            []    -> UICui

resolveInputMode :: ScenarioCapabilities -> [InputMode] -> InputMode -> InputMode
resolveInputMode caps frontendModes pref =
  let allowed = filter (`elem` frontendModes) (supportedInputModes caps)
  in if pref `elem` allowed then pref
     else if defaultInputMode caps `elem` allowed then defaultInputMode caps
     else case allowed of
            (m:_) -> m
            []    -> DirectKey

data TownNames = TownNames {
      townCastle          :: !(LanguageSet String)
    , townTavern          :: !(LanguageSet String)
    , townInn             :: !(LanguageSet String)
    , townTradingPost     :: !(LanguageSet String)
    , townTemple          :: !(LanguageSet String)
    , townEdgeOfTown      :: !(LanguageSet String)
    , townTrainingGrounds :: !(LanguageSet String)
    } deriving (Show, Eq)

defaultTownNames :: TownNames
defaultTownNames = TownNames {
      townCastle          = EnJp "Castle"           "城下町"
    , townTavern          = EnJp "Guild Tavern"     "冒険者の酒場"
    , townInn             = EnJp "Adventurer's Inn" "冒険者の宿"
    , townTradingPost     = EnJp "Bazaar & Shop"    "商店"
    , townTemple          = EnJp "Temple"           "寺院"
    , townEdgeOfTown      = EnJp "Edge of Town"     "町外れ"
    , townTrainingGrounds = EnJp "Training Grounds" "訓練場"
    }

placeDisplayName :: TownNames -> Language -> Place -> Maybe String
placeDisplayName tn lang pl = case pl of
    InCastle        -> Just (pick (townCastle tn))
    Tavern          -> Just (pick (townTavern tn))
    Inn             -> Just (pick (townInn tn))
    TradingPost     -> Just (pick (townTradingPost tn))
    Temple          -> Just (pick (townTemple tn))
    InEdgeOfTown    -> Just (pick (townEdgeOfTown tn))
    TrainingGrounds -> Just (pick (townTrainingGrounds tn))
    Camping _ t     -> Just (if null t then pick (EnJp "Camp" "キャンプ") else t)
    _               -> Nothing
  where
    pick (En a)      = a
    pick (Jp a)      = a
    pick (EnJp e j)  = if lang == ENG then e else j

data ScenarioPictures = ScenarioPictures {
      picCastle              :: !PictureID
    , picTavern              :: !PictureID
    , picInn                 :: !PictureID
    , picTradingPost         :: !PictureID
    , picTemple              :: !PictureID
    , picEdgeOfTown          :: !PictureID
    , picTrainingGrounds     :: !PictureID
    , picAnnihilation        :: !PictureID
    , picTreasureChestClosed :: !PictureID
    , picTreasureChestOpened :: !PictureID
    } deriving (Show, Eq)

defaultScenarioPictures :: ScenarioPictures
defaultScenarioPictures = ScenarioPictures {
      picCastle              = PictureID 101
    , picTavern              = PictureID 102
    , picInn                 = PictureID 103
    , picTradingPost         = PictureID 104
    , picTemple              = PictureID 105
    , picEdgeOfTown          = PictureID 106
    , picTrainingGrounds     = PictureID 107
    , picAnnihilation        = PictureID 108
    , picTreasureChestClosed = PictureID 1
    , picTreasureChestOpened = PictureID 2
    }

placePictureId :: ScenarioPictures -> Place -> Maybe PictureID
placePictureId sp pl = case pl of
    InCastle          -> Just (picCastle sp)
    Tavern            -> Just (picTavern sp)
    Inn               -> Just (picInn sp)
    TradingPost       -> Just (picTradingPost sp)
    Temple            -> Just (picTemple sp)
    InEdgeOfTown      -> Just (picEdgeOfTown sp)
    EnteringMaze      -> Just (picEdgeOfTown sp)
    TrainingGrounds   -> Just (picTrainingGrounds sp)
    TotalAnnihilation -> Just (picAnnihilation sp)
    _                 -> Nothing

data ScenarioOption = ScenarioOption {
      enableEffectDumapic   :: [Spell.CheckLocationType]
    , enableMinimapType     :: [MiniMapType]
    , enableItemCompendium  :: !Bool
    , enableEnemyCompendium :: !Bool
    , scenarioCapabilities  :: !ScenarioCapabilities
    , scenarioTownNames     :: !TownNames
    , scenarioPictures      :: !ScenarioPictures
    }
      

-- | scenario immutable data.
data Scenario = Scenario {
      scenarioName        :: !String -- ^ use this name as save file path.
    , scenarioVersion     :: ![Int]
    , scenarioOption      :: !ScenarioOption
    , scenarioHome        :: !GameMachine
    , enteringMazeMessage :: !String
    , races               :: ![Race]
    , jobs                :: ![Job]
    , mazes               :: Int -> GameState (Maybe (String, Maybe (Coord2D, Size2D), Maze)) -- ^ name, (origin coord, size)*, maze. *:nothing size means infinity maze.
    , encountMap          :: Coord -> Maybe (Int, [EnemyID]) -- !(Map.Map Coord (Int, [EnemyID]))
    , roomBattleMap       :: Coord -> Maybe (Int, [EnemyID]) -- !(Map.Map Coord (Int, [EnemyID]))
    , roomDefine          :: ![[Coord]]
    , eventMap            :: !(Map.Map Coord GameEventID)
    , eventMapDir         :: !(Map.Map Position GameEventID)
    , eventInspect        :: !(Map.Map Position GameEventID)
    , castleReturnEvent   :: !(Maybe GameEventID)
    , mazeEvents          :: !GameEvent.DB
    , enemies             :: !Enemy.DB
    , spells              :: !Spell.DB
    , spellAliases        :: !(Map.Map String String) -- ^ normalized input alias -> official spell name
    , items               :: !Item.DB
    , scenarioFormulas    :: !ScenarioFormulas
    , encKey              :: !String
    }

data InitScenario = InitScenario {
      initScenarioName        :: !String
    , initScenarioVersion     :: ![Int]
    , initScenarioOption      :: !ScenarioOption
    , initEnteringMazeMessage :: !String
    , initRaces               :: ![Race]
    , initJobs                :: ![Job]
    , initMazes               :: ![(String, Maybe (Coord2D, Size2D), Maze)]
    , initEncountMap          :: !(Map.Map Coord (Int, [EnemyID]))
    , initRoomBattleMap       :: !(Map.Map Coord (Int, [EnemyID]))
    , initRoomDefine          :: ![[Coord]]
    , initEventMap            :: !(Map.Map Coord GameEventID)
    , initEventMapDir         :: !(Map.Map Position GameEventID)
    , initEventInspect        :: !(Map.Map Position GameEventID)
    , initCastleReturnEvent   :: !(Maybe GameEventID)
    , initMazeEvents          :: !GameEvent.DB
    , initEnemies             :: !Enemy.DB
    , initSpells              :: !Spell.DB
    , initItems               :: !Item.DB
    , initScenarioFormulas    :: !ScenarioFormulas
    , initEncKey              :: !String
    }

saveContextOf :: Scenario -> SaveData.SaveContext
saveContextOf s = SaveData.SaveContext
  { SaveData.saveScenarioName    = scenarioName s
  , SaveData.saveScenarioVersion = scenarioVersion s
  , SaveData.saveRaces           = races s
  , SaveData.saveJobs            = jobs s
  , SaveData.saveValidItemIds    = Map.keysSet (Engine.GameAuto.items s)
  , SaveData.saveValidSpellIds   = Map.keysSet (Engine.GameAuto.spells s)
  }

initScenario :: InitScenario -> GameMachine -> Scenario
initScenario i home = Scenario {
      scenarioName              = initScenarioName        i
    , scenarioVersion           = initScenarioVersion     i
    , scenarioOption            = initScenarioOption      i
    , scenarioHome              = home
    , enteringMazeMessage       = initEnteringMazeMessage i
    , races                     = initRaces               i
    , jobs                      = initJobs                i
    , mazes                     = \z -> pure $ if z < length (initMazes i) && z >= 0 then Just (initMazes i !! z) else Nothing
    , encountMap                = \c -> Map.lookup c (initEncountMap i)
    , roomBattleMap             = \c -> Map.lookup c (initRoomBattleMap i)
    , roomDefine                = initRoomDefine          i
    , eventMap                  = initEventMap            i
    , eventMapDir               = initEventMapDir         i
    , eventInspect              = initEventInspect        i
    , castleReturnEvent         = initCastleReturnEvent   i
    , mazeEvents                = initMazeEvents          i
    , enemies                   = initEnemies             i
    , Engine.GameAuto.spells    = initSpells              i
    , spellAliases              = Map.empty
    , Engine.GameAuto.items     = initItems               i
    , scenarioFormulas          = initScenarioFormulas    i
    , encKey                    = initEncKey              i
}

data InnPlan = InnPlan {
      innPlanKey         :: !String
    , innPlanName        :: !(LanguageSet String)
    , innPlanHealPerWeek :: !Int
    , innPlanCostPerWeek :: !Int
    , innPlanDaysPerTick :: !Int
    } deriving (Show, Eq)

defaultInnPlans :: [InnPlan]
defaultInnPlans =
  [ InnPlan "a" (EnJp "The Stables"     "馬小屋")           0   0 1
  , InnPlan "b" (EnJp "A Cot"           "簡易寝台")         1  10 7
  , InnPlan "c" (EnJp "Economy Rooms"   "エコノミールーム") 3  50 7
  , InnPlan "d" (EnJp "Merchant Suites" "スイートルーム")   7 200 7
  , InnPlan "e" (EnJp "The Royal Suite" "ロイヤルスイート") 10 500 7
  ]

data ScenarioFormulas = ScenarioFormulas {
      invokeTrapInspectProb   :: !Formula -- ^ probability when invoke trap when failed inspect trap(%).
    , invokeTrapDisarmProb    :: !Formula -- ^ probability when invoke trap when failed disarm trap(%).
    , fleeSucceedProb         :: !Formula -- ^ probability succeed to flee(%).
    , changeAlignmentProb     :: !Formula -- ^ probability change alignment when encount friendly enemy(%).
    , templeResurrectDeadProb :: !Formula -- ^ probability to resurrect Dead at Temple(%).
    , templeResurrectAshProb  :: !Formula -- ^ probability to resurrect Ash at Temple(%).
    , templeFeeDead           :: !Formula -- ^ Temple prayer fee for Dead (G.P.).
    , templeFeeAsh            :: !Formula -- ^ Temple prayer fee for Ash (G.P.).
    , templeFeeStoned         :: !Formula -- ^ Temple prayer fee for Stoned (G.P.).
    , templeFeeParalysis      :: !Formula -- ^ Temple prayer fee for Paralysis (G.P.).
    , partySurpriseProb       :: !Formula -- ^ probability party surprises enemies(%).
    , enemySurpriseProb       :: !Formula -- ^ probability enemies surprise party(%).
    , hideSucceedProb         :: !Formula -- ^ probability Thief/Ninja Hide succeeds(%).
    , initiativeFormula       :: !Formula -- ^ battle initiative roll (lower acts first).
    , strHitBonus             :: !Formula -- ^ STR melee hit bonus.
    , strDamageBonus          :: !Formula -- ^ STR melee damage bonus per hit.
    , innPlans                :: ![InnPlan] -- ^ Adventure's Inn room plans.
    }
defaultFormulas :: ScenarioFormulas
defaultFormulas = ScenarioFormulas {
      invokeTrapInspectProb   = parse' "100*(19-agi)/20"
    , invokeTrapDisarmProb    = parse' "100*(20-agi)/20"
    , fleeSucceedProb         = parse' "max(10,55-floor*3+max(0,20-partySize*5)+demoralized*20)"
    , changeAlignmentProb     = parse' "5"
    , templeResurrectDeadProb = parse' "60-age+3*vit"
    , templeResurrectAshProb  = parse' "50-age+3*vit"
    , templeFeeDead           = parse' "250*lv"
    , templeFeeAsh            = parse' "500*lv"
    , templeFeeStoned         = parse' "200*lv"
    , templeFeeParalysis      = parse' "100*lv"
    , partySurpriseProb       = parse' "32-partySize*2"
    , enemySurpriseProb       = parse' "22-partySize"
    , hideSucceedProb         = parse' "50+agi"
    , initiativeFormula       = parse' "max(2,min(10,1d10+(agi<=3)*3+(agi>3)*(agi<=5)*2+(agi>5)*(agi<=7)-(agi>=15)*min(7,agi-14)))"
    , strHitBonus             = parse' "(str>=16)*(str-15)+(str<6)*(str-6)"
    , strDamageBonus          = parse' "max(0,(str>=16)*(str-15)+(str<6)*(str-6))"
    , innPlans                = defaultInnPlans
    }

-- ==========================================================================

-- | State used in game.
type GameState o = ExceptT String (StateT World (Reader Scenario)) o

runGameState :: Scenario -> World -> GameState a -> (Either String a, World)
runGameState s w g = runReader (runStateT (runExceptT g) w) s

-- | Automaton used in Game (effectful Moore machine over 'GameState').
--   Intentionally provides 'Functor' and 'Applicative' only; state-machine
--   sequencing uses explicit continuation passing (@next :: GameMachine@)
--   because a naive @(>>=)@ over effectful Moore machines violates the
--   monad laws.
newtype GameAuto i o = GameAuto { run :: GameState (o, i -> GameAuto i o) }

instance Functor (GameAuto i) where
  fmap f (GameAuto s) = GameAuto $ do
    (o, next) <- s
    return (f o, fmap f . next)

instance Applicative (GameAuto i) where
    pure o = GameAuto $ return (o, const $ pure o)
    (GameAuto sf) <*> (GameAuto sx) = GameAuto $ do
        (f, next_f) <- sf
        (x, next_x) <- sx
        return (f x, \i -> next_f i <*> next_x i)
      
-- | GameMachine by Automaton.
type GameMachine = GameAuto Input Event

addEff :: (Event -> Event) -> GameMachine -> GameMachine
addEff f g = GameAuto $ do
  (o, next) <- run g
  return (f o, next)

-- ==========================================================================
--
type DisplayIO = Event -> World -> IO ()
type InputIO   = InputType -> IO Input
type AiResponder = AiNpcRequest -> IO AiNpcResponse

type UpdateBackUpList = Scenario -> IO [String]
type SavingGame  = Int    -- ^ slot id
                -> String -- ^ tag
                -> Scenario
                -> World
                -> IO (Maybe World)
type LoadingGame = Int    -- ^ slot id
                -> Scenario
                -> IO (Maybe World)

runGame :: DisplayIO    -- ^ renderer of game.
        -> InputIO      -- ^ input command.
        -> UpdateBackUpList
        -> SavingGame
        -> LoadingGame
        -> Scenario     -- ^ game scenario.
        -> World        -- ^ current environment.
        -> GameMachine  -- ^ target GameMachine.
        -> IO World
runGame = runGameE None

runGameWithAi :: AiResponder
              -> (Input -> IO ()) -- ^ hook invoked whenever an auto-generated AiReply is fed
              -> DisplayIO
              -> InputIO
              -> UpdateBackUpList
              -> SavingGame
              -> LoadingGame
              -> Scenario
              -> World
              -> GameMachine
              -> IO World
runGameWithAi aiResp onAiInput = runGameEWithRecAi aiResp onAiInput Nothing None

runGameE :: Event        -- ^ initial event.
         -> DisplayIO    -- ^ renderer of game.
         -> InputIO      -- ^ input command.
         -> UpdateBackUpList
         -> SavingGame
         -> LoadingGame
         -> Scenario     -- ^ game scenario.
         -> World        -- ^ current environment.
         -> GameMachine  -- ^ target GameMachine.
         -> IO World
runGameE = runGameEWithRecAi (const (return emptyAiFallbackResponse)) (const (return ())) Nothing

runGameEWithRec :: Maybe RecoveryState
                -> Event        -- ^ initial event.
                -> DisplayIO    -- ^ renderer of game.
                -> InputIO      -- ^ input command.
                -> UpdateBackUpList
                -> SavingGame
                -> LoadingGame
                -> Scenario     -- ^ game scenario.
                -> World        -- ^ current environment.
                -> GameMachine  -- ^ target GameMachine.
                -> IO World
runGameEWithRec = runGameEWithRecAi (const (return emptyAiFallbackResponse)) (const (return ()))

runGameEWithRecAi :: AiResponder
                  -> (Input -> IO ())
                  -> Maybe RecoveryState
                  -> Event        -- ^ initial event.
                  -> DisplayIO    -- ^ renderer of game.
                  -> InputIO      -- ^ input command.
                  -> UpdateBackUpList
                  -> SavingGame
                  -> LoadingGame
                  -> Scenario     -- ^ game scenario.
                  -> World        -- ^ current environment.
                  -> GameMachine  -- ^ target GameMachine.
                  -> IO World
runGameEWithRecAi aiResp onAiInput initRec ei render cmd updateBackupList saving loading s =
    runGameEWithRecAiBgm aiResp onAiInput initRec Nothing ei render cmd updateBackupList saving loading s

runGameEWithRecAiBgm :: AiResponder
                     -> (Input -> IO ())
                     -> Maybe RecoveryState
                     -> Maybe String -- ^ pending looping EventBGM restored after Resume replay
                     -> Event        -- ^ initial event.
                     -> DisplayIO    -- ^ renderer of game.
                     -> InputIO      -- ^ input command.
                     -> UpdateBackUpList
                     -> SavingGame
                     -> LoadingGame
                     -> Scenario     -- ^ game scenario.
                     -> World        -- ^ current environment.
                     -> GameMachine  -- ^ target GameMachine.
                     -> IO World
runGameEWithRecAiBgm aiResp onAiInput initRec initPendBgm ei render cmd updateBackupList saving loading s =
    runGame' True initRec initPendBgm ei
  where
    runGame' loadBackupList mRec mPendBgm e0 w g = do
        wp <- if not loadBackupList then return w else do
                ls <- updateBackupList s 
                return $ w { backUpSlotInfo = ls }
        let (e1, w', next', didErr) = stepGameRecover s wp g mRec
        case e1 of
          Exit -> return w'
          RequestAiNpc req -> do
            render (RequestAiNpc req) w'
            resp <- aiResp req
            let aiInp = AiReply resp
            onAiInput aiInp
            let w'' = appendDebugMessage (show aiInp) w'
            runGame' False mRec mPendBgm e0 w'' (next' aiInp)
          _ -> do
            let isENG = language (worldOption w') == ENG
            (wn, emsg, loaded) <- case e1 of
              SaveGame i tag -> do
                wh <- saving i tag s w'
                return $ case wh of
                  Just wh' -> (wh', "", False)
                  Nothing  -> (w' , if isENG then "* Failed to save data *" else "* データのセーブに失敗しました *", False)
              LoadGame i -> do
                wh <- loading i s
                return $ case wh of
                  Just wh' -> (wh', "", True)
                  Nothing  -> (w' , if isENG then "* Failed to load data *" else "* データのロードに失敗しました *", False)
              _ -> return (w', "", False)

            let e2 | not (null emsg) = changeFlashTime emsg 3000 e0
                   | otherwise       = case e1 of Resume f -> f e0
                                                  _        -> e1
            let itype = nextInputType e2

            let (needUpdateBackupList, eu0) = case e2 of SaveGame _ _ -> (True , e0) -- use before event for display.
                                                         LoadGame _   -> (True , e0) -- use before event for display.
                                                         _            -> (False, e2)
            let eu = applyEventBgmIfAmbient (if loaded then Nothing else mPendBgm) eu0
            let mRec'
                  | loaded                              = Nothing
                  | not didErr && isInteractiveEvent eu = Just (RecoveryState eu wn next')
                  | otherwise                           = mRec
            render eu wn

            i <- cmd itype
            let w'' = appendDebugMessage (show i) wn
            runGame' needUpdateBackupList mRec' Nothing eu w'' (next' i)

-- | Track the active looping EventBGM across silent replay steps or WebGUI frames.
--   Mirrors UI.SoundControl's blockingAmbient (/BLOCK/) semantics so Resume and
--   multi-step NPC/boss events preserve event BGM faithfully.
trackActiveEventBgm :: Event -> World -> Maybe String -> Maybe String
trackActiveEventBgm ev w cur =
  let mBgm = case ev of
        General d        -> Just (typeBGM d)
        ShowStatus _ _ d -> Just (typeBGM d)
        _                -> Nothing
  in case mBgm of
       Just (EventBGM key)   -> Just key
       Just TurnOff          -> Nothing
       Just (EventBGMOnce _) -> Nothing
       Just Encounter        -> Nothing
       Just WinBattle        -> Nothing
       Just LevelUp          -> Nothing
       Just AllDead          -> Nothing
       Just Ambient          -> case place w of
         EnteringMaze    -> Nothing
         Camping _ (_:_) -> Nothing
         _               -> cur
       Nothing               -> cur

-- | Re-apply a persisted looping EventBGM onto an Event whose own BGM trigger
--   is Ambient (never overriding an explicit TurnOff / EventBGMOnce / EventBGM).
applyEventBgmIfAmbient :: Maybe String -> Event -> Event
applyEventBgmIfAmbient Nothing    ev = ev
applyEventBgmIfAmbient (Just key) ev = case ev of
  General d        | typeBGM d == Ambient -> General (d { typeBGM = EventBGM key })
  ShowStatus c p d | typeBGM d == Ambient -> ShowStatus c p (d { typeBGM = EventBGM key })
  _                                       -> ev

loadGame :: [Input]
         -> DisplayIO   -- ^ renderer of game.
         -> InputIO     -- ^ input command.
         -> UpdateBackUpList
         -> SavingGame
         -> LoadingGame
         -> Scenario    -- ^ game scenario.
         -> World       -- ^ initial environment.
         -> GameMachine -- ^ initial GameMachine.
         -> IO World
loadGame = loadGameWithAi (const (return emptyAiFallbackResponse)) (const (return ()))

loadGameWithAi :: AiResponder
               -> (Input -> IO ())
               -> [Input]
               -> DisplayIO
               -> InputIO
               -> UpdateBackUpList
               -> SavingGame
               -> LoadingGame
               -> Scenario
               -> World
               -> GameMachine
               -> IO World
loadGameWithAi aiResp onAiInput = loadGameE None Nothing Nothing
  where
    loadGameE e0 mRec mEvBgm [] render cmd update saving loading s w g =
        runGameEWithRecAiBgm aiResp onAiInput mRec mEvBgm e0 render cmd update saving loading s w g
    loadGameE e0 mRec mEvBgm (i:is) render cmd update saving loading s w g = do
        let (e1, w', next', didErr) = stepGameRecover s w g mRec
            eu = case e1 of Resume f -> f e0; _ -> e1
            mRec' = if not didErr && isInteractiveEvent eu
                      then Just (RecoveryState eu w' next')
                      else mRec
            mEvBgm' = trackActiveEventBgm eu w' mEvBgm
        loadGameE eu mRec' mEvBgm' is render cmd update saving loading s w' (next' i)


-- | Last known good interactive state that can be restored if a later step
--   raises a runtime GameState error (e.g., invalid formula or missing ID).
data RecoveryState = RecoveryState
  { recEvent :: !Event
  , recWorld :: !World
  , recNext  :: !(Input -> GameMachine)
  }

-- | Whether an Event waits for user interaction (and is therefore a safe
--   checkpoint to roll back to on a later runtime error).
isInteractiveEvent :: Event -> Bool
isInteractiveEvent Exit             = False
isInteractiveEvent (SaveGame _ _)   = False
isInteractiveEvent (LoadGame _)     = False
isInteractiveEvent (RequestAiNpc _) = False
isInteractiveEvent None             = False
isInteractiveEvent e                = case nextInputType e of
  WaitClock _ -> False
  _           -> True

formatRuntimeError :: World -> String -> String
formatRuntimeError w msg =
  if language (worldOption w) == ENG
    then "Runtime error occurred:\n" ++ msg ++ "\n\n(Press any key to return to the previous state.)"
    else "実行時エラーが発生しました:\n" ++ msg ++ "\n\n(何かキーを押すと直前の状態に戻ります)"

-- | Step a GameMachine, preserving the Either error so callers can recover
--   instead of terminating the game.
stepGameEither :: Scenario
               -> World
               -> GameMachine
               -> Either String (Event, World, Input -> GameMachine)
stepGameEither s w g =
  let (res, w') = runGameState s w $ run g
  in case res of
       Left msg     -> Left msg
       Right (e, n) -> Right (e, w', n)

-- | Step a GameMachine with automatic rollback to a previous RecoveryState on
--   runtime error. Returns (event, world, nextFn, didError).
stepGameRecover :: Scenario
                -> World
                -> GameMachine
                -> Maybe RecoveryState
                -> (Event, World, Input -> GameMachine, Bool)
stepGameRecover s w g mRec = case stepGameEither s w g of
  Right (e, w', n) -> (e, w', n, False)
  Left msg ->
    let errMsg = formatRuntimeError w msg
    in case mRec of
         Just rec ->
           let restore = GameAuto $ return (recEvent rec, recNext rec)
               wBack   = appendDebugMessage ("[Error] " ++ msg) (recWorld rec)
           in (message errMsg, wBack, const restore, True)
         Nothing ->
           let fallback = scenarioHome s
               wBack    = appendDebugMessage ("[Error] " ++ msg) w
           in (message errMsg, wBack, const fallback, True)

stepGame :: Scenario
         -> World
         -> GameMachine
         -> (Event, World, Input -> GameMachine)
stepGame s w g = let (e, w', n, _) = stepGameRecover s w g Nothing in (e, w', n)


nextInputType :: Event -> InputType
nextInputType e = case e of
    General d
      | isJust (waitTime d) -> WaitClock $ fromJust (waitTime d)
      | needPhrase d        -> SequenceKey
      | otherwise           -> SingleKey
    ShowStatus _ _ d
      | isJust (waitTime d) -> WaitClock $ fromJust (waitTime d)
      | needPhrase d        -> SequenceKey
      | otherwise           -> SingleKey
    SaveGame _ _   -> WaitClock 1
    LoadGame _     -> WaitClock 1
    RequestAiNpc _ -> WaitClock 1
    _              -> SingleKey

-- ==========================================================================

events :: [Event] -> GameMachine -> GameMachine
events es = events' $ map (return (),) es

events' :: [(GameState a, Event)] -> GameMachine -> GameMachine
events' []           next = next
events' ((gs, e):es) next = GameAuto $ gs >> return (clearResumeMenu e, const $ events' es next)
  where
    clearResumeMenu (Resume f) = Resume (withMenuOptions [] . f)
    clearResumeMenu other      = other


selectWhen1 :: Event -> [(Input, GameMachine, Bool)] -> GameMachine
selectWhen1 = selectWhen' " "

selectWhenEsc :: Event -> [(Input, GameMachine, Bool)] -> GameMachine
selectWhenEsc = selectWhen' "\ESC"

selectWhen' :: String -> Event -> [(Input, GameMachine, Bool)] -> GameMachine
selectWhen' k e ns = selectWhen e ns'
  where
    fs ((_,g,True) :_)  = [(Key k, g, True)]
    fs ((_,_,False):cs) = fs cs
    fs []               = []
    ns'                 = fs ns ++ ns

selectWhen :: Event -> [(Input, GameMachine, Bool)] -> GameMachine
selectWhen e ns = GameAuto $ return (e', select' ns)
  where
    keyPairs = [ (k, en) | (Key k, _, en) <- ns ]
    e' = attachMenuFromKeys keyPairs e
    select' ((AnyKey, s1, enable):ns) (Key k) = if enable then s1 else select' ns (Key k)
    select' ((i1, s1, enable):ns) (Key k)     = if i1 `elem` (Key <$> addHiragana k) && enable then s1 else select' ns (Key k)
    select' ((i1, s1, enable):ns) i           = if i == i1 && enable then s1 else select' ns i
    select' [] (Key s)                        = if s /= "" then select' ns (Key "") else selectWhen e ns
    select' [] _                              = selectWhen e ns

select :: Event -> [(Input, GameMachine)] -> GameMachine
select e ns = selectWhen e $ map (\(i, g) -> (i, g, True)) ns

select1 :: Event -> [(Input, GameMachine)] -> GameMachine
select1 e ns = selectWhen1 e $ map (\(i, g) -> (i, g, True)) ns

selectEsc :: Event -> [(Input, GameMachine)] -> GameMachine
selectEsc e ns = selectWhenEsc e $ map (\(i, g) -> (i, g, True)) ns

-- --------------------------------------------------------------------------
addHiragana :: String -> [String]
addHiragana s
    | null s || s == "\n" || s == "\ESC" || all isSpaceChar s = [s]
    | otherwise = nub $ filter (not . null) $
        [s, trimmed, lowered, noSpace, katakanaToHiragana lowered, katakanaToHiragana noSpace]
        ++ catMaybes [R2H.romajiToHiragana lowered, R2H.romajiToHiragana noSpace]
  where
    isSpaceChar c = c == ' ' || c == '\t' || c == '　'
    isDecorChar c = isSpaceChar c || c `elem` ("《》「」『』\"'" :: String)
    trimmed = reverse . dropWhile isDecorChar . reverse . dropWhile isDecorChar $ s
    lowered = toLower <$> trimmed
    noSpace = filter (not . isSpaceChar) lowered
    katakanaToHiragana = map kataToHira
    kataToHira c
      | c >= 'ァ' && c <= 'ヶ' = toEnum (fromEnum c - 0x60)
      | otherwise              = c

-- --------------------------------------------------------------------------

talk :: String -> Int -> Maybe PictureInf -> GameMachine -> GameMachine
talk msg t picInf next = talkSelect msg t picInf (\ev -> events [ev] next)

-- | negative time means enable skip.
talkSelect :: String -> Int -> Maybe PictureInf -> (Event -> GameMachine) -> GameMachine
talkSelect []  _ picInf lastStep = lastStep $ messagePic "" picInf
talkSelect msg t picInf lastStep = ac msgs
  where
    msgs = tail $ reverse $ reverse <$> foldr (\c acc -> (c:head acc):acc) [[]] (reverse msg)
    lstep = lastStep $ messagePic msg picInf
    ac ms = let nstep = if length ms <= 1 then lstep else ac (tail ms);
                cs = [(Key "\ESC", lstep), (Key " ", lstep), (Key "\n", lstep), (Clock, nstep)] ++ [(Key [s], lstep) | s <- ['a'..'z']]
            in select (messageTime t (head ms) picInf) cs


-- ==========================================================================

with :: [GameState a] -> GameMachine -> GameMachine
with gs next = GameAuto $ sequence_ gs >> run next

