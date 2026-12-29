module MCP.Session
  ( McpConfig (..)
  , GameSession (..)
  , ServerState (..)
  , toolOk
  , toolErr
  , initNewSession
  , normalizeWaitMode
  , stepToNextState
  , applyGameInput
  , parseInputString
  , inputToStr
  , buildScreenPayload
  , emitWaitSnapshots
  , buildAndLogFrame
  , logLiveOnly
  , withSession
  , updateSession
  ) where

import PreludeL
import Control.Monad (forM_, when)
import Data.Char (toLower, toUpper)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import System.Random (randomIO)

import Control.CUI (Craphic)
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import Data.Maze (Position (..))
import Data.Manifest (AssetManifest, emptyAssetManifest)
import Data.PlayEvent
import Data.Primitive
import Data.SaveData (loadWorldJson)
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath, resolveScenarioPic)
import Data.ScenarioPack (PackStore)
import Data.World
import Engine.GameAuto (GameMachine, RecoveryState (..), Scenario (..), isInteractiveEvent, nextInputType, stepGameRecover)
import qualified Engine.GameAuto as GA
import Engine.InCastle (inCastle)
import Engine.InEdgeOfTown (inEdgeOfTown)
import Engine.Utils (acOf)
import MCP.Json
import MCP.LiveLog
import MCP.Serialize
import UI.Bridge
  ( buildMazeViewJson
  , renderPicAscii
  , resolveAssetUrl
  , resolvePictureImageUrl
  , resolvePlaceBackground
  , serializeEnemyVisuals
  , serializeVisualEffect
  )

-- ==========================================================================
-- Configuration & Session State
-- ==========================================================================

data McpConfig = McpConfig
  { cfgInitScenario    :: IO (Scenario, InitWorld)
  , cfgDefaultScenario :: !(Maybe FilePath)
  , cfgDefaultPackKey  :: !String
  , cfgFallbackPic     :: PictureInf -> Craphic
  , cfgServerName      :: String
  , cfgServerVer       :: String
  , cfgLiveDir         :: Maybe FilePath
  }

data GameSession = GameSession
  { sessScenario      :: !Scenario
  , sessScenarioPath  :: !(Maybe FilePath)
  , sessAssetManifest :: !AssetManifest
  , sessPackStore     :: !(Maybe PackStore)
  , sessPicOf         :: !(Maybe PictureInf -> Craphic)
  , sessWorld         :: !World
  , sessMachine       :: !GameMachine
  , sessLastEvent     :: !Event
  , sessCurrentEvent  :: !Event
  , sessNextFn        :: !(Input -> GameMachine)
  , sessAutoSkipWait  :: !Bool
  , sessLogWaitMode   :: !String -- ^ "off" | "messages" | "all"
  , sessInputLog      :: ![Input]
  , sessExited        :: !Bool
  , sessVirtualSlots  :: !(Map.Map Int World)
  , sessRecovery      :: !(Maybe RecoveryState)
  }

data ServerState = ServerState
  { stConfig             :: !McpConfig
  , stActiveScenarioPath :: !(Maybe FilePath)
  , stActivePackKey      :: !String
  , stSession            :: !(Maybe GameSession)
  , stSnapshots          :: !(Map.Map String GameSession)
  , stLiveLog            :: !LiveLog
  }

toolOk :: JValue -> JValue
toolOk payload = JObj
  [ "content" .= JArr
      [ JObj
          [ "type" .= JStr "text"
          , "text" .= JStr (encodeJson payload)
          ]
      ]
  , "isError" .= JBool False
  ]

toolErr :: String -> JValue
toolErr msg = JObj
  [ "content" .= JArr
      [ JObj
          [ "type" .= JStr "text"
          , "text" .= JStr (encodeJson (JObj ["error" .= JStr msg]))
          ]
      ]
  , "isError" .= JBool True
  ]

-- ==========================================================================
-- Game Stepping Helpers
-- ==========================================================================

maxAutoWaitSteps :: Int
maxAutoWaitSteps = 200

initNewSession :: McpConfig
               -> Maybe FilePath
               -> String
               -> Maybe Int
               -> Maybe Language
               -> Bool
               -> Bool
               -> String
               -> Maybe FilePath
               -> IO (Either String GameSession)
initNewSession cfg mScPath packKey mSeed mLang dbg autoSkip waitMode mLoadPath = do
  eLoaded <- case mScPath of
    Nothing -> do
      (s, iw) <- cfgInitScenario cfg
      return $ Right (s, iw, emptyAssetManifest, Nothing, maybe mempty (cfgFallbackPic cfg))
    Just scPath -> do
      res <- loadScenarioFromPath inCastle packKey scPath
      return $ case res of
        Left err -> Left ("Failed to load scenario '" ++ scPath ++ "': " ++ err)
        Right ls -> Right
          ( loadedScenario ls
          , loadedInitWorld ls
          , loadedAssetManifest ls
          , Just (loadedPackStore ls)
          , resolveScenarioPic (loadedPictureAAs ls) (cfgFallbackPic cfg)
          )
  case eLoaded of
    Left err -> return (Left err)
    Right (s, iw, am, mStore, picFn) -> do
      seed <- maybe randomIO return mSeed
      let wBase = initWorld iw seed dbg
          wOpt0 = worldOption wBase
          wOpt1 = maybe wOpt0 (\l -> wOpt0 { language = l }) mLang
          w0    = wBase { worldOption = wOpt1 }
      eWorld <- case mLoadPath of
        Nothing -> return (Right w0)
        Just fp -> do
          res <- loadWorldJson (GA.saveContextOf s) fp
          return $ case res of
            Left err       -> Left err
            Right (wl, _)  ->
              let wlOpt = maybe (worldOption wl) (\l -> (worldOption wl) { language = l }) mLang
              in Right wl { worldOption = wlOpt, debugMode = dbg }
      case eWorld of
        Left err -> return (Left err)
        Right wInit -> do
          let startMachine = if place wInit == InEdgeOfTown then inEdgeOfTown else inCastle
              sess0 = GameSession
                { sessScenario      = s
                , sessScenarioPath  = mScPath
                , sessAssetManifest = am
                , sessPackStore     = mStore
                , sessPicOf         = picFn
                , sessWorld         = wInit
                , sessMachine       = startMachine
                , sessLastEvent     = None
                , sessCurrentEvent  = None
                , sessNextFn        = const startMachine
                , sessAutoSkipWait  = autoSkip
                , sessLogWaitMode   = normalizeWaitMode waitMode
                , sessInputLog      = []
                , sessExited        = False
                , sessVirtualSlots  = Map.empty
                , sessRecovery      = Nothing
                }
          (sess1, _, _) <- stepToNextState True sess0 startMachine None
          return (Right sess1)

normalizeWaitMode :: String -> String
normalizeWaitMode s = case map toLower s of
  "off"      -> "off"
  "all"      -> "all"
  "messages" -> "messages"
  _          -> "messages"

-- | Advance a GameMachine once, handling SaveGame/LoadGame virtually and
--   optionally skipping WaitClock events until user input is needed.
--   Also returns skipped (Event, World) snapshots for live viewer replay.
stepToNextState :: Bool -> GameSession -> GameMachine -> Event -> IO (GameSession, [JValue], [(Event, World)])
stepToNextState allowSkip sess0 g0 prevEv = go 0 sess0 g0 prevEv [] []
  where
    s = sessScenario sess0
    go steps sess g e0 acc snaps =
      let (e1, w', nextFn, didErr) = stepGameRecover s (sessWorld sess) g (sessRecovery sess)
      in case e1 of
        Exit ->
          let sess' = sess
                { sessWorld        = w'
                , sessMachine      = g
                , sessLastEvent    = e0
                , sessCurrentEvent = Exit
                , sessNextFn       = nextFn
                , sessExited       = True
                }
          in return (sess', reverse (serializeEvent Exit : acc), reverse snaps)
        RequestAiNpc _ ->
          -- Headless MCP automation defaults to deterministic classic fallback
          let aiInp = AiReply emptyAiFallbackResponse
              sessLogged = sess { sessWorld = appendDebugMessage "AiReply(fallback)" w' }
          in go (steps + 1) sessLogged (nextFn aiInp) e0 (serializeEvent e1 : acc) snaps
        _ -> do
          let (wn, slots', emsg, loaded) = case e1 of
                SaveGame slot _ ->
                  let sl = Map.insert slot w' (sessVirtualSlots sess)
                  in (w', sl, "", False)
                LoadGame slot ->
                  case Map.lookup slot (sessVirtualSlots sess) of
                    Just loadedW -> (loadedW, sessVirtualSlots sess, "", True)
                    Nothing      -> (w', sessVirtualSlots sess, "* no virtual save in slot " ++ show slot ++ " *", False)
                _ -> (w', sessVirtualSlots sess, "", False)
              e2
                | not (null emsg) = changeFlashTime emsg 3000 e0
                | otherwise = case e1 of
                    Resume f -> f e0
                    _        -> e1
              eu = case e2 of
                SaveGame _ _ -> e0
                LoadGame _   -> e0
                _            -> e2
              rec'
                | loaded                              = Nothing
                | not didErr && isInteractiveEvent eu = Just (RecoveryState eu wn nextFn)
                | otherwise                           = sessRecovery sess
              sess' = sess
                { sessWorld        = wn
                , sessMachine      = g
                , sessLastEvent    = e0
                , sessCurrentEvent = eu
                , sessNextFn       = nextFn
                , sessExited       = False
                , sessVirtualSlots = slots'
                , sessRecovery     = rec'
                }
              itype = nextInputType e2
              shouldSkip = allowSkip && sessAutoSkipWait sess && steps < maxAutoWaitSteps && case itype of
                WaitClock _ -> True
                _           -> False
              isSaveLoad = case e2 of
                SaveGame _ _ -> True
                LoadGame _   -> True
                _            -> False
          if shouldSkip
            then
              let evSummary = serializeEvent eu
                  snaps' = if isSaveLoad then snaps else (eu, wn) : snaps
                  sessLogged = sess' { sessWorld = appendDebugMessage "Clock(auto)" wn }
              in go (steps + 1) sessLogged (nextFn Clock) eu (evSummary : acc) snaps'
            else
              return (sess', reverse acc, reverse snaps)

applyGameInput :: GameSession -> Input -> IO (GameSession, [JValue], [(Event, World)])
applyGameInput sess inp =
  if sessExited sess
    then return (sess, [], [])
    else
      let w0 = sessWorld sess
          w1 = appendDebugMessage (show inp) w0
          sess1 = sess { sessWorld = w1, sessInputLog = sessInputLog sess ++ [inp] }
          nextG = sessNextFn sess inp
      in stepToNextState True sess1 nextG (sessCurrentEvent sess)

parseInputString :: Bool -> String -> Input
parseInputString True raw = Key raw
parseInputString False s = case map toUpper s of
  "ESC"      -> Key "\ESC"
  "<ESC>"    -> Key "\ESC"
  "\\ESC"    -> Key "\ESC"
  "\\X1B"    -> Key "\ESC"
  "ENTER"    -> Key "\n"
  "<ENTER>"  -> Key "\n"
  "\\N"      -> Key "\n"
  "RETURN"   -> Key "\n"
  "SPACE"    -> Key " "
  "<SPACE>"  -> Key " "
  "CLOCK"    -> Clock
  _          -> Key s

-- Build standard response payload with screen text + event + compact place summary
buildScreenPayload :: McpConfig -> GameSession -> [JValue] -> IO JValue
buildScreenPayload _ sess intermediates = do
  screenTxt <- renderEventText (sessScenario sess) (sessPicOf sess) (sessCurrentEvent sess) (sessWorld sess)
  return $ JObj
    [ "screen"             .= JStr screenTxt
    , "event"              .= serializeEvent (sessCurrentEvent sess)
    , "place"              .= serializePlace (place (sessWorld sess))
    , "scenarioName"       .= JStr (scenarioName (sessScenario sess))
    , "scenarioPath"       .= jMaybe JStr (sessScenarioPath sess)
    , "exited"             .= JBool (sessExited sess)
    , "intermediateEvents" .= JArr intermediates
    , "inputCount"         .= jIntVal (length (sessInputLog sess))
    ]

-- | Emit intermediate WaitClock snapshots according to sessLogWaitMode.
emitWaitSnapshots :: IORef ServerState -> McpConfig -> GameSession -> String -> [(Event, World)] -> IO ()
emitWaitSnapshots stRef _ sess inputLabel snaps = do
  let mode = sessLogWaitMode sess
      selected = case mode of
        "off"      -> []
        "all"      -> snaps
        _          -> dedupWaitSnaps snaps
  st <- readIORef stRef
  forM_ selected $ \(ev, w) -> do
    (screenTxt, screenSgr) <- renderEventTextAndStyle (sessScenario sess) (sessPicOf sess) ev w
    let evJson = serializeEvent ev
        note   = fromMaybe "" (waitSnapText ev)
    frameJ <- makeLiveFrameWith sess ev w ("WAIT:" ++ inputLabel) screenTxt screenSgr evJson note True
    emitLiveFrame (stLiveLog st) frameJ

waitSnapText :: Event -> Maybe String
waitSnapText ev = case ev of
  General d         -> pick d
  ShowStatus _ _ d  -> pick d
  ShowMap m _ _ _   -> let t = clean m in if null t then Nothing else Just t
  _                 -> Nothing
  where
    pick d = case messageBox d of
      Just m | not (null (clean m)) -> Just (clean m)
      _ -> case flashBox d of
        Just f | not (null (clean f)) -> Just (clean f)
        _                             -> Nothing
    clean = unwords . words . stripMarkup

dedupWaitSnaps :: [(Event, World)] -> [(Event, World)]
dedupWaitSnaps = go []
  where
    go acc [] = acc
    go acc (cur@(ev, _):rest) = case waitSnapText ev of
      Nothing -> go acc rest
      Just txt -> case reverse acc of
        [] -> go [cur] rest
        ((prevEv, _):_) -> case waitSnapText prevEv of
          Just prevTxt
            | prevTxt == txt           -> go acc rest
            | prevTxt `isPrefixOf` txt -> go (init acc ++ [cur]) rest
          _ -> go (acc ++ [cur]) rest

-- | Emit a viewer-friendly frame snapshot and return the standard MCP payload.
buildAndLogFrame :: IORef ServerState -> McpConfig -> GameSession -> String -> [JValue] -> [(Event, World)] -> String -> IO JValue
buildAndLogFrame stRef cfg sess inputLabel intermediates snaps fallbackNote = do
  emitWaitSnapshots stRef cfg sess inputLabel snaps
  let ev = sessCurrentEvent sess
      w  = sessWorld sess
  (screenTxt, screenSgr) <- renderEventTextAndStyle (sessScenario sess) (sessPicOf sess) ev w
  st <- readIORef stRef
  let evJson = serializeEvent ev
      note   = pickNote intermediates fallbackNote
  frameJ <- makeLiveFrameWith sess ev w inputLabel screenTxt screenSgr evJson note False
  emitLiveFrame (stLiveLog st) frameJ
  return $ JObj
    [ "screen"             .= JStr screenTxt
    , "event"              .= evJson
    , "place"              .= serializePlace (place w)
    , "scenarioName"       .= JStr (scenarioName (sessScenario sess))
    , "scenarioPath"       .= jMaybe JStr (sessScenarioPath sess)
    , "exited"             .= JBool (sessExited sess)
    , "intermediateEvents" .= JArr intermediates
    , "inputCount"         .= jIntVal (length (sessInputLog sess))
    ]

logLiveOnly :: IORef ServerState -> McpConfig -> GameSession -> String -> [JValue] -> [(Event, World)] -> String -> IO ()
logLiveOnly stRef cfg sess inputLabel intermediates snaps fallbackNote = do
  emitWaitSnapshots stRef cfg sess inputLabel snaps
  let ev = sessCurrentEvent sess
      w  = sessWorld sess
  (screenTxt, screenSgr) <- renderEventTextAndStyle (sessScenario sess) (sessPicOf sess) ev w
  st <- readIORef stRef
  let evJson = serializeEvent ev
      note   = pickNote intermediates fallbackNote
  frameJ <- makeLiveFrameWith sess ev w inputLabel screenTxt screenSgr evJson note False
  emitLiveFrame (stLiveLog st) frameJ

pickNote :: [JValue] -> String -> String
pickNote evs fallback =
  let raw = [ cleanStr m
            | e <- evs
            , Just d <- [jLookup "display" e]
            , Just m <- [firstJust (jLookupStr "messageBox" d) (jLookupStr "flashBox" d)]
            ]
      nonEmpty = filter (not . null) raw
      dedup = foldl mergeMsg [] nonEmpty
  in case dedup of
       [] -> fallback
       _  -> take 120 (last dedup)
  where
    firstJust (Just x) _ = Just x
    firstJust Nothing  y = y
    cleanStr = unwords . words
    mergeMsg [] m = [m]
    mergeMsg acc m
      | last acc `isPrefixOf` m = init acc ++ [m]
      | last acc == m           = acc
      | otherwise               = acc ++ [m]

makeLiveFrameWith :: GameSession -> Event -> World -> String -> String -> String -> JValue -> String -> Bool -> IO JValue
makeLiveFrameWith sess ev w inputLabel screenTxt screenSgr evJson note isWait = do
  let s      = sessScenario sess
      am     = sessAssetManifest sess
      mStore = sessPackStore sess
      mScP   = sessScenarioPath sess
      picFn  = sessPicOf sess
      pName = case place w of
        InCastle               -> "InCastle"
        Tavern                 -> "Tavern"
        Inn                    -> "Inn"
        TradingPost            -> "TradingPost"
        Temple                 -> "Temple"
        InEdgeOfTown           -> "InEdgeOfTown"
        TrainingGrounds        -> "TrainingGrounds"
        EnteringMaze           -> "EnteringMaze"
        TotalAnnihilation      -> "TotalAnnihilation"
        InMaze _               -> "InMaze"
        InBattle _ _           -> "InBattle"
        FindTreasureChest _ _  -> "FindTreasureChest"
        Camping _ _            -> "Camping"
      mPos = case place w of
        InMaze p              -> Just p
        InBattle p _          -> Just p
        FindTreasureChest p _ -> Just p
        Camping p _           -> Just p
        _                     -> Nothing
      posStr = maybe "" (\p -> show (x p) ++ "," ++ show (y p) ++ "," ++ show (z p) ++ " " ++ show (direction p)) mPos
      partyArr =
        [ let acVal = case GA.runGameState s w (acOf (Left c)) of
                (Right v, _) -> v
                _            -> 99
              mBattleCmd = case [cmd | Command cmd <- Chara.statusErrors c] of
                (cmd:_) -> Just cmd
                []      -> Nothing
              realErrs = filter (not . (`areSameStatusError` Command "")) (Chara.statusErrors c)
              stTxt    = langText w (EnJp (toStatusTextEN realErrs) (toStatusText realErrs))
          in JObj
            [ "id"            .= jIntVal (characterId cid)
            , "name"          .= JStr (Chara.name c)
            , "job"           .= JStr (Chara.jobID (Chara.job c))
            , "alignment"     .= JStr (show (Chara.alignment c))
            , "lv"            .= jIntVal (Chara.lv c)
            , "ac"            .= jIntVal acVal
            , "hp"            .= jIntVal (Chara.hp c)
            , "maxhp"         .= jIntVal (Chara.maxhp c)
            , "gold"          .= jIntVal (Chara.gold c)
            , "exp"           .= jIntVal (Chara.exp c)
            , "status"        .= JStr (unwords (map (\se -> case se of Command cmd -> cmd; _ -> show se) (Chara.statusErrors c)))
            , "statusText"    .= JStr stTxt
            , "battleCommand" .= jMaybe JStr mBattleCmd
            ]
        | cid <- party w
        , Just c <- [Map.lookup cid (allCharacters w)]
        ]
      enemyArr = case place w of
        InBattle _ ess ->
          [ JObj
              [ "line"   .= jIntVal lineNo
              , "count"  .= jIntVal (length es)
              , "active" .= jIntVal (length (filter (null . Enemy.statusErrors) es))
              , "detail" .= JStr (unwords [langText w (if Enemy.determined e then Enemy.name (Enemy.define e) else Enemy.nameUndetermined (Enemy.define e)) ++ "(" ++ show (Enemy.hp e) ++ "/" ++ show (Enemy.maxhp e) ++ ")" | e <- es])
              ]
          | (lineNo, es) <- zip [1 :: Int ..] ess
          ]
        _ -> []
      mEventPic = case ev of
        General d        -> picture d
        ShowStatus _ _ d -> picture d
        _                -> Nothing
      picAscii = renderPicAscii picFn mEventPic
      statusJ  = case ev of
        ShowStatus cid his _ ->
          case Map.lookup cid (allCharacters w) of
            Just c  -> JObj
              [ "character"      .= serializeCharacter s w cid c
              , "highlightItems" .= jMaybe (JArr . map (JStr . Chara.itemPosToText)) his
              ]
            Nothing -> JNull
        _ -> JNull
  mazeJ <- buildMazeViewJson mStore mScP s w am ev
  bgAsset <- case resolvePlaceBackground am (place w) of
    Nothing -> return Nothing
    Just p  -> Just <$> resolveAssetUrl mStore mScP p
  picImagePath <- case mEventPic of
    Nothing  -> return Nothing
    Just pi0 -> resolvePictureImageUrl mStore mScP pi0
  enemyVisJ <- serializeEnemyVisuals picFn mStore mScP am w (place w)
  let guiJ = JObj
        [ "mazeView"         .= mazeJ
        , "backgroundPath"   .= jMaybe JStr bgAsset
        , "pictureImagePath" .= jMaybe JStr picImagePath
        , "pictureAscii"     .= jMaybe JStr picAscii
        , "enemyVisuals"     .= enemyVisJ
        , "effects"          .= serializeVisualEffect (eventVisualEffect ev)
        , "minimapType"      .= JStr (show (minimapType (worldOption w)))
        , "language"         .= JStr (show (language (worldOption w)))
        , "event"            .= evJson
        , "statusScreen"     .= statusJ
        ]
  return $ JObj
    [ "input"      .= JStr inputLabel
    , "screen"     .= JStr screenTxt
    , "screenSgr"  .= JStr screenSgr
    , "place"      .= JStr pName
    , "placeLabel" .= jMaybe JStr (GA.placeDisplayName (GA.scenarioTownNames (GA.scenarioOption s)) (language (worldOption w)) (place w))
    , "pos"        .= JStr posStr
    , "time"       .= jIntVal (globalTime w)
    , "inputCount" .= jIntVal (length (sessInputLog sess))
    , "exited"     .= JBool (sessExited sess)
    , "note"       .= JStr note
    , "eventType"  .= JStr (fromMaybe "None" (jLookupStr "type" evJson))
    , "isWait"     .= JBool isWait
    , "party"      .= JArr partyArr
    , "enemies"    .= JArr enemyArr
    , "gui"        .= guiJ
    ]

withSession :: IORef ServerState -> (McpConfig -> GameSession -> IO JValue) -> IO JValue
withSession stRef f = do
  st <- readIORef stRef
  case stSession st of
    Nothing   -> return (toolErr "No active game session. Call start_game first.")
    Just sess -> f (stConfig st) sess

updateSession :: IORef ServerState -> GameSession -> IO ()
updateSession stRef sess =
  modifyIORef' stRef (\st -> st { stSession = Just sess })

inputToStr :: Input -> String
inputToStr Clock      = "CLOCK"
inputToStr AnyKey     = "ANYKEY"
inputToStr Abort      = "ABORT"
inputToStr (Key "\ESC") = "ESC"
inputToStr (Key "\n")   = "ENTER"
inputToStr (Key " ")    = "SPACE"
inputToStr (Key s)      = s
inputToStr (AiReply r)  = "AI_REPLY:" ++ aipReply r

