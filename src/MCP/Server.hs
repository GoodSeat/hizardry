module MCP.Server
  ( runMcpServer
  , McpConfig (..)
  ) where

import PreludeL
import Control.Monad (forM, forM_, when)
import Data.Char (toLower, toUpper)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (delete, isPrefixOf, isSuffixOf, sort)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.IO
  ( BufferMode (LineBuffering)
  , hFlush
  , hIsEOF
  , hPutStrLn
  , hSetBuffering
  , hSetEncoding
  , stderr
  , stdin
  , stdout
  , utf8
  )
import System.Random (mkStdGen, randomIO)
import Text.Read (readMaybe)

import Control.CUI (Craphic)
import Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Items as Item
import Data.Maze (Position (..))
import qualified Data.Maze as Maze
import Data.Manifest (AssetManifest, emptyAssetManifest)
import Data.PlayEvent
import Data.Primitive
import Data.SaveData (saveWorldJson, loadWorldJson)
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath, resolveScenarioPic)
import Data.ScenarioPack (PackStore, defaultPackKey, packDirectoryToHizpack)
import Data.World
import Engine.GameAuto (GameMachine, RecoveryState (..), Scenario (..), isInteractiveEvent, nextInputType, stepGameRecover)
import qualified Engine.GameAuto as GA
import Engine.InCastle (inCastle)
import Engine.InEdgeOfTown (inEdgeOfTown)
import Engine.InMaze (encountEnemy, enterWithoutEncount)
import Engine.Utils (acOf)
import MCP.Json
import MCP.LiveLog
import MCP.Serialize
import UI.Bridge
  ( buildMazeViewJson
  , probeFilterOffset
  , renderPicAscii
  , resolveAssetUrl
  , resolvePictureImageUrl
  , resolvePlaceBackground
  , serializeEnemyVisuals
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

-- ==========================================================================
-- Main JSON-RPC Loop (stdio, UTF-8, newline-delimited)
-- ==========================================================================

runMcpServer :: McpConfig -> IO ()
runMcpServer cfg = do
  hSetEncoding stdin  utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetBuffering stdin  LineBuffering
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering

  liveLog <- initLiveLog (cfgLiveDir cfg)
  stRef <- newIORef (ServerState cfg (cfgDefaultScenario cfg) (cfgDefaultPackKey cfg) Nothing Map.empty liveLog)
  loop stRef
  where
    loop stRef = do
      eof <- hIsEOF stdin
      when (not eof) $ do
        line <- getLine
        let trimmed = dropWhile (== '\r') line
        when (not (null trimmed)) $
          case parseJson trimmed of
            Left err -> do
              let resp = rpcError JNull (-32700) ("Parse error: " ++ err)
              putStrLn (encodeJson resp)
              hFlush stdout
            Right req -> do
              mResp <- handleRpc stRef req
              case mResp of
                Just resp -> do
                  putStrLn (encodeJson resp)
                  hFlush stdout
                Nothing -> return ()
        loop stRef

rpcResult :: JValue -> JValue -> JValue
rpcResult reqId result = JObj
  [ "jsonrpc" .= JStr "2.0"
  , "id"      .= reqId
  , "result"  .= result
  ]

rpcError :: JValue -> Int -> String -> JValue
rpcError reqId code msg = JObj
  [ "jsonrpc" .= JStr "2.0"
  , "id"      .= reqId
  , "error"   .= JObj
      [ "code"    .= jIntVal code
      , "message" .= JStr msg
      ]
  ]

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

handleRpc :: IORef ServerState -> JValue -> IO (Maybe JValue)
handleRpc stRef req = do
  let mId     = jLookup "id" req
      mMethod = jLookupStr "method" req
      params  = fromMaybe (JObj []) (jLookup "params" req)
  case (mMethod, mId) of
    -- Notifications (no id): never send a response
    (Just "notifications/initialized", Nothing) -> return Nothing
    (Just _, Nothing) -> return Nothing

    (Just "initialize", Just reqId) -> do
      st <- readIORef stRef
      let cfg = stConfig st
          clientVer = fromMaybe "2024-11-05" (jLookupStr "protocolVersion" params)
          res = JObj
            [ "protocolVersion" .= JStr clientVer
            , "capabilities" .= JObj
                [ "tools" .= JObj [] ]
            , "serverInfo" .= JObj
                [ "name"    .= JStr (cfgServerName cfg)
                , "version" .= JStr (cfgServerVer cfg)
                ]
            ]
      return (Just (rpcResult reqId res))

    (Just "ping", Just reqId) ->
      return (Just (rpcResult reqId (JObj [])))

    (Just "tools/list", Just reqId) ->
      return (Just (rpcResult reqId (JObj ["tools" .= toolDefinitions])))

    (Just "tools/call", Just reqId) -> do
      case jLookupStr "name" params of
        Nothing -> return (Just (rpcError reqId (-32602) "Missing tool name"))
        Just name -> do
          let args = fromMaybe (JObj []) (jLookup "arguments" params)
          res <- dispatchTool stRef name args
          return (Just (rpcResult reqId res))

    (Just m, Just reqId) ->
      return (Just (rpcError reqId (-32601) ("Method not found: " ++ m)))

    (Nothing, Just reqId) ->
      return (Just (rpcError reqId (-32600) "Invalid Request: missing method"))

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
                  sessLogged = sess' { sessWorld = wn { debugMessage = "Clock(auto)" : debugMessage wn } }
              in go (steps + 1) sessLogged (nextFn Clock) eu (evSummary : acc) snaps'
            else
              return (sess', reverse acc, reverse snaps)

applyGameInput :: GameSession -> Input -> IO (GameSession, [JValue], [(Event, World)])
applyGameInput sess inp =
  if sessExited sess
    then return (sess, [], [])
    else
      let w0 = sessWorld sess
          w1 = w0 { debugMessage = show inp : debugMessage w0 }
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
        Gilgamesh'sTavern      -> "Gilgamesh'sTavern"
        Adventure'sInn         -> "Adventure'sInn"
        Boltac'sTradingPost    -> "Boltac'sTradingPost"
        TempleOfCant           -> "TempleOfCant"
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
            , "job"           .= JStr (jobID (Chara.job c))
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
              , "highlightItems" .= jMaybe (JArr . map (JStr . itemPosToText)) his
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
        , "effects"          .= JObj
            [ "frame" .= let (fx, fy) = probeFilterOffset (frameTrans w) in JArr [jIntVal fx, jIntVal fy]
            , "enemy" .= let (ex, ey) = probeFilterOffset (enemyTrans w) in JArr [jIntVal ex, jIntVal ey]
            , "scene" .= let (sx, sy) = probeFilterOffset (sceneTrans w) in JArr [jIntVal sx, jIntVal sy]
            ]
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

-- ==========================================================================
-- Tool Definitions
-- ==========================================================================

prop :: String -> String -> String -> (String, JValue)
prop name typ desc = name .= JObj ["type" .= JStr typ, "description" .= JStr desc]

toolDef :: String -> String -> [(String, JValue)] -> [String] -> JValue
toolDef name desc props req = JObj
  [ "name"        .= JStr name
  , "description" .= JStr desc
  , "inputSchema" .= JObj
      [ "type"       .= JStr "object"
      , "properties" .= JObj props
      , "required"   .= jStrList req
      ]
  ]

toolDefinitions :: JValue
toolDefinitions = JArr
  [ toolDef "list_scenarios"
      "List available scenarios (built-in Scenario 1 plus plain directories and encrypted .hizpack archives under scenarios/)."
      []
      []
  , toolDef "validate_scenario"
      "Load and validate an external scenario pack (plain directory or .hizpack) from disk, reporting any parse errors or broken ID references."
      [ prop "path" "string" "Path to scenario directory (e.g. 'scenarios/my_dungeon') or .hizpack file."
      , prop "key"  "string" "Optional encryption key for custom-keyed .hizpack files."
      ]
      ["path"]
  , toolDef "pack_scenario"
      "Package a plain external scenario directory (JSON, ASCII art, images, textures, audio) into a spoiler-free encrypted .hizpack archive."
      [ prop "sourceDir"  "string" "Source scenario directory (e.g. 'scenarios/my_dungeon')."
      , prop "outputPath" "string" "Destination .hizpack file path (e.g. 'scenarios/my_dungeon.hizpack')."
      , prop "key"        "string" "Optional custom encryption key (defaults to engine standard pack key)."
      ]
      ["sourceDir", "outputPath"]
  , toolDef "start_game"
      "Start or restart a Hizardry game session in memory, hot-reloading the scenario pack from disk without restarting MCP."
      [ prop "scenarioPath" "string"  "Optional path to external scenario dir or .hizpack (hot-reloads from disk!). Pass 'builtin' or '' to switch back to built-in Scenario 1."
      , prop "key"          "string"  "Optional encryption key when loading a custom-keyed .hizpack."
      , prop "seed"         "integer" "Optional RNG seed for deterministic playtesting."
      , prop "language"     "string"  "UI language: 'JPN' or 'ENG'."
      , prop "debugMode"    "boolean" "Enable debugMode (default true)."
      , prop "autoSkipWait" "boolean" "Automatically advance WaitClock events until player input is needed (default true)."
      , prop "logWaitMode"  "string"  "Live viewer WaitClock logging mode: 'messages' (default, deduplicated completed messages), 'all' (every frame including typewriter), or 'off'."
      , prop "loadFile"     "string"  "Optional save file path to load as initial world state."
      ]
      []
  , toolDef "send_input"
      "Send a single key or text input to the active game session and return the updated screen and event."
      [ prop "input" "string"  "Key or text to send. Special names: 'ESC', 'ENTER', 'SPACE', 'CLOCK'."
      , prop "raw"   "boolean" "If true, send the exact string as Key without special-name translation."
      ]
      ["input"]
  , toolDef "send_inputs"
      "Send a sequence of inputs in order (useful for fast navigation or batch testing) and return the final screen plus event summaries."
      [ "inputs" .= JObj
          [ "type" .= JStr "array"
          , "items" .= JObj ["type" .= JStr "string"]
          , "description" .= JStr "Sequence of inputs (same format as send_input)."
          ]
      , prop "raw" "boolean" "If true, treat each entry as a literal Key string."
      ]
      ["inputs"]
  , toolDef "advance_clock"
      "Send Clock events explicitly to step through timed messages or animations."
      [ prop "steps" "integer" "Number of Clock ticks to advance (default 1, max 200)."
      ]
      []
  , toolDef "get_screen"
      "Render the current game screen as plain UTF-8 text (no ANSI codes) alongside structured Event metadata."
      []
      []
  , toolDef "get_state"
      "Return structured JSON of the full World state: place, party stats/items/spells, battle enemies, flags, shop stock, options."
      []
      []
  , toolDef "get_maze_info"
      "Inspect a maze floor: ASCII map, dimensions, event tiles, encounter tiles, and room battle tiles."
      [ prop "z" "integer" "Floor index (0 = B1F, 1 = B2F, ...). Defaults to current floor or 0."
      ]
      []
  , toolDef "inspect_database"
      "Inspect immutable scenario definitions for balance analysis and tuning."
      [ prop "category" "string"  "One of: summary, formulas, enemies, items, spells, jobs, races."
      , prop "id"       "integer" "Optional numeric ID to fetch a single enemy, item, or spell."
      ]
      ["category"]
  , toolDef "save_snapshot"
      "Save the current in-memory session (including automaton continuation and RNG state) under a name for rollback or A/B testing."
      [ prop "name" "string" "Snapshot name."
      ]
      ["name"]
  , toolDef "load_snapshot"
      "Restore a previously saved in-memory snapshot."
      [ prop "name" "string" "Snapshot name."
      ]
      ["name"]
  , toolDef "list_snapshots"
      "List all saved in-memory snapshot names."
      []
      []
  , toolDef "save_to_file"
      "Write the current World state to a standard Hizardry save file."
      [ prop "path" "string" "Destination file path."
      ]
      ["path"]
  , toolDef "load_from_file"
      "Load a World state from a standard Hizardry save file and restart at Castle or Edge of Town."
      [ prop "path" "string" "Source file path."
      ]
      ["path"]
  , toolDef "get_input_log"
      "Return the recorded input sequence for the current session for bug reproduction or regression testing."
      []
      []
  , toolDef "replay_inputs"
      "Restart a new game with a given seed and replay an input list to reproduce a state or test a scenario change."
      [ prop "seed"         "integer" "RNG seed for the replay."
      , prop "language"     "string"  "Optional UI language: 'JPN' or 'ENG'."
      , prop "debugMode"    "boolean" "Optional debugMode flag."
      , "inputs" .= JObj
          [ "type" .= JStr "array"
          , "items" .= JObj ["type" .= JStr "string"]
          , "description" .= JStr "Input sequence to replay."
          ]
      ]
      ["seed", "inputs"]
  , toolDef "teleport"
      "Jump directly to Castle, Edge of Town, or a maze coordinate with synchronized automaton state (for testing/tuning)."
      [ prop "destination" "string"  "Optional: 'castle', 'edge_of_town', or 'maze' (default 'maze' if x/y/z given)."
      , prop "x"           "integer" "Maze X coordinate."
      , prop "y"           "integer" "Maze Y coordinate."
      , prop "z"           "integer" "Maze floor index (0 = B1F)."
      , prop "direction"   "string"  "Facing direction: 'N', 'E', 'S', or 'W' (default 'N')."
      ]
      []
  , toolDef "start_battle"
      "Force an encounter with a specific EnemyID (useful for combat balance testing and drop verification)."
      [ prop "enemyId"      "integer" "Enemy ID to encounter."
      , prop "isRoomBattle" "boolean" "Whether this counts as a room battle (default false)."
      ]
      ["enemyId"]
  , toolDef "update_character"
      "Directly modify a character's stats, HP, MP, gold, exp, level, status errors, or full heal (for testing/tuning)."
      [ prop "characterId"     "integer" "Target CharacterID."
      , prop "hp"              "integer" "Set HP."
      , prop "maxhp"           "integer" "Set MaxHP."
      , prop "gold"            "integer" "Set gold."
      , prop "exp"             "integer" "Set experience points."
      , prop "lv"              "integer" "Set level."
      , prop "age"             "integer" "Set age."
      , prop "fullHeal"        "boolean" "If true, restore HP to MaxHP, MP to MaxMP, and clear status errors."
      , prop "clearStatus"     "boolean" "If true, clear all status errors."
      , prop "str"             "integer" "Set strength."
      , prop "iq"              "integer" "Set I.Q."
      , prop "pie"             "integer" "Set piety."
      , prop "vit"             "integer" "Set vitality."
      , prop "agi"             "integer" "Set agility."
      , prop "luk"             "integer" "Set luck."
      ]
      ["characterId"]
  , toolDef "give_item"
      "Give an item to a character (respecting or checking the 10-item limit)."
      [ prop "characterId" "integer" "Target CharacterID."
      , prop "itemId"      "integer" "ItemID to grant."
      , prop "identified"  "boolean" "Whether the item is identified (default true)."
      ]
      ["characterId", "itemId"]
  , toolDef "remove_item"
      "Remove an item from a character by 0-based inventory index."
      [ prop "characterId" "integer" "Target CharacterID."
      , prop "index"       "integer" "0-based inventory index."
      ]
      ["characterId", "index"]
  , toolDef "set_event_flag"
      "Set a global scenario event flag value by index."
      [ prop "index" "integer" "Flag index (>= 0)."
      , prop "value" "integer" "New integer value."
      ]
      ["index", "value"]
  , toolDef "set_option"
      "Adjust WorldOption / debug flags on the active session."
      [ prop "language"         "string"  "'JPN' or 'ENG'."
      , prop "minimapType"      "string"  "'Disable', 'Normal', or 'AlwaysN'."
      , prop "hpHealType"       "string"  "'Classic', 'CureWhenInn', or 'CureWhenReturnCastle'."
      , prop "ignoreAlignment"  "boolean" "Allow mixing Good and Evil in party."
      , prop "waitTimeInBattle" "integer" "Battle message wait time in ms (0 = wait for key)."
      , prop "debugMode"        "boolean" "Toggle debugMode."
      , prop "autoSkipWait"     "boolean" "Toggle automatic WaitClock skipping in MCP."
      , prop "logWaitMode"      "string"  "Live viewer WaitClock logging mode: 'messages', 'all', or 'off'."
      ]
      []
  , toolDef "set_random_seed"
      "Replace the current World's RNG seed for controlled probability testing."
      [ prop "seed" "integer" "New integer RNG seed."
      ]
      ["seed"]
  ]

-- ==========================================================================
-- Tool Dispatch
-- ==========================================================================

parseLang :: String -> Maybe Language
parseLang s = case map toUpper s of
  "JPN" -> Just JPN
  "JA"  -> Just JPN
  "ENG" -> Just ENG
  "EN"  -> Just ENG
  _     -> Nothing

parseDir :: String -> Maybe Maze.Direction
parseDir s = case map toUpper s of
  "N" -> Just Maze.N
  "E" -> Just Maze.E
  "S" -> Just Maze.S
  "W" -> Just Maze.W
  _   -> Nothing

dispatchTool :: IORef ServerState -> String -> JValue -> IO JValue
dispatchTool stRef name args = case name of
  "list_scenarios" -> do
    st <- readIORef stRef
    scDirExists <- doesDirectoryExist "scenarios"
    entries <- if scDirExists then sort <$> listDirectory "scenarios" else return []
    extItems <- forM entries $ \e -> do
      let full = "scenarios/" ++ e
      isDir <- doesDirectoryExist full
      if isDir
        then do
          hasMeta <- doesFileExist (full ++ "/scenario.json")
          if hasMeta
            then return $ Just $ JObj
              [ "path"      .= JStr full
              , "kind"      .= JStr "directory"
              , "encrypted" .= JBool False
              ]
            else return Nothing
        else if ".hizpack" `isSuffixOf` map toLower e
          then return $ Just $ JObj
            [ "path"      .= JStr full
            , "kind"      .= JStr "hizpack"
            , "encrypted" .= JBool True
            ]
          else return Nothing
    let builtinEntry = JObj
          [ "path"      .= JStr "builtin"
          , "kind"      .= JStr "builtin"
          , "encrypted" .= JBool False
          ]
        allSc = builtinEntry : [ x | Just x <- extItems ]
    return $ toolOk $ JObj
      [ "activeScenarioPath" .= JStr (fromMaybe "builtin" (stActiveScenarioPath st))
      , "scenarios"          .= JArr allSc
      ]

  "validate_scenario" ->
    case jLookupStr "path" args of
      Nothing -> return (toolErr "Missing required parameter: path")
      Just scPath -> do
        let key = fromMaybe defaultPackKey (jLookupStr "key" args)
        res <- loadScenarioFromPath inCastle key scPath
        case res of
          Left err -> return $ toolOk $ JObj
            [ "valid" .= JBool False
            , "path"  .= JStr scPath
            , "error" .= JStr err
            ]
          Right ls ->
            let s  = loadedScenario ls
                ws = loadedWarnings ls
            in return $ toolOk $ JObj
              [ "valid"        .= JBool (null ws)
              , "path"         .= JStr scPath
              , "scenarioName" .= JStr (scenarioName s)
              , "warningCount" .= jIntVal (length ws)
              , "warnings"     .= jStrList ws
              , "counts"       .= JObj
                  [ "races"   .= jIntVal (length (racies s))
                  , "jobs"    .= jIntVal (length (jobs s))
                  , "spells"  .= jIntVal (Map.size (GA.spells s))
                  , "items"   .= jIntVal (Map.size (GA.items s))
                  , "enemies" .= jIntVal (Map.size (enemies s))
                  , "events"  .= jIntVal (Map.size (mazeEvents s))
                  ]
              ]

  "pack_scenario" ->
    case (jLookupStr "sourceDir" args, jLookupStr "outputPath" args) of
      (Just srcDir, Just outPath) -> do
        let key = fromMaybe defaultPackKey (jLookupStr "key" args)
        res <- packDirectoryToHizpack key srcDir outPath
        case res of
          Left err -> return (toolErr ("Pack failed: " ++ err))
          Right n  -> return $ toolOk $ JObj
            [ "ok"          .= JBool True
            , "sourceDir"   .= JStr srcDir
            , "outputPath"  .= JStr outPath
            , "packedFiles" .= jIntVal n
            ]
      _ -> return (toolErr "Missing required parameters: sourceDir and outputPath")

  "start_game" -> do
    st <- readIORef stRef
    let mSeed    = jLookupInt "seed" args
        mLang    = jLookupStr "language" args >>= parseLang
        dbg      = fromMaybe True (jLookupBool "debugMode" args)
        autoSkip = fromMaybe True (jLookupBool "autoSkipWait" args)
        waitMode = fromMaybe "messages" (jLookupStr "logWaitMode" args)
        mLoad    = jLookupStr "loadFile" args
        nextPath = case jLookupStr "scenarioPath" args of
          Nothing        -> stActiveScenarioPath st
          Just ""        -> Nothing
          Just "builtin" -> Nothing
          Just p         -> Just p
        nextKey  = fromMaybe (stActivePackKey st) (jLookupStr "key" args)
    res <- initNewSession (stConfig st) nextPath nextKey mSeed mLang dbg autoSkip waitMode mLoad
    case res of
      Left err -> return (toolErr err)
      Right sess -> do
        modifyIORef' stRef (\s -> s { stActiveScenarioPath = nextPath, stActivePackKey = nextKey, stSession = Just sess })
        emitLiveReset (stLiveLog st) ("start_game:" ++ scenarioName (sessScenario sess))
        payload <- buildAndLogFrame stRef (stConfig st) sess "START" [] [] ("ゲーム開始 (" ++ scenarioName (sessScenario sess) ++ ")")
        return (toolOk payload)

  "send_input" -> withSession stRef $ \cfg sess ->
    case jLookupStr "input" args of
      Nothing -> return (toolErr "Missing required parameter: input")
      Just rawStr -> do
        let raw = fromMaybe False (jLookupBool "raw" args)
            inp = parseInputString raw rawStr
        (sess', inter, snaps) <- applyGameInput sess inp
        updateSession stRef sess'
        payload <- buildAndLogFrame stRef cfg sess' rawStr inter snaps ""
        return (toolOk payload)

  "send_inputs" -> withSession stRef $ \cfg sess ->
    case jLookupArr "inputs" args of
      Nothing -> return (toolErr "Missing required parameter: inputs")
      Just arr -> do
        let raw = fromMaybe False (jLookupBool "raw" args)
            mStrs = mapM jAsString arr
        case mStrs of
          Nothing -> return (toolErr "All elements of 'inputs' must be strings.")
          Just strs -> do
            let go cur acc [] = return (cur, reverse acc)
                go cur acc (x:xs) = do
                  let inp = parseInputString raw x
                  (cur', inter, snaps) <- applyGameInput cur inp
                  logLiveOnly stRef cfg cur' x inter snaps ""
                  let stepSummary = JObj
                        [ "input" .= JStr x
                        , "place" .= serializePlace (place (sessWorld cur'))
                        , "skippedCount" .= jIntVal (length inter)
                        ]
                  go cur' (stepSummary : acc) xs
            (sessFinal, summaries) <- go sess [] strs
            updateSession stRef sessFinal
            base <- buildScreenPayload cfg sessFinal []
            let extended = case base of
                  JObj kvs -> JObj (kvs ++ ["steps" .= JArr summaries])
                  other    -> other
            return (toolOk extended)

  "advance_clock" -> withSession stRef $ \cfg sess -> do
    let steps = min 200 (max 1 (fromMaybe 1 (jLookupInt "steps" args)))
        go 0 cur acc = return (cur, reverse acc)
        go n cur acc =
          if sessExited cur
            then return (cur, reverse acc)
            else do
              let w0 = sessWorld cur
                  w1 = w0 { debugMessage = "Clock" : debugMessage w0 }
                  cur1 = cur { sessWorld = w1, sessInputLog = sessInputLog cur ++ [Clock] }
              (cur', _, _) <- stepToNextState False cur1 (sessNextFn cur Clock) (sessCurrentEvent cur)
              go (n - 1) cur' (serializeEvent (sessCurrentEvent cur') : acc)
    (sess', evs) <- go steps sess []
    updateSession stRef sess'
    payload <- buildAndLogFrame stRef cfg sess' ("CLOCK x" ++ show steps) evs [] ""
    return (toolOk payload)

  "get_screen" -> withSession stRef $ \cfg sess -> do
    payload <- buildScreenPayload cfg sess []
    return (toolOk payload)

  "get_state" -> withSession stRef $ \_ sess ->
    return (toolOk (serializeWorld (sessScenario sess) (sessWorld sess)))

  "get_maze_info" -> withSession stRef $ \_ sess -> do
    let mZ = jLookupInt "z" args
    return (toolOk (serializeMazeInfo (sessScenario sess) (sessWorld sess) mZ))

  "inspect_database" -> withSession stRef $ \_ sess ->
    case jLookupStr "category" args of
      Nothing  -> return (toolErr "Missing required parameter: category")
      Just cat -> do
        let mId = jLookupInt "id" args
        return (toolOk (serializeDatabase (sessScenario sess) (sessWorld sess) (map toLower cat) mId))

  "save_snapshot" -> withSession stRef $ \_ sess ->
    case jLookupStr "name" args of
      Nothing -> return (toolErr "Missing required parameter: name")
      Just nm -> do
        modifyIORef' stRef (\st -> st { stSnapshots = Map.insert nm sess (stSnapshots st) })
        return (toolOk (JObj ["saved" .= JStr nm]))

  "load_snapshot" ->
    case jLookupStr "name" args of
      Nothing -> return (toolErr "Missing required parameter: name")
      Just nm -> do
        st <- readIORef stRef
        case Map.lookup nm (stSnapshots st) of
          Nothing -> return (toolErr ("Snapshot not found: " ++ nm))
          Just sess -> do
            updateSession stRef sess
            payload <- buildAndLogFrame stRef (stConfig st) sess ("load_snapshot:" ++ nm) [] [] "スナップショット復元"
            return (toolOk payload)

  "list_snapshots" -> do
    st <- readIORef stRef
    return (toolOk (JObj ["snapshots" .= jStrList (Map.keys (stSnapshots st))]))

  "save_to_file" -> withSession stRef $ \_ sess ->
    case jLookupStr "path" args of
      Nothing -> return (toolErr "Missing required parameter: path")
      Just path -> do
        (w', sed) <- saveWorldJson (GA.saveContextOf (sessScenario sess)) (sessWorld sess) path
        updateSession stRef (sess { sessWorld = w' })
        return (toolOk (JObj ["saved" .= JStr path, "seed" .= jIntVal sed]))

  "load_from_file" ->
    case jLookupStr "path" args of
      Nothing -> return (toolErr "Missing required parameter: path")
      Just path -> do
        st <- readIORef stRef
        let autoSkip = maybe True sessAutoSkipWait (stSession st)
            waitMode = maybe "messages" sessLogWaitMode (stSession st)
            dbg      = maybe True (debugMode . sessWorld) (stSession st)
        res <- initNewSession (stConfig st) (stActiveScenarioPath st) (stActivePackKey st) Nothing Nothing dbg autoSkip waitMode (Just path)
        case res of
          Left err -> return (toolErr err)
          Right sess -> do
            updateSession stRef sess
            emitLiveReset (stLiveLog st) "load_from_file"
            payload <- buildAndLogFrame stRef (stConfig st) sess ("load_file:" ++ path) [] [] "セーブデータ読込"
            return (toolOk payload)

  "get_input_log" -> withSession stRef $ \_ sess ->
    return (toolOk (JObj
      [ "count"  .= jIntVal (length (sessInputLog sess))
      , "inputs" .= jStrList (map inputToStr (sessInputLog sess))
      ]))

  "replay_inputs" -> do
    st <- readIORef stRef
    case (jLookupInt "seed" args, jLookupArr "inputs" args) of
      (Just seed, Just arr) -> case mapM jAsString arr of
        Nothing -> return (toolErr "All elements of 'inputs' must be strings.")
        Just strs -> do
          let mLang    = jLookupStr "language" args >>= parseLang
              dbg      = fromMaybe True (jLookupBool "debugMode" args)
              waitMode = fromMaybe (maybe "messages" sessLogWaitMode (stSession st)) (jLookupStr "logWaitMode" args)
          res <- initNewSession (stConfig st) (stActiveScenarioPath st) (stActivePackKey st) (Just seed) mLang dbg True waitMode Nothing
          case res of
            Left err -> return (toolErr err)
            Right sess0 -> do
              emitLiveReset (stLiveLog st) "replay_inputs"
              logLiveOnly stRef (stConfig st) sess0 "REPLAY START" [] [] ("seed=" ++ show seed)
              let go cur [] = return cur
                  go cur (x:xs) = do
                    (cur', inter, snaps) <- applyGameInput cur (parseInputString False x)
                    logLiveOnly stRef (stConfig st) cur' x inter snaps ""
                    go cur' xs
              sessFinal <- go sess0 strs
              updateSession stRef sessFinal
              payload <- buildScreenPayload (stConfig st) sessFinal []
              return (toolOk payload)
      _ -> return (toolErr "Missing required parameters: seed and inputs")

  "teleport" -> withSession stRef $ \cfg sess -> do
    let mDest = map toLower <$> jLookupStr "destination" args
        mx    = jLookupInt "x" args
        my    = jLookupInt "y" args
        mz    = jLookupInt "z" args
        mDir  = jLookupStr "direction" args >>= parseDir
        dest  = fromMaybe (if mx /= Nothing || my /= Nothing || mz /= Nothing then "maze" else "castle") mDest
    case dest of
      "castle" -> do
        (sess', inter, snaps) <- stepToNextState True sess inCastle (sessCurrentEvent sess)
        updateSession stRef sess'
        payload <- buildAndLogFrame stRef cfg sess' "teleport:castle" inter snaps "城下町へ移動"
        return (toolOk payload)
      "edge_of_town" -> do
        (sess', inter, snaps) <- stepToNextState True sess inEdgeOfTown (sessCurrentEvent sess)
        updateSession stRef sess'
        payload <- buildAndLogFrame stRef cfg sess' "teleport:edge_of_town" inter snaps "町外れへ移動"
        return (toolOk payload)
      "maze" ->
        if null (party (sessWorld sess))
          then return (toolErr "Cannot teleport to maze with an empty party. Add members in Tavern first.")
          else do
            let curPos = case place (sessWorld sess) of
                  InMaze p              -> p
                  InBattle p _          -> p
                  FindTreasureChest p _ -> p
                  Camping p _           -> p
                  _                     -> Position Maze.N 0 0 0
                targetPos = Position
                  (fromMaybe (direction curPos) mDir)
                  (fromMaybe (x curPos) mx)
                  (fromMaybe (y curPos) my)
                  (fromMaybe (z curPos) mz)
                targetG = enterWithoutEncount None targetPos
            (sess', inter, snaps) <- stepToNextState True sess targetG (sessCurrentEvent sess)
            updateSession stRef sess'
            payload <- buildAndLogFrame stRef cfg sess' "teleport:maze" inter snaps "迷宮へテレポート"
            return (toolOk payload)
      other -> return (toolErr ("Unknown destination: " ++ other))

  "start_battle" -> withSession stRef $ \cfg sess ->
    case jLookupInt "enemyId" args of
      Nothing -> return (toolErr "Missing required parameter: enemyId")
      Just eidInt ->
        let eid = EnemyID eidInt
            isRB = fromMaybe False (jLookupBool "isRoomBattle" args)
            w = sessWorld sess
        in if null (party w)
          then return (toolErr "Cannot start battle with an empty party.")
          else if not (Map.member eid (enemies (sessScenario sess)))
            then return (toolErr ("EnemyID not found: " ++ show eidInt))
            else do
              let w' = case place w of
                    InMaze _              -> w
                    InBattle p _          -> w { place = InMaze p }
                    FindTreasureChest p _ -> w { place = InMaze p }
                    Camping p _           -> w { place = InMaze p }
                    _                     -> w { place = InMaze (Position Maze.N 0 0 0) }
                  sess' = sess { sessWorld = w' }
                  battleG = encountEnemy eid isRB
              (sessFinal, inter, snaps) <- stepToNextState True sess' battleG (sessCurrentEvent sess)
              updateSession stRef sessFinal
              payload <- buildAndLogFrame stRef cfg sessFinal ("start_battle:" ++ show eidInt) inter snaps "強制戦闘開始"
              return (toolOk payload)

  "update_character" -> withSession stRef $ \_ sess ->
    case jLookupInt "characterId" args of
      Nothing -> return (toolErr "Missing required parameter: characterId")
      Just cidInt ->
        let cid = CharacterID cidInt
            w = sessWorld sess
        in case Map.lookup cid (allCharacters w) of
          Nothing -> return (toolErr ("CharacterID not found: " ++ show cidInt))
          Just c0 ->
            let p0 = Chara.param c0
                p1 = Parameter
                  (fromMaybe (strength p0) (jLookupInt "str" args))
                  (fromMaybe (iq p0)       (jLookupInt "iq" args))
                  (fromMaybe (piety p0)    (jLookupInt "pie" args))
                  (fromMaybe (vitality p0) (jLookupInt "vit" args))
                  (fromMaybe (agility p0)  (jLookupInt "agi" args))
                  (fromMaybe (luck p0)     (jLookupInt "luk" args))
                c1 = c0
                  { Chara.maxhp = fromMaybe (Chara.maxhp c0) (jLookupInt "maxhp" args)
                  , Chara.hp    = fromMaybe (Chara.hp c0)    (jLookupInt "hp" args)
                  , Chara.gold  = fromMaybe (Chara.gold c0)  (jLookupInt "gold" args)
                  , Chara.exp   = fromMaybe (Chara.exp c0)   (jLookupInt "exp" args)
                  , Chara.lv    = fromMaybe (Chara.lv c0)    (jLookupInt "lv" args)
                  , Chara.age   = fromMaybe (Chara.age c0)   (jLookupInt "age" args)
                  , Chara.param = p1
                  }
                c2 = if fromMaybe False (jLookupBool "clearStatus" args)
                       then c1 { Chara.statusErrors = [] }
                       else c1
                c3 = if fromMaybe False (jLookupBool "fullHeal" args)
                       then c2 { Chara.hp = Chara.maxhp c2, Chara.mp = Chara.maxmp c2, Chara.statusErrors = [] }
                       else c2
                w' = w { allCharacters = Map.insert cid c3 (allCharacters w) }
            in do
              let sess' = sess { sessWorld = w' }
              updateSession stRef sess'
              st <- readIORef stRef
              logLiveOnly stRef (stConfig st) sess' ("update_character:" ++ show cidInt) [] [] ("キャラ編集: " ++ Chara.name c3)
              return (toolOk (serializeCharacter (sessScenario sess) w' cid c3))

  "give_item" -> withSession stRef $ \_ sess ->
    case (jLookupInt "characterId" args, jLookupInt "itemId" args) of
      (Just cidInt, Just iidInt) ->
        let cid = CharacterID cidInt
            iid = ItemID iidInt
            isId = fromMaybe True (jLookupBool "identified" args)
            w = sessWorld sess
        in if not (Map.member iid (GA.items (sessScenario sess)))
          then return (toolErr ("ItemID not found: " ++ show iidInt))
          else case Map.lookup cid (allCharacters w) of
            Nothing -> return (toolErr ("CharacterID not found: " ++ show cidInt))
            Just c ->
              if hasMaxCountItem c
                then return (toolErr "Character inventory is full (max 10 items).")
                else
                  let c' = c { Chara.items = Chara.items c ++ [ItemInf iid isId] }
                      w' = w { allCharacters = Map.insert cid c' (allCharacters w) }
                  in do
                    let sess' = sess { sessWorld = w' }
                    updateSession stRef sess'
                    st <- readIORef stRef
                    logLiveOnly stRef (stConfig st) sess' ("give_item:" ++ show iidInt) [] [] ("アイテム付与: " ++ Chara.name c')
                    return (toolOk (serializeCharacter (sessScenario sess) w' cid c'))
      _ -> return (toolErr "Missing required parameters: characterId and itemId")

  "remove_item" -> withSession stRef $ \_ sess ->
    case (jLookupInt "characterId" args, jLookupInt "index" args) of
      (Just cidInt, Just idx) ->
        let cid = CharacterID cidInt
            w = sessWorld sess
        in case Map.lookup cid (allCharacters w) of
          Nothing -> return (toolErr ("CharacterID not found: " ++ show cidInt))
          Just c ->
            let its = Chara.items c
            in if idx < 0 || idx >= length its
              then return (toolErr ("Invalid inventory index: " ++ show idx))
              else
                let removed = its !! idx
                    its' = take idx its ++ drop (idx + 1) its
                    eqs' = delete removed (Chara.equips c)
                    c' = c { Chara.items = its', Chara.equips = eqs' }
                    w' = w { allCharacters = Map.insert cid c' (allCharacters w) }
                in do
                  let sess' = sess { sessWorld = w' }
                  updateSession stRef sess'
                  st <- readIORef stRef
                  logLiveOnly stRef (stConfig st) sess' ("remove_item:" ++ show idx) [] [] ("アイテム削除: " ++ Chara.name c')
                  return (toolOk (serializeCharacter (sessScenario sess) w' cid c'))
      _ -> return (toolErr "Missing required parameters: characterId and index")

  "set_event_flag" -> withSession stRef $ \_ sess ->
    case (jLookupInt "index" args, jLookupInt "value" args) of
      (Just idx, Just val) ->
        if idx < 0
          then return (toolErr "Flag index must be >= 0.")
          else
            let w = sessWorld sess
                flags = eventFlags w
                flags' = take idx flags ++ [val] ++ drop (idx + 1) flags
                w' = w { eventFlags = flags' }
            in do
              updateSession stRef (sess { sessWorld = w' })
              return (toolOk (JObj ["index" .= jIntVal idx, "value" .= jIntVal val]))
      _ -> return (toolErr "Missing required parameters: index and value")

  "set_option" -> withSession stRef $ \_ sess ->
    let w = sessWorld sess
        o0 = worldOption w
        o1 = case jLookupStr "language" args >>= parseLang of
          Just l  -> o0 { language = l }
          Nothing -> o0
        o2 = case jLookupStr "minimapType" args >>= readMaybe of
          Just mt -> o1 { minimapType = mt }
          Nothing -> o1
        o3 = case jLookupStr "hpHealType" args >>= readMaybe of
          Just ht -> o2 { hpHealType = ht }
          Nothing -> o2
        o4 = o3
          { ignoreAlignment  = fromMaybe (ignoreAlignment o3)  (jLookupBool "ignoreAlignment" args)
          , waitTimeInBattle = fromMaybe (waitTimeInBattle o3) (jLookupInt "waitTimeInBattle" args)
          }
        w' = w
          { worldOption = o4
          , debugMode   = fromMaybe (debugMode w) (jLookupBool "debugMode" args)
          }
        sess' = sess
          { sessWorld        = w'
          , sessAutoSkipWait = fromMaybe (sessAutoSkipWait sess) (jLookupBool "autoSkipWait" args)
          , sessLogWaitMode  = maybe (sessLogWaitMode sess) normalizeWaitMode (jLookupStr "logWaitMode" args)
          }
    in do
      updateSession stRef sess'
      return (toolOk (JObj
        [ "worldOption"  .= serializeWorldOption (worldOption w')
        , "debugMode"    .= JBool (debugMode w')
        , "autoSkipWait" .= JBool (sessAutoSkipWait sess')
        , "logWaitMode"  .= JStr (sessLogWaitMode sess')
        ]))

  "set_random_seed" -> withSession stRef $ \_ sess ->
    case jLookupInt "seed" args of
      Nothing -> return (toolErr "Missing required parameter: seed")
      Just seed ->
        let w' = (sessWorld sess) { randomGen = mkStdGen seed }
        in do
          updateSession stRef (sess { sessWorld = w' })
          return (toolOk (JObj ["seed" .= jIntVal seed]))

  other -> return (toolErr ("Unknown tool: " ++ other))

inputToStr :: Input -> String
inputToStr Clock      = "CLOCK"
inputToStr AnyKey     = "ANYKEY"
inputToStr Abort      = "ABORT"
inputToStr (Key "\ESC") = "ESC"
inputToStr (Key "\n")   = "ENTER"
inputToStr (Key " ")    = "SPACE"
inputToStr (Key s)      = s
