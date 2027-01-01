module UI.Bridge
  ( BridgeConfig(..)
  , BridgeScenarioData(..)
  , BridgeSession(..)
  , runUiBridge
  , handleRpc
  , initBridgeSession
  , initBridgeSessionWithMode
  , checkBridgeSaves
  , stepBridgeInput
  , serializeUiFrame
  , buildMazeViewJson
  , parseClientInput
  , resolvePlaceBackground
  , resolvePictureImageUrl
  , resolveAssetUrl
  , resolveThemeTextureUrl
  , serializeEnemyVisuals
  , renderPicAscii
  , primaryPictureId
  , serializeVisualEffect
  ) where

import PreludeL
import Control.Monad (when)
import Data.Char (isSpace, toLower, toUpper)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import System.Directory (doesFileExist)
import Text.Read (readMaybe)
import System.IO
  ( BufferMode (LineBuffering)
  , hFlush
  , hIsEOF
  , hSetBuffering
  , hSetEncoding
  , stdin
  , stdout
  , stderr
  , utf8
  )
import System.Random (randomIO)

import Control.CUI (Craphic)
import Data.Characters as Chara
import qualified Data.Enemies as Enemy
import Data.Manifest
  ( AssetManifest(..)
  , AudioManifest(..)
  , DungeonTheme(..)
  , VisualAssetEntry(..)
  , VisualAssetId(..)
  , bgPictureId
  , defaultAssetManifest
  , defaultAudioManifest
  , emptyDungeonTheme
  , lookupScenarioTitleBgm
  , resolveAudioBgm
  , resolveAudioSe
  , resolveDungeonTheme
  , resolveDungeonThemeName
  , resolveTitleBgm
  , resolveVisualAsset
  )
import Data.Maze
import Data.PlayEvent
import Data.Primitive
import Data.SaveSlot
  ( GameStartMode(..)
  , SaveStatus(..)
  , appendRtsdInput
  , inspectSaveStatus
  , loadSlotData
  , replayInputsPureWithBgm
  , resetRtsdLog
  , saveSlotData
  , updateBackUpList
  )
import Data.ScenarioLoader (resolveScenarioPic)
import Data.ScenarioPack (PackStore(..), encodeBase64, normalizeRelPath)
import Data.World
import Engine.AiClient (askAiNpc)
import Engine.GameAuto
  ( GameMachine
  , RecoveryState(..)
  , Scenario(..)
  , ScenarioCapabilities(..)
  , ScenarioOption(..)
  , ScenarioPictures(..)
  , applyEventBgmIfAmbient
  , isInteractiveEvent
  , nextInputType
  , placeDisplayName
  , placePictureId
  , resolveInputMode
  , resolveUIMode
  , runGameState
  , saveContextOf
  , trackActiveEventBgm
  , stepGameRecover
  )
import Engine.InCastle (inCastle)
import Engine.InEdgeOfTown (inEdgeOfTown)
import Engine.InMaze (enterWithoutEncount)
import MCP.Json
import MCP.Serialize
  ( craphicToText
  , langText
  , parseAiNpcResponseJson
  , renderEventTextAndStyle
  , serializeAiNpcRequest
  , serializeCharacter
  , serializeEvent
  , serializePlace
  , serializeWorld
  , serializeWorldOption
  )

-- ==========================================================================
-- Configuration & Session State
-- ==========================================================================

data BridgeScenarioData = BridgeScenarioData
  { bsdScenario      :: !Scenario
  , bsdInitWorld     :: !InitWorld
  , bsdAssetManifest :: !AssetManifest
  , bsdAudioManifest :: !AudioManifest
  , bsdPackStore     :: !(Maybe PackStore)
  , bsdPictureAAs    :: !(Map.Map PictureID Craphic)
  }

data BridgeConfig = BridgeConfig
  { bcInitScenario  :: IO BridgeScenarioData
  , bcPicOf         :: PictureInf -> Craphic
  , bcScenarioPath  :: !(Maybe FilePath)
  , bcSaveDir       :: !FilePath
  , bcServerVer     :: !String
  }

data BridgeSession = BridgeSession
  { bsScenario       :: !Scenario
  , bsInitWorld      :: !InitWorld
  , bsAssetManifest  :: !AssetManifest
  , bsAudioManifest  :: !AudioManifest
  , bsPackStore      :: !(Maybe PackStore)
  , bsPictureAAs     :: !(Map.Map PictureID Craphic)
  , bsWorld          :: !World
  , bsCurrentEvent   :: !Event
  , bsNextFn         :: !(Input -> GameMachine)
  , bsExited         :: !Bool
  , bsClientUIs      :: ![UIMode]
  , bsClientInputs   :: ![InputMode]
  , bsActiveEventBgm :: !(Maybe String)
  , bsSaveNotice     :: !(Maybe String)
  , bsRecovery       :: !(Maybe RecoveryState)
  }

-- ==========================================================================
-- Stdio JSON-RPC 2.0 Loop (for Local Web Server / Tauri Sidecar)
-- ==========================================================================

runUiBridge :: BridgeConfig -> IO ()
runUiBridge cfg = do
  hSetEncoding stdin  utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetBuffering stdin  LineBuffering
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering

  sessRef <- newIORef (Nothing :: Maybe BridgeSession)
  loop sessRef
  where
    loop sessRef = do
      eof <- hIsEOF stdin
      when (not eof) $ do
        line <- getLine
        let trimmed = dropWhile (== '\r') line
        when (not (null trimmed)) $
          case parseJson trimmed of
            Left err -> do
              putStrLn (encodeJson (rpcErr JNull (-32700) ("Parse error: " ++ err)))
              hFlush stdout
            Right req -> do
              resp <- handleRpc cfg sessRef req
              putStrLn (encodeJson resp)
              hFlush stdout
        loop sessRef

rpcOk :: JValue -> JValue -> JValue
rpcOk reqId res = JObj
  [ "jsonrpc" .= JStr "2.0"
  , "id"      .= reqId
  , "result"  .= res
  ]

rpcErr :: JValue -> Int -> String -> JValue
rpcErr reqId code msg = JObj
  [ "jsonrpc" .= JStr "2.0"
  , "id"      .= reqId
  , "error"   .= JObj ["code" .= jIntVal code, "message" .= JStr msg]
  ]

-- ==========================================================================
-- Session Lifecycle & Stepping (Unified with CUI SaveSlot & Real-Time Log)
-- ==========================================================================

parseVersionBranch :: String -> [Int]
parseVersionBranch s =
  let parts = splitDots s
      nums  = mapM readMaybe parts
  in case nums of
       Just xs | not (null xs) -> xs
       _                       -> [0, 1, 0, 0]
  where
    splitDots [] = []
    splitDots xs =
      let (a, b) = break (== '.') xs
      in a : case b of
               []     -> []
               (_:rs) -> splitDots rs

parseStartMode :: Maybe String -> Bool -> GameStartMode
parseStartMode (Just s) _ = case map toLower s of
  "resume" -> StartResume
  "load"   -> StartLoad
  "new"    -> StartNew
  _        -> StartNew
parseStartMode Nothing True  = StartLoad
parseStartMode Nothing False = StartNew

checkBridgeSaves :: BridgeConfig -> IO JValue
checkBridgeSaves cfg = do
  bsd <- bcInitScenario cfg
  let s      = bsdScenario bsd
      caps   = scenarioCapabilities (scenarioOption s)
      appVer = parseVersionBranch (bcServerVer cfg)
  st <- inspectSaveStatus (bcSaveDir cfg) appVer s
  titleBgm <- resolveBridgeTitleBgm (bsdPackStore bsd) (bcScenarioPath cfg) (bsdAudioManifest bsd)
  return $ JObj
    [ "scenarioName"    .= JStr (scenarioName s)
    , "scenarioVersion" .= JArr (map jIntVal (scenarioVersion s))
    , "canLoad"         .= JBool (ssCanLoad st)
    , "canResume"       .= JBool (ssCanResume st)
    , "backupSlots"     .= JArr (map JStr (ssBackupSlots st))
    , "titleBgmPath"    .= JStr titleBgm
    , "capabilities"    .= JObj
        [ "supportedUIModes"    .= JArr (map (JStr . uiModeTag) (supportedUIModes caps))
        , "defaultUIMode"       .= JStr (uiModeTag (defaultUIMode caps))
        , "supportedInputModes" .= JArr (map (JStr . inputModeTag) (supportedInputModes caps))
        , "defaultInputMode"    .= JStr (inputModeTag (defaultInputMode caps))
        ]
    ]

initBridgeSession :: BridgeConfig
                  -> [UIMode]
                  -> [InputMode]
                  -> Maybe Int
                  -> Bool
                  -> Maybe Language
                  -> IO BridgeSession
initBridgeSession cfg clientUIs clientIns mSeed tryLoad mLang =
  initBridgeSessionWithMode cfg clientUIs clientIns mSeed (if tryLoad then StartLoad else StartNew) mLang

initBridgeSessionWithMode :: BridgeConfig
                          -> [UIMode]
                          -> [InputMode]
                          -> Maybe Int
                          -> GameStartMode
                          -> Maybe Language
                          -> IO BridgeSession
initBridgeSessionWithMode cfg clientUIs clientIns mSeed reqMode mLang = do
  bsd <- bcInitScenario cfg
  let s      = bsdScenario bsd
      iw     = bsdInitWorld bsd
      am     = bsdAssetManifest bsd
      audM   = bsdAudioManifest bsd
      appVer = parseVersionBranch (bcServerVer cfg)
  st <- inspectSaveStatus (bcSaveDir cfg) appVer s
  seedFresh <- maybe randomIO return mSeed
  let wFresh = (initWorld iw seedFresh False) { backUpSlotInfo = ssBackupSlots st }
      applyLang w0 = case mLang of
        Just l  -> w0 { worldOption = (worldOption w0) { language = l } }
        Nothing -> w0
      startMachineFor w0 = case place w0 of
        InEdgeOfTown -> inEdgeOfTown
        _            -> inCastle
      mkBase w0 = BridgeSession
        { bsScenario      = s
        , bsInitWorld     = iw
        , bsAssetManifest = am
        , bsAudioManifest = audM
        , bsPackStore     = bsdPackStore bsd
        , bsPictureAAs    = bsdPictureAAs bsd
        , bsWorld         = w0
        , bsCurrentEvent  = None
        , bsNextFn        = const (startMachineFor w0)
        , bsExited        = False
        , bsClientUIs     = if null clientUIs then [UICui, UIGui2D] else clientUIs
        , bsClientInputs   = if null clientIns then [DirectKey, CursorMenu] else clientIns
        , bsActiveEventBgm = Nothing
        , bsSaveNotice     = Nothing
        , bsRecovery       = Nothing
        }
  case reqMode of
    StartResume
      | ssCanResume st
      , Just (w0, _) <- ssSlot0 st
      , Just inps    <- ssResumeInputs st -> do
          let w1 = applyLang (w0 { backUpSlotInfo = ssBackupSlots st })
              gm0 = startMachineFor w1
              (lastEv, wRep, gmRep, mRepBgm) = replayInputsPureWithBgm s w1 gm0 inps
              baseSess = (mkBase wRep) { bsActiveEventBgm = mRepBgm }
          advanceMachine cfg baseSess gmRep lastEv
    StartLoad
      | Just (w0, sed0) <- ssSlot0 st -> do
          let w1 = applyLang (w0 { backUpSlotInfo = ssBackupSlots st })
          resetRtsdLog (bcSaveDir cfg) appVer s sed0
          advanceMachine cfg (mkBase w1) (startMachineFor w1) None
    _ -> do
      let w1 = applyLang wFresh
      resetRtsdLog (bcSaveDir cfg) appVer s seedFresh
      advanceMachine cfg (mkBase w1) (startMachineFor w1) None

-- | Advance GameMachine until it produces a user-visible Event (handling SaveGame/LoadGame
--   with unified SaveSlot & real-time rtsd_<Scenario>.iks logging identical to CUI).
advanceMachine :: BridgeConfig -> BridgeSession -> GameMachine -> Event -> IO BridgeSession
advanceMachine cfg sess0 gm prevEv = go (0 :: Int) sess0 gm prevEv
  where
    appVer = parseVersionBranch (bcServerVer cfg)
    go steps sess g e0
      | steps > 32 = return sess
      | otherwise =
          let s = bsScenario sess
              (ev, wn, nextFn, didErr) = stepGameRecover s (bsWorld sess) g (bsRecovery sess)
          in case ev of
            Exit -> return sess
              { bsWorld        = wn
              , bsCurrentEvent = Exit
              , bsNextFn       = nextFn
              , bsExited       = True
              }
            SaveGame slot tag -> do
              mRes <- saveSlotData (bcSaveDir cfg) slot tag s wn
              slots <- updateBackUpList (bcSaveDir cfg) s
              wNext <- case mRes of
                Just (wSaved, sed) -> do
                  resetRtsdLog (bcSaveDir cfg) appVer s sed
                  appendRtsdInput (bcSaveDir cfg) s Clock
                  return (wSaved { backUpSlotInfo = slots })
                Nothing ->
                  return (wn { backUpSlotInfo = slots })
              let notice = if slot == 0 then Nothing else Just ("Saved to slot " ++ show slot)
                  sess' = sess
                    { bsWorld      = wNext
                    , bsSaveNotice = notice
                    }
              go (steps + 1) sess' (nextFn Clock) e0
            LoadGame slot -> do
              mRes <- loadSlotData (bcSaveDir cfg) slot s
              slots <- updateBackUpList (bcSaveDir cfg) s
              (wNext, loaded) <- case mRes of
                Just (wLoaded, sed) -> do
                  resetRtsdLog (bcSaveDir cfg) appVer s sed
                  appendRtsdInput (bcSaveDir cfg) s Clock
                  return (wLoaded { backUpSlotInfo = slots }, True)
                Nothing ->
                  return (wn { backUpSlotInfo = slots }, False)
              let sess' = sess
                    { bsWorld          = wNext
                    , bsSaveNotice     = Just ("Loaded slot " ++ show slot)
                    , bsRecovery       = if loaded then Nothing else bsRecovery sess
                    , bsActiveEventBgm = if loaded then Nothing else bsActiveEventBgm sess
                    }
              go (steps + 1) sess' (nextFn Clock) e0
            Resume f ->
              let eu = f e0
                  rec' = if not didErr && isInteractiveEvent eu
                           then Just (RecoveryState eu wn nextFn)
                           else bsRecovery sess
                  bgm' = trackActiveEventBgm eu wn (bsActiveEventBgm sess)
              in return sess
                { bsWorld          = wn
                , bsCurrentEvent   = eu
                , bsNextFn         = nextFn
                , bsExited         = False
                , bsRecovery       = rec'
                , bsActiveEventBgm = bgm'
                }
            _ ->
              let rec' = if not didErr && isInteractiveEvent ev
                           then Just (RecoveryState ev wn nextFn)
                           else bsRecovery sess
                  bgm' = trackActiveEventBgm ev wn (bsActiveEventBgm sess)
              in return sess
                { bsWorld          = wn
                , bsCurrentEvent   = ev
                , bsNextFn         = nextFn
                , bsExited         = False
                , bsRecovery       = rec'
                , bsActiveEventBgm = bgm'
                }

isWaitClockEvent :: Event -> Bool
isWaitClockEvent ev = case nextInputType ev of
  WaitClock _ -> True
  _           -> False

stepBridgeInput :: BridgeConfig -> BridgeSession -> Input -> IO BridgeSession
stepBridgeInput cfg sess inp
  | bsExited sess = return sess
  | inp == Clock && not (isWaitClockEvent (bsCurrentEvent sess)) = return sess
  | otherwise = do
      appendRtsdInput (bcSaveDir cfg) (bsScenario sess) inp
      let sess1 = sess { bsSaveNotice = Nothing }
          nextG = bsNextFn sess inp
      sess' <- advanceMachine cfg sess1 nextG (bsCurrentEvent sess)
      when (bsExited sess') $
        appendRtsdInput (bcSaveDir cfg) (bsScenario sess') Abort
      return sess'

parseClientInput :: Bool -> String -> Input
parseClientInput True raw
  | all isSpace raw = Key "\n"
  | otherwise       = Key raw
parseClientInput False s = case map toUpper s of
  "ESC"      -> Key "\ESC"
  "<ESC>"    -> Key "\ESC"
  "ESCAPE"   -> Key "\ESC"
  "ENTER"    -> Key "\n"
  "RETURN"   -> Key "\n"
  "SPACE"    -> Key " "
  "CLOCK"    -> Clock
  _          -> Key s

-- ==========================================================================
-- RPC Dispatcher
-- ==========================================================================

handleRpc :: BridgeConfig -> IORef (Maybe BridgeSession) -> JValue -> IO JValue
handleRpc cfg sessRef req = do
  let reqId  = fromMaybe JNull (jLookup "id" req)
      method = fromMaybe "" (jLookupStr "method" req)
      params = fromMaybe (JObj []) (jLookup "params" req)
  case method of
    "ui/check_saves" -> do
      info <- checkBridgeSaves cfg
      return (rpcOk reqId info)

    "ui/init" -> do
      let clientUIs = parseUIs (jLookup "clientUIModes" params)
          clientIns = parseIns (jLookup "clientInputModes" params)
          mSeed     = jLookupInt "seed" params
          tryLoad   = fromMaybe False (jLookupBool "loadSave" params)
          mode      = parseStartMode (jLookupStr "startMode" params) tryLoad
          mLang     = jLookupStr "language" params >>= parseLangStr
      sess0 <- initBridgeSessionWithMode cfg clientUIs clientIns mSeed mode mLang
      let sess1 = applyOptionalPrefs params sess0
      sess' <- applyPlaytestOverride cfg params sess1
      writeIORef sessRef (Just sess')
      frame <- serializeUiFrame cfg sess'
      return (rpcOk reqId frame)

    "ui/input" -> do
      mSess <- readIORef sessRef
      case mSess of
        Nothing -> return (rpcErr reqId (-32000) "Session not initialized. Call ui/init first.")
        Just sess -> case jLookupStr "key" params of
          Nothing -> return (rpcErr reqId (-32602) "Missing 'key' parameter.")
          Just rawKey -> do
            let isPhrase = case bsCurrentEvent sess of
                  General d        -> needPhrase d
                  ShowStatus _ _ d -> needPhrase d
                  _                -> False
                isRaw = fromMaybe isPhrase (jLookupBool "raw" params)
                inp = parseClientInput isRaw rawKey
            sess' <- stepBridgeInput cfg sess inp
            writeIORef sessRef (Just sess')
            frame <- serializeUiFrame cfg sess'
            return (rpcOk reqId frame)

    "ui/ai_step" -> do
      mSess <- readIORef sessRef
      case mSess of
        Nothing -> return (rpcErr reqId (-32000) "Session not initialized. Call ui/init first.")
        Just sess -> case bsCurrentEvent sess of
          RequestAiNpc aiReq -> do
            resp <- askAiNpc aiReq
            sess' <- stepBridgeInput cfg sess (AiReply resp)
            writeIORef sessRef (Just sess')
            frame <- serializeUiFrame cfg sess'
            return (rpcOk reqId frame)
          _ -> do
            frame <- serializeUiFrame cfg sess
            return (rpcOk reqId frame)

    "ui/ai_reply" -> do
      mSess <- readIORef sessRef
      case mSess of
        Nothing -> return (rpcErr reqId (-32000) "Session not initialized. Call ui/init first.")
        Just sess -> do
          let resp = parseAiNpcResponseJson params
          sess' <- stepBridgeInput cfg sess (AiReply resp)
          writeIORef sessRef (Just sess')
          frame <- serializeUiFrame cfg sess'
          return (rpcOk reqId frame)

    "ui/state" -> do
      mSess <- readIORef sessRef
      case mSess of
        Nothing   -> return (rpcErr reqId (-32000) "Session not initialized.")
        Just sess -> rpcOk reqId <$> serializeUiFrame cfg sess

    "ui/set_preferences" -> do
      mSess <- readIORef sessRef
      case mSess of
        Nothing   -> return (rpcErr reqId (-32000) "Session not initialized.")
        Just sess -> do
          let sess' = applyOptionalPrefs params sess
          writeIORef sessRef (Just sess')
          frame <- serializeUiFrame cfg sess'
          return (rpcOk reqId frame)

    "ui/save_now" -> do
      mSess <- readIORef sessRef
      case mSess of
        Nothing   -> return (rpcErr reqId (-32000) "Session not initialized.")
        Just sess -> do
          let w = bsWorld sess
              s = bsScenario sess
              appVer = parseVersionBranch (bcServerVer cfg)
          if place w `elem` [InCastle, InEdgeOfTown]
            then do
              mRes <- saveSlotData (bcSaveDir cfg) 0 "AutoSave" s w
              slots <- updateBackUpList (bcSaveDir cfg) s
              sess' <- case mRes of
                Just (wSaved, sed) -> do
                  resetRtsdLog (bcSaveDir cfg) appVer s sed
                  appendRtsdInput (bcSaveDir cfg) s Clock
                  return sess
                    { bsWorld      = wSaved { backUpSlotInfo = slots }
                    , bsSaveNotice = Just "セーブしました"
                    }
                Nothing ->
                  return sess { bsSaveNotice = Just "セーブに失敗しました" }
              writeIORef sessRef (Just sess')
              frame <- serializeUiFrame cfg sess'
              return (rpcOk reqId frame)
            else do
              let sess' = sess { bsSaveNotice = Just "城下町または町外れでのみ手動保存できます" }
              writeIORef sessRef (Just sess')
              frame <- serializeUiFrame cfg sess'
              return (rpcOk reqId frame)

    "ui/reset" -> do
      mSess <- readIORef sessRef
      let prevUIs = maybe [UICui, UIGui2D] bsClientUIs mSess
          prevIns = maybe [DirectKey, CursorMenu] bsClientInputs mSess
          mSeed   = jLookupInt "seed" params
          tryLoad = fromMaybe False (jLookupBool "loadSave" params)
          mode    = parseStartMode (jLookupStr "startMode" params) tryLoad
          mLang   = jLookupStr "language" params >>= parseLangStr
      sess <- initBridgeSessionWithMode cfg prevUIs prevIns mSeed mode mLang
      writeIORef sessRef (Just sess)
      frame <- serializeUiFrame cfg sess
      return (rpcOk reqId frame)

    "ui/asset" -> do
      mSess <- readIORef sessRef
      case mSess >>= bsPackStore of
        Nothing -> return (rpcErr reqId (-32004) "No external scenario pack is loaded.")
        Just store -> case jLookupStr "path" params of
          Nothing -> return (rpcErr reqId (-32602) "Missing 'path' parameter.")
          Just rawPath -> do
            let rel = normalizeRelPath rawPath
            if ".." `isInfixOf` rel
              then return (rpcErr reqId (-32602) "Invalid asset path.")
              else do
                res <- packReadFile store rel
                case res of
                  Left  err -> return (rpcErr reqId (-32004) err)
                  Right bs  -> return $ rpcOk reqId $ JObj
                    [ "path"       .= JStr rel
                    , "mime"       .= JStr (guessMimeType rel)
                    , "dataBase64" .= JStr (encodeBase64 bs)
                    ]

    _ -> return (rpcErr reqId (-32601) ("Unknown method: " ++ method))

applyOptionalPrefs :: JValue -> BridgeSession -> BridgeSession
applyOptionalPrefs params sess =
  let w  = bsWorld sess
      o0 = worldOption w
      o1 = case jLookupStr "preferredUI" params >>= parseUIStr of
             Just u  -> o0 { preferredUI = u }
             Nothing -> o0
      o2 = case jLookupStr "preferredInput" params >>= parseInStr of
             Just i  -> o1 { preferredInput = i }
             Nothing -> o1
      o3 = case jLookupStr "language" params >>= parseLangStr of
             Just l  -> o2 { language = l }
             Nothing -> o2
      o4 = case jLookupBool "switchBGM" params of
             Just b  -> o3 { switchBGM = b }
             Nothing -> o3
      o5 = case jLookupBool "switchSE" params of
             Just b  -> o4 { switchSE = b }
             Nothing -> o4
      o6 = case jLookupStr "minimapType" params >>= parseMinimapStr of
             Just m  -> o5 { minimapType = m }
             Nothing -> o5
      o7 = case jLookupInt "waitTimeInBattle" params of
             Just t  -> o6 { waitTimeInBattle = max 0 t }
             Nothing -> o6
  in sess { bsWorld = w { worldOption = o7 } }

parseUIs :: Maybe JValue -> [UIMode]
parseUIs (Just (JArr xs)) = [ u | JStr s <- xs, Just u <- [parseUIStr s] ]
parseUIs _                = [UICui, UIGui2D]

parseIns :: Maybe JValue -> [InputMode]
parseIns (Just (JArr xs)) = [ i | JStr s <- xs, Just i <- [parseInStr s] ]
parseIns _                = [DirectKey, CursorMenu]

parseUIStr :: String -> Maybe UIMode
parseUIStr s = case map toUpper s of
  "CUI"     -> Just UICui
  "UICUI"   -> Just UICui
  "GUI2D"   -> Just UIGui2D
  "UIGUI2D" -> Just UIGui2D
  "GUI3D"   -> Just UIGui3D
  "UIGUI3D" -> Just UIGui3D
  _         -> Nothing

parseInStr :: String -> Maybe InputMode
parseInStr s = case map toUpper s of
  "DIRECT_KEY"  -> Just DirectKey
  "DIRECTKEY"   -> Just DirectKey
  "CURSOR_MENU" -> Just CursorMenu
  "CURSORMENU"  -> Just CursorMenu
  _             -> Nothing

parseLangStr :: String -> Maybe Language
parseLangStr s = case map toUpper s of
  "JPN" -> Just JPN
  "JP"  -> Just JPN
  "ENG" -> Just ENG
  "EN"  -> Just ENG
  _     -> Nothing

parsePlaytestDir :: String -> Direction
parsePlaytestDir s = case map toUpper s of
  "E" -> Data.Maze.E
  "S" -> Data.Maze.S
  "W" -> Data.Maze.W
  _   -> Data.Maze.N

-- | Instant Playtest from Studio Editor: auto-forms a party if empty, sets
--   requested event flags, enables debugMode, and teleports straight to (x,y,z,dir).
applyPlaytestOverride :: BridgeConfig -> JValue -> BridgeSession -> IO BridgeSession
applyPlaytestOverride cfg params sess = case jLookupObj "playtest" params of
  Nothing -> return sess
  Just pt -> do
    let tx   = fromMaybe 0 (jLookupInt "x" pt)
        ty   = fromMaybe 0 (jLookupInt "y" pt)
        tz   = fromMaybe 0 (jLookupInt "z" pt)
        tdir = maybe Data.Maze.N parsePlaytestDir (jLookupStr "direction" pt)
        w0   = bsWorld sess
        -- Populate party from tavern/roster if currently empty so dungeon is immediately playable
        (party', tavern') = if not (null (party w0))
          then (party w0, inTavernMember w0)
          else
            let candidates = if not (null (inTavernMember w0))
                  then take 6 (inTavernMember w0)
                  else take 6 (Map.keys (allCharacters w0))
                remTavern  = filter (`notElem` candidates) (inTavernMember w0)
            in (candidates, remTavern)
        applyFlags w = case jLookupObj "flags" pt of
          Just (JObj kvs) ->
            foldl (\acc (k, v) -> case (readMaybe k, jAsInt v) of
              (Just idx, Just val) | idx >= 0 -> setEventFlag idx val acc
              _ -> acc) w kvs
          _ -> w
        w1 = applyFlags w0
          { party          = party'
          , inTavernMember = tavern'
          , debugMode      = True
          }
        targetPos = Position tdir tx ty tz
        sess1     = sess { bsWorld = w1, bsSaveNotice = Just ("Playtest: B" ++ show (tz + 1) ++ "F (" ++ show tx ++ "," ++ show ty ++ ")") }
    advanceMachine cfg sess1 (enterWithoutEncount None targetPos) None

parseMinimapStr :: String -> Maybe MiniMapType
parseMinimapStr s = case map toUpper s of
  "DISABLE" -> Just Disable
  "NORMAL"  -> Just Normal
  "ALWAYSN" -> Just AlwaysN
  _         -> Nothing

uiModeTag :: UIMode -> String
uiModeTag UICui   = "cui"
uiModeTag UIGui2D = "gui2d"
uiModeTag UIGui3D = "gui3d"

inputModeTag :: InputMode -> String
inputModeTag DirectKey  = "direct_key"
inputModeTag CursorMenu = "cursor_menu"

-- ==========================================================================
-- Rich UI Frame Serialization (CUI + 2D GUI + 3D-ready Maze Grid + Audio)
-- ==========================================================================

serializeUiFrame :: BridgeConfig -> BridgeSession -> IO JValue
serializeUiFrame cfg sess = do
  let s      = bsScenario sess
      w      = bsWorld sess
      ev     = bsCurrentEvent sess
      am     = bsAssetManifest sess
      audM   = bsAudioManifest sess
      mStore = bsPackStore sess
      picFn  = resolveScenarioPic (bsPictureAAs sess) (bcPicOf cfg)
      caps   = scenarioCapabilities (scenarioOption s)
      opt    = worldOption w
      activeUI    = resolveUIMode    caps (bsClientUIs sess)    (preferredUI opt)
      activeInput = resolveInputMode caps (bsClientInputs sess) (preferredInput opt)
      mEventPic   = case ev of
        General d        -> picture d
        ShowStatus _ _ d -> picture d
        RequestAiNpc req -> airPic req
        _                -> Nothing
      aiRequestJ  = case ev of
        RequestAiNpc req -> serializeAiNpcRequest req
        _                -> JNull
      mTreasureOpened = case (mEventPic, place w) of
        (Nothing, FindTreasureChest _ opened) -> Just opened
        _                                     -> Nothing
      sp          = scenarioPictures (scenarioOption s)
      treasurePid opened = if opened then picTreasureChestOpened sp else picTreasureChestClosed sp
      picAscii    = case mTreasureOpened of
        Just opened ->
          let txt = craphicToText (75, 41) (picFn (Just (Single (treasurePid opened))))
          in if null (filter (\c -> c /= ' ' && c /= '\n') txt) then Nothing else Just txt
        Nothing -> renderPicAscii picFn mEventPic
      statusJ     = case ev of
        ShowStatus cid his _ ->
          case Map.lookup cid (allCharacters w) of
            Just c  -> JObj
              [ "character"      .= serializeCharacter s w cid c
              , "highlightItems" .= jMaybe (JArr . map (JStr . itemPosToText)) his
              ]
            Nothing -> JNull
        _ -> JNull
  let hideBg = case ev of
        General d        -> hideScene d
        ShowStatus _ _ d -> hideScene d
        _                -> False
  mazeJ <- buildMazeViewJson mStore (bcScenarioPath cfg) s w am ev
  bgAsset0 <- if hideBg
                then return Nothing
                else resolvePlaceBackgroundUrl mStore (bcScenarioPath cfg) am sp (place w)
  picImagePath <- case mEventPic of
    Just pi0 -> resolvePictureImageUrl mStore (bcScenarioPath cfg) pi0
    Nothing  -> case mTreasureOpened of
      Just opened -> resolvePictureImageUrl mStore (bcScenarioPath cfg) (Single (treasurePid opened))
      Nothing     -> return Nothing
  let audioEv = applyEventBgmIfAmbient (bsActiveEventBgm sess) ev
  (bgmJ, seJ) <- resolveAudioFrame mStore (bcScenarioPath cfg) audM (place w) audioEv
  enemyVisJ   <- serializeEnemyVisuals picFn mStore (bcScenarioPath cfg) am w (place w)
  (cuiScreen, cuiScreenSgr) <-
    if activeUI == UICui
      then renderEventTextAndStyle s picFn ev w
      else return ("", "")
  return $ JObj
    [ "protocolVersion" .= jIntVal 1
    , "serverVersion"   .= JStr (bcServerVer cfg)
    , "exited"          .= JBool (bsExited sess)
    , "saveNotice"      .= jMaybe JStr (bsSaveNotice sess)
    , "scenario"        .= JObj
        [ "name"         .= JStr (scenarioName s)
        , "version"      .= JArr (map jIntVal (scenarioVersion s))
        , "externalPath" .= jMaybe JStr (bcScenarioPath cfg)
        , "capabilities" .= JObj
            [ "supportedUIModes"    .= JArr (map (JStr . uiModeTag) (supportedUIModes caps))
            , "defaultUIMode"       .= JStr (uiModeTag (defaultUIMode caps))
            , "supportedInputModes" .= JArr (map (JStr . inputModeTag) (supportedInputModes caps))
            , "defaultInputMode"    .= JStr (inputModeTag (defaultInputMode caps))
            ]
        ]
    , "resolved" .= JObj
        [ "activeUI"    .= JStr (uiModeTag activeUI)
        , "activeInput" .= JStr (inputModeTag activeInput)
        , "cuiOnly"     .= JBool (supportedUIModes caps == [UICui])
        ]
    , "event"            .= serializeEvent ev
    , "aiRequest"        .= aiRequestJ
    , "pictureAscii"     .= jMaybe JStr picAscii
    , "pictureImagePath" .= jMaybe JStr picImagePath
    , "cuiScreen"        .= JStr cuiScreen
    , "cuiScreenSgr"     .= JStr cuiScreenSgr
    , "placeLabel"       .= jMaybe JStr (placeDisplayName (scenarioTownNames (scenarioOption s)) (language opt) (place w))
    , "world"            .= serializeWorld s w
    , "mazeView"         .= mazeJ
    , "statusScreen"     .= statusJ
    , "visual"           .= JObj
        [ "backgroundPath" .= jMaybe JStr bgAsset0
        , "enemyVisuals"   .= enemyVisJ
        , "effects"        .= serializeVisualEffect (eventVisualEffect ev)
        ]
    , "audio"            .= JObj
        [ "bgm" .= bgmJ
        , "se"  .= seJ
        ]
    ]

-- | Serialize structured VisualEffect from Display directly (no CUI Filter probing).
serializeVisualEffect :: VisualEffect -> JValue
serializeVisualEffect ve =
  let (fx, fy) = veFrameOffset ve
      (ex, ey) = veEnemyOffset ve
      (sx, sy) = veSceneOffset ve
      kindStr = case veKind ve of
        NoVisualEffect -> "none"
        FrameShake     -> "frame_shake"
        EnemyHit       -> "enemy_hit"
        StairsUp       -> "stairs_up"
        StairsDown     -> "stairs_down"
  in JObj
       [ "kind"  .= JStr kindStr
       , "frame" .= JArr [jIntVal fx, jIntVal fy]
       , "enemy" .= JArr [jIntVal ex, jIntVal ey]
       , "scene" .= JArr [jIntVal sx, jIntVal sy]
       ]

renderPicAscii :: (Maybe PictureInf -> Craphic) -> Maybe PictureInf -> Maybe String
renderPicAscii _     Nothing = Nothing
renderPicAscii picFn mp =
  let txt = craphicToText (40, 22) (picFn mp)
  in if null (filter (\c -> c /= ' ' && c /= '\n') txt) then Nothing else Just txt

-- | Extract primary PictureID from a PictureInf tree for convention-based GUI image lookup.
primaryPictureId :: PictureInf -> Maybe PictureID
primaryPictureId (Single pid)  = Just pid
primaryPictureId (Trans _ _ p) = primaryPictureId p
primaryPictureId (List (p:_))  = primaryPictureId p
primaryPictureId _             = Nothing

imageExts :: [String]
imageExts = [".png", ".webp", ".jpg", ".jpeg", ".svg"]

audioExts :: [String]
audioExts = [".ogg", ".mp3", ".wav"]

guessMimeType :: FilePath -> String
guessMimeType fp =
  let lf = map toLower fp
  in if ".png"  `isSuffixOf` lf then "image/png"
     else if ".jpg"  `isSuffixOf` lf || ".jpeg" `isSuffixOf` lf then "image/jpeg"
     else if ".webp" `isSuffixOf` lf then "image/webp"
     else if ".svg"  `isSuffixOf` lf then "image/svg+xml"
     else if ".ogg"  `isSuffixOf` lf then "audio/ogg"
     else if ".mp3"  `isSuffixOf` lf then "audio/mpeg"
     else if ".wav"  `isSuffixOf` lf then "audio/wav"
     else if ".txt"  `isSuffixOf` lf then "text/plain; charset=utf-8"
     else "application/octet-stream"

-- | Turn a scenario-pack relative path into a browser-accessible URL
--   (either `/api/pack-asset/<rel>` for encrypted .hizpack, or `<scenarioDir>/<rel>` for plain dirs).
packRelToUrl :: PackStore -> Maybe FilePath -> FilePath -> String
packRelToUrl store mScPath rel =
  let normRel = normalizeRelPath rel
  in if packIsEncrypted store
       then "/api/pack-asset/" ++ normRel
       else case mScPath of
              Just sc -> normalizeRelPath sc ++ "/" ++ normRel
              Nothing -> normRel

-- | Resolve a PictureInf to a GUI image URL by Convention over Configuration:
--   1. Scenario PackStore: `pictures/<id>.(png|webp|jpg|jpeg)`
--   2. Engine RTP:         `res/pictures/<id>.(png|webp|jpg|jpeg)`
--   3. Nothing (frontend automatically falls back to CUI ASCII art)
resolvePictureImageUrl :: Maybe PackStore -> Maybe FilePath -> PictureInf -> IO (Maybe String)
resolvePictureImageUrl mStore mScPath pi0 = case primaryPictureId pi0 of
  Nothing -> return Nothing
  Just (PictureID n) -> resolveNamedPictureUrl mStore mScPath (show n)

-- | Resolve a named picture slot (e.g. "1", "2", "101", "1184") by Convention:
--   1. Scenario PackStore: `pictures/<name>.(png|webp|jpg|jpeg|svg)`
--   2. Engine RTP:         `res/pictures/<name>.(png|webp|jpg|jpeg|svg)`
resolveNamedPictureUrl :: Maybe PackStore -> Maybe FilePath -> String -> IO (Maybe String)
resolveNamedPictureUrl mStore mScPath slotName = do
  let candidates = [ "pictures/" ++ slotName ++ ext | ext <- imageExts ]
  fromStore <- case mStore of
    Nothing -> return Nothing
    Just store -> do
      listed <- packListFiles store "pictures/"
      let lowerMap = Map.fromList [(map toLower f, f) | f <- listed]
          hit = find (`Map.member` lowerMap) (map (map toLower) candidates)
      return $ case hit >>= (`Map.lookup` lowerMap) of
        Just realRel -> Just (packRelToUrl store mScPath realRel)
        Nothing      -> Nothing
  case fromStore of
    Just url -> return (Just url)
    Nothing  -> findFirstExisting [ "res/pictures/" ++ slotName ++ ext | ext <- imageExts ]

findFirstExisting :: [FilePath] -> IO (Maybe FilePath)
findFirstExisting []     = return Nothing
findFirstExisting (p:ps) = do
  ex <- doesFileExist p
  if ex then return (Just p) else findFirstExisting ps

resolveAssetUrl :: Maybe PackStore -> Maybe FilePath -> FilePath -> IO FilePath
resolveAssetUrl mStore mScPath fp =
  let norm = normalizeRelPath fp
  in if "http://" `isPrefixOf` fp || "https://" `isPrefixOf` fp
       then return norm
       else case mStore of
         Nothing -> return norm
         Just store -> do
           listed <- packListFiles store ""
           if norm `elem` listed
             then return (packRelToUrl store mScPath norm)
             else return norm

placeVisualAssetId :: Place -> Maybe VisualAssetId
placeVisualAssetId pl = case pl of
  InCastle              -> Just BgCastle
  Tavern                -> Just BgTavern
  Inn                   -> Just BgInn
  TradingPost           -> Just BgTradingPost
  Temple                -> Just BgTemple
  InEdgeOfTown          -> Just BgEdgeOfTown
  EnteringMaze          -> Just BgEdgeOfTown
  TrainingGrounds       -> Just BgTrainingGrounds
  TotalAnnihilation     -> Just BgAnnihilation
  _                     -> Nothing

resolvePlaceBackground :: AssetManifest -> Place -> Maybe FilePath
resolvePlaceBackground scM pl = do
  vid <- placeVisualAssetId pl
  entry <- resolveVisualAsset scM defaultAssetManifest vid
  vaImagePath entry

-- | Resolve town/facility background URL:
--   1. Explicit override in scenario `assets.json` (`amVisuals scM`)
--   2. Configured PictureID from scenario `pictures` (defaults 101..108):
--      scenario `pictures/<id>.ext` -> `res/pictures/<id>.ext`
resolvePlaceBackgroundUrl :: Maybe PackStore -> Maybe FilePath -> AssetManifest -> ScenarioPictures -> Place -> IO (Maybe FilePath)
resolvePlaceBackgroundUrl mStore mScPath scM sp pl = case placeVisualAssetId pl of
  Nothing  -> return Nothing
  Just vid -> case Map.lookup vid (amVisuals scM) >>= vaImagePath of
    Just explicitPath -> Just <$> resolveAssetUrl mStore mScPath explicitPath
    Nothing           -> case placePictureId sp pl of
      Just pid -> resolvePictureImageUrl mStore mScPath (Single pid)
      Nothing  -> case bgPictureId vid of
        Just pid -> resolvePictureImageUrl mStore mScPath (Single (PictureID pid))
        Nothing  -> return Nothing

serializeEnemyVisuals :: (Maybe PictureInf -> Craphic)
                      -> Maybe PackStore
                      -> Maybe FilePath
                      -> AssetManifest
                      -> World
                      -> Place
                      -> IO JValue
serializeEnemyVisuals picFn mStore mScPath scM w (InBattle _ ess) =
  JArr <$> sequence [ groupVis lineNo es | (lineNo, es) <- zip [1..] ess, not (null es) ]
  where
    groupVis lineNo es = do
      let lead = head es
          def  = Enemy.define lead
          det  = Enemy.determined lead
          eid  = Enemy.id lead
          vid  = if det then EnemyPicAsset eid else EnemyUnidPicAsset eid
          pInf = if det then Enemy.pic def else Enemy.picUndetermined def
          aa     = renderPicAscii picFn (Just pInf)
          alive  = length (filter (\e -> Enemy.hp e > 0) es)
          active = length (filter (null . Enemy.statusErrors) es)
      -- Priority: 1) explicit AssetManifest override, 2) 1-ID convention (pictures/<id>.png -> res/pictures/<id>.png)
      mImg <- case resolveVisualAsset scM defaultAssetManifest vid >>= vaImagePath of
        Just explicitPath -> Just <$> resolveAssetUrl mStore mScPath explicitPath
        Nothing           -> resolvePictureImageUrl mStore mScPath pInf
      return $ JObj
        [ "line"        .= jIntVal lineNo
        , "enemyId"     .= jIntVal (enemyID eid)
        , "displayName" .= JStr (langText w (if det then Enemy.name def else Enemy.nameUndetermined def))
        , "determined"  .= JBool det
        , "count"       .= jIntVal (length es)
        , "aliveCount"  .= jIntVal alive
        , "activeCount" .= jIntVal active
        , "imagePath"   .= jMaybe JStr mImg
        , "ascii"       .= jMaybe JStr aa
        ]
serializeEnemyVisuals _ _ _ _ _ _ = return (JArr [])

resolveConventionAudio :: Maybe PackStore -> Maybe FilePath -> FilePath -> IO FilePath
resolveConventionAudio mStore mScPath fp = do
  let norm = normalizeRelPath fp
      hasExt = any (`isSuffixOf` map toLower norm) audioExts
      bareKey
        | "res/bgm/" `isPrefixOf` norm = drop 8 norm
        | "res/se/"  `isPrefixOf` norm = drop 7 norm
        | "res/"     `isPrefixOf` norm = drop 4 norm
        | otherwise                    = norm
  if hasExt
    then resolveAssetUrl mStore mScPath norm
    else do
      -- Convention lookup: PackStore (audio/ -> res/bgm/ -> res/se/) -> disk res/
      fromPack <- case mStore of
        Nothing -> return Nothing
        Just store -> do
          listed <- packListFiles store ""
          let lowerMap = Map.fromList [(map toLower f, f) | f <- listed]
              cands = [ dir ++ map toLower bareKey ++ ext
                      | dir <- ["audio/", "res/bgm/", "res/se/", "res/"]
                      , ext <- audioExts
                      ]
              hit = find (`Map.member` lowerMap) cands
          return $ case hit >>= (`Map.lookup` lowerMap) of
            Just realRel -> Just (packRelToUrl store mScPath realRel)
            Nothing      -> Nothing
      case fromPack of
        Just url -> return url
        Nothing -> do
          let rtpCands = [ dir ++ bareKey ++ ext
                         | dir <- ["res/bgm/", "res/se/", "res/"]
                         , ext <- audioExts
                         ]
          fromRtp <- findFirstExisting rtpCands
          return (fromMaybe (norm ++ ".mp3") fromRtp)

resolveBridgeTitleBgm :: Maybe PackStore -> Maybe FilePath -> AudioManifest -> IO FilePath
resolveBridgeTitleBgm mStore mScPath audM =
  case lookupScenarioTitleBgm audM of
    Just fp -> resolveConventionAudio mStore mScPath fp
    Nothing -> do
      fromPack <- case mStore of
        Nothing -> return Nothing
        Just store -> do
          listed <- packListFiles store "audio/"
          let lowerMap = Map.fromList [(map toLower f, f) | f <- listed]
              cands = [ "audio/title" ++ ext | ext <- audioExts ]
              hit = find (`Map.member` lowerMap) cands
          return $ case hit >>= (`Map.lookup` lowerMap) of
            Just realRel -> Just (packRelToUrl store mScPath realRel)
            Nothing      -> Nothing
      case fromPack of
        Just url -> return url
        Nothing  -> resolveConventionAudio mStore mScPath (resolveTitleBgm audM defaultAudioManifest)

resolveAudioFrame :: Maybe PackStore -> Maybe FilePath -> AudioManifest -> Place -> Event -> IO (JValue, JValue)
resolveAudioFrame mStore mScPath audM pl ev = do
  let (mBgmType, mSeType) = case ev of
        General d        -> (Just (typeBGM d), Just (typeSE d))
        ShowStatus _ _ d -> (Just (typeBGM d), Just (typeSE d))
        _                -> (Just Ambient, Nothing)
  bgmVal <- case mBgmType >>= resolveAudioBgm audM defaultAudioManifest (pl, "") pl of
    Nothing         -> return JNull
    Just (Left  "") -> return $ JObj ["stop" .= JBool True]
    Just (Right "") -> return JNull
    Just (Left  fp) -> do
      url <- resolveConventionAudio mStore mScPath fp
      return $ JObj ["path" .= JStr url, "loop" .= JBool False]
    Just (Right fp) -> do
      url <- resolveConventionAudio mStore mScPath fp
      return $ JObj ["path" .= JStr url, "loop" .= JBool True]
  seVal <- case mSeType >>= resolveAudioSe audM defaultAudioManifest of
    Nothing -> return JNull
    Just fp -> do
      url <- resolveConventionAudio mStore mScPath fp
      return $ JObj ["path" .= JStr url]
  return (bgmVal, seVal)

-- ==========================================================================
-- Maze View Geometry (2D Classic Perspective + Local 13x13 Grid for Map & 3D)
-- ==========================================================================

faceTag :: Bool -> Face -> String
faceTag _          Passage    = "Passage"
faceTag _          Wall       = "Wall"
faceTag _          Door       = "Door"
faceTag superLight SecretDoor = if superLight then "SecretDoor" else "Wall"

noticeTag :: Notice -> String
noticeTag Up    = "Up"
noticeTag Down  = "Down"
noticeTag Dark  = "Dark"
noticeTag Stone = "Stone"

-- | Resolve a dungeon theme texture slot by Convention over Configuration:
--   1. Explicit non-empty path from assets.json (if present in pack or RTP)
--   2. Scenario pack: `textures/<themeName>/<slot>.(png|webp|jpg|jpeg)`
--   3. Scenario pack: `textures/default/<slot>.(png|webp|jpg|jpeg)`
--   4. Engine RTP:    `res/textures/<themeName>/<slot>.(png|webp|jpg|jpeg)`
--   5. Engine RTP:    `res/textures/default/<slot>.(png|webp|jpg|jpeg)`
--   6. Nothing (frontend falls back cleanly to built-in procedural renderer)
resolveThemeTextureUrl :: Maybe PackStore
                       -> Maybe FilePath
                       -> String
                       -> String
                       -> FilePath
                       -> IO (Maybe String)
resolveThemeTextureUrl mStore mScPath themeName slot explicitPath =
  if not (null explicitPath)
    then do
      url <- resolveAssetUrl mStore mScPath explicitPath
      exists <- assetUrlExists mStore explicitPath
      if exists then return (Just url) else searchConvention
    else searchConvention
  where
    themeSearchList =
      if null themeName || themeName == "default"
        then ["default"]
        else [themeName, "default"]
    searchConvention = do
      fromPack <- findInPackStore mStore mScPath
        [ "textures/" ++ th ++ "/" ++ slot ++ ext
        | th <- themeSearchList, ext <- imageExts
        ]
      case fromPack of
        Just url -> return (Just url)
        Nothing  -> findFirstExisting
          [ "res/textures/" ++ th ++ "/" ++ slot ++ ext
          | th <- themeSearchList, ext <- imageExts
          ]
    assetUrlExists mSt fp =
      let norm = normalizeRelPath fp
      in if "http://" `isPrefixOf` fp || "https://" `isPrefixOf` fp
           then return True
           else case mSt of
             Just st -> do
               listed <- packListFiles st ""
               if norm `elem` listed
                 then return True
                 else doesFileExist norm
             Nothing -> doesFileExist norm

findInPackStore :: Maybe PackStore -> Maybe FilePath -> [FilePath] -> IO (Maybe String)
findInPackStore Nothing      _       _          = return Nothing
findInPackStore (Just store) mScPath candidates = do
  listed <- packListFiles store "textures/"
  let lowerMap = Map.fromList [(map toLower f, f) | f <- listed]
      hit = find (`Map.member` lowerMap) (map (map toLower) candidates)
  return $ case hit >>= (`Map.lookup` lowerMap) of
    Just realRel -> Just (packRelToUrl store mScPath realRel)
    Nothing      -> Nothing

buildMazeViewJson :: Maybe PackStore -> Maybe FilePath -> Scenario -> World -> AssetManifest -> Event -> IO JValue
buildMazeViewJson mStore mScPath s w am ev =
  let mPos = case place w of
        InMaze p              -> Just p
        InBattle p _          -> Just p
        FindTreasureChest p _ -> Just p
        Camping p _           -> Just p
        _                     -> Nothing
      (mTargetZ, (offX, offY), mapRadius, showMark) = case ev of
        ShowMap _ (dx, dy) zt mk -> (Just zt, (dx, dy), 16, mk)
        _                        -> (z <$> mPos, (0, 0), 6, False)
  in case (mPos, mTargetZ) of
    (Just pos, Just fz) ->
      case runGameState s w (mazes s fz) of
        (Right (Just (floorName, mBounds, mz)), _) -> do
          let onLight    = partyLight w > 0
              superLight = partyLight' w > 0
              maxDepth   = if onLight || superLight then 3 else 1
              maxSide    = if onLight || superLight then 2 else 1
              -- Classic 2D first-person relative perspective cells
              relCells =
                [ let nts   = noticesInView mz pos d sOff
                      isDrk = Dark `elem` nts && not superLight
                      fF    = faceTag superLight (visiblityAt mz pos d sOff F)
                      fL    = faceTag superLight (visiblityAt mz pos d sOff L)
                      fR    = faceTag superLight (visiblityAt mz pos d sOff R)
                  in JObj
                    [ "depth"   .= jIntVal d
                    , "offset"  .= jIntVal sOff
                    , "front"   .= JStr fF
                    , "left"    .= JStr fL
                    , "right"   .= JStr fR
                    , "notices" .= JArr (map (JStr . noticeTag) nts)
                    , "isDark"  .= JBool isDrk
                    ]
                | d    <- [0 .. maxDepth]
                , sOff <- [(-maxSide) .. maxSide]
                ]
              -- Local world-space grid around view center (player + ShowMap scroll offset)
              cx0 = x pos + offX
              cy0 = y pos + offY
              localCells =
                [ let Grid (fn, fe, fs, fw) nts = mz (gx, gy)
                      vis = Map.findWithDefault False (gx, gy, fz) (visitHistory w)
                  in JObj
                    [ "x"       .= jIntVal gx
                    , "y"       .= jIntVal gy
                    , "n"       .= JStr (faceTag superLight fn)
                    , "e"       .= JStr (faceTag superLight fe)
                    , "s"       .= JStr (faceTag superLight fs)
                    , "w"       .= JStr (faceTag superLight fw)
                    , "notices" .= JArr (map (JStr . noticeTag) nts)
                    , "visited" .= JBool vis
                    ]
                | gy <- [cy0 - mapRadius .. cy0 + mapRadius]
                , gx <- [cx0 - mapRadius .. cx0 + mapRadius]
                ]
              themeName = resolveDungeonThemeName am defaultAssetManifest fz
              theme = fromMaybe
                (emptyDungeonTheme "#0b0d13" 1.2 5.5)
                (resolveDungeonTheme am defaultAssetManifest fz)
              boundsJ = case mBounds of
                Nothing -> JNull
                Just ((ox, oy), (bw, bh)) -> JObj
                  [ "originX" .= jIntVal ox
                  , "originY" .= jIntVal oy
                  , "width"   .= jIntVal bw
                  , "height"  .= jIntVal bh
                  ]
              inDark  = Dark  `elem` noticesInView mz pos 0 0 && not superLight
              inStone = Stone `elem` noticesInView mz pos 0 0
          uWall   <- resolveThemeTextureUrl mStore mScPath themeName "wall"        (dtWall theme)
          uFloor  <- resolveThemeTextureUrl mStore mScPath themeName "floor"       (dtFloor theme)
          uCeil   <- resolveThemeTextureUrl mStore mScPath themeName "ceiling"     (dtCeiling theme)
          uDoor   <- resolveThemeTextureUrl mStore mScPath themeName "door"        (dtDoor theme)
          uSecret <- resolveThemeTextureUrl mStore mScPath themeName "secret_door" (dtSecretDoor theme)
          uStUp   <- resolveThemeTextureUrl mStore mScPath themeName "stairs_up"   (dtStairsUp theme)
          uStDn   <- resolveThemeTextureUrl mStore mScPath themeName "stairs_down" (dtStairsDown theme)
          return $ JObj
            [ "floorName"   .= JStr floorName
            , "z"           .= jIntVal fz
            , "isInfinite"  .= JBool (mBounds == Nothing)
            , "bounds"      .= boundsJ
            , "position"    .= JObj
                [ "x"         .= jIntVal (x pos)
                , "y"         .= jIntVal (y pos)
                , "z"         .= jIntVal (z pos)
                , "direction" .= JStr (show (direction pos))
                ]
            , "viewCenter"  .= JObj
                [ "x" .= jIntVal cx0
                , "y" .= jIntVal cy0
                , "z" .= jIntVal fz
                ]
            , "viewOffset"  .= JObj
                [ "dx" .= jIntVal offX
                , "dy" .= jIntVal offY
                ]
            , "showMark"    .= JBool showMark
            , "onLight"     .= JBool onLight
            , "superLight"  .= JBool superLight
            , "inDark"      .= JBool inDark
            , "inStone"     .= JBool inStone
            , "maxDepth"    .= jIntVal maxDepth
            , "theme"       .= JObj
                [ "name"       .= JStr themeName
                , "wall"       .= JStr (fromMaybe "" uWall)
                , "floor"      .= JStr (fromMaybe "" uFloor)
                , "ceiling"    .= JStr (fromMaybe "" uCeil)
                , "door"       .= JStr (fromMaybe "" uDoor)
                , "secretDoor" .= JStr (fromMaybe "" uSecret)
                , "stairsUp"   .= JStr (fromMaybe "" uStUp)
                , "stairsDown" .= JStr (fromMaybe "" uStDn)
                , "fogColor"   .= JStr (dtFogColor theme)
                , "fogNear"    .= JFloat (dtFogNear theme)
                , "fogFar"     .= JFloat (dtFogFar theme)
                ]
            , "relativeView" .= JArr relCells
            , "localCells"   .= JArr localCells
            ]
        _ -> return JNull
    _ -> return JNull
