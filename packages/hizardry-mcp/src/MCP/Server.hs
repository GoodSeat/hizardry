module MCP.Server
  ( runMcpServer
  , McpConfig (..)
  ) where

import PreludeL
import Control.Monad (forM, when)
import Data.Char (toLower, toUpper)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (delete, isSuffixOf, partition, sort)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.IO
  ( BufferMode (LineBuffering)
  , hFlush
  , hIsEOF
  , hSetBuffering
  , hSetEncoding
  , stderr
  , stdin
  , stdout
  , utf8
  )
import System.Random (mkStdGen)
import Text.Read (readMaybe)

import Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Items as Item
import Data.Maze (Position (..))
import qualified Data.Maze as Maze
import Data.PlayEvent
import Data.Primitive
import Data.SaveData (saveWorldJson, loadWorldJson)
import Data.ScenarioEditor
  ( aesonToJValue
  , createMazeFloor
  , createScenarioFromTemplate
  , deleteDbEntity
  , deleteEventDef
  , editorErrorToAeson
  , evalFormulaPreview
  , getEditableMaze
  , getEventsData
  , getScenarioOverview
  , jValueToAeson
  , listEditHistory
  , listScenarioAssets
  , patchMazeFloor
  , readScenarioJson
  , rollbackEdit
  , setEventHooks
  , upsertDbEntity
  , upsertEventDef
  , writeScenarioJson
  )
import Data.ScenarioLoader (LoadedScenario(..), MazeFloorSummary(..), defaultScenarioPath, loadScenarioFromPath)
import Data.ScenarioBundler (PackOptions(..), PackReport(..), defaultPackOptions, packScenarioToHizpack)
import Data.ScenarioPack (defaultPackKey)
import Data.World
import Engine.GameAuto (Scenario (..))
import qualified Engine.GameAuto as GA
import Engine.InCastle (inCastle)
import Engine.InEdgeOfTown (inEdgeOfTown)
import Engine.InMaze (encountEnemy, enterWithoutEncount)
import MCP.Json
import MCP.LiveLog
import MCP.Resources (getPromptContent, mcpInstructions, promptDefinitions, readResourceContentIO, resourceDefinitions)
import MCP.Serialize
import MCP.Session
import MCP.ToolDefs (toolDefinitions)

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
                [ "tools"     .= JObj []
                , "resources" .= JObj []
                , "prompts"   .= JObj []
                ]
            , "serverInfo" .= JObj
                [ "name"    .= JStr (cfgServerName cfg)
                , "version" .= JStr (cfgServerVer cfg)
                ]
            , "instructions" .= JStr mcpInstructions
            ]
      return (Just (rpcResult reqId res))

    (Just "ping", Just reqId) ->
      return (Just (rpcResult reqId (JObj [])))

    (Just "resources/list", Just reqId) ->
      return (Just (rpcResult reqId (JObj ["resources" .= resourceDefinitions])))

    (Just "resources/read", Just reqId) ->
      case jLookupStr "uri" params of
        Nothing -> return (Just (rpcError reqId (-32602) "Missing required parameter: uri"))
        Just uri -> do
          mRes <- readResourceContentIO uri
          case mRes of
            Nothing -> return (Just (rpcError reqId (-32002) ("Resource not found: " ++ uri)))
            Just (mime, txt) ->
              return (Just (rpcResult reqId (JObj
                [ "contents" .= JArr
                    [ JObj
                        [ "uri"      .= JStr uri
                        , "mimeType" .= JStr mime
                        , "text"     .= JStr txt
                        ]
                    ]
                ])))

    (Just "prompts/list", Just reqId) ->
      return (Just (rpcResult reqId (JObj ["prompts" .= promptDefinitions])))

    (Just "prompts/get", Just reqId) ->
      case jLookupStr "name" params of
        Nothing -> return (Just (rpcError reqId (-32602) "Missing required parameter: name"))
        Just nm ->
          let pArgs = fromMaybe (JObj []) (jLookup "arguments" params)
          in case getPromptContent nm pArgs of
               Nothing  -> return (Just (rpcError reqId (-32602) ("Prompt not found: " ++ nm)))
               Just res -> return (Just (rpcResult reqId res))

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
  "get_authoring_guide" -> do
    let topic = map toLower (fromMaybe "all" (jLookupStr "topic" args))
        pick uri = maybe "" snd <$> readResourceContentIO uri
    body <- case topic of
      "dungeon"          -> pick "hizardry://docs/dungeon-design"
      "dungeon-design"   -> pick "hizardry://docs/dungeon-design"
      "spec"             -> pick "hizardry://docs/scenario-spec"
      "scenario-spec"    -> pick "hizardry://docs/scenario-spec"
      "events"           -> pick "hizardry://docs/events-and-traps"
      "traps"            -> pick "hizardry://docs/events-and-traps"
      "events-and-traps" -> pick "hizardry://docs/events-and-traps"
      "example"          -> pick "hizardry://examples/mini-crypt"
      "mini-crypt"       -> pick "hizardry://examples/mini-crypt"
      "mini_crypt"       -> pick "hizardry://examples/mini-crypt"
      _ -> do
        d1 <- pick "hizardry://docs/dungeon-design"
        d2 <- pick "hizardry://docs/scenario-spec"
        d3 <- pick "hizardry://docs/events-and-traps"
        return (d1 ++ "\n---\n\n" ++ d2 ++ "\n---\n\n" ++ d3)
    return $ toolOk $ JObj
      [ "topic" .= JStr topic
      , "guide" .= JStr body
      ]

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
            then return $ Just (full, JObj
              [ "path"      .= JStr full
              , "kind"      .= JStr "directory"
              , "encrypted" .= JBool False
              ])
            else return Nothing
        else if ".hizpack" `isSuffixOf` map toLower e
          then return $ Just (full, JObj
            [ "path"      .= JStr full
            , "kind"      .= JStr "hizpack"
            , "encrypted" .= JBool True
            ])
          else return Nothing
    let present = [ pair | Just pair <- extItems ]
        (defSc, otherSc) = partition (\(p, _) -> p == defaultScenarioPath) present
        allSc = map snd (defSc ++ otherSc)
    return $ toolOk $ JObj
      [ "activeScenarioPath" .= JStr (fromMaybe defaultScenarioPath (stActiveScenarioPath st))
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
                serializeFloor mfs = JObj
                  [ "z"                .= jIntVal (mfsZ mfs)
                  , "name"             .= JStr (mfsName mfs)
                  , "infinite"         .= JBool (mfsInfinite mfs)
                  , "doors"            .= jIntVal (mfsDoorCount mfs)
                  , "enclosedRooms"    .= jIntVal (mfsEnclosedRooms mfs)
                  , "roomBattles"      .= jIntVal (mfsRoomBattleCount mfs)
                  , "validRoomBattles" .= jIntVal (mfsValidRoomBattles mfs)
                  , "roomGroups"       .= jIntVal (mfsRoomGroupCount mfs)
                  , "unreachableTiles" .= jIntVal (mfsUnreachableTiles mfs)
                  ]
            in return $ toolOk $ JObj
              [ "valid"        .= JBool (null ws)
              , "path"         .= JStr scPath
              , "scenarioName" .= JStr (scenarioName s)
              , "warningCount" .= jIntVal (length ws)
              , "warnings"     .= jStrList ws
              , "mazes"        .= JArr (map serializeFloor (loadedMazeSummaries ls))
              , "counts"       .= JObj
                  [ "races"   .= jIntVal (length (races s))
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
        let key    = fromMaybe defaultPackKey (jLookupStr "key" args)
            incSc  = fromMaybe False (jLookupBool "includeUnusedScenario" args)
            incRtp = fromMaybe False (jLookupBool "includeUnusedRtp" args)
            opts   = defaultPackOptions
              { poIncludeUnusedScenario = incSc
              , poIncludeUnusedRtp      = incRtp
              }
        res <- packScenarioToHizpack key srcDir outPath opts
        case res of
          Left err -> return (toolErr ("Pack failed: " ++ err))
          Right r  -> return $ toolOk $ JObj
            [ "ok"                    .= JBool True
            , "sourceDir"             .= JStr srcDir
            , "outputPath"            .= JStr outPath
            , "packedFiles"           .= jIntVal (prTotalFiles r)
            , "scenarioFiles"         .= jIntVal (prScenarioFiles r)
            , "rtpSupplemented"       .= jIntVal (prRtpSupplemented r)
            , "skippedUnusedScenario" .= JArr (map JStr (prSkippedScenario r))
            , "missingPictureIds"     .= JArr (map jIntVal (prMissingPictureIds r))
            , "missingAssetPaths"     .= JArr (map JStr (prMissingAssetPaths r))
            , "outputSizeBytes"       .= jIntVal (prOutputSizeBytes r)
            ]
      _ -> return (toolErr "Missing required parameters: sourceDir and outputPath")

  "create_scenario" ->
    case jLookupStr "slug" args of
      Nothing -> return (toolErr "Missing required parameter: slug")
      Just slug -> do
        let mId  = jLookupStr "id" args
            mTit = jLookupStr "title" args
            mTpl = jLookupStr "templatePath" args
        res <- createScenarioFromTemplate "scenarios" slug mId mTit mTpl
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res

  "get_scenario_overview" ->
    case jLookupStr "scenarioPath" args of
      Nothing -> return (toolErr "Missing required parameter: scenarioPath")
      Just scPath -> do
        res <- getScenarioOverview scPath
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res

  "read_scenario_json" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "file" args) of
      (Just scPath, Just relFile) -> do
        res <- readScenarioJson scPath relFile
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath and file")

  "write_scenario_json" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "file" args, jLookup "content" args) of
      (Just scPath, Just relFile, Just contentJ) -> do
        let mExpRev = jLookupStr "expectedRevision" args
            summary = fromMaybe ("AI edit " ++ relFile) (jLookupStr "summary" args)
        res <- writeScenarioJson scPath relFile mExpRev "ai" summary (jValueToAeson contentJ)
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath, file, content")

  "get_maze_editable" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "file" args) of
      (Just scPath, Just relFile) -> do
        res <- getEditableMaze scPath relFile
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath and file")

  "patch_maze_floor" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "file" args, jLookup "patch" args) of
      (Just scPath, Just relFile, Just patchJ) -> do
        let mExpRev = jLookupStr "expectedRevision" args
            summary = fromMaybe ("AI patch maze " ++ relFile) (jLookupStr "summary" args)
        res <- patchMazeFloor scPath relFile mExpRev "ai" summary (jValueToAeson patchJ)
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath, file, patch")

  "create_maze_floor" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "file" args, jLookupInt "z" args) of
      (Just scPath, Just fileName, Just fz) -> do
        let nameEn = fromMaybe ("B" ++ show (fz + 1) ++ "F") (jLookupStr "nameEn" args)
            nameJp = fromMaybe ("地下" ++ show (fz + 1) ++ "階") (jLookupStr "nameJp" args)
            w      = fromMaybe 10 (jLookupInt "width" args)
            h      = fromMaybe 10 (jLookupInt "height" args)
            mTheme = jLookupStr "theme" args
        res <- createMazeFloor scPath fileName fz nameEn nameJp (w, h) mTheme "ai"
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath, file, and z")

  "list_edit_history" ->
    case jLookupStr "scenarioPath" args of
      Nothing -> return (toolErr "Missing required parameter: scenarioPath")
      Just scPath -> do
        let lim = fromMaybe 25 (jLookupInt "limit" args)
        res <- listEditHistory scPath lim
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res

  "rollback_edit" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "historyId" args) of
      (Just scPath, Just hid) -> do
        res <- rollbackEdit scPath hid "ai"
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath and historyId")

  "upsert_db_entity" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "category" args, jLookup "entity" args) of
      (Just scPath, Just cat, Just entJ) -> do
        let mExpRev = jLookupStr "expectedRevision" args
            mSum    = jLookupStr "summary" args
        res <- upsertDbEntity scPath cat (jValueToAeson entJ) mExpRev "ai" mSum
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath, category, and entity")

  "delete_db_entity" ->
    case (jLookupStr "scenarioPath" args, jLookupStr "category" args, jLookup "id" args) of
      (Just scPath, Just cat, Just idJ) -> do
        let mExpRev = jLookupStr "expectedRevision" args
            mSum    = jLookupStr "summary" args
        res <- deleteDbEntity scPath cat (jValueToAeson idJ) mExpRev "ai" mSum
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath, category, and id")

  "list_scenario_assets" ->
    case jLookupStr "scenarioPath" args of
      Nothing -> return (toolErr "Missing required parameter: scenarioPath")
      Just scPath -> do
        res <- listScenarioAssets scPath
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res

  "eval_formula" ->
    case jLookupStr "expr" args of
      Nothing -> return (toolErr "Missing required parameter: expr")
      Just expr ->
        let varsMap = case jLookup "vars" args of
              Just (JObj kvs) -> Map.fromList [(k, n) | (k, v) <- kvs, Just n <- [jAsInt v]]
              _               -> Map.empty
        in return $ toolOk (aesonToJValue (evalFormulaPreview expr varsMap))

  "get_events_editable" ->
    case jLookupStr "scenarioPath" args of
      Nothing -> return (toolErr "Missing required parameter: scenarioPath")
      Just scPath -> do
        res <- getEventsData scPath
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res

  "upsert_event" ->
    case (jLookupStr "scenarioPath" args, jLookupInt "id" args, jLookup "body" args) of
      (Just scPath, Just evId, Just bodyJ) -> do
        let mExpRev = jLookupStr "expectedRevision" args
            mSum    = jLookupStr "summary" args
        res <- upsertEventDef scPath evId (jValueToAeson bodyJ) mExpRev "ai" mSum
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath, id, and body")

  "delete_event" ->
    case (jLookupStr "scenarioPath" args, jLookupInt "id" args) of
      (Just scPath, Just evId) -> do
        let cleanH  = fromMaybe True (jLookupBool "cleanHooks" args)
            mExpRev = jLookupStr "expectedRevision" args
            mSum    = jLookupStr "summary" args
        res <- deleteEventDef scPath evId cleanH mExpRev "ai" mSum
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath and id")

  "set_event_hooks" ->
    case (jLookupStr "scenarioPath" args, jLookup "hooks" args) of
      (Just scPath, Just hooksJ) -> do
        let mExpRev = jLookupStr "expectedRevision" args
            mSum    = jLookupStr "summary" args
        res <- setEventHooks scPath (jValueToAeson hooksJ) mExpRev "ai" mSum
        return $ either (toolOk . aesonToJValue . editorErrorToAeson) (toolOk . aesonToJValue) res
      _ -> return (toolErr "Missing required parameters: scenarioPath and hooks")

  "start_game" -> do
    st <- readIORef stRef
    let mSeed    = jLookupInt "seed" args
        mLang    = jLookupStr "language" args >>= parseLang
        dbg      = fromMaybe True (jLookupBool "debugMode" args)
        autoSkip = fromMaybe True (jLookupBool "autoSkipWait" args)
        waitMode = fromMaybe "messages" (jLookupStr "logWaitMode" args)
        mLoad    = jLookupStr "loadFile" args
        nextPath = case jLookupStr "scenarioPath" args of
          Nothing        -> Just (fromMaybe defaultScenarioPath (stActiveScenarioPath st))
          Just ""        -> Just defaultScenarioPath
          Just "builtin" -> Just defaultScenarioPath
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
                  w1 = appendDebugMessage "Clock" w0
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
                w' = setEventFlag idx val w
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
