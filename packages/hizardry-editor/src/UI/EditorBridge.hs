{-# LANGUAGE OverloadedStrings #-}
module UI.EditorBridge
  ( runEditorBridge
  , handleEditorRpc
  ) where

import PreludeL
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)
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

import Data.ScenarioAiAssistant
import Data.ScenarioEditor
import Data.ScenarioBundler (PackOptions(..), PackReport(..), defaultPackOptions, packScenarioToHizpack)
import Data.ScenarioPack (defaultPackKey)
import MCP.Json

-- ==========================================================================
-- Persistent JSON-RPC 2.0 Stdio Loop (for Web Studio & Future Tauri Sidecar)
-- ==========================================================================

runEditorBridge :: IO ()
runEditorBridge = do
  hSetEncoding stdin  utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetBuffering stdin  LineBuffering
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  loop
  where
    loop = do
      eof <- hIsEOF stdin
      when (not eof) $ do
        line <- getLine
        let trimmed = dropWhile (== '\r') line
        when (not (null trimmed)) $
          case parseJson trimmed of
            Left err -> do
              putStrLn (encodeJson (rpcErr JNull (-32700) ("Parse error: " ++ err) JNull))
              hFlush stdout
            Right req -> do
              resp <- handleEditorRpc req
              putStrLn (encodeJson resp)
              hFlush stdout
        loop

rpcOk :: JValue -> Aeson.Value -> JValue
rpcOk reqId res = JObj
  [ "jsonrpc" .= JStr "2.0"
  , "id"      .= reqId
  , "result"  .= aesonToJValue res
  ]

rpcErr :: JValue -> Int -> String -> JValue -> JValue
rpcErr reqId code msg dat = JObj
  [ "jsonrpc" .= JStr "2.0"
  , "id"      .= reqId
  , "error"   .= JObj
      [ "code"    .= jIntVal code
      , "message" .= JStr msg
      , "data"    .= dat
      ]
  ]

errResponse :: JValue -> EditorError -> JValue
errResponse reqId e =
  let code = case e of
        ErrConflict{}     -> -32009
        ErrNotFound{}     -> -32004
        ErrInvalidInput{} -> -32602
        ErrLocked{}       -> -32023
        ErrIO{}           -> -32000
  in rpcErr reqId code (editorErrorMessage e) (aesonToJValue (editorErrorToAeson e))

handleEditorRpc :: JValue -> IO JValue
handleEditorRpc req = do
  let reqId  = fromMaybe JNull (jLookup "id" req)
      mMeth  = jLookupStr "method" req
      params = fromMaybe (JObj []) (jLookup "params" req)
  case mMeth of
    Nothing -> return $ rpcErr reqId (-32600) "Missing method" JNull
    Just "editor/ping" ->
      return $ rpcOk reqId (Aeson.object ["ok" Aeson..= True, "bridge" Aeson..= ("hizardry-editor-v1" :: String)])

    Just "editor/list_scenarios" -> do
      let root = fromMaybe "scenarios" (jLookupStr "scenariosRoot" params)
      scs <- listEditableScenarios root
      return $ rpcOk reqId (Aeson.object ["scenarios" Aeson..= scs])

    Just "editor/create_scenario" ->
      case jLookupStr "slug" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: slug" JNull
        Just slug -> do
          let root  = fromMaybe "scenarios" (jLookupStr "scenariosRoot" params)
              mId   = jLookupStr "id" params
              mTit  = jLookupStr "title" params
              mTpl  = jLookupStr "templatePath" params
          res <- createScenarioFromTemplate root slug mId mTit mTpl
          return $ either (errResponse reqId) (rpcOk reqId) res

    Just "editor/overview" ->
      case jLookupStr "scenarioPath" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: scenarioPath" JNull
        Just scPath -> do
          res <- getScenarioOverview scPath
          return $ either (errResponse reqId) (rpcOk reqId) res

    Just "editor/read_json" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "file" params) of
        (Just scPath, Just relFile) -> do
          res <- readScenarioJson scPath relFile
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and file" JNull

    Just "editor/write_json" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "file" params, jLookup "content" params) of
        (Just scPath, Just relFile, Just contentJ) -> do
          let mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              summary = fromMaybe ("Edit " ++ relFile) (jLookupStr "summary" params)
          res <- writeScenarioJson scPath relFile mExpRev actor summary (jValueToAeson contentJ)
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, file, content" JNull

    Just "editor/get_maze" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "file" params) of
        (Just scPath, Just relFile) -> do
          res <- getEditableMaze scPath relFile
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and file" JNull

    Just "editor/patch_maze" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "file" params, jLookup "patch" params) of
        (Just scPath, Just relFile, Just patchJ) -> do
          let mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              summary = fromMaybe ("Patch maze " ++ relFile) (jLookupStr "summary" params)
          res <- patchMazeFloor scPath relFile mExpRev actor summary (jValueToAeson patchJ)
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, file, patch" JNull

    Just "editor/create_maze" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "file" params) of
        (Just scPath, Just fileName) -> do
          let fz     = fromMaybe 0 (jLookupInt "z" params)
              nameEn = fromMaybe ("B" ++ show (fz + 1) ++ "F") (jLookupStr "nameEn" params)
              nameJp = fromMaybe ("地下" ++ show (fz + 1) ++ "階") (jLookupStr "nameJp" params)
              w      = fromMaybe 10 (jLookupInt "width" params)
              h      = fromMaybe 10 (jLookupInt "height" params)
              mTheme = jLookupStr "theme" params
              actor  = fromMaybe "human" (jLookupStr "actor" params)
          res <- createMazeFloor scPath fileName fz nameEn nameJp (w, h) mTheme actor
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and file" JNull

    Just "editor/history" ->
      case jLookupStr "scenarioPath" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: scenarioPath" JNull
        Just scPath -> do
          let lim = fromMaybe 30 (jLookupInt "limit" params)
          res <- listEditHistory scPath lim
          return $ either (errResponse reqId) (rpcOk reqId) res

    Just "editor/rollback" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "historyId" params) of
        (Just scPath, Just hid) -> do
          let actor = fromMaybe "human" (jLookupStr "actor" params)
          res <- rollbackEdit scPath hid actor
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and historyId" JNull

    Just "editor/validate" ->
      case jLookupStr "scenarioPath" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: scenarioPath" JNull
        Just scPath -> do
          valJ <- validateScenarioJson scPath
          return $ rpcOk reqId valJ

    Just "editor/get_db" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "category" params) of
        (Just scPath, Just cat) -> do
          res <- getDbCategory scPath cat
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and category" JNull

    Just "editor/upsert_db" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "category" params, jLookup "entity" params) of
        (Just scPath, Just cat, Just entJ) -> do
          let mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              mSum    = jLookupStr "summary" params
          res <- upsertDbEntity scPath cat (jValueToAeson entJ) mExpRev actor mSum
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, category, entity" JNull

    Just "editor/delete_db" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "category" params, jLookup "id" params) of
        (Just scPath, Just cat, Just idJ) -> do
          let mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              mSum    = jLookupStr "summary" params
          res <- deleteDbEntity scPath cat (jValueToAeson idJ) mExpRev actor mSum
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, category, id" JNull

    Just "editor/eval_formula" ->
      case jLookupStr "expr" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: expr" JNull
        Just expr ->
          let varsMap = case jLookup "vars" params of
                Just (JObj kvs) -> Map.fromList [(k, n) | (k, v) <- kvs, Just n <- [jAsInt v]]
                _               -> Map.empty
              mSeed   = jLookupInt "seed" params
          in return $ rpcOk reqId (evalFormulaPreviewWithSeed expr varsMap mSeed)

    Just "editor/list_assets" ->
      case jLookupStr "scenarioPath" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: scenarioPath" JNull
        Just scPath -> do
          res <- listScenarioAssets scPath
          return $ either (errResponse reqId) (rpcOk reqId) res

    Just "editor/get_picture_aa" ->
      case (jLookupStr "scenarioPath" params, jLookupInt "pictureId" params) of
        (Just scPath, Just pid) -> do
          res <- getPictureAaPreview scPath pid
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, pictureId" JNull

    Just "editor/upload_asset" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "kind" params, jLookupStr "fileName" params, jLookupStr "dataBase64" params) of
        (Just scPath, Just kind, Just fileName, Just b64) -> do
          let mTheme = jLookupStr "theme" params
          res <- uploadScenarioAsset scPath kind fileName b64 mTheme
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, kind, fileName, dataBase64" JNull

    Just "editor/delete_asset" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "kind" params, jLookupStr "fileName" params) of
        (Just scPath, Just kind, Just fileName) -> do
          let mTheme  = jLookupStr "theme" params
              mTarget = jLookupStr "target" params
          res <- deleteScenarioAsset scPath kind fileName mTheme mTarget
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, kind, fileName" JNull

    Just "editor/get_events" ->
      case jLookupStr "scenarioPath" params of
        Nothing -> return $ rpcErr reqId (-32602) "Missing required parameter: scenarioPath" JNull
        Just scPath -> do
          res <- getEventsData scPath
          return $ either (errResponse reqId) (rpcOk reqId) res

    Just "editor/upsert_event" ->
      case (jLookupStr "scenarioPath" params, jLookupInt "id" params, jLookup "body" params) of
        (Just scPath, Just evId, Just bodyJ) -> do
          let mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              mSum    = jLookupStr "summary" params
          res <- upsertEventDef scPath evId (jValueToAeson bodyJ) mExpRev actor mSum
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, id, body" JNull

    Just "editor/delete_event" ->
      case (jLookupStr "scenarioPath" params, jLookupInt "id" params) of
        (Just scPath, Just evId) -> do
          let cleanH  = fromMaybe True (jLookupBool "cleanHooks" params)
              mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              mSum    = jLookupStr "summary" params
          res <- deleteEventDef scPath evId cleanH mExpRev actor mSum
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, id" JNull

    Just "editor/set_event_hooks" ->
      case (jLookupStr "scenarioPath" params, jLookup "hooks" params) of
        (Just scPath, Just hooksJ) -> do
          let mExpRev = jLookupStr "expectedRevision" params
              actor   = fromMaybe "human" (jLookupStr "actor" params)
              mSum    = jLookupStr "summary" params
          res <- setEventHooks scPath (jValueToAeson hooksJ) mExpRev actor mSum
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath, hooks" JNull

    Just "editor/test_ai_npc" ->
      case (jLookup "profile" params, jLookupStr "playerText" params) of
        (Just profJ, Just txt) -> do
          let lang = fromMaybe "JPN" (jLookupStr "language" params)
          res <- testAiNpcProfile (jValueToAeson profJ) txt lang
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: profile, playerText" JNull

    Just "editor/render_cui_preview" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "file" params) of
        (Just scPath, Just relFile) -> do
          let cx     = fromMaybe 0 (jLookupInt "x" params)
              cy     = fromMaybe 0 (jLookupInt "y" params)
              dirStr = fromMaybe "N" (jLookupStr "direction" params)
              onL    = fromMaybe True (jLookupBool "onLight" params)
              supL   = fromMaybe False (jLookupBool "superLight" params)
              lang   = fromMaybe "JPN" (jLookupStr "language" params)
              flagsM = case jLookup "activeFlags" params of
                Just (JObj kvs) -> Map.fromList [(idx, val) | (k, v) <- kvs, Just idx <- [readMaybe k], Just val <- [jAsInt v]]
                _               -> Map.empty
          res <- renderMazeCuiPreview scPath relFile cx cy dirStr onL supL flagsM lang
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and file" JNull

    Just "editor/ai_status" -> do
      st <- getAiAssistantStatus
      return $ rpcOk reqId st

    Just "editor/ai_chat" ->
      case (jLookupStr "scenarioPath" params, jLookupArr "messages" params) of
        (Just scPath, Just msgArr) -> do
          let focusJ    = fromMaybe (JObj []) (jLookup "focus" params)
              autoApply = fromMaybe True (jLookupBool "autoApply" params)
              turns     = [ (fromMaybe "user" (jLookupStr "role" m), fromMaybe "" (jLookupStr "content" m))
                          | m <- msgArr
                          ]
          res <- runAiEditorChat scPath (jValueToAeson focusJ) turns autoApply
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and messages" JNull

    Just "editor/apply_ai_ops" ->
      case (jLookupStr "scenarioPath" params, jLookupArr "operations" params) of
        (Just scPath, Just opsArr) -> do
          res <- applyAiOperations scPath (map jValueToAeson opsArr)
          return $ either (errResponse reqId) (rpcOk reqId) res
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and operations" JNull

    Just "editor/pack" ->
      case (jLookupStr "scenarioPath" params, jLookupStr "outputPath" params) of
        (Just scPath, Just outPath) -> do
          let key    = fromMaybe defaultPackKey (jLookupStr "key" params)
              incSc  = fromMaybe False (jLookupBool "includeUnusedScenario" params)
              incRtp = fromMaybe False (jLookupBool "includeUnusedRtp" params)
              opts   = defaultPackOptions
                { poIncludeUnusedScenario = incSc
                , poIncludeUnusedRtp      = incRtp
                }
          res <- packScenarioToHizpack key scPath outPath opts
          case res of
            Left err -> return $ rpcErr reqId (-32000) ("Pack failed: " ++ err) JNull
            Right r  -> return $ rpcOk reqId (Aeson.object
              [ "ok"                    Aeson..= True
              , "sourceDir"             Aeson..= scPath
              , "outputPath"            Aeson..= outPath
              , "packedFiles"           Aeson..= prTotalFiles r
              , "scenarioFiles"         Aeson..= prScenarioFiles r
              , "rtpSupplemented"       Aeson..= prRtpSupplemented r
              , "skippedUnusedScenario" Aeson..= prSkippedScenario r
              , "missingPictureIds"     Aeson..= prMissingPictureIds r
              , "missingAssetPaths"     Aeson..= prMissingAssetPaths r
              , "outputSizeBytes"       Aeson..= prOutputSizeBytes r
              ])
        _ -> return $ rpcErr reqId (-32602) "Missing required parameters: scenarioPath and outputPath" JNull

    Just other ->
      return $ rpcErr reqId (-32601) ("Unknown editor method: " ++ other) JNull
