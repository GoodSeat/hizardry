{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioAiAssistant
  ( getAiAssistantStatus
  , parseAiAssistantReply
  , applyAiOperations
  , runAiEditorChat
  ) where

import PreludeL
import Control.Monad (forM)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Data.ScenarioEditor
import Engine.AiClient
  ( AiConfig(..)
  , askAiJsonText
  , extractJsonBlock
  , isAiEnabled
  , loadAiConfig
  , resolveApiKey
  )

-- ==========================================================================
-- Status Discovery (Reuses ai_config.json & Environment Variables)
-- ==========================================================================

getAiAssistantStatus :: IO Aeson.Value
getAiAssistantStatus = do
  cfg <- loadAiConfig
  key <- resolveApiKey cfg
  let enabled = isAiEnabled cfg key
      msg = if enabled
        then "接続可能 (" ++ acProvider cfg ++ " / " ++ acModel cfg ++ ")"
        else "AI 未設定です。ai_config.json（または GEMINI_API_KEY 等の環境変数）を設定すると、エディタ内から直接 AI にシナリオ編集を依頼できます。"
  return $ Aeson.object
    [ "enabled"  .= enabled
    , "provider" .= acProvider cfg
    , "model"    .= acModel cfg
    , "endpoint" .= acEndpoint cfg
    , "message"  .= msg
    ]

-- ==========================================================================
-- Pure Response Parser (Extracts { "reply": ..., "operations": [...] })
-- ==========================================================================

parseAiAssistantReply :: String -> (String, [Aeson.Value])
parseAiAssistantReply raw =
  let candidate = extractJsonBlock raw
      bs        = TE.encodeUtf8 (T.pack candidate)
  in case (Aeson.eitherDecodeStrict bs :: Either String Aeson.Value) of
       Right (Aeson.Object o) ->
         let replyTxt = fromMaybe "" (lookupStr "reply" o)
             ops = case KM.lookup "operations" o of
               Just (Aeson.Array arr) -> toList arr
               _                      -> []
             finalReply = if null replyTxt
               then if null ops then raw else "編集操作を生成しました。"
               else replyTxt
         in (finalReply, ops)
       _ -> (raw, [])

-- ==========================================================================
-- Safe Whitelisted Operation Executor (Routes Everything Through ScenarioEditor)
-- ==========================================================================

applySingleAiOp :: FilePath -> Aeson.Value -> IO Aeson.Value
applySingleAiOp scDir opVal = case opVal of
  Aeson.Object o ->
    let opName  = map toLower (fromMaybe "" (lookupStr "op" o))
        mSum    = lookupStr "summary" o
        defSum  = fromMaybe ("AI assistant: " ++ opName) mSum
    in case opName of
      "patch_maze_floor" ->
        case (lookupStr "file" o, KM.lookup "patch" o) of
          (Just relFile, Just patchV) -> do
            res <- patchMazeFloor scDir relFile Nothing "ai" defSum patchV
            return (formatOpResult opName relFile res)
          _ -> return (opFail opName "patch_maze_floor requires 'file' and 'patch'")

      "create_maze_floor" ->
        case (lookupStr "file" o, lookupInt "z" o) of
          (Just relFile, Just fz) -> do
            let nEn = fromMaybe ("B" ++ show (fz + 1) ++ "F") (lookupStr "nameEn" o)
                nJp = fromMaybe ("地下" ++ show (fz + 1) ++ "階") (lookupStr "nameJp" o)
                w   = fromMaybe 10 (lookupInt "width" o)
                h   = fromMaybe 10 (lookupInt "height" o)
                mTh = lookupStr "theme" o
            res <- createMazeFloor scDir relFile fz nEn nJp (w, h) mTh "ai"
            return (formatOpResult opName relFile res)
          _ -> return (opFail opName "create_maze_floor requires 'file' and 'z'")

      "upsert_db_entity" ->
        case (lookupStr "category" o, KM.lookup "entity" o) of
          (Just cat, Just ent) -> do
            res <- upsertDbEntity scDir cat ent Nothing "ai" mSum
            return (formatOpResult opName (cat ++ ".json") res)
          _ -> return (opFail opName "upsert_db_entity requires 'category' and 'entity'")

      "delete_db_entity" ->
        case (lookupStr "category" o, KM.lookup "id" o) of
          (Just cat, Just idV) -> do
            res <- deleteDbEntity scDir cat idV Nothing "ai" mSum
            return (formatOpResult opName (cat ++ ".json") res)
          _ -> return (opFail opName "delete_db_entity requires 'category' and 'id'")

      "upsert_event" ->
        case (lookupInt "id" o, KM.lookup "body" o) of
          (Just evId, Just bodyV) -> do
            res <- upsertEventDef scDir evId bodyV Nothing "ai" mSum
            return (formatOpResult opName "events.json" res)
          _ -> return (opFail opName "upsert_event requires integer 'id' and object 'body'")

      "delete_event" ->
        case lookupInt "id" o of
          Just evId -> do
            let cleanH = fromMaybe True (lookupBool "cleanHooks" o)
            res <- deleteEventDef scDir evId cleanH Nothing "ai" mSum
            return (formatOpResult opName "events.json" res)
          Nothing -> return (opFail opName "delete_event requires integer 'id'")

      "set_event_hooks" ->
        case KM.lookup "hooks" o of
          Just hooksV -> do
            res <- setEventHooks scDir hooksV Nothing "ai" mSum
            return (formatOpResult opName "events.json" res)
          Nothing -> return (opFail opName "set_event_hooks requires 'hooks'")

      "write_scenario_json" ->
        case (lookupStr "file" o, KM.lookup "content" o) of
          (Just relFile, Just contentV) -> do
            res <- writeScenarioJson scDir relFile Nothing "ai" defSum contentV
            return (formatOpResult opName relFile res)
          _ -> return (opFail opName "write_scenario_json requires 'file' and 'content'")

      other ->
        return (opFail other ("Unsupported operation: " ++ other))
  _ ->
    return (opFail "unknown" "Operation entry must be a JSON object.")

formatOpResult :: String -> String -> Either EditorError Aeson.Value -> Aeson.Value
formatOpResult opName target (Left err) = Aeson.object
  [ "ok"     .= False
  , "op"     .= opName
  , "target" .= target
  , "error"  .= editorErrorMessage err
  ]
formatOpResult opName target (Right val) =
  let mHid = case val of
        Aeson.Object o -> lookupStr "historyId" o
        _              -> Nothing
  in Aeson.object
    [ "ok"        .= True
    , "op"        .= opName
    , "target"    .= target
    , "historyId" .= mHid
    ]

opFail :: String -> String -> Aeson.Value
opFail opName msg = Aeson.object
  [ "ok"    .= False
  , "op"    .= opName
  , "error" .= msg
  ]

applyAiOperations :: FilePath -> [Aeson.Value] -> IO (Either EditorError Aeson.Value)
applyAiOperations scDir ops = do
  results <- forM ops (applySingleAiOp scDir)
  let okCnt   = length [ () | Aeson.Object o <- results, lookupBool "ok" o == Just True ]
      failCnt = length results - okCnt
  valJ <- validateScenarioJson scDir
  eOv  <- getScenarioOverview scDir
  let scRev = case eOv of
        Right (Aeson.Object o) -> fromMaybe "" (lookupStr "scenarioRevision" o)
        _                      -> ""
  return $ Right $ Aeson.object
    [ "ok"               .= (failCnt == 0)
    , "appliedCount"     .= okCnt
    , "failedCount"      .= failCnt
    , "results"          .= results
    , "validation"       .= valJ
    , "scenarioRevision" .= scRev
    ]

-- ==========================================================================
-- Context Builder + LLM Chat Runner
-- ==========================================================================

compactDbCatalog :: FilePath -> String -> IO String
compactDbCatalog scDir cat = do
  eDb <- getDbCategory scDir cat
  return $ case eDb of
    Left _ -> ""
    Right (Aeson.Object o) -> case KM.lookup "entries" o of
      Just (Aeson.Array arr) ->
        let items = take 80 (toList arr)
            fmt (Aeson.Object e) =
              let idStr = case KM.lookup "id" e of
                    Just (Aeson.String t) -> T.unpack t
                    Just v                -> T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v)))
                    Nothing               -> "?"
                  nmStr = case KM.lookup "name" e of
                    Just (Aeson.String t)  -> T.unpack t
                    Just (Aeson.Object no) -> fromMaybe (fromMaybe "" (lookupStr "en" no)) (lookupStr "jp" no)
                    _                      -> ""
              in idStr ++ ":" ++ nmStr
            fmt _ = ""
        in cat ++ "=[" ++ intercalate ", " (filter (not . null) (map fmt items)) ++ "]"
      _ -> ""
    _ -> ""

buildAssistantContext :: FilePath -> Aeson.Value -> IO String
buildAssistantContext scDir focusVal = do
  eOv <- getScenarioOverview scDir
  let ovSummary = case eOv of
        Right (Aeson.Object o) ->
          let mazesStr = case KM.lookup "mazes" o of
                Just (Aeson.Array arr) ->
                  intercalate ", "
                    [ fromMaybe "?" (lookupStr "file" mo) ++ "(z=" ++ show (fromMaybe 0 (lookupInt "z" mo)) ++ ")"
                    | Aeson.Object mo <- toList arr
                    ]
                _ -> ""
              warnsStr = case KM.lookup "validation" o of
                Just (Aeson.Object vo) -> case KM.lookup "warnings" vo of
                  Just (Aeson.Array warr) ->
                    let ws = [ T.unpack t | Aeson.String t <- take 15 (toList warr) ]
                    in if null ws then "0 warnings" else intercalate "; " ws
                  _ -> ""
                _ -> ""
          in "Scenario: " ++ scDir ++ "\nMazes: " ++ mazesStr ++ "\nValidation: " ++ warnsStr
        _ -> "Scenario: " ++ scDir

  catEn <- compactDbCatalog scDir "enemies"
  catIt <- compactDbCatalog scDir "items"
  catSp <- compactDbCatalog scDir "spells"
  catJb <- compactDbCatalog scDir "jobs"
  catRc <- compactDbCatalog scDir "races"

  eEv <- getEventsData scDir
  let evCatalog = case eEv of
        Right (Aeson.Object eo) -> case KM.lookup "events" eo of
          Just (Aeson.Array arr) ->
            let ids = [ show eid ++ "(" ++ fromMaybe "?" (case KM.lookup "body" o of Just (Aeson.Object bo) -> lookupStr "kind" bo; _ -> Nothing) ++ ")"
                      | Aeson.Object o <- take 60 (toList arr)
                      , Just eid <- [lookupInt "id" o]
                      ]
            in "events=[" ++ intercalate ", " ids ++ "]"
          _ -> ""
        _ -> ""

  focusDetail <- case focusVal of
    Aeson.Object fo -> case lookupStr "kind" fo of
      Just "maze" -> case lookupStr "file" fo of
        Just mf -> do
          eM <- getEditableMaze scDir mf
          return $ case eM of
            Right (Aeson.Object mo) ->
              let compact = Aeson.object
                    [ "file"        .= KM.lookup "file" mo
                    , "z"           .= KM.lookup "z" mo
                    , "name"        .= KM.lookup "name" mo
                    , "origin"      .= KM.lookup "origin" mo
                    , "size"        .= KM.lookup "size" mo
                    , "lines"       .= KM.lookup "lines" mo
                    , "flagPatches" .= KM.lookup "flagPatches" mo
                    , "roomBattles" .= KM.lookup "roomBattles" mo
                    , "rooms"       .= KM.lookup "rooms" mo
                    , "encounters"  .= KM.lookup "encounters" mo
                    , "eventsOnFloor" .= KM.lookup "eventsOnFloor" mo
                    , "selectedCell"  .= KM.lookup "selectedCell" fo
                    ]
              in "Focused Maze:\n" ++ take 6000 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode compact))))
            _ -> ""
        Nothing -> return ""
      Just "events" -> return $ case eEv of
        Right v -> "Focused Events (truncated):\n" ++ take 5000 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v))))
        Left _  -> ""
      _ -> return ("Focused UI Context: " ++ take 2000 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode focusVal)))))
    _ -> return ""

  return $ unlines $ filter (not . null)
    [ ovSummary
    , "Master IDs:"
    , catEn, catIt, catSp, catJb, catRc, evCatalog
    , focusDetail
    ]

assistantSystemPrompt :: String -> String
assistantSystemPrompt ctxBlock = unlines
  [ "You are the built-in AI Scenario Authoring Assistant inside HIZARDRY Studio (a Wizardry-like dungeon RPG maker)."
  , "Respond in Japanese (matching the user's language) and ALWAYS output a single valid JSON object with this exact schema:"
  , "{"
  , "  \"reply\": \"Concise explanation of what you changed or answered in Japanese\","
  , "  \"operations\": [ /* 0 or more structured edit operations; empty [] if user only asked a question */ ]"
  , "}"
  , ""
  , "Supported operations:"
  , "1) patch_maze_floor: { \"op\": \"patch_maze_floor\", \"file\": \"mazes/b1f.json\", \"summary\": \"...\", \"patch\": { optional: name, theme, z, resize:{origin:[x,y],size:[w,h]}, setEdges:[{x,y,dir:\"N\"|\"E\"|\"S\"|\"W\",face:\"Wall\"|\"Door\"|\"SecretDoor\"|\"Passage\",oneWay?:bool}], setNotices:[{x,y,notices:[\"Up\"|\"Down\"|\"Dark\"|\"Stone\"]}], flagPatches, roomBattles, rooms, encounters } }"
  , "2) create_maze_floor: { \"op\": \"create_maze_floor\", \"file\": \"b3f.json\", \"z\": 2, \"nameEn\": \"B3F\", \"nameJp\": \"地下3階\", \"width\": 10, \"height\": 10, \"theme\": \"crypt_stone\" }"
  , "3) upsert_db_entity: { \"op\": \"upsert_db_entity\", \"category\": \"enemies\"|\"items\"|\"spells\"|\"jobs\"|\"races\", \"summary\": \"...\", \"entity\": { full entity object with \"id\" } }"
  , "4) delete_db_entity: { \"op\": \"delete_db_entity\", \"category\": \"enemies\"|\"items\"|\"spells\"|\"jobs\"|\"races\", \"id\": 99, \"summary\": \"...\" }"
  , "5) upsert_event: { \"op\": \"upsert_event\", \"id\": 10, \"summary\": \"...\", \"body\": { GameEvent object } }"
  , "6) delete_event: { \"op\": \"delete_event\", \"id\": 10, \"cleanHooks\": true, \"summary\": \"...\" }"
  , "7) set_event_hooks: { \"op\": \"set_event_hooks\", \"summary\": \"...\", \"hooks\": { optional: eventMap, eventMapDir, eventInspect, castleReturnEventId } }"
  , ""
  , "CRITICAL HIZARDRY RULES:"
  , "- Maze coordinates: (x, y) increases East (+x) and North (+y). Origin is usually [0,0] at bottom-left."
  , "- Room battles (玄室戦闘) ONLY trigger when stepping through a Door, SecretDoor, or OneWay wall. Always place roomBattles on the tile immediately inside a door."
  , "- In events.json: cancel branches MUST use {\"kind\":\"Escape\"} (NOT End). FormulaCheckParty evaluates as 0..100%, so deterministic flag conditions MUST be written like \"(evf.1 >= 1) * 100\"."
  , "- Always reference ONLY valid IDs from the Master IDs below (or create the new enemy/item/spell/event in an earlier operation in the same array)."
  , "- Never output markdown outside the JSON object."
  , ""
  , "=== CURRENT SCENARIO CONTEXT ==="
  , ctxBlock
  ]

runAiEditorChat
  :: FilePath
  -> Aeson.Value         -- ^ UI focus context
  -> [(String, String)]  -- ^ chat turns [(role, text)]
  -> Bool                -- ^ autoApply operations immediately
  -> IO (Either EditorError Aeson.Value)
runAiEditorChat scDir focusVal turns autoApply = do
  ctxBlock <- buildAssistantContext scDir focusVal
  let sysPrompt = assistantSystemPrompt ctxBlock
  eResp <- askAiJsonText sysPrompt turns 3072
  case eResp of
    Left errMsg ->
      return $ Right $ Aeson.object
        [ "aiEnabled"   .= False
        , "error"       .= errMsg
        , "reply"       .= errMsg
        , "operations"  .= ([] :: [Aeson.Value])
        , "applied"     .= False
        ]
    Right (usedCfg, rawText) -> do
      let (replyTxt, ops) = parseAiAssistantReply rawText
      if autoApply && not (null ops)
        then do
          eApp <- applyAiOperations scDir ops
          return $ case eApp of
            Left err -> Left err
            Right appVal -> Right $ Aeson.object
              [ "aiEnabled"   .= True
              , "provider"    .= acProvider usedCfg
              , "model"       .= acModel usedCfg
              , "reply"       .= replyTxt
              , "operations"  .= ops
              , "applied"     .= True
              , "applyResult" .= appVal
              ]
        else
          return $ Right $ Aeson.object
            [ "aiEnabled"  .= True
            , "provider"   .= acProvider usedCfg
            , "model"      .= acModel usedCfg
            , "reply"      .= replyTxt
            , "operations" .= ops
            , "applied"    .= False
            ]

-- ==========================================================================
-- Local Field Helpers
-- ==========================================================================

lookupStr :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe String
lookupStr k o = case KM.lookup k o of
  Just (Aeson.String t) -> Just (T.unpack t)
  _                     -> Nothing

lookupInt :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe Int
lookupInt k o = KM.lookup k o >>= AesonT.parseMaybe Aeson.parseJSON

lookupBool :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe Bool
lookupBool k o = case KM.lookup k o of
  Just (Aeson.Bool b) -> Just b
  _                   -> Nothing
