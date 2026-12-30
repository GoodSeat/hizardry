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
import Data.List (find, intercalate, nub)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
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
-- Pure Response Parser (Tolerant of common LLM JSON shapes)
-- ==========================================================================

parseAiAssistantReply :: String -> (String, [Aeson.Value])
parseAiAssistantReply raw =
  let candidate = extractJsonBlock raw
      bs        = TE.encodeUtf8 (T.pack candidate)
  in case (Aeson.eitherDecodeStrict bs :: Either String Aeson.Value) of
       Right (Aeson.Object o) ->
         let replyTxt = fromMaybe ""
               ( lookupStr "reply" o
                 `orElseM` lookupStr "message" o
                 `orElseM` lookupStr "explanation" o
               )
             ops =
               case ( KM.lookup "operations" o
                      `orElseM` KM.lookup "ops" o
                      `orElseM` KM.lookup "edits" o
                      `orElseM` KM.lookup "actions" o
                    ) of
                 Just (Aeson.Array arr) -> toList arr
                 _ ->
                   -- If the model returned a single operation object directly
                   if KM.member "op" o
                     then [Aeson.Object o]
                     else []
             finalReply = if null replyTxt
               then if null ops then raw else "編集操作案を生成しました。内容を確認して適用してください。"
               else replyTxt
         in (finalReply, ops)
       Right (Aeson.Array arr) ->
         let xs = toList arr
         in if not (null xs) && all isOpObj xs
              then ("編集操作案を生成しました。内容を確認して適用してください。", xs)
              else (raw, [])
       _ -> (raw, [])
  where
    orElseM (Just x) _ = Just x
    orElseM Nothing  y = y
    isOpObj (Aeson.Object o) = KM.member "op" o
    isOpObj _                = False

-- ==========================================================================
-- Safe Whitelisted Operation Executor (Routes Everything Through ScenarioEditor)
-- ==========================================================================

-- | Deep-merge two JSON objects (for nested maps like scenario.json formulas/options/shopItems).
deepMergeObjects :: KM.KeyMap Aeson.Value -> KM.KeyMap Aeson.Value -> KM.KeyMap Aeson.Value
deepMergeObjects base patch =
  foldl mergeOne base (KM.toList patch)
  where
    mergeOne acc (k, v) = case (KM.lookup k acc, v) of
      (Just (Aeson.Object oldO), Aeson.Object newO) ->
        KM.insert k (Aeson.Object (deepMergeObjects oldO newO)) acc
      _ ->
        KM.insert k v acc

matchEntityId :: Aeson.Value -> Aeson.Value -> Bool
matchEntityId targetId (Aeson.Object eo) = case KM.lookup "id" eo of
  Just curId -> normalizeId curId == normalizeId targetId
  Nothing    -> False
  where
    normalizeId (Aeson.String t) = T.unpack t
    normalizeId v                = T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v)))
matchEntityId _ _ = False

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

      "patch_scenario_meta" ->
        case KM.lookup "patch" o of
          Just (Aeson.Object patchObj) -> do
            eCur <- readScenarioJson scDir "scenario.json"
            case eCur of
              Left err -> return (formatOpResult opName "scenario.json" (Left err))
              Right (Aeson.Object curWrap) ->
                case KM.lookup "content" curWrap of
                  Just (Aeson.Object curMeta) -> do
                    let merged = Aeson.Object (deepMergeObjects curMeta patchObj)
                    res <- writeScenarioJson scDir "scenario.json" Nothing "ai" defSum merged
                    return (formatOpResult opName "scenario.json" res)
                  _ -> return (opFail opName "Existing scenario.json is not a JSON object")
              Right _ -> return (opFail opName "Unexpected scenario.json response")
          _ -> return (opFail opName "patch_scenario_meta requires object 'patch'")

      "patch_db_entity" ->
        case (lookupStr "category" o, KM.lookup "patch" o) of
          (Just cat, Just (Aeson.Object patchObj)) -> do
            eDb <- getDbCategory scDir cat
            case eDb of
              Left err -> return (formatOpResult opName (cat ++ ".json") (Left err))
              Right (Aeson.Object dbObj) ->
                case (lookupStr "file" dbObj, KM.lookup "entries" dbObj) of
                  (Just relFile, Just (Aeson.Array arr)) ->
                    let entries = toList arr
                        applyAll = fromMaybe False (lookupBool "all" o)
                        targetIds = case (KM.lookup "ids" o, KM.lookup "id" o) of
                          (Just (Aeson.Array idArr), _) -> toList idArr
                          (_, Just singleId)            -> [singleId]
                          _                             -> []
                        shouldPatch ent =
                          applyAll || any (`matchEntityId` ent) targetIds
                        matchedCount = length (filter shouldPatch entries)
                    in if matchedCount == 0
                         then return (opFail opName ("No matching entries found in " ++ relFile ++ " (specify id, ids, or all:true)"))
                         else do
                           let updated =
                                 [ case ent of
                                     Aeson.Object eo | shouldPatch ent ->
                                       Aeson.Object (deepMergeObjects eo patchObj)
                                     other -> other
                                 | ent <- entries
                                 ]
                           res <- writeScenarioJson scDir relFile Nothing "ai" defSum (Aeson.toJSON updated)
                           return (formatOpResult opName relFile res)
                  _ -> return (opFail opName ("Invalid DB structure for " ++ cat))
              Right _ -> return (opFail opName ("Invalid DB response for " ++ cat))
          _ -> return (opFail opName "patch_db_entity requires 'category' and object 'patch'")

      "upsert_db_entity" ->
        case (lookupStr "category" o, KM.lookup "entity" o) of
          (Just cat, Just ent@(Aeson.Object entObj)) -> do
            -- Smart merge: if an entity with the same id already exists, merge fields
            -- so partial AI updates never accidentally erase existing name/actions/etc.
            mergedEnt <- case KM.lookup "id" entObj of
              Nothing -> return ent
              Just eid -> do
                eDb <- getDbCategory scDir cat
                return $ case eDb of
                  Right (Aeson.Object dbObj) -> case KM.lookup "entries" dbObj of
                    Just (Aeson.Array arr) ->
                      case find (matchEntityId eid) (toList arr) of
                        Just (Aeson.Object prevObj) -> Aeson.Object (deepMergeObjects prevObj entObj)
                        _                           -> ent
                    _ -> ent
                  _ -> ent
            res <- upsertDbEntity scDir cat mergedEnt Nothing "ai" mSum
            return (formatOpResult opName (cat ++ ".json") res)
          _ -> return (opFail opName "upsert_db_entity requires 'category' and object 'entity'")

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

-- | Recursively collect enemy IDs referenced by StartBattle in events.json (likely bosses / fixed encounters).
collectEventBattleEnemyIds :: Aeson.Value -> Set.Set String
collectEventBattleEnemyIds = go
  where
    go (Aeson.Array arr) = Set.unions (map go (toList arr))
    go (Aeson.Object o) =
      let selfHit = case lookupStr "kind" o of
            Just "StartBattle" -> case KM.lookup "enemyId" o of
              Just (Aeson.String t) -> Set.singleton (T.unpack t)
              Just v                -> Set.singleton (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v))))
              Nothing               -> Set.empty
            _ -> Set.empty
          childHits = Set.unions [go v | (_, v) <- KM.toList o]
      in Set.union selfHit childHits
    go _ = Set.empty

compactDbCatalog :: FilePath -> String -> Set.Set String -> IO String
compactDbCatalog scDir cat eventBattleEnemyIds = do
  eDb <- getDbCategory scDir cat
  return $ case eDb of
    Left _ -> ""
    Right (Aeson.Object o) -> case KM.lookup "entries" o of
      Just (Aeson.Array arr) ->
        let lim = if cat == "enemies" then 200 else 100
            items = take lim (toList arr)
            fmt (Aeson.Object e) =
              let idStr = case KM.lookup "id" e of
                    Just (Aeson.String t) -> T.unpack t
                    Just v                -> T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v)))
                    Nothing               -> "?"
                  nmStr = case KM.lookup "name" e of
                    Just (Aeson.String t)  -> T.unpack t
                    Just (Aeson.Object no) -> fromMaybe (fromMaybe "" (lookupStr "en" no)) (lookupStr "jp" no)
                    _                      -> ""
                  extra = if cat == "enemies"
                    then
                      let lvS = "lv=" ++ show (fromMaybe 1 (lookupInt "lv" e))
                          frS = "fr=" ++ show (fromMaybe 0 (lookupInt "friendlyProb" e)) ++ "%"
                          attrs = case KM.lookup "attrLabels" e of
                            Just (Aeson.Array a) -> [T.unpack t | Aeson.String t <- toList a]
                            _                    -> []
                          attrS = if null attrs then "" else "," ++ intercalate "/" attrs
                          noRun = case lookupBool "enableRun" e of
                            Just False -> ",NO_RUN"
                            _          -> ""
                          evTag = if Set.member idStr eventBattleEnemyIds then ",BOSS/EVENT" else ""
                      in "(" ++ lvS ++ "," ++ frS ++ attrS ++ noRun ++ evTag ++ ")"
                    else ""
              in idStr ++ ":" ++ nmStr ++ extra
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

  -- Always include scenario.json settings (excluding bulky initialCharacters)
  eMeta <- readScenarioJson scDir "scenario.json"
  let metaSummary = case eMeta of
        Right (Aeson.Object wrap) -> case KM.lookup "content" wrap of
          Just (Aeson.Object mo) ->
            let slim = KM.delete "initialCharacters" mo
            in "scenario.json (core): " ++ take 2500 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode (Aeson.Object slim)))))
          _ -> ""
        _ -> ""

  eEv <- getEventsData scDir
  let eventBattleIds = case eEv of
        Right v -> collectEventBattleEnemyIds v
        Left _  -> Set.empty

  catEn <- compactDbCatalog scDir "enemies" eventBattleIds
  catIt <- compactDbCatalog scDir "items"   Set.empty
  catSp <- compactDbCatalog scDir "spells"  Set.empty
  catJb <- compactDbCatalog scDir "jobs"    Set.empty
  catRc <- compactDbCatalog scDir "races"   Set.empty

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
                    [ "file"          .= KM.lookup "file" mo
                    , "z"             .= KM.lookup "z" mo
                    , "name"          .= KM.lookup "name" mo
                    , "origin"        .= KM.lookup "origin" mo
                    , "size"          .= KM.lookup "size" mo
                    , "lines"         .= KM.lookup "lines" mo
                    , "flagPatches"   .= KM.lookup "flagPatches" mo
                    , "roomBattles"   .= KM.lookup "roomBattles" mo
                    , "rooms"         .= KM.lookup "rooms" mo
                    , "encounters"    .= KM.lookup "encounters" mo
                    , "eventsOnFloor" .= KM.lookup "eventsOnFloor" mo
                    , "selectedCell"  .= KM.lookup "selectedCell" fo
                    ]
              in "Focused Maze:\n" ++ take 6000 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode compact))))
            _ -> ""
        Nothing -> return ""
      Just "db" -> case lookupStr "category" fo of
        Just cat -> do
          eDb <- getDbCategory scDir cat
          return $ case eDb of
            Right (Aeson.Object dbObj) -> case KM.lookup "entries" dbObj of
              Just (Aeson.Array arr) ->
                let entries = toList arr
                    selBlock = case KM.lookup "selectedId" fo of
                      Just sid | sid /= Aeson.Null ->
                        case find (matchEntityId sid) entries of
                          Just ent -> "Currently Selected Entity:\n" ++ T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode ent))) ++ "\n"
                          Nothing  -> ""
                      _ -> ""
                    sampleBlock = "Focused DB (" ++ cat ++ ", up to 20 entries):\n"
                      ++ take 4500 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode (take 20 entries)))))
                in selBlock ++ sampleBlock
              _ -> ""
            _ -> ""
        Nothing -> return ""
      Just "events" -> return $ case eEv of
        Right v -> "Focused Events (truncated):\n" ++ take 5000 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v))))
        Left _  -> ""
      _ -> return ("Focused UI Context: " ++ take 2000 (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode focusVal)))))
    _ -> return ""

  return $ unlines $ filter (not . null)
    [ ovSummary
    , metaSummary
    , "Master IDs:"
    , catEn, catIt, catSp, catJb, catRc, evCatalog
    , focusDetail
    ]

assistantSystemPrompt :: String -> String
assistantSystemPrompt ctxBlock = unlines
  [ "You are the built-in AI Scenario Authoring Assistant inside HIZARDRY Studio (a Wizardry-like dungeon RPG maker)."
  , "Respond in Japanese (matching the user's language) and ALWAYS output a single valid JSON object with EXACTLY these two top-level keys:"
  , "{"
  , "  \"reply\": \"Concise explanation in Japanese of what you changed or proposed\","
  , "  \"operations\": [ /* 1 or more structured edit operations whenever the user asks to change/create/adjust anything! Empty [] ONLY for pure Q&A. */ ]"
  , "}"
  , ""
  , "CRITICAL: Do NOT put proposed JSON changes only inside the \"reply\" text! To actually modify the scenario, you MUST put structured operation objects inside the \"operations\" array!"
  , ""
  , "Supported operations (exact \"op\" names):"
  , "1) patch_scenario_meta: { \"op\": \"patch_scenario_meta\", \"summary\": \"...\", \"patch\": { optional: formulas:{changeAlignmentProb:\"20\", ...}, options:{...}, capabilities:{...}, shopItems:{...} } }"
  , "2) patch_db_entity (PREFERRED for modifying existing enemies/items/spells/jobs/races!):"
  , "   { \"op\": \"patch_db_entity\", \"category\": \"enemies\"|\"items\"|\"spells\"|\"jobs\"|\"races\", \"id\": 1 (OR \"ids\": [1,2] OR \"all\": true), \"summary\": \"...\", \"patch\": { fields to merge, e.g. {\"friendlyProb\": 25} } }"
  , "3) upsert_db_entity (for creating a brand-new entity or full replacement):"
  , "   { \"op\": \"upsert_db_entity\", \"category\": \"enemies\"|\"items\"|\"spells\"|\"jobs\"|\"races\", \"summary\": \"...\", \"entity\": { full entity object with \"id\" } }"
  , "4) delete_db_entity: { \"op\": \"delete_db_entity\", \"category\": \"enemies\"|..., \"id\": 99, \"summary\": \"...\" }"
  , "5) patch_maze_floor: { \"op\": \"patch_maze_floor\", \"file\": \"mazes/b1f.json\", \"summary\": \"...\", \"patch\": { optional: name, theme, z, resize:{origin:[x,y],size:[w,h]}, setEdges:[{x,y,dir:\"N\"|\"E\"|\"S\"|\"W\",face:\"Wall\"|\"Door\"|\"SecretDoor\"|\"Passage\",oneWay?:bool}], setNotices:[{x,y,notices:[\"Up\"|\"Down\"|\"Dark\"|\"Stone\"]}], flagPatches, roomBattles, rooms, encounters } }"
  , "6) create_maze_floor: { \"op\": \"create_maze_floor\", \"file\": \"b3f.json\", \"z\": 2, \"nameEn\": \"B3F\", \"nameJp\": \"地下3階\", \"width\": 10, \"height\": 10, \"theme\": \"crypt_stone\" }"
  , "7) upsert_event: { \"op\": \"upsert_event\", \"id\": 10, \"summary\": \"...\", \"body\": { GameEvent object } }"
  , "8) delete_event: { \"op\": \"delete_event\", \"id\": 10, \"cleanHooks\": true, \"summary\": \"...\" }"
  , "9) set_event_hooks: { \"op\": \"set_event_hooks\", \"summary\": \"...\", \"hooks\": { optional: eventMap, eventMapDir, eventInspect, castleReturnEventId } }"
  , ""
  , "KEY HIZARDRY & CLASSIC WIZARDRY GAME-DESIGN RULES (MUST FOLLOW):"
  , "- NEVER lazily apply a uniform value with `all: true` when the user asks to tune enemies/items/etc. thoughtfully (\"良い感じに\", \"バランスよく\", etc.)! Instead, emit multiple `patch_db_entity` operations grouped by archetype using `ids: [...]` or per-enemy `id`, and briefly explain your rationale in `reply`."
  , "- Friendly enemy encounter probability (`friendlyProb`: 0..100 on each enemy in `enemies.json`), following classic Wizardry ecology:"
  , "  * Bosses, guardians, fixed event encounters (`BOSS/EVENT` or `NO_RUN` tags, or boss escorts) MUST ALWAYS stay `friendlyProb: 0`!"
  , "  * Mindless/hostile creatures (undead, slime, demon, construct, golem, spirit, insect, trap) should stay `0%` (do NOT make undead or slimes friendly unless explicitly requested)."
  , "  * Intelligent humanoids, mercenaries, adventurers, knights, priests, mages, thieves, ninjas, elves, dwarves, or neutral beasts/tribes (e.g. kobolds, orcs, bandits, neutral humanoids) should receive varied, lore-appropriate probabilities (e.g., 15%–35% for humanoids/adventurers, 5%–15% for goblins/orcs/animals), with higher-tier / prouder foes lower than low-tier wanderers."
  , "  * If ALL enemies in a tiny scenario are undead/slime/bosses and none fit friendly encounters, either keep bosses/undead at 0% and explain why, or only assign low values to non-boss humanoid-like foes while keeping bosses strictly 0%."
  , "- Alignment change probability when fighting/leaving friendly enemies: `formulas.changeAlignmentProb` (formula string like \"15\") in `scenario.json` via `patch_scenario_meta`."
  , "- Maze coordinates: (x, y) increases East (+x) and North (+y). Room battles ONLY trigger through Door / SecretDoor / OneWay faces."
  , "- Events: cancel branches MUST use {\"kind\":\"Escape\"} (NOT End). Deterministic flag checks in FormulaCheckParty MUST be like \"(evf.1 >= 1) * 100\"."
  , "- Output ONLY raw valid JSON (no markdown commentary outside the JSON object)."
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
  eResp <- askAiJsonText sysPrompt turns 4096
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
