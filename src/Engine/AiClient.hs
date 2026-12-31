{-# LANGUAGE OverloadedStrings #-}
module Engine.AiClient
  ( AiConfig (..)
  , defaultAiConfig
  , loadAiConfig
  , parseAiConfigJson
  , resolveApiKey
  , isAiEnabled
  , formatSystemPrompt
  , geminiThinkingCandidates
  , extractJsonBlock
  , normalizeAiReply
  , askAiNpc
  , askAiNpcWithConfig
  , askAiJsonText
  , listAvailableModels
  ) where

import PreludeL
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:?), (.!=), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.CaseInsensitive as CI
import Data.Char (isSpace, toLower, toUpper)
import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as Status
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)

import Data.PlayEvent (AiNpcRequest (..), AiNpcResponse (..), emptyAiFallbackResponse)

-- ==========================================================================
-- Configuration (ai_config.json + Environment Overrides)
-- ==========================================================================

data AiConfig = AiConfig
  { acEnabled         :: !(Maybe Bool) -- ^ Nothing = auto-enable when API key is present
  , acProvider        :: !String       -- ^ "gemini" | "openai" | "anthropic" | "openrouter" | "ollama" | "lmstudio"
  , acEndpoint        :: !String       -- ^ API endpoint URL
  , acModel           :: !String       -- ^ Primary model name
  , acFallbackModels  :: ![String]     -- ^ Optional backup model names tried on 503/404
  , acApiKey          :: !String       -- ^ Optional literal API key
  , acApiKeyEnv       :: !String       -- ^ Environment variable name holding API key
  , acTimeoutMs       :: !Int          -- ^ HTTP timeout in milliseconds
  , acTemperature     :: !Double       -- ^ Sampling temperature
  , acReasoningEffort :: !String       -- ^ "none" | "low" | "" (Gemini thinkingBudget=0 when "none")
  , acMaxTokens       :: !Int          -- ^ Max output tokens (used by Anthropic)
  , acExtraHeaders    :: ![(String, String)]
  } deriving (Show, Eq)

defaultAiConfig :: AiConfig
defaultAiConfig = AiConfig
  { acEnabled         = Nothing
  , acProvider        = "gemini"
  , acEndpoint        = "https://generativelanguage.googleapis.com/v1beta/openai/chat/completions"
  , acModel           = "gemini-3.5-flash-lite"
  , acFallbackModels  = []
  , acApiKey          = ""
  , acApiKeyEnv       = "GEMINI_API_KEY"
  , acTimeoutMs       = 15000
  , acTemperature     = 0.7
  , acReasoningEffort = "none"
  , acMaxTokens       = 512
  , acExtraHeaders    = []
  }

defaultConfigPath :: FilePath
defaultConfigPath = "ai_config.json"

parseAiConfigJson :: BS.ByteString -> Either String AiConfig
parseAiConfigJson rawBs =
  let bs = if BS.pack [0xEF, 0xBB, 0xBF] `BS.isPrefixOf` rawBs
             then BS.drop 3 rawBs
             else rawBs
  in case Aeson.eitherDecodeStrict' bs of
       Left err  -> Left err
       Right val -> AesonT.parseEither parser val
  where
    parser = Aeson.withObject "AiConfig" $ \o -> do
      en   <- o .:? "enabled"
      prov <- o .:? "provider"        .!= acProvider defaultAiConfig
      endp <- o .:? "endpoint"        .!= acEndpoint defaultAiConfig
      mdl  <- o .:? "model"           .!= acModel defaultAiConfig
      fbm  <- o .:? "fallbackModels"  .!= []
      key  <- o .:? "apiKey"          .!= ""
      kenv <- o .:? "apiKeyEnv"       .!= acApiKeyEnv defaultAiConfig
      tmo  <- o .:? "timeoutMs"       .!= acTimeoutMs defaultAiConfig
      tmp  <- o .:? "temperature"     .!= acTemperature defaultAiConfig
      reff <- o .:? "reasoningEffort" .!= acReasoningEffort defaultAiConfig
      mtok <- o .:? "maxTokens"       .!= acMaxTokens defaultAiConfig
      hdrs <- o .:? "extraHeaders"    >>= maybe (pure []) parseHeaders
      pure AiConfig
        { acEnabled         = en
        , acProvider        = prov
        , acEndpoint        = endp
        , acModel           = mdl
        , acFallbackModels  = fbm
        , acApiKey          = key
        , acApiKeyEnv       = kenv
        , acTimeoutMs       = tmo
        , acTemperature     = tmp
        , acReasoningEffort = reff
        , acMaxTokens       = mtok
        , acExtraHeaders    = hdrs
        }
    parseHeaders = Aeson.withObject "extraHeaders" $ \km ->
      pure [ (Key.toString k, T.unpack v) | (k, Aeson.String v) <- KM.toList km ]

loadAiConfig :: IO AiConfig
loadAiConfig = loadAiConfigFrom defaultConfigPath

loadAiConfigFrom :: FilePath -> IO AiConfig
loadAiConfigFrom fp = do
  ex <- doesFileExist fp
  cfg0 <- if not ex
    then return defaultAiConfig
    else do
      eBs <- try (BS.readFile fp) :: IO (Either SomeException BS.ByteString)
      return $ case eBs of
        Left _ -> defaultAiConfig { acEnabled = Just False }
        Right bs -> case parseAiConfigJson bs of
          Right c -> c
          Left  _ -> defaultAiConfig { acEnabled = Just False }
  mEndp <- lookupEnv "HIZARDRY_AI_ENDPOINT"
  mMdl  <- lookupEnv "HIZARDRY_AI_MODEL"
  return cfg0
    { acEndpoint = maybe (acEndpoint cfg0) id (nonEmpty mEndp)
    , acModel    = maybe (acModel cfg0)    id (nonEmpty mMdl)
    }
  where
    nonEmpty (Just s) | not (null (trim s)) = Just (trim s)
    nonEmpty _                              = Nothing

resolveApiKey :: AiConfig -> IO String
resolveApiKey cfg
  | not (null (trim (acApiKey cfg))) = return (trim (acApiKey cfg))
  | not (null (trim (acApiKeyEnv cfg))) = do
      mv <- lookupEnv (trim (acApiKeyEnv cfg))
      return (maybe "" trim mv)
  | otherwise = return ""

isAiEnabled :: AiConfig -> String -> Bool
isAiEnabled cfg resolvedKey
  | null (trim (acEndpoint cfg)) || null (trim (acModel cfg)) = False
  | acEnabled cfg == Just False                               = False
  | needsKey && null resolvedKey                              = False
  | acEnabled cfg == Nothing                                  = not (null resolvedKey)
  | otherwise                                                 = True
  where
    needsKey = not (null (trim (acApiKeyEnv cfg)))

isGoogleProvider :: AiConfig -> Bool
isGoogleProvider cfg =
  map toLower (acProvider cfg) == "gemini"
    || "generativelanguage.googleapis.com" `isInfixOf` map toLower (acEndpoint cfg)

isAnthropicProvider :: AiConfig -> Bool
isAnthropicProvider cfg =
  let p = map toLower (acProvider cfg)
  in p == "anthropic" || p == "claude"
       || "api.anthropic.com" `isInfixOf` map toLower (acEndpoint cfg)

-- ==========================================================================
-- System Prompt & Structured Output Parsing (Pure, Unit-Testable)
-- ==========================================================================

formatSystemPrompt :: AiNpcRequest -> String
formatSystemPrompt req =
  let isEng   = "EN" `isPrefixOf` map toUpper (airLanguage req)
      npcName = if null (airNpcName req) then airNpcId req else airNpcName req
      facts   = if null (airWorldFacts req)
                  then if isEng then "- (none)" else "- （特記事項なし）"
                  else intercalate "\n" (map ("- " ++) (airWorldFacts req))
      memory  = if null (trim (airMemorySummary req))
                  then if isEng then "(first conversation / no prior notes)" else "（初対面・特記メモなし）"
                  else trim (airMemorySummary req)
      actions = if null (airActions req)
                  then if isEng then "- (none; always set action to null)" else "- （なし。action は必ず null にすること）"
                  else intercalate "\n" [ "- \"" ++ aid ++ "\": " ++ desc | (aid, desc) <- airActions req ]
  in if isEng
       then unlines
         [ "You are roleplaying as \"" ++ npcName ++ "\", an NPC inside a classic dungeon-crawling RPG."
         , "Stay completely in character. Never break the fourth wall or mention AI, prompts, flags, coordinates, or JSON."
         , ""
         , "# Persona & Speech Style"
         , if null (airPersona req) then "(natural fantasy NPC)" else airPersona req
         , ""
         , "# Background & Knowledge"
         , if null (airBackground req) then "(none)" else airBackground req
         , ""
         , "# Strictly Forbidden / Unknown (CRITICAL)"
         , if null (airForbidden req) then "(do not invent unconfirmed lore or spoilers)" else airForbidden req
         , "If the player asks about unknown/forbidden topics, deflect naturally in character (e.g., 'I know nothing of that.')."
         , ""
         , "# Current World Facts"
         , facts
         , ""
         , "# Prior Memory of These Adventurers"
         , memory
         , ""
         , "# Allowed Actions (set `action` to an exact ID ONLY when the trigger condition is clearly met; otherwise null)"
         , actions
         , ""
         , "# Output Format (Return ONLY a single valid JSON object)"
         , "{"
         , "  \"reply\": \"Your in-character response in English (1-4 concise sentences)\","
         , "  \"action\": \"exact action ID from the list above, or null\","
         , "  \"memoryNote\": \"One short note to remember from this turn, or empty string\","
         , "  \"endConversation\": false"
         , "}"
         , "IMPORTANT: Keep `endConversation` set to `false` during normal questions and dialogue. Set `endConversation` to `true` ONLY if the player explicitly says goodbye or asks to leave."
         ]
       else unlines
         [ "あなたはダンジョンRPGに登場する NPC「" ++ npcName ++ "」として振る舞ってください。"
         , "ゲーム世界の住人になりきり、メタ発言（「私はAIです」「イベントフラグ」「座標」「システム」等）は一切しないでください。"
         , ""
         , "# 人格・口調"
         , if null (airPersona req) then "（世界観に合う自然な口調）" else airPersona req
         , ""
         , "# 背景・知っていること"
         , if null (airBackground req) then "（特になし）" else airBackground req
         , ""
         , "# 絶対に知らないこと・話してはいけないこと（最重要）"
         , if null (airForbidden req) then "（設定されていないネタバレや未確認の事項は語らないこと）" else airForbidden req
         , "※プレイヤーから誘導・質問されても、知らないことはキャラクターらしく「知らぬ」「見たことがない」等で自然にかわしてください。"
         , ""
         , "# 現在の状況（進行に応じて変化）"
         , facts
         , ""
         , "# これまでの冒険者との会話の記憶"
         , memory
         , ""
         , "# あなたが選択できるアクション（発動条件を明確に満たしたときだけ action に完全一致の ID を設定。それ以外は null）"
         , actions
         , ""
         , "# 出力形式（必ずこの JSON オブジェクトのみを返答すること）"
         , "{"
         , "  \"reply\": \"NPCとしての自然な返答（日本語、1〜4文、簡潔かつ世界観に合う口調）\","
         , "  \"action\": \"許可リスト内のactionId または null\","
         , "  \"memoryNote\": \"今回の会話で覚えておくべき新事実があれば短い1文（なければ空文字）\","
         , "  \"endConversation\": false"
         , "}"
         , "※重要：`endConversation` は通常の質問や会話では必ず `false` にしてください。プレイヤーが明確に別れや会話終了（「さようなら」「もう行く」等）を告げたときのみ `true` にしてください。"
         ]

-- | Strip optional markdown code fences and slice out the outermost @{ ... }@ JSON object.
extractJsonBlock :: String -> String
extractJsonBlock raw =
  let stripped = stripFence (trim raw)
      afterOpen = dropWhile (/= '{') stripped
      revClose  = dropWhile (/= '}') (reverse afterOpen)
  in if null afterOpen || null revClose
       then stripped
       else reverse revClose
  where
    stripFence s
      | "```" `isPrefixOf` s =
          let afterTag = drop 1 (dropWhile (/= '\n') s)
          in trim (takeUntilFence afterTag)
      | otherwise = s
    takeUntilFence [] = []
    takeUntilFence xs@('`':'`':'`':_) = []
    takeUntilFence (c:cs) = c : takeUntilFence cs

-- | Parse LLM output into a validated 'AiNpcResponse' enforcing the whitelisted action IDs.
normalizeAiReply :: String -> Set.Set String -> AiNpcResponse
normalizeAiReply rawContent allowedIds =
  let candidate = extractJsonBlock rawContent
      bs        = TE.encodeUtf8 (T.pack candidate)
  in case Aeson.decodeStrict' bs >>= AesonT.parseMaybe parseReplyObj of
       Just resp | not (null (aipReply resp)) || aipAction resp /= Nothing -> resp
       _ ->
         let plain = trim rawContent
         in if null plain
              then emptyAiFallbackResponse
              else AiNpcResponse (take 600 plain) Nothing "" False False
  where
    parseReplyObj = Aeson.withObject "AiReply" $ \o -> do
      rep  <- trim <$> (o .:? "reply"           .!= "")
      mAct <- o .:? "action"
      let cleanAct = case mAct :: Maybe String of
            Just s ->
              let s' = trim s
              in if null s' || s' == "null" || not (Set.member s' allowedIds)
                   then Nothing
                   else Just s'
            Nothing -> Nothing
      note <- trim <$> (o .:? "memoryNote"      .!= "")
      endC <- o .:? "endConversation" .!= False
      pure AiNpcResponse
        { aipReply           = rep
        , aipAction          = cleanAct
        , aipMemoryNote      = note
        , aipEndConversation = endC
        , aipFallback        = False
        }

-- ==========================================================================
-- Native Haskell HTTPS/TLS Client (Gemini / Anthropic / OpenAI-Compatible)
-- ==========================================================================

data ChatMsg = ChatMsg !String !String -- role ("system"|"user"|"assistant"), content

buildMessages :: AiNpcRequest -> [ChatMsg]
buildMessages req =
  [ ChatMsg "system" (formatSystemPrompt req) ]
  ++ concat
       [ [ ChatMsg "user" p | not (null (trim p)) ]
         ++ [ ChatMsg "assistant" n | not (null (trim n)) ]
       | (p, n) <- airRecentTurns req
       ]
  ++ [ ChatMsg "user" (airPlayerText req) ]

askAiNpc :: AiNpcRequest -> IO AiNpcResponse
askAiNpc req = do
  cfg <- loadAiConfig
  askAiNpcWithConfig cfg req

askAiNpcWithConfig :: AiConfig -> AiNpcRequest -> IO AiNpcResponse
askAiNpcWithConfig cfg req = do
  apiKey <- resolveApiKey cfg
  if not (isAiEnabled cfg apiKey)
    then return emptyAiFallbackResponse
    else do
      eRes <- try (runModels cfg apiKey) :: IO (Either SomeException AiNpcResponse)
      return $ case eRes of
        Right r -> r
        Left  _ -> emptyAiFallbackResponse
  where
    msgs       = buildMessages req
    allowedIds = Set.fromList (map fst (airActions req))
    models     = acModel cfg : filter (not . null . trim) (acFallbackModels cfg)

    runModels _ key = do
      mgr <- TLS.getGlobalManager
      goModels mgr key models

    goModels _ _ [] = return emptyAiFallbackResponse
    goModels mgr key (mdl:rest) = do
      let subCfg     = cfg { acModel = mdl }
          allowRetry = null rest -- fail over immediately on 503/429 when backup models exist
      eRes <- try (askSingleModel mgr allowRetry subCfg key msgs allowedIds)
                :: IO (Either SomeException (Maybe AiNpcResponse))
      case eRes of
        Right (Just r) | not (aipFallback r) -> return r
        _                                    -> goModels mgr key rest

sendJsonPost :: HTTP.Manager
             -> Int
             -> String
             -> [(BS.ByteString, BS.ByteString)]
             -> Aeson.Value
             -> IO (Int, BS.ByteString)
sendJsonPost mgr timeoutMs url hdrs bodyVal = do
  req0 <- HTTP.parseRequest url
  let hdrList = (CI.mk "Content-Type", "application/json")
                : [ (CI.mk k, v) | (k, v) <- hdrs ]
      req1 = req0
        { HTTP.method          = "POST"
        , HTTP.requestHeaders  = hdrList
        , HTTP.requestBody     = HTTP.RequestBodyLBS (Aeson.encode bodyVal)
        , HTTP.responseTimeout = HTTP.responseTimeoutMicro (max 1000 timeoutMs * 1000)
        }
  resp <- HTTP.httpLbs req1 mgr
  let code = Status.statusCode (HTTP.responseStatus resp)
      body = LBS.toStrict (HTTP.responseBody resp)
  return (code, body)

postWithRetry :: Bool -> IO (Int, BS.ByteString) -> IO (Int, BS.ByteString)
postWithRetry allowRetry act = do
  res@(code, _) <- act
  if allowRetry && (code == 503 || code == 429)
    then threadDelay 400000 >> act
    else return res

askSingleModel :: HTTP.Manager
               -> Bool
               -> AiConfig
               -> String
               -> [ChatMsg]
               -> Set.Set String
               -> IO (Maybe AiNpcResponse)
askSingleModel mgr allowRetry cfg apiKey msgs allowedIds = do
  eTxt <- askSingleModelRaw mgr allowRetry cfg apiKey msgs
  return $ case eTxt of
    Left _    -> Nothing
    Right txt -> Just (normalizeAiReply txt allowedIds)

-- | Generic JSON-mode LLM completion reusing the exact same multi-provider
--   routing (Gemini native, Anthropic native, OpenAI-compatible/Ollama) and
--   model fallback list from @ai_config.json@.
askAiJsonText
  :: String              -- ^ system prompt
  -> [(String, String)]  -- ^ conversation history: (role "user"|"assistant", content)
  -> Int                 -- ^ minimum maxTokens (e.g. 2048 for structured JSON)
  -> IO (Either String (AiConfig, String))
askAiJsonText sysPrompt turns minTokens = do
  cfg    <- loadAiConfig
  apiKey <- resolveApiKey cfg
  if not (isAiEnabled cfg apiKey)
    then return $ Left "AI プロバイダが未設定です。ai_config.json または環境変数（GEMINI_API_KEY 等）を設定してください。"
    else do
      let cfg2 = cfg
            { acMaxTokens = max minTokens (acMaxTokens cfg)
            , acTimeoutMs = max 30000 (acTimeoutMs cfg)
            }
          msgs = ChatMsg "system" sysPrompt
                 : [ ChatMsg (if r == "assistant" then "assistant" else "user") c
                   | (r, c) <- turns
                   , not (null (trim c))
                   ]
          models = acModel cfg2 : filter (not . null . trim) (acFallbackModels cfg2)
      mgr <- TLS.getGlobalManager
      goModels mgr apiKey cfg2 models "No models configured."
  where
    goModels _ _ _ [] lastErr = return (Left lastErr)
    goModels mgr key baseCfg (mdl:rest) _ = do
      let subCfg     = baseCfg { acModel = mdl }
          allowRetry = null rest
      eRes <- try (askSingleModelRaw mgr allowRetry subCfg key msgs)
                :: IO (Either SomeException (Either String String))
      case eRes of
        Right (Right txt) | not (null (trim txt)) -> return (Right (subCfg, txt))
        Right (Right _)   -> goModels mgr key baseCfg rest ("Empty response from model " ++ mdl)
        Right (Left err)  -> goModels mgr key baseCfg rest err
        Left ex           -> goModels mgr key baseCfg rest (show ex)
      where
        msgs = ChatMsg "system" sysPrompt
               : [ ChatMsg (if r == "assistant" then "assistant" else "user") c
                 | (r, c) <- turns
                 , not (null (trim c))
                 ]

askSingleModelRaw :: HTTP.Manager
                  -> Bool
                  -> AiConfig
                  -> String
                  -> [ChatMsg]
                  -> IO (Either String String)
askSingleModelRaw mgr allowRetry cfg apiKey msgs
  | isGoogleProvider cfg    = askGeminiRaw mgr allowRetry cfg apiKey msgs
  | isAnthropicProvider cfg = askAnthropicRaw mgr allowRetry cfg apiKey msgs
  | otherwise               = askOpenAiCompatRaw mgr allowRetry cfg apiKey msgs

-- | Ordered list of Gemini @thinkingConfig@ payloads to try for a given model and
--   @reasoningEffort@. Gemini 3.x models require @thinkingLevel@ (rejecting
--   @thinkingBudget: 0@ with HTTP 400 and falling back to slow default thinking),
--   while Gemini 2.5 models use @thinkingBudget: 0@.
geminiThinkingCandidates :: String -> String -> [Maybe Aeson.Value]
geminiThinkingCandidates modelName effortRaw =
  let lm  = map toLower (trim modelName)
      eff = map toLower (trim effortRaw)
      lvl s = Just (Aeson.object ["thinkingLevel" .= (T.pack s)])
      bud n = Just (Aeson.object ["thinkingBudget" .= (n :: Int)])
      isG2  = "gemini-2" `isPrefixOf` lm
  in case eff of
       "none" ->
         if isG2
           then [bud 0, lvl "minimal", Nothing]
           else [lvl "minimal", bud 0, Nothing]
       "minimal" ->
         [lvl "minimal", bud 0, Nothing]
       "low" ->
         if isG2
           then [bud 512, lvl "low", Nothing]
           else [lvl "low", Nothing]
       _ ->
         [Nothing]

-- Route 1: Google Gemini Native generateContent (handles both AIza* and AQ.* keys!)
askGeminiRaw :: HTTP.Manager -> Bool -> AiConfig -> String -> [ChatMsg] -> IO (Either String String)
askGeminiRaw mgr allowRetry cfg apiKey msgs = do
  let modelClean = stripModelsPrefix (trim (acModel cfg))
      url        = "https://generativelanguage.googleapis.com/v1beta/models/" ++ modelClean ++ ":generateContent"
      hdrs       = [ ("x-goog-api-key", BS8.pack apiKey) ]
      sysParts   = [ Aeson.object ["text" .= T.pack c] | ChatMsg "system" c <- msgs ]
      contents   = [ Aeson.object
                       [ "role"  .= T.pack (if r == "assistant" then "model" else "user")
                       , "parts" .= [ Aeson.object ["text" .= T.pack c] ]
                       ]
                   | ChatMsg r c <- msgs, r /= "system"
                   ]
      mkBody mThink =
        let genCfg =
              [ "temperature"      .= acTemperature cfg
              , "maxOutputTokens"  .= max 64 (acMaxTokens cfg)
              , "responseMimeType" .= ("application/json" :: T.Text)
              ] ++ [ "thinkingConfig" .= tc | Just tc <- [mThink] ]
        in Aeson.object $
             [ "contents"         .= contents
             , "generationConfig" .= Aeson.object genCfg
             ] ++ [ "systemInstruction" .= Aeson.object ["parts" .= sysParts]
                  | not (null sysParts)
                  ]
      tryCands [] = return (0, BS.empty)
      tryCands [tc] = postWithRetry allowRetry (sendJsonPost mgr (acTimeoutMs cfg) url hdrs (mkBody tc))
      tryCands (tc:rest) = do
        res@(code, _) <- postWithRetry allowRetry (sendJsonPost mgr (acTimeoutMs cfg) url hdrs (mkBody tc))
        if code == 400 then tryCands rest else return res
  (code, body) <- tryCands (geminiThinkingCandidates modelClean (acReasoningEffort cfg))
  if code < 200 || code >= 300
    then return $ Left ("Gemini HTTP " ++ show code ++ ": " ++ take 240 (BS8.unpack body))
    else return $ Right (extractGeminiText body)
  where
    stripModelsPrefix s = fromMaybe s (stripPrefix' "models/" s)
    extractGeminiText bs = fromMaybe "" $ do
      val <- Aeson.decodeStrict' bs
      AesonT.parseMaybe parseCand val
    parseCand = Aeson.withObject "GeminiResp" $ \o -> do
      cands <- o .:? "candidates" .!= ([] :: [Aeson.Value])
      case cands of
        (c0:_) -> Aeson.withObject "Cand" (\co -> do
          cnt <- co .: "content"
          Aeson.withObject "Content" (\cno -> do
            ps <- cno .:? "parts" .!= ([] :: [Aeson.Value])
            txts <- mapM (Aeson.withObject "Part" (\po -> po .:? "text" .!= ("" :: T.Text))) ps
            pure (T.unpack (T.concat txts))) cnt) c0
        [] -> pure ""

-- Route 2: Anthropic Claude Native /v1/messages
askAnthropicRaw :: HTTP.Manager -> Bool -> AiConfig -> String -> [ChatMsg] -> IO (Either String String)
askAnthropicRaw mgr allowRetry cfg apiKey msgs = do
  let url = if null (trim (acEndpoint cfg))
              then "https://api.anthropic.com/v1/messages"
              else trim (acEndpoint cfg)
      hdrs = [ ("x-api-key", BS8.pack apiKey)
             , ("anthropic-version", "2023-06-01")
             ]
      sysTxt = intercalate "\n\n" [ c | ChatMsg "system" c <- msgs ]
      convo  = [ Aeson.object
                   [ "role"    .= T.pack (if r == "assistant" then "assistant" else "user")
                   , "content" .= T.pack c
                   ]
               | ChatMsg r c <- msgs, r /= "system"
               ]
      bodyVal = Aeson.object
        [ "model"       .= T.pack (acModel cfg)
        , "max_tokens"  .= max 64 (acMaxTokens cfg)
        , "temperature" .= acTemperature cfg
        , "system"      .= T.pack sysTxt
        , "messages"    .= convo
        ]
  (code, body) <- postWithRetry allowRetry (sendJsonPost mgr (acTimeoutMs cfg) url hdrs bodyVal)
  if code < 200 || code >= 300
    then return $ Left ("Anthropic HTTP " ++ show code ++ ": " ++ take 240 (BS8.unpack body))
    else return $ Right (extractAnthropicText body)
  where
    extractAnthropicText bs = fromMaybe "" $ do
      val <- Aeson.decodeStrict' bs
      AesonT.parseMaybe parseAnth val
    parseAnth = Aeson.withObject "AnthResp" $ \o -> do
      blocks <- o .:? "content" .!= ([] :: [Aeson.Value])
      txts <- mapM (Aeson.withObject "Block" (\bo -> bo .:? "text" .!= ("" :: T.Text))) blocks
      pure (T.unpack (T.concat txts))

-- Route 3: OpenAI-Compatible /v1/chat/completions
askOpenAiCompatRaw :: HTTP.Manager -> Bool -> AiConfig -> String -> [ChatMsg] -> IO (Either String String)
askOpenAiCompatRaw mgr allowRetry cfg apiKey msgs = do
  let url  = trim (acEndpoint cfg)
      hdrs = [ ("Authorization", BS8.pack ("Bearer " ++ apiKey)) | not (null apiKey) ]
             ++ [ (BS8.pack k, BS8.pack v) | (k, v) <- acExtraHeaders cfg ]
      msgObjs = [ Aeson.object ["role" .= T.pack r, "content" .= T.pack c] | ChatMsg r c <- msgs ]
      mkBody incHints = Aeson.object $
        [ "model"       .= T.pack (acModel cfg)
        , "messages"    .= msgObjs
        , "temperature" .= acTemperature cfg
        , "max_tokens"  .= max 64 (acMaxTokens cfg)
        ] ++ [ "response_format" .= Aeson.object ["type" .= ("json_object" :: T.Text)]
             | incHints
             ]
          ++ [ "reasoning_effort" .= T.pack (trim (acReasoningEffort cfg))
             | incHints && not (null (trim (acReasoningEffort cfg)))
             ]
  (code0, body0) <- postWithRetry allowRetry (sendJsonPost mgr (acTimeoutMs cfg) url hdrs (mkBody True))
  (code, body) <- if code0 == 400
                    then postWithRetry allowRetry (sendJsonPost mgr (acTimeoutMs cfg) url hdrs (mkBody False))
                    else return (code0, body0)
  if code < 200 || code >= 300
    then return $ Left ("OpenAI-compat HTTP " ++ show code ++ ": " ++ take 240 (BS8.unpack body))
    else return $ Right (extractOpenAiText body)
  where
    extractOpenAiText bs = fromMaybe "" $ do
      val <- Aeson.decodeStrict' bs
      AesonT.parseMaybe parseOai val
    parseOai = Aeson.withObject "OpenAiResp" $ \o -> do
      chs <- o .:? "choices" .!= ([] :: [Aeson.Value])
      case chs of
        (c0:_) -> Aeson.withObject "Choice" (\co -> do
          m <- co .: "message"
          Aeson.withObject "Msg" (\mo -> T.unpack <$> (mo .:? "content" .!= ("" :: T.Text))) m) c0
        [] -> pure ""

-- ==========================================================================
-- Model Discovery (--list-models)
-- ==========================================================================

listAvailableModels :: IO (Either String [String])
listAvailableModels = do
  cfg    <- loadAiConfig
  apiKey <- resolveApiKey cfg
  mgr    <- TLS.getGlobalManager
  eRes   <- try (fetchModels mgr cfg apiKey) :: IO (Either SomeException (Either String [String]))
  return $ case eRes of
    Left ex -> Left (show ex)
    Right r -> r
  where
    fetchModels mgr cfg apiKey
      | isGoogleProvider cfg =
          if null apiKey
            then return (Left "Missing Gemini API key (set GEMINI_API_KEY or \"apiKey\" in ai_config.json).")
            else do
              (code, body) <- getJson mgr (acTimeoutMs cfg)
                "https://generativelanguage.googleapis.com/v1beta/models?pageSize=100"
                [("x-goog-api-key", BS8.pack apiKey)]
              if code < 200 || code >= 300
                then return (Left ("HTTP " ++ show code ++ ": " ++ take 300 (BS8.unpack body)))
                else return (Right (parseGeminiModels body))
      | isAnthropicProvider cfg = do
          (code, body) <- getJson mgr (acTimeoutMs cfg)
            "https://api.anthropic.com/v1/models"
            [("x-api-key", BS8.pack apiKey), ("anthropic-version", "2023-06-01")]
          if code < 200 || code >= 300
            then return (Left ("HTTP " ++ show code ++ ": " ++ take 300 (BS8.unpack body)))
            else return (Right (parseOpenAiModels body))
      | otherwise = do
          let url = replaceSuffix "/chat/completions" "/models" (trim (acEndpoint cfg))
              hdrs = [ ("Authorization", BS8.pack ("Bearer " ++ apiKey)) | not (null apiKey) ]
          (code, body) <- getJson mgr (acTimeoutMs cfg) url hdrs
          if code < 200 || code >= 300
            then return (Left ("HTTP " ++ show code ++ ": " ++ take 300 (BS8.unpack body)))
            else return (Right (parseOpenAiModels body))

    getJson mgr timeoutMs url hdrs = do
      req0 <- HTTP.parseRequest url
      let req1 = req0
            { HTTP.requestHeaders  = [ (CI.mk k, v) | (k, v) <- hdrs ]
            , HTTP.responseTimeout = HTTP.responseTimeoutMicro (max 1000 timeoutMs * 1000)
            }
      resp <- HTTP.httpLbs req1 mgr
      return (Status.statusCode (HTTP.responseStatus resp), LBS.toStrict (HTTP.responseBody resp))

    parseGeminiModels bs = fromMaybe [] $ do
      val <- Aeson.decodeStrict' bs
      AesonT.parseMaybe (Aeson.withObject "GModels" $ \o -> do
        ms <- o .:? "models" .!= ([] :: [Aeson.Value])
        fmap concat $ mapM (Aeson.withObject "M" $ \mo -> do
          nm   <- mo .:? "name" .!= ("" :: T.Text)
          mths <- mo .:? "supportedGenerationMethods" .!= ([] :: [T.Text])
          let clean = fromMaybe (T.unpack nm) (stripPrefix' "models/" (T.unpack nm))
          pure [ clean | "generateContent" `elem` mths ]) ms) val

    parseOpenAiModels bs = fromMaybe [] $ do
      val <- Aeson.decodeStrict' bs
      AesonT.parseMaybe (Aeson.withObject "OModels" $ \o -> do
        ms <- o .:? "data" .!= ([] :: [Aeson.Value])
        mapM (Aeson.withObject "M" $ \mo -> T.unpack <$> (mo .:? "id" .!= ("" :: T.Text))) ms) val

-- ==========================================================================
-- Small Utilities
-- ==========================================================================

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

stripPrefix' :: Eq a => [a] -> [a] -> Maybe [a]
stripPrefix' [] ys = Just ys
stripPrefix' (x:xs) (y:ys) | x == y = stripPrefix' xs ys
stripPrefix' _ _ = Nothing

replaceSuffix :: String -> String -> String -> String
replaceSuffix suf rep s =
  let rs = reverse s
      rsuf = reverse suf
  in case stripPrefix' rsuf rs of
       Just rest -> reverse rest ++ rep
       Nothing   -> s
