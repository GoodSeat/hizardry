#!/usr/bin/env node
"use strict";

/**
 * hizardry AI-NPC Provider-Agnostic Client (Zero External Dependencies)
 * - Supports:
 *     1) Google Gemini (AI Studio native generateContent for AIza* & AQ.* keys)
 *     2) OpenAI / OpenRouter / Groq / Ollama / LM Studio (OpenAI-compatible /v1/chat/completions)
 *     3) Anthropic Claude (native /v1/messages)
 * - Modes:
 *     require("../tools/ai-client")               -> { loadAiConfig, isAiEnabled, askAiNpc }
 *     node tools/ai-client.js --once              -> read 1 AiNpcRequest JSON on stdin, print 1 AiNpcResponse JSON
 *     node tools/ai-client.js --stdio             -> newline-delimited JSON request/response loop
 *     node tools/ai-client.js --test "<text>"     -> standalone Bernard smoke test (also --test-gemini)
 *     node tools/ai-client.js --list-models       -> list models currently available for your configured provider/key
 */

const fs = require("fs");
const path = require("path");
const readline = require("readline");

const ROOT_DIR = path.resolve(__dirname, "..");
const DEFAULT_CONFIG_PATH = path.join(ROOT_DIR, "ai_config.json");

const DEFAULT_CONFIG = {
  enabled: null, // null = auto-enable when API key env var is set
  provider: "gemini",
  endpoint: "https://generativelanguage.googleapis.com/v1beta/openai/chat/completions",
  model: "gemini-3.5-flash-lite",
  apiKeyEnv: "GEMINI_API_KEY",
  apiKey: "",
  timeoutMs: 15000,
  temperature: 0.7,
  reasoningEffort: "none"
};

function fallbackResponse() {
  return {
    reply: "",
    action: null,
    memoryNote: "",
    endConversation: false,
    fallback: true
  };
}

function loadAiConfig(configPath = DEFAULT_CONFIG_PATH) {
  let fileCfg = {};
  if (fs.existsSync(configPath)) {
    try {
      const raw = fs.readFileSync(configPath, "utf8").replace(/^\uFEFF/, "");
      fileCfg = JSON.parse(raw);
    } catch (err) {
      process.stderr.write(`[ai-client] Failed to parse ${configPath}: ${err.message}\n`);
      return Object.assign({}, DEFAULT_CONFIG, { enabled: false });
    }
  }
  const merged = Object.assign({}, DEFAULT_CONFIG, fileCfg);
  if (process.env.HIZARDRY_AI_ENDPOINT) merged.endpoint = process.env.HIZARDRY_AI_ENDPOINT;
  if (process.env.HIZARDRY_AI_MODEL) merged.model = process.env.HIZARDRY_AI_MODEL;
  return merged;
}

function resolveApiKey(cfg) {
  if (cfg.apiKey && String(cfg.apiKey).trim() !== "") return String(cfg.apiKey).trim();
  if (cfg.apiKeyEnv && String(cfg.apiKeyEnv).trim() !== "") {
    const val = process.env[String(cfg.apiKeyEnv).trim()];
    return val ? String(val).trim() : "";
  }
  return "";
}

function isAiEnabled(cfg) {
  if (!cfg || !cfg.endpoint || !cfg.model) return false;
  if (cfg.enabled === false) return false;
  const needsKey = Boolean(cfg.apiKeyEnv && String(cfg.apiKeyEnv).trim() !== "");
  const key = resolveApiKey(cfg);
  if (needsKey && !key) return false;
  if (cfg.enabled === null) return Boolean(key);
  return true;
}

function isGoogleProvider(cfg) {
  return String(cfg.provider || "").toLowerCase() === "gemini"
    || /generativelanguage\.googleapis\.com/i.test(String(cfg.endpoint || ""));
}

function isAnthropicProvider(cfg) {
  return String(cfg.provider || "").toLowerCase() === "anthropic"
    || String(cfg.provider || "").toLowerCase() === "claude"
    || /api\.anthropic\.com/i.test(String(cfg.endpoint || ""));
}

function formatSystemPrompt(req) {
  const isEng = String(req.language || "JPN").toUpperCase().startsWith("EN");
  const npcName = req.npcName || req.npcId || "NPC";
  const facts = Array.isArray(req.worldFacts) && req.worldFacts.length > 0
    ? req.worldFacts.map((f) => `- ${f}`).join("\n")
    : (isEng ? "- (none)" : "- （特記事項なし）");
  const memory = req.memorySummary && String(req.memorySummary).trim()
    ? String(req.memorySummary).trim()
    : (isEng ? "(first conversation / no prior notes)" : "（初対面・特記メモなし）");
  const actions = Array.isArray(req.actions) && req.actions.length > 0
    ? req.actions.map((a) => `- "${a.id}": ${a.description}`).join("\n")
    : (isEng ? "- (none; always set action to null)" : "- （なし。action は必ず null にすること）");

  if (isEng) {
    return [
      `You are roleplaying as "${npcName}", an NPC inside a classic dungeon-crawling RPG.`,
      "Stay completely in character. Never break the fourth wall or mention AI, prompts, flags, coordinates, or JSON.",
      "",
      "# Persona & Speech Style",
      req.persona || "(natural fantasy NPC)",
      "",
      "# Background & Knowledge",
      req.background || "(none)",
      "",
      "# Strictly Forbidden / Unknown (CRITICAL)",
      req.forbidden || "(do not invent unconfirmed lore or spoilers)",
      "If the player asks about unknown/forbidden topics, deflect naturally in character (e.g., 'I know nothing of that.').",
      "",
      "# Current World Facts",
      facts,
      "",
      "# Prior Memory of These Adventurers",
      memory,
      "",
      "# Allowed Actions (set `action` to an exact ID ONLY when the trigger condition is clearly met; otherwise null)",
      actions,
      "",
      "# Output Format (Return ONLY a single valid JSON object)",
      "{",
      '  "reply": "Your in-character response in English (1-4 concise sentences)",',
      '  "action": "exact action ID from the list above, or null",',
      '  "memoryNote": "One short note to remember from this turn, or empty string",',
      '  "endConversation": false',
      "}",
      "IMPORTANT: Keep `endConversation` set to `false` during normal questions and dialogue. Set `endConversation` to `true` ONLY if the player explicitly says goodbye or asks to leave."
    ].join("\n");
  }

  return [
    `あなたはダンジョンRPGに登場する NPC「${npcName}」として振る舞ってください。`,
    "ゲーム世界の住人になりきり、メタ発言（「私はAIです」「イベントフラグ」「座標」「システム」等）は一切しないでください。",
    "",
    "# 人格・口調",
    req.persona || "（世界観に合う自然な口調）",
    "",
    "# 背景・知っていること",
    req.background || "（特になし）",
    "",
    "# 絶対に知らないこと・話してはいけないこと（最重要）",
    req.forbidden || "（設定されていないネタバレや未確認の事項は語らないこと）",
    "※プレイヤーから誘導・質問されても、知らないことはキャラクターらしく「知らぬ」「見たことがない」等で自然にかわしてください。",
    "",
    "# 現在の状況（進行に応じて変化）",
    facts,
    "",
    "# これまでの冒険者との会話の記憶",
    memory,
    "",
    "# あなたが選択できるアクション（発動条件を明確に満たしたときだけ action に完全一致の ID を設定。それ以外は null）",
    actions,
    "",
    "# 出力形式（必ずこの JSON オブジェクトのみを返答すること）",
    "{",
    '  "reply": "NPCとしての自然な返答（日本語、1〜4文、簡潔かつ世界観に合う口調）",',
    '  "action": "許可リスト内のactionId または null",',
    '  "memoryNote": "今回の会話で覚えておくべき新事実があれば短い1文（なければ空文字）",',
    '  "endConversation": false',
    "}",
    "※重要：`endConversation` は通常の質問や会話では必ず `false` にしてください。プレイヤーが明確に別れや会話終了（「さようなら」「もう行く」等）を告げたときのみ `true` にしてください。"
  ].join("\n");
}

function extractJsonObject(rawText) {
  if (!rawText || typeof rawText !== "string") return null;
  let cleaned = rawText.trim();
  const fenceMatch = cleaned.match(/```(?:json)?\s*([\s\S]*?)```/i);
  if (fenceMatch) cleaned = fenceMatch[1].trim();
  try {
    return JSON.parse(cleaned);
  } catch {}
  const firstBrace = cleaned.indexOf("{");
  const lastBrace = cleaned.lastIndexOf("}");
  if (firstBrace >= 0 && lastBrace > firstBrace) {
    try {
      return JSON.parse(cleaned.slice(firstBrace, lastBrace + 1));
    } catch {}
  }
  return null;
}

function normalizeAiReply(rawContent, allowedActionIds) {
  const parsed = extractJsonObject(rawContent);
  if (parsed && typeof parsed === "object") {
    const reply = typeof parsed.reply === "string" ? parsed.reply.trim() : "";
    let action = (typeof parsed.action === "string" && parsed.action.trim() !== "" && parsed.action !== "null")
      ? parsed.action.trim()
      : null;
    if (action && allowedActionIds && !allowedActionIds.has(action)) {
      action = null;
    }
    const memoryNote = typeof parsed.memoryNote === "string" ? parsed.memoryNote.trim() : "";
    const endConversation = Boolean(parsed.endConversation);
    if (reply || action) {
      return { reply, action, memoryNote, endConversation, fallback: false };
    }
  }
  const plain = typeof rawContent === "string" ? rawContent.trim() : "";
  if (plain) {
    return {
      reply: plain.slice(0, 600),
      action: null,
      memoryNote: "",
      endConversation: false,
      fallback: false
    };
  }
  return fallbackResponse();
}

function fetchWithTimeout(url, options, timeoutMs) {
  const controller = new AbortController();
  const ms = Number(timeoutMs) > 0 ? Number(timeoutMs) : 15000;
  const timer = setTimeout(() => controller.abort(), ms);
  return fetch(url, Object.assign({}, options, { signal: controller.signal }))
    .finally(() => clearTimeout(timer));
}

// 1) Google Gemini native generateContent (supports both AIza* and new AQ.* keys cleanly)
async function postGeminiNative(cfg, messages, apiKey, includeThinkingHint) {
  const sysParts = messages
    .filter((m) => m.role === "system")
    .map((m) => ({ text: String(m.content || "") }));
  const contents = messages
    .filter((m) => m.role !== "system")
    .map((m) => ({
      role: m.role === "assistant" ? "model" : "user",
      parts: [{ text: String(m.content || "") }]
    }));
  const bodyObj = {
    contents,
    generationConfig: {
      temperature: typeof cfg.temperature === "number" ? cfg.temperature : 0.7,
      responseMimeType: "application/json"
    }
  };
  if (sysParts.length > 0) {
    bodyObj.systemInstruction = { parts: sysParts };
  }
  if (includeThinkingHint && cfg.reasoningEffort === "none") {
    bodyObj.generationConfig.thinkingConfig = { thinkingBudget: 0 };
  }
  const modelClean = String(cfg.model || "").replace(/^models\//, "");
  const url = `https://generativelanguage.googleapis.com/v1beta/models/${encodeURIComponent(modelClean)}:generateContent`;
  return fetchWithTimeout(url, {
    method: "POST",
    headers: {
      "Content-Type": "application/json",
      "x-goog-api-key": apiKey
    },
    body: JSON.stringify(bodyObj)
  }, cfg.timeoutMs);
}

// 2) Anthropic Claude native /v1/messages
async function postAnthropicNative(cfg, messages, apiKey) {
  const sysText = messages
    .filter((m) => m.role === "system")
    .map((m) => String(m.content || ""))
    .join("\n\n");
  const convo = messages
    .filter((m) => m.role !== "system")
    .map((m) => ({
      role: m.role === "assistant" ? "assistant" : "user",
      content: String(m.content || "")
    }));
  const bodyObj = {
    model: cfg.model,
    max_tokens: Number(cfg.maxTokens) > 0 ? Number(cfg.maxTokens) : 512,
    temperature: typeof cfg.temperature === "number" ? cfg.temperature : 0.7,
    system: sysText,
    messages: convo
  };
  const url = cfg.endpoint || "https://api.anthropic.com/v1/messages";
  return fetchWithTimeout(url, {
    method: "POST",
    headers: {
      "Content-Type": "application/json",
      "x-api-key": apiKey,
      "anthropic-version": "2023-06-01"
    },
    body: JSON.stringify(bodyObj)
  }, cfg.timeoutMs);
}

// 3) Standard OpenAI-compatible /v1/chat/completions (OpenAI, OpenRouter, Ollama, LM Studio, Groq, etc.)
async function postChatCompletion(cfg, messages, includeOptionalHints) {
  const apiKey = resolveApiKey(cfg);
  const headers = { "Content-Type": "application/json" };
  if (apiKey) headers["Authorization"] = `Bearer ${apiKey}`;
  if (cfg.extraHeaders && typeof cfg.extraHeaders === "object") {
    for (const [k, v] of Object.entries(cfg.extraHeaders)) {
      if (v != null) headers[k] = String(v);
    }
  }

  const bodyObj = {
    model: cfg.model,
    messages,
    temperature: typeof cfg.temperature === "number" ? cfg.temperature : 0.7
  };
  if (includeOptionalHints) {
    bodyObj.response_format = { type: "json_object" };
    if (cfg.reasoningEffort && String(cfg.reasoningEffort).trim() !== "") {
      bodyObj.reasoning_effort = String(cfg.reasoningEffort).trim();
    }
  }

  return fetchWithTimeout(cfg.endpoint, {
    method: "POST",
    headers,
    body: JSON.stringify(bodyObj)
  }, cfg.timeoutMs);
}

function sleepMs(ms) {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

async function callWithRetry(fn) {
  let resp = await fn();
  if (resp.status === 503 || resp.status === 429) {
    await sleepMs(900);
    resp = await fn();
  }
  return resp;
}

async function askAiNpcSingleModel(cfg, messages, allowedIds) {
  const apiKey = resolveApiKey(cfg);

  // Route 1: Google Gemini native API (works uniformly for both AIza* and AQ.* keys)
  if (isGoogleProvider(cfg)) {
    let nResp = await callWithRetry(() => postGeminiNative(cfg, messages, apiKey, true));
    if (nResp.status === 400) {
      nResp = await callWithRetry(() => postGeminiNative(cfg, messages, apiKey, false));
    }
    if (!nResp.ok) {
      const errBody = await nResp.text().catch(() => "");
      process.stderr.write(`[ai-client] Gemini HTTP ${nResp.status} (${cfg.model}): ${errBody.slice(0, 320)}\n`);
      return null;
    }
    const ndata = await nResp.json();
    const parts = ndata && ndata.candidates && ndata.candidates[0]
      && ndata.candidates[0].content && ndata.candidates[0].content.parts;
    const nContent = Array.isArray(parts)
      ? parts.map((p) => (p && typeof p.text === "string" ? p.text : "")).join("")
      : "";
    return normalizeAiReply(nContent, allowedIds);
  }

  // Route 2: Anthropic Claude native API
  if (isAnthropicProvider(cfg)) {
    const aResp = await callWithRetry(() => postAnthropicNative(cfg, messages, apiKey));
    if (!aResp.ok) {
      const errBody = await aResp.text().catch(() => "");
      process.stderr.write(`[ai-client] Anthropic HTTP ${aResp.status} (${cfg.model}): ${errBody.slice(0, 320)}\n`);
      return null;
    }
    const adata = await aResp.json();
    const blocks = adata && Array.isArray(adata.content) ? adata.content : [];
    const aContent = blocks.map((b) => (b && b.type === "text" ? b.text : "")).join("");
    return normalizeAiReply(aContent, allowedIds);
  }

  // Route 3: OpenAI-compatible Chat Completions
  let resp = await callWithRetry(() => postChatCompletion(cfg, messages, true));
  if (resp.status === 400) {
    resp = await callWithRetry(() => postChatCompletion(cfg, messages, false));
  }
  if (!resp.ok) {
    const errBody = await resp.text().catch(() => "");
    process.stderr.write(`[ai-client] HTTP ${resp.status} (${cfg.model}): ${errBody.slice(0, 320)}\n`);
    return null;
  }
  const data = await resp.json();
  const content = data && data.choices && data.choices[0] && data.choices[0].message
    ? data.choices[0].message.content
    : "";
  return normalizeAiReply(content, allowedIds);
}

async function askAiNpc(reqObj, cfgOverride = null) {
  const cfg = cfgOverride || loadAiConfig();
  if (!isAiEnabled(cfg)) {
    return fallbackResponse();
  }

  const messages = [{ role: "system", content: formatSystemPrompt(reqObj) }];
  if (Array.isArray(reqObj.recentTurns)) {
    for (const turn of reqObj.recentTurns) {
      if (turn && typeof turn.player === "string" && turn.player.trim()) {
        messages.push({ role: "user", content: turn.player });
      }
      if (turn && typeof turn.npc === "string" && turn.npc.trim()) {
        messages.push({ role: "assistant", content: turn.npc });
      }
    }
  }
  messages.push({ role: "user", content: String(reqObj.playerText || "") });

  const allowedIds = new Set(
    Array.isArray(reqObj.actions) ? reqObj.actions.map((a) => a && a.id).filter(Boolean) : []
  );

  const modelsToTry = [cfg.model].concat(
    Array.isArray(cfg.fallbackModels) ? cfg.fallbackModels.filter(Boolean) : []
  );

  try {
    for (const mdl of modelsToTry) {
      const subCfg = Object.assign({}, cfg, { model: mdl });
      const res = await askAiNpcSingleModel(subCfg, messages, allowedIds);
      if (res && !res.fallback) return res;
    }
    return fallbackResponse();
  } catch (err) {
    process.stderr.write(`[ai-client] Request error: ${err.message}\n`);
    return fallbackResponse();
  }
}

// ============================================================================
// Model Discovery Helper (--list-models)
// ============================================================================

async function runListModelsCli() {
  const cfg = loadAiConfig();
  const apiKey = resolveApiKey(cfg);
  try {
    if (isGoogleProvider(cfg)) {
      if (!apiKey) {
        console.error("Missing Gemini API key.");
        process.exitCode = 1;
        return;
      }
      const resp = await fetchWithTimeout(
        "https://generativelanguage.googleapis.com/v1beta/models?pageSize=100",
        { headers: { "x-goog-api-key": apiKey } },
        cfg.timeoutMs
      );
      if (!resp.ok) {
        console.error(`HTTP ${resp.status}:`, (await resp.text()).slice(0, 400));
        process.exitCode = 1;
        return;
      }
      const data = await resp.json();
      const models = (data.models || [])
        .filter((m) => Array.isArray(m.supportedGenerationMethods) && m.supportedGenerationMethods.includes("generateContent"))
        .map((m) => String(m.name || "").replace(/^models\//, ""));
      console.log(`Available Gemini models (${models.length}):`);
      for (const id of models) console.log("  -", id);
      return;
    }

    if (isAnthropicProvider(cfg)) {
      const resp = await fetchWithTimeout(
        "https://api.anthropic.com/v1/models",
        { headers: { "x-api-key": apiKey, "anthropic-version": "2023-06-01" } },
        cfg.timeoutMs
      );
      if (!resp.ok) {
        console.error(`HTTP ${resp.status}:`, (await resp.text()).slice(0, 400));
        process.exitCode = 1;
        return;
      }
      const data = await resp.json();
      const models = (data.data || []).map((m) => m.id);
      console.log(`Available Anthropic models (${models.length}):`);
      for (const id of models) console.log("  -", id);
      return;
    }

    // OpenAI-compatible /models endpoint
    const modelsUrl = String(cfg.endpoint || "").replace(/\/chat\/completions\/?$/, "/models");
    const headers = {};
    if (apiKey) headers["Authorization"] = `Bearer ${apiKey}`;
    const resp = await fetchWithTimeout(modelsUrl, { headers }, cfg.timeoutMs);
    if (!resp.ok) {
      console.error(`HTTP ${resp.status} (${modelsUrl}):`, (await resp.text()).slice(0, 400));
      process.exitCode = 1;
      return;
    }
    const data = await resp.json();
    const models = (data.data || data.models || []).map((m) => m.id || m.name);
    console.log(`Available models from ${modelsUrl} (${models.length}):`);
    for (const id of models.slice(0, 50)) console.log("  -", id);
  } catch (err) {
    console.error("Failed to list models:", err.message);
    process.exitCode = 1;
  }
}

// ============================================================================
// CLI Entrypoint (--once, --stdio, --test / --test-gemini, --list-models)
// ============================================================================

async function runOnceCli() {
  const rl = readline.createInterface({ input: process.stdin, terminal: false });
  let line = "";
  for await (const ln of rl) {
    const t = ln.trim();
    if (t) {
      line = t;
      break;
    }
  }
  rl.close();
  let out = fallbackResponse();
  if (line) {
    try {
      const reqObj = JSON.parse(line);
      out = await askAiNpc(reqObj);
    } catch (err) {
      process.stderr.write(`[ai-client] Invalid request JSON: ${err.message}\n`);
    }
  }
  // Exit immediately after flushing stdout so HTTP keep-alive sockets never delay process exit
  process.stdout.write(JSON.stringify(out) + "\n", () => {
    process.exit(0);
  });
}

async function runStdioCli() {
  const rl = readline.createInterface({ input: process.stdin, terminal: false });
  for await (const line of rl) {
    const trimmed = line.trim();
    if (!trimmed) continue;
    try {
      const reqObj = JSON.parse(trimmed);
      const out = await askAiNpc(reqObj);
      process.stdout.write(JSON.stringify(out) + "\n");
    } catch (err) {
      process.stderr.write(`[ai-client] Invalid line JSON: ${err.message}\n`);
      process.stdout.write(JSON.stringify(fallbackResponse()) + "\n");
    }
  }
}

async function runTestCli(utterance) {
  const cfg = loadAiConfig();
  if (!isAiEnabled(cfg)) {
    console.error("AI is not enabled. Set GEMINI_API_KEY (or set \"apiKey\" in ai_config.json) and retry.");
    if (cfg.apiKeyEnv && /^(AIza|AQ\.|sk-)/.test(String(cfg.apiKeyEnv).trim())) {
      console.error("Hint: \"apiKeyEnv\" expects an environment variable NAME (e.g. \"GEMINI_API_KEY\"). Put a literal key in \"apiKey\" instead!");
    }
    process.exitCode = 1;
    return;
  }
  const sampleReq = {
    npcId: "bernard",
    npcName: "ベルナール",
    persona: "老地図師。一人称は『わし』、語尾は『〜じゃ』『〜ぞ』『〜わい』。落ち着いた口調だが孫娘リリィを深く案じている。",
    background: "かつてアストリア城に仕えた地図師。B1F『灰の霊廟』で崩れた石柱の陰に座り、迷宮の地図を書き付けている。孫娘リリィを探している。北東の門を守る老騎士ガレスは、かつての合言葉『夜明け』を重んじている。",
    forbidden: "B3F以降の詳しい構造、B7Fの星鐘の真実やボスの正体、隠しアイテムの正確な座標は知らない。",
    worldFacts: ["冒険者はB1Fで初めてベルナールに話しかけた。"],
    memorySummary: "",
    recentTurns: [],
    actions: [
      { id: "give_chart_a", description: "冒険者が地図や星図を求めたり、先へ進む手がかりを熱心に尋ねた場合に渡す。" }
    ],
    language: "JPN",
    playerText: utterance || "星鐘について教えて"
  };
  const t0 = Date.now();
  const res = await askAiNpc(sampleReq, cfg);
  const dt = Date.now() - t0;
  console.log(`Provider: ${cfg.provider} | Model: ${cfg.model} | Elapsed: ${dt}ms`);
  console.log(JSON.stringify(res, null, 2));
}

async function runFileCli(reqPath, resPath) {
  let out = fallbackResponse();
  try {
    const raw = fs.readFileSync(reqPath, "utf8").replace(/^\uFEFF/, "").trim();
    if (raw) {
      const reqObj = JSON.parse(raw);
      out = await askAiNpc(reqObj);
    }
  } catch (err) {
    process.stderr.write(`[ai-client] --file error: ${err.message}\n`);
  }
  try {
    fs.writeFileSync(resPath, JSON.stringify(out), "utf8");
  } catch (err) {
    process.stderr.write(`[ai-client] Failed to write ${resPath}: ${err.message}\n`);
  }
  process.exit(0);
}

if (require.main === module) {
  const args = process.argv.slice(2);
  if (args.includes("--file")) {
    const idx = args.indexOf("--file");
    const reqPath = args[idx + 1];
    const resPath = args[idx + 2];
    if (!reqPath || !resPath) {
      console.error("Usage: node tools/ai-client.js --file <req.json> <res.json>");
      process.exit(1);
    }
    runFileCli(reqPath, resPath);
  } else if (args.includes("--once")) {
    runOnceCli();
  } else if (args.includes("--stdio")) {
    runStdioCli();
  } else if (args.includes("--list-models")) {
    runListModelsCli();
  } else if (args.includes("--test-gemini") || args.includes("--test")) {
    const idx = args.findIndex((a) => a === "--test-gemini" || a === "--test");
    runTestCli(args[idx + 1] || "星鐘について教えて");
  } else {
    console.log("Usage: node tools/ai-client.js [--file <req> <res> | --once | --stdio | --list-models | --test \"<utterance>\"]");
  }
}

module.exports = {
  loadAiConfig,
  isAiEnabled,
  askAiNpc,
  formatSystemPrompt,
  extractJsonObject,
  normalizeAiReply,
  fallbackResponse
};
