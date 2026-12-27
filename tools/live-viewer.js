#!/usr/bin/env node
"use strict";

const http = require("http");
const fs = require("fs");
const path = require("path");

function parseArg(flag, fallback) {
  const idx = process.argv.indexOf(flag);
  if (idx !== -1 && idx + 1 < process.argv.length) return process.argv[idx + 1];
  return fallback;
}

const PORT = parseInt(parseArg("--port", process.env.HIZARDRY_VIEWER_PORT || "8765"), 10);
const LIVE_DIR = path.resolve(parseArg("--dir", process.env.HIZARDRY_LIVE_DIR || ".hizardry-live"));
const FRAMES_FILE = path.join(LIVE_DIR, "frames.jsonl");
const SESSIONS_DIR = path.join(LIVE_DIR, "sessions");
const META_FILE = path.join(SESSIONS_DIR, "meta.json");

let frames = [];
let status = "待機中";
let liveReason = "";
let readOffset = 0;
let partialLine = "";
const clients = new Set();
const sessionSummaryCache = new Map(); // filename -> { sig, summary }

fs.mkdirSync(SESSIONS_DIR, { recursive: true });

function broadcast(eventName, data) {
  const payload = `event: ${eventName}\ndata: ${JSON.stringify(data)}\n\n`;
  for (const res of clients) {
    try { res.write(payload); } catch {}
  }
}

// ============================================================================
// Sessions Metadata (Pin / Protect & Custom Labels)
// ============================================================================

function readMeta() {
  try {
    if (!fs.existsSync(META_FILE)) return { pinned: [], labels: {} };
    const parsed = JSON.parse(fs.readFileSync(META_FILE, "utf8"));
    return {
      pinned: Array.isArray(parsed.pinned) ? parsed.pinned : [],
      labels: (parsed.labels && typeof parsed.labels === "object") ? parsed.labels : {}
    };
  } catch {
    return { pinned: [], labels: {} };
  }
}

function writeMeta(meta) {
  fs.mkdirSync(SESSIONS_DIR, { recursive: true });
  const tmp = META_FILE + ".tmp";
  fs.writeFileSync(tmp, JSON.stringify({
    pinned: Array.from(new Set(meta.pinned || [])),
    labels: meta.labels || {}
  }, null, 2) + "\n", "utf8");
  fs.renameSync(tmp, META_FILE);
}

function isSafeSessionFilename(id) {
  return typeof id === "string"
    && id.endsWith(".jsonl")
    && !id.includes("/")
    && !id.includes("\\")
    && !id.includes("..");
}

function parseJsonlFrames(filePath) {
  const raw = fs.readFileSync(filePath, "utf8");
  const lines = raw.split(/\r?\n/);
  const parsedFrames = [];
  let reason = "";
  let timestamp = "";
  for (const line of lines) {
    const t = line.trim();
    if (!t) continue;
    try {
      const rec = JSON.parse(t);
      if (rec.type === "reset") {
        if (rec.reason) reason = rec.reason;
        if (rec.timestamp) timestamp = rec.timestamp;
      } else if (rec.type === "frame") {
        parsedFrames.push(rec);
      }
    } catch {}
  }
  return { reason, timestamp, frames: parsedFrames };
}

function summarizeSessionFile(filename) {
  const full = path.join(SESSIONS_DIR, filename);
  let stat;
  try { stat = fs.statSync(full); } catch { return null; }
  const sig = `${stat.size}:${stat.mtimeMs}`;
  const cached = sessionSummaryCache.get(filename);
  if (cached && cached.sig === sig) return cached.summary;

  const { reason, timestamp, frames: sesFrames } = parseJsonlFrames(full);
  const last = sesFrames.length ? sesFrames[sesFrames.length - 1] : null;
  // Extract scenario name from "start_game:MiniCrypt" or filename
  let scenario = "";
  if (reason && reason.includes(":")) scenario = reason.split(":").slice(1).join(":");
  if (!scenario) {
    const m = /^\d{8}_\d{6}_(.+?)(?:_\d+)?\.jsonl$/.exec(filename);
    if (m) scenario = m[1].replace(/^start_game_/, "");
  }
  const summary = {
    id: filename,
    createdAt: timestamp || new Date(stat.mtimeMs).toISOString(),
    reason: reason || "session",
    scenario: scenario || "session",
    frameCount: sesFrames.length,
    lastPlace: last ? (last.place || "") : "",
    sizeBytes: stat.size
  };
  sessionSummaryCache.set(filename, { sig, summary });
  return summary;
}

function listAllSessions() {
  const meta = readMeta();
  const pinnedSet = new Set(meta.pinned);
  let entries = [];
  try {
    entries = fs.readdirSync(SESSIONS_DIR).filter((f) => f.endsWith(".jsonl"));
  } catch {}
  entries.sort().reverse(); // Newest timestamp prefix first

  const archived = [];
  for (const f of entries) {
    const sum = summarizeSessionFile(f);
    if (!sum) continue;
    archived.push({
      ...sum,
      pinned: pinnedSet.has(f),
      label: meta.labels[f] || ""
    });
  }

  // Sort pinned sessions first? Keep chronological newest-first, with pinned clearly marked (UI also offers filter)
  return {
    live: {
      id: "live",
      status,
      reason: liveReason,
      frameCount: frames.length,
      lastPlace: frames.length ? (frames[frames.length - 1].place || "") : ""
    },
    sessions: archived
  };
}

// ============================================================================
// Live Tail Polling for frames.jsonl
// ============================================================================

function handleRecord(rec) {
  if (!rec || typeof rec !== "object") return;
  if (rec.type === "reset") {
    frames = [];
    liveReason = rec.reason || "";
    status = rec.reason ? `プレイ中 (${rec.reason})` : "プレイ中";
    broadcast("reset", { status, reason: liveReason });
    broadcast("sessions_updated", listAllSessions());
    return;
  }
  if (rec.type === "frame") {
    frames.push(rec);
    status = rec.exited ? "終了" : `プレイ中 (${rec.place || ""})`;
    broadcast("frame", rec);
    broadcast("status", { status });
  }
}

function resetState() {
  frames = [];
  liveReason = "";
  readOffset = 0;
  partialLine = "";
  status = "待機中";
}

function pollFramesFile() {
  let stat;
  try {
    stat = fs.statSync(FRAMES_FILE);
  } catch {
    return;
  }

  if (stat.size < readOffset) {
    resetState();
    broadcast("reset", { status: "新セッション開始" });
    broadcast("sessions_updated", listAllSessions());
  }
  if (stat.size === readOffset) return;

  try {
    const fd = fs.openSync(FRAMES_FILE, "r");
    const len = stat.size - readOffset;
    const buf = Buffer.alloc(len);
    const bytesRead = fs.readSync(fd, buf, 0, len, readOffset);
    fs.closeSync(fd);
    if (bytesRead <= 0) return;

    readOffset += bytesRead;
    const chunk = partialLine + buf.subarray(0, bytesRead).toString("utf8");
    const lines = chunk.split(/\r?\n/);
    partialLine = lines.pop() || "";

    for (const line of lines) {
      const trimmed = line.trim();
      if (!trimmed) continue;
      try {
        handleRecord(JSON.parse(trimmed));
      } catch {}
    }
  } catch {}
}

let lastSessionsSignature = "";
function checkSessionsChanged() {
  try {
    const list = fs.readdirSync(SESSIONS_DIR).filter((f) => f.endsWith(".jsonl")).sort().join("|");
    if (list !== lastSessionsSignature) {
      lastSessionsSignature = list;
      broadcast("sessions_updated", listAllSessions());
    }
  } catch {}
}

pollFramesFile();
checkSessionsChanged();
try { fs.watch(LIVE_DIR, () => pollFramesFile()); } catch {}
try { fs.watch(SESSIONS_DIR, () => checkSessionsChanged()); } catch {}
setInterval(() => { pollFramesFile(); checkSessionsChanged(); }, 250);

// ============================================================================
// HTML Frontend (Multi-Session History + Pin/Delete + Search & Filter)
// ============================================================================

const html = `<!DOCTYPE html>
<html lang="ja">
<head>
<meta charset="UTF-8">
<title>Hizardry MCP Live Viewer</title>
<style>
  :root {
    --bg: #0c0e12;
    --panel: #141820;
    --border: #2a3240;
    --text: #e6edf3;
    --muted: #8b949e;
    --accent: #58a6ff;
    --gold: #e6c278;
    --green: #3fb950;
    --red: #f85149;
    --yellow: #d29922;
  }
  * { box-sizing: border-box; }
  body {
    margin: 0;
    padding: 14px 16px;
    background: var(--bg);
    color: var(--text);
    font-family: "Segoe UI", "Yu Gothic UI", sans-serif;
  }
  header {
    display: flex;
    align-items: center;
    justify-content: space-between;
    margin-bottom: 10px;
    gap: 12px;
    flex-wrap: wrap;
  }
  h1 { margin: 0; font-size: 18px; letter-spacing: 0.4px; }
  .badge {
    display: inline-block;
    padding: 2px 9px;
    border-radius: 999px;
    font-size: 12px;
    background: #1f2937;
    border: 1px solid var(--border);
    color: var(--accent);
    margin-left: 6px;
  }
  .badge-live-alert {
    background: rgba(248, 81, 73, 0.18);
    border-color: var(--red);
    color: #ff8e88;
    cursor: pointer;
    animation: pulse 1.6s infinite;
  }
  @keyframes pulse {
    0%, 100% { opacity: 1; }
    50% { opacity: 0.55; }
  }
  .hidden { display: none !important; }
  .meta { font-size: 11px; color: var(--muted); }

  /* Session History Bar */
  .session-bar {
    display: flex;
    align-items: center;
    gap: 8px;
    flex-wrap: wrap;
    background: var(--panel);
    border: 1px solid var(--border);
    border-radius: 8px;
    padding: 8px 12px;
    margin-bottom: 12px;
  }
  .session-bar label {
    font-size: 12px;
    color: var(--muted);
    font-weight: 600;
  }
  .session-bar select {
    flex: 1;
    min-width: 280px;
    max-width: 560px;
    background: #0d1118;
    color: var(--text);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 6px 10px;
    font-size: 12px;
  }
  button.pinned {
    background: rgba(230, 194, 120, 0.2);
    border-color: var(--gold);
    color: var(--gold);
  }
  button.danger:hover:not(:disabled) {
    border-color: var(--red);
    color: #ff8e88;
  }
  button:disabled {
    opacity: 0.4;
    cursor: not-allowed;
  }

  .layout {
    display: grid;
    grid-template-columns: auto 1fr;
    gap: 14px;
    align-items: start;
  }
  .screen-wrap {
    background: #000;
    border: 1px solid var(--border);
    border-radius: 8px;
    padding: 12px 14px;
    box-shadow: 0 8px 24px rgba(0,0,0,0.45);
  }
  pre#screen {
    margin: 0;
    font-family: "ＭＳ ゴシック", "MS Gothic", "BIZ UDGothic", "Noto Sans Mono CJK JP", Consolas, monospace;
    font-size: 14px;
    line-height: 17px;
    color: #d8dee9;
    white-space: pre;
    letter-spacing: 0;
    font-variant-east-asian: full-width;
  }
  pre#screen .row {
    display: block;
    height: 17px;
    line-height: 17px;
    white-space: pre;
  }
  pre#screen .c1 {
    display: inline-block;
    width: 1ch;
    text-align: center;
    vertical-align: top;
    line-height: 17px;
  }
  pre#screen .c2 {
    display: inline-block;
    width: 2ch;
    text-align: center;
    vertical-align: top;
    line-height: 17px;
  }
  .side {
    display: flex;
    flex-direction: column;
    gap: 10px;
    min-width: 320px;
  }
  .card {
    background: var(--panel);
    border: 1px solid var(--border);
    border-radius: 8px;
    padding: 10px 12px;
  }
  .card h2 {
    margin: 0 0 8px 0;
    font-size: 12px;
    color: var(--muted);
    text-transform: uppercase;
    letter-spacing: 0.6px;
    display: flex;
    justify-content: space-between;
    align-items: center;
  }
  .controls {
    display: flex;
    gap: 6px;
    flex-wrap: wrap;
    align-items: center;
  }
  button, a.btn {
    background: #1f2633;
    color: var(--text);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 5px 10px;
    cursor: pointer;
    font-size: 12px;
    text-decoration: none;
  }
  button:hover:not(:disabled), a.btn:hover { border-color: var(--accent); }
  button.active { background: #1f3b5c; border-color: var(--accent); color: #fff; }
  input[type="range"] { width: 100%; margin-top: 6px; }

  /* Search & Filter */
  .search-row {
    display: flex;
    gap: 6px;
    margin-bottom: 6px;
  }
  .search-row input {
    flex: 1;
    background: #0d1118;
    color: var(--text);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 5px 9px;
    font-size: 12px;
  }
  .search-row input:focus {
    outline: none;
    border-color: var(--accent);
  }
  .filter-pills {
    display: flex;
    gap: 4px;
    flex-wrap: wrap;
    margin-bottom: 6px;
  }
  .pill {
    padding: 3px 8px;
    font-size: 11px;
    border-radius: 999px;
    background: #181e2a;
    border: 1px solid var(--border);
    color: var(--muted);
    cursor: pointer;
  }
  .pill.active {
    background: #1f3b5c;
    border-color: var(--accent);
    color: #fff;
  }

  .kv { font-size: 13px; line-height: 1.5; }
  .kv b { color: var(--accent); }
  .party-row {
    display: flex;
    justify-content: space-between;
    font-family: Consolas, monospace;
    font-size: 12px;
    padding: 2px 0;
  }
  .dead { color: var(--red); }
  .warn { color: var(--yellow); }
  .ok { color: var(--green); }
  .log {
    max-height: 270px;
    overflow-y: auto;
    font-family: Consolas, monospace;
    font-size: 12px;
    line-height: 1.45;
  }
  .log-row {
    padding: 3px 5px;
    border-bottom: 1px solid #1d222c;
    cursor: pointer;
    border-radius: 3px;
  }
  .log-row:hover { background: #1e2636; }
  .log-row.current { background: #1f3554; border-left: 3px solid var(--accent); }
  .log-row.wait-row { color: #9da7b3; }
  .tag-wait {
    display: inline-block;
    font-size: 10px;
    padding: 0 4px;
    border-radius: 3px;
    background: #2b3240;
    color: #d29922;
    margin-right: 4px;
  }
  label.toggle {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    font-size: 12px;
    margin-top: 6px;
    cursor: pointer;
    color: var(--text);
  }
  @media (max-width: 1100px) {
    .layout { grid-template-columns: 1fr; }
  }
</style>
</head>
<body>
  <header>
    <div>
      <h1>
        Hizardry MCP Live Viewer
        <span class="badge" id="statusBadge">接続中...</span>
        <span class="badge badge-live-alert hidden" id="liveUpdateAlert" title="クリックで進行中のLIVEセッションに戻る">🔴 LIVE更新あり（戻る）</span>
      </h1>
      <div class="meta">監視中: ${LIVE_DIR.replace(/\\/g, "\\\\")}</div>
    </div>
    <div class="kv" id="summary">Frame: 0 / 0</div>
  </header>

  <!-- Multi-Session Switcher & Pin/Delete Bar -->
  <div class="session-bar">
    <label for="sessionSelect">セッション:</label>
    <select id="sessionSelect">
      <option value="live">🔴 LIVE — 現在のセッション</option>
    </select>
    <button id="btnPin" disabled title="このセッションを保護（自動削除・一括削除の対象外にします）">☆ 保護</button>
    <button id="btnLabel" disabled title="このセッションに任意のメモ・ラベルを付ける">✎ ラベル</button>
    <button id="btnDelete" class="danger" disabled title="選択中のセッションを削除">🗑 削除</button>
    <button id="btnClearUnpinned" class="danger" title="保護されていない過去セッションをすべて削除">🧹 未保護を一括削除</button>
    <a class="btn" id="btnDownload" href="/api/sessions/live/download" download="hizardry-live.jsonl">⬇ JSONL</a>
  </div>

  <div class="layout">
    <div class="screen-wrap">
      <pre id="screen">待機中... AIが hizardry-mcp のツールを呼ぶとここに画面全体がリアルタイム表示されます。</pre>
    </div>

    <div class="side">
      <div class="card">
        <h2>再生コントロール</h2>
        <div class="controls">
          <button id="btnLive" class="active">LIVE追従</button>
          <button id="btnReplay">最初から再生</button>
          <button id="btnPrev">◀ 1手戻る</button>
          <button id="btnPlay">▶ 再生</button>
          <button id="btnNext">1手進む ▶</button>
        </div>
        <div class="kv" style="margin-top:6px;">
          速度: <b id="speedLabel">250ms</b> / 手
          <input type="range" id="speed" min="50" max="1500" step="50" value="250">
        </div>
        <label class="toggle">
          <input type="checkbox" id="chkWait" checked>
          時間待ちメッセージ（戦闘ログ・会話）も表示
        </label>
        <input type="range" id="scrubber" min="0" max="0" value="0">
      </div>

      <div class="card">
        <h2>現在の状態</h2>
        <div class="kv" id="info">まだフレームがありません。</div>
      </div>

      <div class="card">
        <h2>
          <span>検索・フィルタ / ログ一覧</span>
          <span id="matchBadge" style="color:var(--accent);font-weight:600;">0 件</span>
        </h2>
        <div class="search-row">
          <input type="text" id="searchBox" placeholder="キーワード検索 (画面・メッセージ・入力・場所)...">
          <button id="btnClearSearch" title="検索をクリア">✕</button>
        </div>
        <div class="filter-pills" id="filterPills">
          <button class="pill active" data-cat="all">すべて</button>
          <button class="pill" data-cat="battle">⚔ 戦闘</button>
          <button class="pill" data-cat="maze">🗺 迷宮</button>
          <button class="pill" data-cat="event">💬 会話/イベント</button>
          <button class="pill" data-cat="town">🏰 街</button>
          <button class="pill" data-cat="inputs">⌨ 入力のみ</button>
        </div>
        <div class="log" id="log"></div>
      </div>
    </div>
  </div>

<script>
  let liveFrames = [];
  let archivedFrames = [];
  let activeSessionId = "live";
  let sessionsList = [];
  let liveStatus = "待機中";

  let showWait = true;
  let filterCat = "all";
  let searchQuery = "";
  let idx = -1;
  let liveMode = true;
  let playing = false;
  let timer = null;
  let speedMs = 250;

  const $ = id => document.getElementById(id);

  function currentRawFrames() {
    return activeSessionId === "live" ? liveFrames : archivedFrames;
  }

  const TOWN_PLACES = new Set([
    "InCastle", "Gilgamesh'sTavern", "Adventure'sInn",
    "Boltac'sTradingPost", "TempleOfCant", "InEdgeOfTown", "TrainingGrounds"
  ]);
  const MAZE_PLACES = new Set(["InMaze", "Camping", "FindTreasureChest", "EnteringMaze"]);

  function matchesCategory(f, cat) {
    if (cat === "all") return true;
    if (cat === "battle") return f.place === "InBattle" || (Array.isArray(f.enemies) && f.enemies.length > 0);
    if (cat === "maze") return MAZE_PLACES.has(f.place);
    if (cat === "town") return TOWN_PLACES.has(f.place);
    if (cat === "event") return Boolean(f.note && f.note.trim()) || (f.eventType === "General" && f.place === "InMaze");
    if (cat === "inputs") return !f.isWait;
    return true;
  }

  function matchesSearch(f, q) {
    if (!q) return true;
    const low = q.toLowerCase();
    if ((f.screen || "").toLowerCase().includes(low)) return true;
    if ((f.note || "").toLowerCase().includes(low)) return true;
    if ((f.input || "").toLowerCase().includes(low)) return true;
    if ((f.place || "").toLowerCase().includes(low)) return true;
    if ((f.pos || "").toLowerCase().includes(low)) return true;
    if (Array.isArray(f.enemies) && f.enemies.some(e => (e.detail || "").toLowerCase().includes(low))) return true;
    return false;
  }

  function visibleFrames() {
    const raw = currentRawFrames();
    const out = [];
    for (let i = 0; i < raw.length; i++) {
      const f = raw[i];
      if (!showWait && f.isWait) continue;
      if (!matchesCategory(f, filterCat)) continue;
      if (!matchesSearch(f, searchQuery)) continue;
      out.push({ f, rawIndex: i });
    }
    return out;
  }

  function esc(s) {
    return String(s ?? "").replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
  }

  function isHalfCode(cp) {
    return cp <= 0x7f || cp === 0x00a5 || cp === 0x203e || (cp >= 0xff61 && cp <= 0xff9f);
  }

  function renderGridHtml(text) {
    const rows = String(text || "").split("\\n");
    return rows.map(row => {
      if (!row) return '<span class="row"> </span>';
      let out = '<span class="row">';
      let asciiBuf = "";
      const flushAscii = () => {
        if (asciiBuf) { out += esc(asciiBuf); asciiBuf = ""; }
      };
      for (const ch of row) {
        const cp = ch.codePointAt(0);
        if (cp <= 0x7f) {
          asciiBuf += ch;
        } else if (isHalfCode(cp)) {
          flushAscii();
          out += '<span class="c1">' + esc(ch) + '</span>';
        } else {
          flushAscii();
          out += '<span class="c2">' + esc(ch) + '</span>';
        }
      }
      flushAscii();
      out += '</span>';
      return out;
    }).join("");
  }

  function formatDate(iso) {
    if (!iso) return "";
    const d = new Date(iso);
    if (Number.isNaN(d.getTime())) return iso;
    const pad = n => String(n).padStart(2, "0");
    return \`\${pad(d.getMonth() + 1)}/\${pad(d.getDate())} \${pad(d.getHours())}:\${pad(d.getMinutes())}\`;
  }

  function activeSessionMeta() {
    if (activeSessionId === "live") return null;
    return sessionsList.find(s => s.id === activeSessionId) || null;
  }

  function refreshSessionControls() {
    const sel = $("sessionSelect");
    const prevVal = activeSessionId;
    const liveOptText = \`🔴 LIVE — 現在のセッション (\${liveFrames.length} frames)\`;
    let htmlOpts = \`<option value="live">\${esc(liveOptText)}</option>\`;
    for (const s of sessionsList) {
      const icon = s.pinned ? "★ [保護]" : "📼";
      const title = s.label ? \`\${s.label} (\${s.scenario})\` : s.scenario;
      const text = \`\${icon} \${formatDate(s.createdAt)} — \${title} (\${s.frameCount} frames)\`;
      htmlOpts += \`<option value="\${esc(s.id)}">\${esc(text)}</option>\`;
    }
    sel.innerHTML = htmlOpts;
    if ([...sel.options].some(o => o.value === prevVal)) {
      sel.value = prevVal;
    } else {
      activeSessionId = "live";
      sel.value = "live";
    }

    const meta = activeSessionMeta();
    const isArchive = meta !== null;
    $("btnPin").disabled = !isArchive;
    $("btnLabel").disabled = !isArchive;
    $("btnDelete").disabled = !isArchive || Boolean(meta && meta.pinned);

    if (meta && meta.pinned) {
      $("btnPin").textContent = "★ 保護中";
      $("btnPin").classList.add("pinned");
      $("btnDelete").title = "保護中のセッションは削除できません（先に保護を解除してください）";
    } else {
      $("btnPin").textContent = "☆ 保護";
      $("btnPin").classList.remove("pinned");
      $("btnDelete").title = "選択中のセッションを削除";
    }

    const dlId = encodeURIComponent(activeSessionId);
    $("btnDownload").href = \`/api/sessions/\${dlId}/download\`;
    $("btnDownload").download = activeSessionId === "live" ? "hizardry-live.jsonl" : activeSessionId;
    $("btnLive").disabled = false;
  }

  function renderLogList() {
    const raw = currentRawFrames();
    const view = visibleFrames();
    const totalRaw = raw.length;
    $("matchBadge").textContent = \`\${view.length} / \${totalRaw} 件\`;

    if (!view.length) {
      $("log").innerHTML = "<div style='color:#8b949e;padding:6px;'>該当するフレームがありません。</div>";
      return;
    }

    // Center log window around current frame if matched, otherwise show nearest window
    let posInView = view.findIndex(v => v.rawIndex === idx);
    if (posInView < 0) {
      posInView = view.findIndex(v => v.rawIndex > idx);
      if (posInView < 0) posInView = view.length - 1;
    }
    const start = Math.max(0, posInView - 30);
    const end = Math.min(view.length, start + 60);
    const rowsHtml = [];
    for (let k = end - 1; k >= start; k--) {
      const { f: item, rawIndex } = view[k];
      const msg = item.note ? \` — \${esc(item.note)}\` : "";
      const cls = ["log-row", item.isWait ? "wait-row" : "", rawIndex === idx ? "current" : ""].filter(Boolean).join(" ");
      const tag = item.isWait ? "<span class='tag-wait'>WAIT</span>" : "";
      rowsHtml.push(\`<div class="\${cls}" data-raw-idx="\${rawIndex}">#\${rawIndex + 1} \${tag}[<b>\${esc(item.input)}</b>] \${esc(item.place)}\${msg}</div>\`);
    }
    $("log").innerHTML = rowsHtml.join("");
  }

  function renderFrame(rawIdx) {
    const raw = currentRawFrames();
    const totalRaw = raw.length;

    if (!totalRaw) {
      idx = -1;
      $("scrubber").max = 0;
      $("scrubber").value = 0;
      $("summary").textContent = "Frame: 0 / 0";
      $("screen").textContent = activeSessionId === "live"
        ? "待機中... AIが hizardry-mcp のツールを呼ぶとここに画面全体がリアルタイム表示されます。"
        : "このセッションにはフレームがありません。";
      $("info").textContent = "フレームなし";
      renderLogList();
      return;
    }
    if (rawIdx < 0) rawIdx = 0;
    if (rawIdx >= totalRaw) rawIdx = totalRaw - 1;
    idx = rawIdx;
    const f = raw[idx];

    $("screen").innerHTML = renderGridHtml(f.screen || "");
    const modeTag = activeSessionId === "live" ? "LIVE" : "履歴";
    $("summary").textContent = \`[\${modeTag}] Frame: \${idx + 1} / \${totalRaw}  |  Inputs: \${f.inputCount ?? 0}\`;
    $("scrubber").max = Math.max(0, totalRaw - 1);
    $("scrubber").value = idx;

    const place = esc(f.place) + (f.pos ? \` (\${esc(f.pos)})\` : "");
    const partyHtml = (f.party || []).map(p => {
      const cls = p.hp <= 0 ? "dead" : (p.status ? "warn" : "ok");
      const st = p.status ? \` [\${esc(p.status)}]\` : "";
      return \`<div class="party-row \${cls}"><span>\${esc(p.name)} Lv\${p.lv} \${esc(p.job)}</span><span>HP \${p.hp}/\${p.maxhp}\${st}</span></div>\`;
    }).join("") || "<div style='color:#8b949e'>なし</div>";

    const enemyHtml = (f.enemies || []).length
      ? f.enemies.map(g => \`<div style="font-family:Consolas,monospace;font-size:12px;">L\${g.line}: \${g.count}体 (活動:\${g.active}) \${esc(g.detail)}</div>\`).join("")
      : "<div style='color:#8b949e'>なし</div>";

    const waitTag = f.isWait ? "<span class='tag-wait'>WAIT</span>" : "";
    $("info").innerHTML =
      \`<div><b>Input:</b> \${waitTag}<code>\${esc(f.input)}</code></div>\` +
      \`<div><b>Place:</b> \${place} | <b>Time:</b> \${f.time ?? 0}</div>\` +
      \`<div><b>Event:</b> \${esc(f.eventType || "")}</div>\` +
      (f.note ? \`<div style="color:#d29922;font-size:12px;margin-top:2px;">\${esc(f.note)}</div>\` : "") +
      \`<div style='margin-top:6px'><b>Party:</b>\${partyHtml}</div>\` +
      \`<div style='margin-top:6px'><b>Enemies:</b>\${enemyHtml}</div>\`;

    renderLogList();
  }

  $("log").addEventListener("click", (e) => {
    const row = e.target.closest(".log-row[data-raw-idx]");
    if (!row) return;
    stopReplay();
    liveMode = false;
    $("btnLive").classList.remove("active");
    renderFrame(parseInt(row.dataset.rawIdx, 10));
  });

  function stopReplay() {
    playing = false;
    if (timer) { clearInterval(timer); timer = null; }
    $("btnPlay").textContent = "▶ 再生";
  }

  function startReplay() {
    stopReplay();
    liveMode = false;
    $("btnLive").classList.remove("active");
    playing = true;
    $("btnPlay").textContent = "⏸ 停止";
    timer = setInterval(() => {
      const raw = currentRawFrames();
      if (idx + 1 < raw.length) renderFrame(idx + 1);
      else stopReplay();
    }, speedMs);
  }

  async function switchSession(sessionId) {
    stopReplay();
    activeSessionId = sessionId;
    if (sessionId === "live") {
      $("liveUpdateAlert").classList.add("hidden");
      liveMode = true;
      $("btnLive").classList.add("active");
      $("statusBadge").textContent = liveStatus;
      refreshSessionControls();
      renderFrame(liveFrames.length ? liveFrames.length - 1 : 0);
      return;
    }

    liveMode = false;
    $("btnLive").classList.remove("active");
    try {
      const res = await fetch(\`/api/sessions/\${encodeURIComponent(sessionId)}\`);
      const data = await res.json();
      archivedFrames = data.frames || [];
      const meta = activeSessionMeta();
      $("statusBadge").textContent = meta && meta.pinned ? "★ 保護セッション閲覧中" : "📼 過去セッション閲覧中";
      refreshSessionControls();
      renderFrame(0);
    } catch (err) {
      $("screen").textContent = "セッション読込エラー: " + err.message;
    }
  }

  async function fetchSessions() {
    try {
      const data = await fetch("/api/sessions").then(r => r.json());
      sessionsList = data.sessions || [];
      refreshSessionControls();
    } catch {}
  }

  // Controls
  $("sessionSelect").onchange = e => switchSession(e.target.value);
  $("liveUpdateAlert").onclick = () => switchSession("live");

  $("btnPin").onclick = async () => {
    const meta = activeSessionMeta();
    if (!meta) return;
    const nextPinned = !meta.pinned;
    await fetch(\`/api/sessions/\${encodeURIComponent(meta.id)}/pin\`, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ pinned: nextPinned })
    });
    await fetchSessions();
    if (activeSessionId === meta.id) {
      $("statusBadge").textContent = nextPinned ? "★ 保護セッション閲覧中" : "📼 過去セッション閲覧中";
    }
  };

  $("btnLabel").onclick = async () => {
    const meta = activeSessionMeta();
    if (!meta) return;
    const nextLabel = window.prompt("このセッションに付けるメモ・ラベルを入力（空欄で解除）:", meta.label || "");
    if (nextLabel === null) return;
    await fetch(\`/api/sessions/\${encodeURIComponent(meta.id)}/pin\`, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ pinned: meta.pinned, label: nextLabel.trim() })
    });
    await fetchSessions();
  };

  $("btnDelete").onclick = async () => {
    const meta = activeSessionMeta();
    if (!meta || meta.pinned) return;
    if (!window.confirm(\`セッション「\${meta.label || meta.scenario}」を削除しますか？\`)) return;
    const r = await fetch(\`/api/sessions/\${encodeURIComponent(meta.id)}\`, { method: "DELETE" });
    if (r.ok) {
      await fetchSessions();
      switchSession("live");
    }
  };

  $("btnClearUnpinned").onclick = async () => {
    const unpinnedCount = sessionsList.filter(s => !s.pinned).length;
    if (unpinnedCount === 0) {
      window.alert("削除できる未保護セッションはありません。");
      return;
    }
    if (!window.confirm(\`未保護の過去セッション \${unpinnedCount} 件をすべて削除しますか？\\n（★保護中のセッションは残ります）\`)) return;
    await fetch("/api/sessions", { method: "DELETE" });
    await fetchSessions();
    if (activeSessionId !== "live" && !sessionsList.some(s => s.id === activeSessionId)) {
      switchSession("live");
    }
  };

  $("btnLive").onclick = () => switchSession("live");
  $("btnReplay").onclick = () => {
    if (!currentRawFrames().length) return;
    renderFrame(0);
    startReplay();
  };
  $("btnPrev").onclick = () => {
    stopReplay();
    liveMode = false;
    $("btnLive").classList.remove("active");
    if (idx > 0) renderFrame(idx - 1);
  };
  $("btnNext").onclick = () => {
    stopReplay();
    liveMode = false;
    $("btnLive").classList.remove("active");
    if (idx + 1 < currentRawFrames().length) renderFrame(idx + 1);
  };
  $("btnPlay").onclick = () => {
    if (playing) stopReplay();
    else startReplay();
  };
  $("speed").oninput = e => {
    speedMs = parseInt(e.target.value, 10);
    $("speedLabel").textContent = speedMs + "ms";
    if (playing) startReplay();
  };
  $("chkWait").onchange = e => {
    showWait = e.target.checked;
    renderLogList();
  };
  $("scrubber").oninput = e => {
    stopReplay();
    liveMode = false;
    $("btnLive").classList.remove("active");
    renderFrame(parseInt(e.target.value, 10));
  };

  // Search & Category Filter (updates log list ONLY without altering current frame!)
  $("searchBox").oninput = e => {
    searchQuery = e.target.value.trim();
    renderLogList();
  };
  $("btnClearSearch").onclick = () => {
    searchQuery = "";
    $("searchBox").value = "";
    renderLogList();
  };
  $("filterPills").addEventListener("click", (e) => {
    const btn = e.target.closest(".pill[data-cat]");
    if (!btn) return;
    filterCat = btn.dataset.cat;
    $("filterPills").querySelectorAll(".pill").forEach(p => p.classList.toggle("active", p === btn));
    renderLogList();
  });

  // Keyboard stepping (ArrowLeft / ArrowRight step unfiltered prev/next when not typing)
  document.addEventListener("keydown", (e) => {
    if (e.target && (e.target.tagName === "INPUT" || e.target.tagName === "TEXTAREA" || e.target.tagName === "SELECT")) return;
    if (e.key === "ArrowLeft") {
      e.preventDefault();
      $("btnPrev").click();
    } else if (e.key === "ArrowRight") {
      e.preventDefault();
      $("btnNext").click();
    }
  });

  // Initial load
  Promise.all([
    fetch("/state").then(r => r.json()),
    fetch("/api/sessions").then(r => r.json())
  ]).then(([stData, sesData]) => {
    liveFrames = stData.frames || [];
    liveStatus = stData.status || "待機中";
    sessionsList = sesData.sessions || [];
    $("statusBadge").textContent = liveStatus;
    refreshSessionControls();
    if (liveFrames.length) renderFrame(liveFrames.length - 1);
  });

  // Live SSE Stream
  const es = new EventSource("/events");
  es.addEventListener("frame", e => {
    const f = JSON.parse(e.data);
    liveFrames.push(f);
    refreshSessionControls();
    if (activeSessionId !== "live") {
      $("liveUpdateAlert").classList.remove("hidden");
      return;
    }
    if (liveMode) {
      renderFrame(liveFrames.length - 1);
    } else {
      $("scrubber").max = Math.max(0, liveFrames.length - 1);
      $("summary").textContent = \`[LIVE] Frame: \${idx + 1} / \${liveFrames.length}  |  Inputs: \${(liveFrames[idx] && liveFrames[idx].inputCount) ?? 0}\`;
      renderLogList();
    }
  });
  es.addEventListener("reset", e => {
    const data = JSON.parse(e.data || "{}");
    liveFrames = [];
    if (data.status) liveStatus = data.status;
    refreshSessionControls();
    if (activeSessionId !== "live") {
      $("liveUpdateAlert").classList.remove("hidden");
      return;
    }
    idx = -1;
    $("screen").textContent = "新セッションを開始しました。フレーム受信中...";
    $("summary").textContent = "Frame: 0 / 0";
    $("info").textContent = "フレーム待機中...";
    $("log").innerHTML = "";
    $("statusBadge").textContent = liveStatus;
  });
  es.addEventListener("status", e => {
    const data = JSON.parse(e.data || "{}");
    if (data.status) {
      liveStatus = data.status;
      if (activeSessionId === "live") $("statusBadge").textContent = liveStatus;
    }
  });
  es.addEventListener("sessions_updated", e => {
    const data = JSON.parse(e.data || "{}");
    if (Array.isArray(data.sessions)) {
      sessionsList = data.sessions;
      refreshSessionControls();
    }
  });
  es.onerror = () => {
    if (activeSessionId === "live") $("statusBadge").textContent = "再接続中...";
  };
</script>
</body>
</html>`;

// ============================================================================
// HTTP Server
// ============================================================================

function readBody(req) {
  return new Promise((resolve, reject) => {
    let body = "";
    req.on("data", c => { body += c.toString("utf8"); });
    req.on("end", () => resolve(body));
    req.on("error", reject);
  });
}

function sendJson(res, code, obj) {
  res.writeHead(code, { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" });
  res.end(JSON.stringify(obj));
}

const server = http.createServer(async (req, res) => {
  const urlObj = new URL(req.url || "/", `http://127.0.0.1:${PORT}`);
  const urlPath = urlObj.pathname;

  if (urlPath === "/" || urlPath === "/index.html") {
    res.writeHead(200, { "Content-Type": "text/html; charset=utf-8", "Cache-Control": "no-store" });
    res.end(html);
    return;
  }

  if (urlPath === "/state") {
    sendJson(res, 200, { status, frames, framesFile: FRAMES_FILE });
    return;
  }

  if (urlPath === "/frames.jsonl") {
    if (!fs.existsSync(FRAMES_FILE)) {
      res.writeHead(200, { "Content-Type": "application/x-ndjson; charset=utf-8" });
      res.end("");
      return;
    }
    res.writeHead(200, { "Content-Type": "application/x-ndjson; charset=utf-8" });
    fs.createReadStream(FRAMES_FILE).pipe(res);
    return;
  }

  if (urlPath === "/events") {
    res.writeHead(200, {
      "Content-Type": "text/event-stream; charset=utf-8",
      "Cache-Control": "no-cache",
      "Connection": "keep-alive"
    });
    res.write(": connected\n\n");
    clients.add(res);
    req.on("close", () => clients.delete(res));
    return;
  }

  // Multi-session REST APIs
  if (urlPath === "/api/sessions" && req.method === "GET") {
    sendJson(res, 200, listAllSessions());
    return;
  }

  if (urlPath === "/api/sessions" && req.method === "DELETE") {
    const meta = readMeta();
    const pinnedSet = new Set(meta.pinned);
    let deleted = 0;
    try {
      for (const f of fs.readdirSync(SESSIONS_DIR)) {
        if (!f.endsWith(".jsonl")) continue;
        if (pinnedSet.has(f)) continue;
        try {
          fs.unlinkSync(path.join(SESSIONS_DIR, f));
          delete meta.labels[f];
          sessionSummaryCache.delete(f);
          deleted++;
        } catch {}
      }
      writeMeta(meta);
    } catch {}
    broadcast("sessions_updated", listAllSessions());
    sendJson(res, 200, { ok: true, deleted });
    return;
  }

  const mPin = /^\/api\/sessions\/([^/]+)\/pin$/.exec(urlPath);
  if (mPin && req.method === "POST") {
    const id = decodeURIComponent(mPin[1]);
    if (!isSafeSessionFilename(id) || !fs.existsSync(path.join(SESSIONS_DIR, id))) {
      sendJson(res, 404, { error: "Session not found" });
      return;
    }
    try {
      const body = JSON.parse((await readBody(req)) || "{}");
      const meta = readMeta();
      const pinnedSet = new Set(meta.pinned);
      if (body.pinned === true) pinnedSet.add(id);
      else if (body.pinned === false) pinnedSet.delete(id);
      meta.pinned = Array.from(pinnedSet);
      if (typeof body.label === "string") {
        if (body.label.trim()) meta.labels[id] = body.label.trim();
        else delete meta.labels[id];
      }
      writeMeta(meta);
      broadcast("sessions_updated", listAllSessions());
      sendJson(res, 200, { ok: true, id, pinned: pinnedSet.has(id), label: meta.labels[id] || "" });
    } catch (err) {
      sendJson(res, 400, { error: err.message });
    }
    return;
  }

  const mDl = /^\/api\/sessions\/([^/]+)\/download$/.exec(urlPath);
  if (mDl && req.method === "GET") {
    const id = decodeURIComponent(mDl[1]);
    const target = id === "live" ? FRAMES_FILE : (isSafeSessionFilename(id) ? path.join(SESSIONS_DIR, id) : null);
    if (!target || !fs.existsSync(target)) {
      res.writeHead(404);
      res.end("Not found");
      return;
    }
    res.writeHead(200, {
      "Content-Type": "application/x-ndjson; charset=utf-8",
      "Content-Disposition": `attachment; filename="${id === "live" ? "hizardry-live.jsonl" : id}"`
    });
    fs.createReadStream(target).pipe(res);
    return;
  }

  const mOne = /^\/api\/sessions\/([^/]+)$/.exec(urlPath);
  if (mOne) {
    const id = decodeURIComponent(mOne[1]);
    if (req.method === "GET") {
      if (id === "live") {
        sendJson(res, 200, { id: "live", frames });
        return;
      }
      if (!isSafeSessionFilename(id)) {
        sendJson(res, 400, { error: "Invalid session id" });
        return;
      }
      const full = path.join(SESSIONS_DIR, id);
      if (!fs.existsSync(full)) {
        sendJson(res, 404, { error: "Session not found" });
        return;
      }
      const parsed = parseJsonlFrames(full);
      sendJson(res, 200, { id, reason: parsed.reason, timestamp: parsed.timestamp, frames: parsed.frames });
      return;
    }

    if (req.method === "DELETE") {
      if (!isSafeSessionFilename(id)) {
        sendJson(res, 400, { error: "Invalid session id" });
        return;
      }
      const full = path.join(SESSIONS_DIR, id);
      if (!fs.existsSync(full)) {
        sendJson(res, 404, { error: "Session not found" });
        return;
      }
      const meta = readMeta();
      const force = urlObj.searchParams.get("force") === "true";
      if (!force && meta.pinned.includes(id)) {
        sendJson(res, 409, { error: "保護中のセッションは削除できません。先に保護を解除してください。" });
        return;
      }
      fs.unlinkSync(full);
      meta.pinned = meta.pinned.filter(p => p !== id);
      delete meta.labels[id];
      writeMeta(meta);
      sessionSummaryCache.delete(id);
      broadcast("sessions_updated", listAllSessions());
      sendJson(res, 200, { ok: true, id });
      return;
    }
  }

  res.writeHead(404);
  res.end("Not found");
});

server.listen(PORT, "127.0.0.1", () => {
  console.log(`Hizardry MCP Live Viewer: http://127.0.0.1:${PORT}`);
  console.log(`Watching: ${FRAMES_FILE}`);
  console.log(`Sessions archive: ${SESSIONS_DIR}`);
});
