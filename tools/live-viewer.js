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
const REPO_ROOT = path.resolve(__dirname, "..");
const WEB_PUBLIC_DIR = path.join(REPO_ROOT, "web", "public");
const FRAMES_FILE = path.join(LIVE_DIR, "frames.jsonl");
const SESSIONS_DIR = path.join(LIVE_DIR, "sessions");
const META_FILE = path.join(SESSIONS_DIR, "meta.json");

const MIME_TYPES = {
  ".html": "text/html; charset=utf-8",
  ".js": "application/javascript; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".json": "application/json; charset=utf-8",
  ".png": "image/png",
  ".jpg": "image/jpeg",
  ".jpeg": "image/jpeg",
  ".webp": "image/webp",
  ".gif": "image/gif",
  ".svg": "image/svg+xml"
};

function serveStaticFile(res, baseDir, relPath) {
  const safeRel = String(relPath || "").replace(/^\/+/, "");
  const resolved = path.resolve(baseDir, safeRel);
  const normBase = path.resolve(baseDir) + path.sep;
  if (resolved !== path.resolve(baseDir) && !resolved.startsWith(normBase)) {
    res.writeHead(403);
    res.end("Forbidden");
    return;
  }
  fs.stat(resolved, (err, st) => {
    if (err || !st.isFile()) {
      res.writeHead(404);
      res.end("Not found");
      return;
    }
    const ext = path.extname(resolved).toLowerCase();
    res.writeHead(200, {
      "Content-Type": MIME_TYPES[ext] || "application/octet-stream",
      "Cache-Control": "no-cache"
    });
    fs.createReadStream(resolved).pipe(res);
  });
}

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
  /* Authentic 16-color CUI ANSI/SGR palette */
  pre#screen .sgr-B { color: #6e7681; }
  pre#screen .sgr-R { color: #ff6b6b; }
  pre#screen .sgr-G { color: #56d364; }
  pre#screen .sgr-Y { color: #f2cc60; }
  pre#screen .sgr-L { color: #6cb6ff; }
  pre#screen .sgr-M { color: #d2a8ff; }
  pre#screen .sgr-C { color: #56d4dd; }
  pre#screen .sgr-W { color: #ffffff; font-weight: 700; }
  pre#screen .sgr-b { color: #30363d; }
  pre#screen .sgr-r { color: #e05252; }
  pre#screen .sgr-g { color: #3fb950; }
  pre#screen .sgr-y { color: #d29922; }
  pre#screen .sgr-l { color: #388bfd; }
  pre#screen .sgr-m { color: #bc8cff; }
  pre#screen .sgr-c { color: #39c5cf; }
  pre#screen .sgr-w { color: #b1bac4; }
  pre#screen .sgr-0 { background-color: #484f58; color: #f0f6fc; }
  pre#screen .sgr-1 { background-color: #b62324; color: #ffffff; }
  pre#screen .sgr-2 { background-color: #238636; color: #ffffff; }
  pre#screen .sgr-3 { background-color: #9e6a03; color: #ffffff; }
  pre#screen .sgr-4 { background-color: #1f6feb; color: #ffffff; }
  pre#screen .sgr-5 { background-color: #8957e5; color: #ffffff; }
  pre#screen .sgr-6 { background-color: #2b8a9e; color: #2b8a9e; }
  pre#screen .sgr-7 { background-color: #d0d7de; color: #0d1117; }

  /* Mode Switcher */
  .mode-group {
    display: inline-flex;
    align-items: center;
    gap: 2px;
    background: #0d1118;
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 2px;
  }
  .mode-btn {
    padding: 4px 9px;
    font-size: 12px;
    border: none;
    background: transparent;
    color: var(--muted);
    border-radius: 4px;
    cursor: pointer;
  }
  .mode-btn.active {
    background: #1f3b5c;
    color: #fff;
    font-weight: 600;
  }
  .badge-fallback {
    background: rgba(210, 153, 34, 0.16);
    border-color: var(--yellow);
    color: var(--gold);
  }

  /* LiveViewer GUI Stage (2D / 3D) */
  .gui-wrap {
    width: 668px;
    max-width: 100%;
    background: #131722;
    border: 1px solid rgba(184, 148, 79, 0.6);
    border-radius: 8px;
    overflow: hidden;
    box-shadow: 0 8px 24px rgba(0, 0, 0, 0.5);
  }
  .gui-hdr {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 6px 12px;
    background: #171b28;
    border-bottom: 1px solid var(--border);
    font-size: 13px;
  }
  .gui-place { font-weight: 700; color: var(--gold); }
  .gui-floor { font-size: 12px; color: var(--muted); }
  .gui-stage-outer {
    background: #06070b;
    padding: 8px 12px;
    display: flex;
    justify-content: center;
    align-items: center;
    position: relative;
  }
  .stage-frame {
    position: relative;
    width: 640px;
    height: 400px;
    max-width: 100%;
    aspect-ratio: 16 / 10;
    background: #040509;
    border: 1px solid #262c3f;
    border-radius: 4px;
    overflow: hidden;
  }
  .stage-frame.hit-flash {
    border-color: #541216;
    box-shadow: 0 0 0 1px rgba(72, 10, 14, 0.45), inset 0 0 46px rgba(64, 6, 10, 0.58);
  }
  .stage-frame.hit-flash::after {
    content: "";
    position: absolute;
    inset: 0;
    background: radial-gradient(ellipse at center, transparent 52%, rgba(56, 5, 8, 0.44) 100%);
    pointer-events: none;
    z-index: 20;
  }
  .scene-bg, .maze-canvas {
    position: absolute;
    inset: 0;
    width: 100%;
    height: 100%;
    display: block;
  }
  .scene-bg { object-fit: cover; filter: contrast(1.06) brightness(0.92); }
  .hud3d-badges {
    position: absolute;
    top: 8px;
    left: 10px;
    right: 10px;
    display: flex;
    justify-content: space-between;
    pointer-events: none;
    font-family: Consolas, monospace;
    font-size: 11px;
    text-shadow: 0 1px 4px rgba(0, 0, 0, 0.9);
  }
  .hud3d-center-msg {
    position: absolute;
    top: 50%;
    left: 50%;
    transform: translate(-50%, -50%);
    color: rgba(200, 210, 232, 0.72);
    font-size: 15px;
    pointer-events: none;
  }
  .battle-layer {
    position: absolute;
    inset: 0;
    display: flex;
    align-items: flex-end;
    justify-content: center;
    padding: 6px 12px;
    pointer-events: none;
    z-index: 8;
  }
  .enemy-stage {
    display: flex;
    flex-direction: column;
    align-items: center;
    justify-content: flex-end;
    max-width: 72%;
    max-height: 82%;
  }
  .enemy-sprite-img {
    max-width: 245px;
    max-height: 225px;
    object-fit: contain;
    filter: drop-shadow(0 8px 16px rgba(0, 0, 0, 0.92)) drop-shadow(0 0 5px rgba(0, 0, 0, 0.7));
  }
  .battle-layer.enemy-hit .enemy-sprite-img,
  .battle-layer.enemy-hit .enemy-sprite-ascii {
    filter: sepia(0.32) saturate(1.45) hue-rotate(-36deg) brightness(0.72) contrast(1.04) drop-shadow(0 8px 16px rgba(0, 0, 0, 0.92));
  }
  .enemy-sprite-ascii {
    margin: 0;
    padding: 6px 10px;
    font-family: Consolas, "MS Gothic", monospace;
    font-size: 11px;
    line-height: 1.08;
    color: #edf2ff;
    white-space: pre;
    background: rgba(6, 8, 14, 0.45);
    border-radius: 6px;
  }
  .enemy-roster-box {
    position: absolute;
    top: 26px;
    left: 50%;
    transform: translateX(-50%);
    width: 536px;
    max-width: calc(100% - 24px);
    min-height: 92px;
    padding: 7px 14px;
    border-radius: 5px;
    background: rgba(8, 10, 18, 0.86);
    border: 1px solid rgba(230, 194, 120, 0.6);
    box-shadow: 0 4px 16px rgba(0, 0, 0, 0.78);
    display: flex;
    flex-direction: column;
    gap: 2px;
    font-family: Consolas, "MS Gothic", monospace;
    font-size: 13px;
    line-height: 1.42;
    pointer-events: none;
    z-index: 12;
  }
  .enemy-roster-row {
    display: grid;
    grid-template-columns: 24px 28px 1fr 48px;
    align-items: center;
    gap: 6px;
    color: #f0f4ff;
  }
  .enemy-roster-row.enemy-roster-dim { opacity: 0.62; }
  .er-line { color: var(--gold); font-weight: 700; }
  .er-total { text-align: right; color: #f0b878; font-weight: 700; }
  .er-name { color: #f3d796; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .er-active { text-align: right; color: #cfe0ff; }
  .pic-img {
    position: absolute;
    left: 50%;
    bottom: 4px;
    transform: translateX(-50%);
    max-width: 240px;
    max-height: 235px;
    object-fit: contain;
    filter: drop-shadow(0 8px 16px rgba(0, 0, 0, 0.92));
    pointer-events: none;
    z-index: 9;
  }
  .pic-ascii {
    position: absolute;
    left: 50%;
    bottom: 8px;
    transform: translateX(-50%);
    margin: 0;
    padding: 8px 12px;
    background: rgba(8, 10, 16, 0.65);
    border: 1px solid rgba(184, 148, 79, 0.5);
    border-radius: 6px;
    font-family: Consolas, "MS Gothic", monospace;
    font-size: 10px;
    line-height: 1.08;
    color: #f0f4ff;
    white-space: pre;
    z-index: 9;
  }
  .flash-banner {
    position: absolute;
    top: 12px;
    left: 50%;
    transform: translateX(-50%);
    background: rgba(12, 15, 25, 0.9);
    border: 1px solid var(--gold);
    color: #f3d796;
    padding: 4px 14px;
    border-radius: 999px;
    font-family: Consolas, monospace;
    font-weight: 700;
    font-size: 13px;
    white-space: pre-wrap;
    max-width: 90%;
    z-index: 15;
  }
  .overlay-card {
    position: absolute;
    inset: 12px;
    background: rgba(11, 14, 22, 0.95);
    border: 1px solid rgba(184, 148, 79, 0.65);
    border-radius: 6px;
    padding: 10px 12px;
    overflow: auto;
    z-index: 25;
    display: flex;
    flex-direction: column;
    align-items: center;
    gap: 6px;
  }
  .overlay-title { font-weight: 700; color: var(--gold); font-size: 13px; }
  .gui-party-panel {
    background: #101420;
    border-top: 1px solid var(--border);
    padding: 5px 10px 7px;
    font-family: Consolas, "MS Gothic", monospace;
  }
  .gui-party-hdr, .gui-party-row {
    display: grid;
    grid-template-columns: 20px minmax(110px, 1.4fr) minmax(82px, 1fr) 34px 38px minmax(120px, 1.15fr) minmax(74px, 0.9fr);
    align-items: center;
    gap: 6px;
    padding: 0 6px;
  }
  .gui-party-hdr {
    height: 18px;
    margin-bottom: 3px;
    font-size: 10px;
    color: var(--muted);
    border-bottom: 1px solid #22283a;
  }
  .gui-party-rows { display: flex; flex-direction: column; gap: 3px; }
  .gui-party-row {
    height: 24px;
    background: #171c2b;
    border: 1px solid #252c40;
    border-radius: 4px;
    font-size: 11.5px;
    box-sizing: border-box;
  }
  .gui-party-row.empty { opacity: 0.34; background: #131724; border-color: #1c2233; }
  .gp-num { color: var(--gold); font-weight: 700; }
  .gp-name { color: #f3d796; font-weight: 700; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .gui-party-row.empty .gp-name { color: var(--muted); font-weight: 400; }
  .gp-class { color: var(--muted); font-size: 11px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .gp-lv, .gp-ac { text-align: right; }
  .gp-hp { display: flex; flex-direction: column; gap: 2px; }
  .gp-hp-nums { text-align: right; font-size: 10.5px; line-height: 1; }
  .gp-hp-track { display: block; height: 3px; background: #090b12; border-radius: 2px; overflow: hidden; }
  .gp-hp-fill { display: block; height: 100%; }
  .gp-st { text-align: right; font-size: 11px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .gp-st-ok { color: var(--green); }
  .gp-st-cmd { color: #f3d796; font-weight: 700; }
  .gp-st-bad { color: var(--red); font-weight: 700; }

  .gui-bottom-split {
    display: grid;
    grid-template-columns: 196px 1fr;
    gap: 8px;
    padding: 8px 10px 10px;
    background: #0f131d;
    border-top: 1px solid var(--border);
  }
  .gui-minimap-box {
    background: #141926;
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 4px 6px 6px;
    display: flex;
    flex-direction: column;
    align-items: center;
  }
  .gui-sub-hdr {
    width: 100%;
    display: flex;
    justify-content: space-between;
    font-size: 11px;
    font-weight: 600;
    color: var(--gold);
    margin-bottom: 4px;
  }
  #guiMinimap {
    display: block;
    background: #080a10;
    border: 1px solid #242a3d;
    border-radius: 4px;
  }
  .gui-msg-box {
    background: #141926;
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 6px 9px;
    display: flex;
    flex-direction: column;
    gap: 5px;
    min-height: 152px;
    max-height: 190px;
  }
  .gui-msg-content {
    flex: 1;
    overflow-y: auto;
    font-family: Consolas, "MS Gothic", monospace;
    font-size: 12px;
    line-height: 1.5;
    white-space: pre-wrap;
    color: #edf0f8;
  }
  .gui-cmd-content {
    font-family: Consolas, "MS Gothic", monospace;
    font-size: 11.5px;
    line-height: 1.4;
    white-space: pre-wrap;
    color: #b7c3db;
    border-top: 1px dashed #29324a;
    padding-top: 4px;
    max-height: 68px;
    overflow-y: auto;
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

  <!-- Multi-Session Switcher & View Mode Bar -->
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
    <span style="margin-left:auto;display:inline-flex;align-items:center;gap:6px;">
      <label>表示:</label>
      <div class="mode-group" id="viewModeGroup">
        <button class="mode-btn" data-mode="cui">CUI</button>
        <button class="mode-btn" data-mode="gui2d">2D GUI</button>
        <button class="mode-btn" data-mode="gui3d">3D GUI</button>
      </div>
      <span class="badge badge-fallback hidden" id="guiFallbackNotice">旧ログ形式のため CUI で表示中</span>
    </span>
  </div>

  <div class="layout">
    <div>
      <div class="screen-wrap" id="cuiWrap">
        <pre id="screen">待機中... AIが hizardry-mcp のツールを呼ぶとここに画面全体がリアルタイム表示されます。</pre>
      </div>

      <div class="gui-wrap hidden" id="guiWrap">
        <div class="gui-hdr">
          <span class="gui-place" id="guiPlaceLabel">—</span>
          <span class="gui-floor" id="guiFloorLabel"></span>
        </div>
        <div class="gui-stage-outer">
          <div class="stage-frame" id="guiStageFrame">
            <img id="guiBgImage" class="scene-bg hidden" alt="Scene Background" />
            <canvas id="guiMaze2d" width="640" height="400" class="maze-canvas hidden"></canvas>
            <canvas id="guiMaze3d" width="640" height="400" class="maze-canvas hidden"></canvas>
            <div id="guiHud3d" class="hud3d-badges hidden"></div>
            <div id="guiBattleLayer" class="battle-layer hidden"></div>
            <div id="guiEnemyRoster" class="enemy-roster-box hidden"></div>
            <img id="guiPicImg" class="pic-img hidden" alt="Picture" />
            <pre id="guiPicAscii" class="pic-ascii hidden"></pre>
            <div id="guiFlashBanner" class="flash-banner hidden"></div>
            <div id="guiMapOverlay" class="overlay-card hidden">
              <div class="overlay-title" id="guiMapTitle">AUTOMAP</div>
              <canvas id="guiFullMap" width="520" height="330"></canvas>
            </div>
            <div id="guiStatusOverlay" class="overlay-card hidden"></div>
          </div>
        </div>
        <div class="gui-party-panel">
          <div class="gui-party-hdr">
            <span>#</span><span>NAME</span><span>CLASS</span><span style="text-align:right">LV</span><span style="text-align:right">AC</span><span style="text-align:right">HP</span><span style="text-align:right">STATUS</span>
          </div>
          <div id="guiPartyRows" class="gui-party-rows"></div>
        </div>
        <div class="gui-bottom-split">
          <div class="gui-minimap-box">
            <div class="gui-sub-hdr">
              <span>ミニマップ</span>
              <span id="guiCompass">—</span>
            </div>
            <canvas id="guiMinimap" width="180" height="130"></canvas>
          </div>
          <div class="gui-msg-box">
            <div class="gui-sub-hdr">
              <span>メッセージ / コマンド</span>
              <span id="guiInputTag" style="color:var(--accent);font-family:Consolas,monospace;"></span>
            </div>
            <div id="guiMsgContent" class="gui-msg-content"></div>
            <div id="guiCmdContent" class="gui-cmd-content hidden"></div>
          </div>
        </div>
      </div>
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

<script src="/assets/maze2d.js"></script>
<script src="/assets/maze3d.js"></script>
<script>
  let liveFrames = [];
  let archivedFrames = [];
  let activeSessionId = "live";
  let sessionsList = [];
  let liveStatus = "待機中";

  let viewMode = (function() {
    try {
      const saved = localStorage.getItem("hizardry_live_view_mode");
      if (saved === "cui" || saved === "gui2d" || saved === "gui3d") return saved;
    } catch {}
    return "cui";
  })();
  let lastGuiSceneY = 0;

  let showWait = true;
  let filterCat = "all";
  let searchQuery = "";
  let idx = -1;
  let liveMode = true;
  let playing = false;
  let timer = null;
  let speedMs = 250;

  const PLACE_LABELS = {
    InCastle: "城下町",
    Tavern: "酒場",
    Inn: "冒険者の宿",
    TradingPost: "商店",
    Temple: "寺院",
    InEdgeOfTown: "町外れ",
    TrainingGrounds: "訓練場",
    EnteringMaze: "迷宮入口",
    TotalAnnihilation: "全滅",
    InMaze: "迷宮探索",
    InBattle: "戦闘中",
    FindTreasureChest: "宝箱",
    Camping: "キャンプ"
  };

  const $ = id => document.getElementById(id);

  function syncViewModeButtons() {
    $("viewModeGroup").querySelectorAll(".mode-btn[data-mode]").forEach(btn => {
      btn.classList.toggle("active", btn.dataset.mode === viewMode);
    });
  }
  syncViewModeButtons();

  $("viewModeGroup").addEventListener("click", (e) => {
    const btn = e.target.closest(".mode-btn[data-mode]");
    if (!btn) return;
    viewMode = btn.dataset.mode;
    try { localStorage.setItem("hizardry_live_view_mode", viewMode); } catch {}
    syncViewModeButtons();
    if (viewMode !== "gui3d" && window.HizardryMaze3D) window.HizardryMaze3D.stop();
    if (idx >= 0) renderFrame(idx);
  });

  function currentRawFrames() {
    return activeSessionId === "live" ? liveFrames : archivedFrames;
  }

  const TOWN_PLACES = new Set([
    "InCastle", "Tavern", "Inn",
    "TradingPost", "Temple", "InEdgeOfTown", "TrainingGrounds",
    "Gilgamesh'sTavern", "Adventure'sInn", "Boltac'sTradingPost", "TempleOfCant"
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

  function renderGridHtml(text, sgrText) {
    const rows = String(text || "").split("\\n");
    const sgrRows = sgrText ? String(sgrText).split("\\n") : null;
    return rows.map((row, rIdx) => {
      if (!row) return '<span class="row"> </span>';
      const chars = Array.from(row);
      const sgrChars = sgrRows ? Array.from(sgrRows[rIdx] || "") : null;
      let out = '<span class="row">';
      let asciiBuf = "";
      const flushAscii = () => {
        if (asciiBuf) { out += esc(asciiBuf); asciiBuf = ""; }
      };
      for (let i = 0; i < chars.length; i++) {
        const ch = chars[i];
        const code = sgrChars ? (sgrChars[i] || ".") : ".";
        const hasColor = code !== "." && code !== " ";
        const cp = ch.codePointAt(0);
        if (!hasColor && cp <= 0x7f) {
          asciiBuf += ch;
        } else {
          flushAscii();
          const wCls = isHalfCode(cp) ? "c1" : "c2";
          const cCls = hasColor ? (' sgr-' + code) : '';
          out += '<span class="' + wCls + cCls + '">' + esc(ch) + '</span>';
        }
      }
      flushAscii();
      out += '</span>';
      return out;
    }).join("");
  }

  function normUrl(p) {
    if (!p) return "";
    if (p.startsWith("http://") || p.startsWith("https://") || p.startsWith("/")) return p;
    return "/" + p.replace(/^\\/+/, "");
  }

  function renderGuiPanel(f) {
    const g = f.gui;
    const use3d = (viewMode === "gui3d") && window.HizardryMaze3D && window.HizardryMaze3D.isSupported();
    const pName = f.place || "";
    const ev = (g && g.event) || {};
    const disp = ev.display || {};
    const mv = g && g.mazeView;
    const eff = (g && g.effects) || null;

    $("guiPlaceLabel").textContent = f.placeLabel || PLACE_LABELS[pName] || pName || "—";
    $("guiFloorLabel").textContent = (mv && mv.floorName) ? mv.floorName : "";
    $("guiInputTag").textContent = (f.isWait ? "WAIT " : "") + "[" + (f.input || "") + "]";

    const inDungeon = ["InMaze", "InBattle", "FindTreasureChest", "Camping"].includes(pName);
    const elBg = $("guiBgImage");
    const elM2 = $("guiMaze2d");
    const elM3 = $("guiMaze3d");
    const elHud3 = $("guiHud3d");

    if (inDungeon && mv) {
      elBg.classList.add("hidden");
      if (use3d && window.HizardryMaze3D && window.HizardryMaze3D.updateFrame(elM3, mv, eff)) {
        elM2.classList.add("hidden");
        elM3.classList.remove("hidden");
        const leftBadge = mv.superLight ? '<span style="color:#8ce0ff">✦ LOMILWA</span>' : (mv.onLight ? '<span style="color:#ffe29e">☀ MILWA</span>' : '<span></span>');
        const rightBadge = mv.isInfinite ? '<span style="color:#c4b5fd">∞ ENDLESS · 3D</span>' : '<span style="color:#9aa8c7">3D WebGL</span>';
        const centerMsg = mv.inStone ? '<div class="hud3d-center-msg" style="color:#e05252">IN SOLID ROCK !!</div>'
                        : mv.inDark  ? '<div class="hud3d-center-msg">— 暗闇 (DARK ZONE) —</div>' : '';
        elHud3.innerHTML = leftBadge + rightBadge + centerMsg;
        elHud3.classList.remove("hidden");
      } else {
        if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
        elM3.classList.add("hidden");
        elHud3.classList.add("hidden");
        elM2.classList.remove("hidden");
        if (window.HizardryMaze2D) window.HizardryMaze2D.renderMaze2D(elM2, mv);
      }
    } else if (g && g.backgroundPath) {
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
      elM2.classList.add("hidden");
      elM3.classList.add("hidden");
      elHud3.classList.add("hidden");
      const src = normUrl(g.backgroundPath);
      if (elBg.getAttribute("src") !== src) elBg.src = src;
      elBg.classList.remove("hidden");
    } else {
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
      elM2.classList.add("hidden");
      elM3.classList.add("hidden");
      elHud3.classList.add("hidden");
      elBg.classList.add("hidden");
    }

    // Lead enemy group sprite + CUI-style All-Groups Roster Box
    const elBattle = $("guiBattleLayer");
    const elRoster = $("guiEnemyRoster");
    const enemyVis = (g && g.enemyVisuals) || [];
    if (pName === "InBattle" && enemyVis.length > 0) {
      const lead = enemyVis.find(x => x.aliveCount > 0) || enemyVis[0];
      elBattle.innerHTML = "";
      const stage = document.createElement("div");
      stage.className = "enemy-stage";
      if (lead.imagePath) {
        const img = document.createElement("img");
        img.className = "enemy-sprite-img";
        img.src = normUrl(lead.imagePath);
        img.alt = lead.displayName || "Enemy";
        stage.appendChild(img);
      } else if (lead.ascii) {
        const pre = document.createElement("pre");
        pre.className = "enemy-sprite-ascii";
        pre.textContent = lead.ascii;
        stage.appendChild(pre);
      }
      elBattle.appendChild(stage);
      elBattle.classList.remove("hidden");

      const rows = enemyVis.slice(0, 4).map((grp, gi) => {
        const ln = grp.line ?? (gi + 1);
        const tot = grp.count ?? 0;
        const act = (grp.activeCount !== undefined && grp.activeCount !== null) ? grp.activeCount : (grp.aliveCount ?? tot);
        const dimCls = act === 0 ? " enemy-roster-dim" : "";
        return \`<div class="enemy-roster-row\${dimCls}"><span class="er-line">\${ln})</span><span class="er-total">\${tot}</span><span class="er-name">\${esc(grp.displayName || "")}</span><span class="er-active">(\${act})</span></div>\`;
      }).join("");
      elRoster.innerHTML = rows;
      elRoster.classList.remove("hidden");
    } else {
      elBattle.classList.add("hidden");
      elRoster.classList.add("hidden");
    }

    // NPC / Event picture overlay
    const elPicImg = $("guiPicImg");
    const elPicAscii = $("guiPicAscii");
    if (g && g.pictureImagePath && pName !== "InBattle") {
      const pSrc = normUrl(g.pictureImagePath);
      if (elPicImg.getAttribute("src") !== pSrc) elPicImg.src = pSrc;
      elPicImg.classList.remove("hidden");
      elPicAscii.classList.add("hidden");
    } else if (g && g.pictureAscii && pName !== "InBattle") {
      elPicImg.classList.add("hidden");
      elPicAscii.textContent = g.pictureAscii;
      elPicAscii.classList.remove("hidden");
    } else {
      elPicImg.classList.add("hidden");
      elPicAscii.classList.add("hidden");
    }

    // Flash banner
    const elFlash = $("guiFlashBanner");
    if (disp.flashBox) {
      elFlash.textContent = disp.flashBox.trim();
      elFlash.classList.remove("hidden");
    } else {
      elFlash.classList.add("hidden");
    }

    // Visual effects (frame shake, enemy hit shake, stairs scroll)
    const fOff = (eff && Array.isArray(eff.frame)) ? eff.frame : [0, 0];
    const eOff = (eff && Array.isArray(eff.enemy)) ? eff.enemy : [0, 0];
    const sOff = (eff && Array.isArray(eff.scene)) ? eff.scene : [0, 0];
    const fx = Number(fOff[0]) || 0, fy = Number(fOff[1]) || 0;
    const ex = Number(eOff[0]) || 0, ey = Number(eOff[1]) || 0;
    const sy = Number(sOff[1]) || 0;

    const elFrame = $("guiStageFrame");
    elFrame.style.transform = (fx || fy) ? \`translate(\${fx * 7}px, \${fy * 7}px)\` : "";
    elFrame.classList.toggle("hit-flash", pName === "InBattle" && (fx !== 0 || fy !== 0));
    elBattle.style.transform = (ex || ey) ? \`translate(\${ex * 10}px, \${ey * 10}px)\` : "";
    elBattle.classList.toggle("enemy-hit", ex !== 0 || ey !== 0);

    const activeCanvas = (use3d && inDungeon && mv) ? elM3 : elM2;
    const otherCanvas = (activeCanvas === elM3) ? elM2 : elM3;
    otherCanvas.style.transition = "";
    otherCanvas.style.transform = "";
    const stairsY = (fx === 0 && fy === 0) ? sy : 0;
    if (stairsY !== 0 || lastGuiSceneY !== 0) {
      const pxY = Math.round((stairsY / 20) * 400);
      if (Math.abs(stairsY - lastGuiSceneY) > 15) {
        activeCanvas.style.transition = "none";
        activeCanvas.style.transform = \`translateY(\${pxY}px)\`;
        void activeCanvas.offsetHeight;
      } else {
        activeCanvas.style.transition = "transform 55ms linear";
        activeCanvas.style.transform = stairsY === 0 ? "" : \`translateY(\${pxY}px)\`;
      }
    } else {
      activeCanvas.style.transition = "";
      activeCanvas.style.transform = "";
    }
    lastGuiSceneY = stairsY;

    // Automap overlay (ShowMap)
    const elMapOv = $("guiMapOverlay");
    if (ev.type === "ShowMap" && mv && window.HizardryMaze2D) {
      $("guiMapTitle").textContent = ev.message || mv.floorName || "AUTOMAP";
      window.HizardryMaze2D.renderMiniMap2D($("guiFullMap"), mv, "AlwaysN", true);
      elMapOv.classList.remove("hidden");
    } else {
      elMapOv.classList.add("hidden");
    }

    // Status sheet overlay (ShowStatus)
    const elStOv = $("guiStatusOverlay");
    if (ev.type === "ShowStatus" && g && g.statusScreen && g.statusScreen.character) {
      const c = g.statusScreen.character;
      const bp = c.baseParam || {};
      const itemsStr = (c.items || []).map(it => \`\${it.slot}) \${it.equipped ? "★" : ""}\${it.identified ? it.name : it.nameUndetermined}\`).join("\\n") || "(なし)";
      elStOv.innerHTML =
        \`<div class="overlay-title">\${esc(c.name)} — \${esc(c.alignment)} \${esc(c.race)} \${esc(c.job)} LV \${c.lv}</div>\` +
        \`<div style="font-family:Consolas,monospace;font-size:12px;width:100%;display:grid;grid-template-columns:1fr 1fr;gap:8px;">\` +
        \`<div>HP: \${c.hp}/\${c.maxhp}  AC: \${c.ac}<br>EXP: \${c.exp} / Next: \${c.nextLvExp}<br>GOLD: \${c.gold} GP<br>STR:\${bp.str} IQ:\${bp.iq} PIE:\${bp.pie}<br>VIT:\${bp.vit} AGI:\${bp.agi} LUK:\${bp.luk}</div>\` +
        \`<pre style="margin:0;white-space:pre-wrap;font-size:11px;color:#dce4f7;">\${esc(itemsStr)}</pre>\` +
        \`</div>\`;
      elStOv.classList.remove("hidden");
    } else {
      elStOv.classList.add("hidden");
    }

    // Classic 6-row fixed-height Party Table
    const party = f.party || [];
    const rowsHtml = [];
    for (let i = 0; i < 6; i++) {
      const p = party[i];
      if (!p) {
        rowsHtml.push(\`<div class="gui-party-row empty"><span class="gp-num">\${i + 1}</span><span class="gp-name">—</span><span></span><span></span><span></span><span></span><span></span></div>\`);
      } else {
        const ratio = p.maxhp > 0 ? Math.max(0, Math.min(100, (p.hp / p.maxhp) * 100)) : 0;
        const hpCol = ratio > 50 ? "#3fb950" : ratio > 22 ? "#d29922" : "#f85149";
        let stTxt = "OK", stCls = "gp-st-ok";
        if (p.battleCommand) { stTxt = p.battleCommand; stCls = "gp-st-cmd"; }
        else if (p.statusText) { stTxt = p.statusText; stCls = "gp-st-bad"; }
        else if (p.status) { stTxt = p.status; stCls = "gp-st-bad"; }
        const clsText = p.alignment ? \`\${p.alignment}-\${p.job}\` : (p.job || "");
        const acText = (p.ac !== undefined && p.ac !== null) ? p.ac : "—";
        rowsHtml.push(
          \`<div class="gui-party-row">\` +
          \`<span class="gp-num">\${i + 1}</span>\` +
          \`<span class="gp-name">\${esc(p.name)}</span>\` +
          \`<span class="gp-class">\${esc(clsText)}</span>\` +
          \`<span class="gp-lv">\${p.lv}</span>\` +
          \`<span class="gp-ac">\${acText}</span>\` +
          \`<span class="gp-hp"><span class="gp-hp-nums">\${p.hp}/\${p.maxhp}</span><span class="gp-hp-track"><span class="gp-hp-fill" style="width:\${ratio}%;background:\${hpCol};"></span></span></span>\` +
          \`<span class="gp-st \${stCls}">\${esc(stTxt)}</span>\` +
          \`</div>\`
        );
      }
    }
    $("guiPartyRows").innerHTML = rowsHtml.join("");

    // Live Mini-Map
    $("guiCompass").textContent = (mv && mv.position && mv.position.direction) || "—";
    if (window.HizardryMaze2D) {
      window.HizardryMaze2D.renderMiniMap2D($("guiMinimap"), mv, (g && g.minimapType) || "Normal", false);
    }

    // Message & Command Box
    const msgParts = [];
    if (disp.flashBox && (ev.type === "ShowStatus" || disp.flashBox.includes("\\n"))) msgParts.push(disp.flashBox.trim());
    if (disp.messageBox) msgParts.push(disp.messageBox);
    if (ev.type === "ShowMap" && ev.message) msgParts.push(ev.message);
    if (!msgParts.length && f.note) msgParts.push(f.note);
    $("guiMsgContent").textContent = msgParts.join("\\n\\n") || (pName === "InMaze" ? "(迷宮探索中)" : "");

    const elCmd = $("guiCmdContent");
    if (disp.commandBox) {
      elCmd.textContent = disp.commandBox.trim();
      elCmd.classList.remove("hidden");
    } else {
      elCmd.textContent = "";
      elCmd.classList.add("hidden");
    }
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
      $("cuiWrap").classList.remove("hidden");
      $("guiWrap").classList.add("hidden");
      $("guiFallbackNotice").classList.add("hidden");
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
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

    const wantGui = (viewMode === "gui2d" || viewMode === "gui3d");
    const hasGui = Boolean(f && f.gui);
    const showGui = wantGui && hasGui;

    $("guiFallbackNotice").classList.toggle("hidden", !(wantGui && !hasGui));
    $("cuiWrap").classList.toggle("hidden", showGui);
    $("guiWrap").classList.toggle("hidden", !showGui);

    if (showGui) {
      renderGuiPanel(f);
    } else {
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
      $("screen").innerHTML = renderGridHtml(f.screen || "", f.screenSgr || "");
    }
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

  // Static renderer modules & game visual assets for GUI 2D/3D mode
  if (urlPath === "/assets/maze2d.js") {
    serveStaticFile(res, WEB_PUBLIC_DIR, "maze2d.js");
    return;
  }
  if (urlPath === "/assets/maze3d.js") {
    serveStaticFile(res, WEB_PUBLIC_DIR, "maze3d.js");
    return;
  }
  if (urlPath.startsWith("/res/")) {
    serveStaticFile(res, path.join(REPO_ROOT, "res"), decodeURIComponent(urlPath.slice("/res/".length)));
    return;
  }
  if (urlPath.startsWith("/scenarios/")) {
    serveStaticFile(res, path.join(REPO_ROOT, "scenarios"), decodeURIComponent(urlPath.slice("/scenarios/".length)));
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
