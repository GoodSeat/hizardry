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

let frames = [];
let status = "待機中";
let readOffset = 0;
let partialLine = "";
const clients = new Set();

function broadcast(eventName, data) {
  const payload = `event: ${eventName}\ndata: ${JSON.stringify(data)}\n\n`;
  for (const res of clients) {
    try { res.write(payload); } catch {}
  }
}

function handleRecord(rec) {
  if (!rec || typeof rec !== "object") return;
  if (rec.type === "reset") {
    frames = [];
    status = rec.reason ? `プレイ中 (${rec.reason})` : "プレイ中";
    broadcast("reset", { status });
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

  // File was truncated or recreated -> restart reading from byte 0
  if (stat.size < readOffset) {
    resetState();
    broadcast("reset", { status: "新セッション開始" });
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
      } catch {
        // Ignore malformed/partial line until complete
      }
    }
  } catch {
    // Retry on next poll tick
  }
}

// Initial load & file watching (watch + polling fallback for Windows reliability)
fs.mkdirSync(LIVE_DIR, { recursive: true });
pollFramesFile();
try {
  fs.watch(LIVE_DIR, () => pollFramesFile());
} catch {}
setInterval(pollFramesFile, 200);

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
    --green: #3fb950;
    --red: #f85149;
    --yellow: #d29922;
  }
  * { box-sizing: border-box; }
  body {
    margin: 0;
    padding: 16px;
    background: var(--bg);
    color: var(--text);
    font-family: "Segoe UI", "Yu Gothic UI", sans-serif;
  }
  header {
    display: flex;
    align-items: center;
    justify-content: space-between;
    margin-bottom: 12px;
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
  .meta { font-size: 12px; color: var(--muted); }
  .layout {
    display: grid;
    grid-template-columns: auto 1fr;
    gap: 16px;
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
    gap: 12px;
    min-width: 300px;
  }
  .card {
    background: var(--panel);
    border: 1px solid var(--border);
    border-radius: 8px;
    padding: 12px;
  }
  .card h2 {
    margin: 0 0 8px 0;
    font-size: 12px;
    color: var(--muted);
    text-transform: uppercase;
    letter-spacing: 0.6px;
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
    padding: 6px 10px;
    cursor: pointer;
    font-size: 12px;
    text-decoration: none;
  }
  button:hover, a.btn:hover { border-color: var(--accent); }
  button.active { background: #1f3b5c; border-color: var(--accent); }
  input[type="range"] { width: 100%; margin-top: 8px; }
  .kv { font-size: 13px; line-height: 1.55; }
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
    max-height: 290px;
    overflow-y: auto;
    font-family: Consolas, monospace;
    font-size: 12px;
    line-height: 1.45;
  }
  .log div { padding: 2px 0; border-bottom: 1px solid #1d222c; }
  .log div.wait-row { color: #9da7b3; }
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
    margin-top: 8px;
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
      <h1>Hizardry MCP Live Viewer <span class="badge" id="statusBadge">接続中...</span></h1>
      <div class="meta">監視中: ${FRAMES_FILE.replace(/\\/g, "\\\\")}</div>
    </div>
    <div class="kv" id="summary">Frame: 0 / 0</div>
  </header>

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
          <a class="btn" href="/frames.jsonl" download="hizardry-frames.jsonl">JSONL保存</a>
        </div>
        <div class="kv" style="margin-top:8px;">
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
        <h2>最近の入力 / イベントログ</h2>
        <div class="log" id="log"></div>
      </div>
    </div>
  </div>

<script>
  let frames = [];
  let showWait = true;
  let idx = -1;
  let liveMode = true;
  let playing = false;
  let timer = null;
  let speedMs = 250;

  const $ = id => document.getElementById(id);

  function visibleFrames() {
    return showWait ? frames : frames.filter(f => !f.isWait);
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

  function renderFrame(i) {
    const view = visibleFrames();
    if (!view.length) return;
    if (i < 0) i = 0;
    if (i >= view.length) i = view.length - 1;
    idx = i;
    const f = view[i];
    $("screen").innerHTML = renderGridHtml(f.screen || "");
    $("summary").textContent = \`Frame: \${i + 1} / \${view.length} (全\${frames.length})  |  Inputs: \${f.inputCount ?? 0}\`;
    $("scrubber").max = Math.max(0, view.length - 1);
    $("scrubber").value = i;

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

    const logSlice = view.slice(Math.max(0, i - 24), i + 1).reverse();
    $("log").innerHTML = logSlice.map((item, k) => {
      const stepNo = i + 1 - k;
      const msg = item.note ? \` — \${esc(item.note)}\` : "";
      const cls = item.isWait ? " class='wait-row'" : "";
      const tag = item.isWait ? "<span class='tag-wait'>WAIT</span>" : "";
      return \`<div\${cls}>#\${stepNo} \${tag}[<b>\${esc(item.input)}</b>] \${esc(item.place)}\${msg}</div>\`;
    }).join("");
  }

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
      const view = visibleFrames();
      if (idx + 1 < view.length) renderFrame(idx + 1);
      else stopReplay();
    }, speedMs);
  }

  $("btnLive").onclick = () => {
    stopReplay();
    liveMode = true;
    $("btnLive").classList.add("active");
    const view = visibleFrames();
    if (view.length) renderFrame(view.length - 1);
  };
  $("btnReplay").onclick = () => {
    if (!visibleFrames().length) return;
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
    if (idx + 1 < visibleFrames().length) renderFrame(idx + 1);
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
    const view = visibleFrames();
    if (!view.length) return;
    if (liveMode) renderFrame(view.length - 1);
    else renderFrame(Math.min(idx, view.length - 1));
  };
  $("scrubber").oninput = e => {
    stopReplay();
    liveMode = false;
    $("btnLive").classList.remove("active");
    renderFrame(parseInt(e.target.value, 10));
  };

  fetch("/state").then(r => r.json()).then(data => {
    frames = data.frames || [];
    $("statusBadge").textContent = data.status || "待機中";
    const view = visibleFrames();
    if (view.length) renderFrame(view.length - 1);
  });

  const es = new EventSource("/events");
  es.addEventListener("frame", e => {
    const f = JSON.parse(e.data);
    frames.push(f);
    const view = visibleFrames();
    if (liveMode) {
      if (showWait || !f.isWait) renderFrame(view.length - 1);
    } else {
      $("scrubber").max = Math.max(0, view.length - 1);
    }
  });
  es.addEventListener("reset", e => {
    const data = JSON.parse(e.data || "{}");
    frames = [];
    idx = -1;
    $("screen").textContent = "新セッションを開始しました。フレーム受信中...";
    $("summary").textContent = "Frame: 0 / 0";
    $("info").textContent = "フレーム待機中...";
    $("log").innerHTML = "";
    if (data.status) $("statusBadge").textContent = data.status;
  });
  es.addEventListener("status", e => {
    const data = JSON.parse(e.data || "{}");
    if (data.status) $("statusBadge").textContent = data.status;
  });
  es.onerror = () => { $("statusBadge").textContent = "再接続中..."; };
</script>
</body>
</html>`;

const server = http.createServer((req, res) => {
  const urlPath = (req.url || "/").split("?")[0];
  if (urlPath === "/" || urlPath === "/index.html") {
    res.writeHead(200, { "Content-Type": "text/html; charset=utf-8" });
    res.end(html);
    return;
  }
  if (urlPath === "/state") {
    res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
    res.end(JSON.stringify({ status, frames, framesFile: FRAMES_FILE }));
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
  res.writeHead(404);
  res.end("Not found");
});

server.listen(PORT, "127.0.0.1", () => {
  console.log(`Hizardry MCP Live Viewer: http://127.0.0.1:${PORT}`);
  console.log(`Watching: ${FRAMES_FILE}`);
});
