#!/usr/bin/env node
"use strict";

/**
 * hizardry Local Web / WebSocket UI Bridge Server
 * - Zero external npm dependencies (Node.js standard library only)
 * - Serves 2D GUI frontend (web/public), Engine RTP (/res), and scenario assets
 * - Bridges browser WebSocket (/ws) and HTTP JSON-RPC (/api/rpc) to `hizardry-exe --ui-bridge`
 */

const http = require("http");
const fs = require("fs");
const path = require("path");
const crypto = require("crypto");
const { spawn } = require("child_process");

const ROOT_DIR = path.resolve(__dirname, "..");
const PUBLIC_DIR = path.join(__dirname, "public");
const RES_DIR = path.join(ROOT_DIR, "res");
const SCENARIOS_DIR = path.join(ROOT_DIR, "scenarios");

function parseArg(flag, fallback) {
  const idx = process.argv.indexOf(flag);
  if (idx !== -1 && idx + 1 < process.argv.length) return process.argv[idx + 1];
  return fallback;
}

const DEFAULT_SCENARIO_PATH = "scenarios/echoes_of_the_endless";

function normalizeScenarioPath(p) {
  if (p == null || p === "" || p === "builtin") return DEFAULT_SCENARIO_PATH;
  return p;
}

const PORT = parseInt(parseArg("--port", process.env.HIZARDRY_GUI_PORT || "8780"), 10);
const DEFAULT_SCENARIO = normalizeScenarioPath(parseArg("--scenario", DEFAULT_SCENARIO_PATH));
const DEFAULT_KEY = parseArg("--key", null);

// ============================================================================
// Locate hizardry-exe binary
// ============================================================================

function findBinary(baseName, cliFlag, envKey) {
  const explicit = parseArg(cliFlag, process.env[envKey] || null);
  if (explicit && fs.existsSync(explicit)) return explicit;

  const exeName = process.platform === "win32" ? `${baseName}.exe` : baseName;
  const localBin = path.join(ROOT_DIR, "bin", exeName);
  if (fs.existsSync(localBin)) return localBin;

  const installDir = path.join(ROOT_DIR, ".stack-work", "install");
  if (fs.existsSync(installDir)) {
    const candidates = [];
    function walk(dir, depth) {
      if (depth > 4) return;
      let entries;
      try { entries = fs.readdirSync(dir, { withFileTypes: true }); } catch { return; }
      for (const e of entries) {
        const full = path.join(dir, e.name);
        if (e.isDirectory()) walk(full, depth + 1);
        else if (e.name === exeName) {
          try {
            const st = fs.statSync(full);
            candidates.push({ path: full, mtime: st.mtimeMs });
          } catch {}
        }
      }
    }
    walk(installDir, 0);
    candidates.sort((a, b) => b.mtime - a.mtime);
    if (candidates.length > 0) return candidates[0].path;
  }
  return null;
}

function prepareRunnableExe(srcExe, prefix = "hizardry-gui-") {
  if (process.platform !== "win32" || !srcExe || !fs.existsSync(srcExe)) return srcExe;
  try {
    const shadowDir = path.join(ROOT_DIR, ".hizardry-live", "bin");
    fs.mkdirSync(shadowDir, { recursive: true });
    // Best-effort cleanup of old unused shadow executables
    for (const f of fs.readdirSync(shadowDir)) {
      if (f.startsWith(prefix) && f.endsWith(".exe")) {
        try { fs.unlinkSync(path.join(shadowDir, f)); } catch {}
      }
    }
    const dst = path.join(shadowDir, `${prefix}${process.pid}-${Date.now()}.exe`);
    fs.copyFileSync(srcExe, dst);
    return dst;
  } catch {
    return srcExe;
  }
}

const HIZARDRY_EXE = findBinary("hizardry-exe", "--exe", "HIZARDRY_EXE")
  || (process.platform === "win32" ? "hizardry-exe.exe" : "hizardry-exe");
const HIZARDRY_EDITOR_EXE = findBinary("hizardry-editor", "--editor-exe", "HIZARDRY_EDITOR_EXE");

// ============================================================================
// Scenario Discovery
// ============================================================================

function listScenarios() {
  const list = [];

  if (!fs.existsSync(SCENARIOS_DIR)) return list;
  let entries;
  try { entries = fs.readdirSync(SCENARIOS_DIR, { withFileTypes: true }); } catch { return list; }

  entries.sort((a, b) => a.name.localeCompare(b.name));

  for (const e of entries) {
    const relPath = path.join("scenarios", e.name).replace(/\\/g, "/");
    const fullPath = path.join(SCENARIOS_DIR, e.name);
    if (e.isDirectory()) {
      const metaPath = path.join(fullPath, "scenario.json");
      if (fs.existsSync(metaPath)) {
        const isDefault = relPath === DEFAULT_SCENARIO_PATH;
        try {
          const meta = JSON.parse(fs.readFileSync(metaPath, "utf8"));
          list.push({
            id: meta.id || e.name,
            name: isDefault ? "Echoes of the Endless" : (meta.id || e.name),
            path: relPath,
            encrypted: false,
            uiModes: (meta.capabilities && meta.capabilities.uiModes) || ["cui"],
            description: isDefault
              ? `公式シナリオ1『忘却の星鐘』（CUI / 2D / 3D 全UI＆全操作方式対応 / ${relPath}）`
              : `シナリオパック (${relPath})`
          });
        } catch {
          list.push({
            id: e.name,
            name: e.name,
            path: relPath,
            encrypted: false,
            uiModes: ["cui"],
            description: `シナリオパック (${relPath})`
          });
        }
      }
    } else if (e.isFile() && e.name.toLowerCase().endsWith(".hizpack")) {
      const base = e.name.replace(/\.hizpack$/i, "");
      list.push({
        id: base,
        name: `${base} (.hizpack)`,
        path: relPath,
        encrypted: true,
        uiModes: ["cui", "gui2d", "gui3d"],
        description: `暗号化シナリオアーカイブ (${relPath})`
      });
    }
  }

  // Place the default flagship scenario first if present.
  list.sort((a, b) => {
    const ad = a.path === DEFAULT_SCENARIO_PATH ? 0 : 1;
    const bd = b.path === DEFAULT_SCENARIO_PATH ? 0 : 1;
    return ad - bd;
  });
  return list;
}

// ============================================================================
// Haskell Bridge Process Wrapper (Newline-delimited JSON-RPC 2.0 over stdio)
// ============================================================================

class HaskellBridge {
  constructor(scenarioPath = DEFAULT_SCENARIO_PATH, packKey = null) {
    this.scenarioPath = normalizeScenarioPath(scenarioPath);
    this.packKey = packKey;
    this.nextId = 1;
    this.pending = new Map();
    this.buffer = "";
    this.closed = false;

    const args = ["--ui-bridge"];
    if (this.scenarioPath) args.push("--scenario", this.scenarioPath);
    if (packKey) args.push("--key", packKey);

    this.runExe = prepareRunnableExe(HIZARDRY_EXE);
    this.proc = spawn(this.runExe, args, {
      cwd: ROOT_DIR,
      stdio: ["pipe", "pipe", "pipe"]
    });

    this.proc.stdout.setEncoding("utf8");
    this.proc.stdout.on("data", (chunk) => {
      this.buffer += chunk;
      let idx;
      while ((idx = this.buffer.indexOf("\n")) >= 0) {
        const line = this.buffer.slice(0, idx).trim();
        this.buffer = this.buffer.slice(idx + 1);
        if (!line) continue;
        try {
          const msg = JSON.parse(line);
          if (msg.id != null && this.pending.has(msg.id)) {
            const { resolve, reject } = this.pending.get(msg.id);
            this.pending.delete(msg.id);
            if (msg.error) reject(new Error(msg.error.message || JSON.stringify(msg.error)));
            else resolve(msg.result);
          }
        } catch (err) {
          console.error("[bridge] JSON parse error:", err.message, line.slice(0, 120));
        }
      }
    });

    this.proc.stderr.setEncoding("utf8");
    this.proc.stderr.on("data", (chunk) => {
      const txt = chunk.trim();
      if (txt) console.error("[hizardry-exe stderr]", txt);
    });

    this.proc.on("exit", (code, sig) => {
      this.closed = true;
      if (this.runExe && this.runExe !== this.srcExe) {
        try { fs.unlinkSync(this.runExe); } catch {}
      }
      for (const [, { reject }] of this.pending) {
        reject(new Error(`Bridge exited (code=${code}, sig=${sig})`));
      }
      this.pending.clear();
    });
  }

  rpc(method, params = {}) {
    if (this.closed) return Promise.reject(new Error("Bridge process is closed"));
    const id = this.nextId++;
    return new Promise((resolve, reject) => {
      this.pending.set(id, { resolve, reject });
      const payload = JSON.stringify({ jsonrpc: "2.0", id, method, params }) + "\n";
      this.proc.stdin.write(payload, "utf8");
    });
  }

  close() {
    if (!this.closed) {
      this.closed = true;
      try { this.proc.kill(); } catch {}
    }
  }
}

// ============================================================================
// Haskell Editor Bridge Process Wrapper (`hizardry-editor`)
// ============================================================================

class HaskellEditorBridge {
  constructor() {
    this.nextId = 1;
    this.pending = new Map();
    this.buffer = "";
    this.closed = false;

    const resolvedEditor = HIZARDRY_EDITOR_EXE || findBinary("hizardry-editor", "--editor-exe", "HIZARDRY_EDITOR_EXE");
    if (!resolvedEditor) {
      throw new Error(
        "hizardry-editor バイナリが見つかりません。先に `.\\scripts\\build.ps1 editor` または `.\\scripts\\build.ps1 all`（`stack build --fast hizardry-editor`）でビルドしてください。"
      );
    }

    this.srcExe = resolvedEditor;
    this.runExe = prepareRunnableExe(resolvedEditor, "hizardry-editor-");
    this.proc = spawn(this.runExe, [], {
      cwd: ROOT_DIR,
      stdio: ["pipe", "pipe", "pipe"]
    });

    this.proc.stdout.setEncoding("utf8");
    this.proc.stdout.on("data", (chunk) => {
      this.buffer += chunk;
      let idx;
      while ((idx = this.buffer.indexOf("\n")) >= 0) {
        const line = this.buffer.slice(0, idx).trim();
        this.buffer = this.buffer.slice(idx + 1);
        if (!line) continue;
        try {
          const msg = JSON.parse(line);
          if (msg.id != null && this.pending.has(msg.id)) {
            const { resolve, reject } = this.pending.get(msg.id);
            this.pending.delete(msg.id);
            if (msg.error) {
              const err = new Error(msg.error.message || JSON.stringify(msg.error));
              err.rpcError = msg.error;
              reject(err);
            } else {
              resolve(msg.result);
            }
          }
        } catch (err) {
          console.error("[editor-bridge] JSON parse error:", err.message, line.slice(0, 120));
        }
      }
    });

    this.proc.stderr.setEncoding("utf8");
    this.proc.stderr.on("data", (chunk) => {
      const txt = chunk.trim();
      if (txt) console.error("[editor-bridge stderr]", txt);
    });

    this.proc.on("exit", (code, sig) => {
      this.closed = true;
      if (this.runExe && this.runExe !== this.srcExe) {
        try { fs.unlinkSync(this.runExe); } catch {}
      }
      for (const [, { reject }] of this.pending) {
        reject(new Error(`Editor bridge exited (code=${code}, sig=${sig})`));
      }
      this.pending.clear();
    });
  }

  rpc(method, params = {}) {
    if (this.closed) return Promise.reject(new Error("Editor bridge process is closed"));
    const id = this.nextId++;
    return new Promise((resolve, reject) => {
      this.pending.set(id, { resolve, reject });
      const payload = JSON.stringify({ jsonrpc: "2.0", id, method, params }) + "\n";
      this.proc.stdin.write(payload, "utf8");
    });
  }

  close() {
    if (!this.closed) {
      this.closed = true;
      try { this.proc.kill(); } catch {}
    }
  }
}

let sharedEditorBridge = null;
function getEditorBridge() {
  if (!sharedEditorBridge || sharedEditorBridge.closed) {
    sharedEditorBridge = new HaskellEditorBridge();
  }
  return sharedEditorBridge;
}

// ============================================================================
// Scenario File Watcher Hub (Real-Time Sync for MCP / Direct Disk / Multi-Tab)
// ============================================================================

class ScenarioWatchHub {
  constructor() {
    /** @type {Map<string, { watchers: fs.FSWatcher[], clients: Set<object>, timer: any, dirtyFiles: Set<string> }>} */
    this.rooms = new Map();
  }

  normalizeKey(scPath) {
    return String(scPath || "").replace(/\\/g, "/").replace(/\/+$/, "");
  }

  subscribe(ws, rawScenarioPath) {
    this.unsubscribe(ws);
    const key = this.normalizeKey(rawScenarioPath);
    if (!key) return;
    const absDir = path.resolve(ROOT_DIR, key);
    if (!absDir.startsWith(ROOT_DIR) || !fs.existsSync(absDir)) return;

    let room = this.rooms.get(key);
    if (!room) {
      room = { watchers: [], clients: new Set(), timer: null, dirtyFiles: new Set() };
      this.rooms.set(key, room);
      this._startWatchers(key, absDir, room);
    }
    room.clients.add(ws);
    ws._watchedScenario = key;
  }

  unsubscribe(ws) {
    const key = ws._watchedScenario;
    if (!key) return;
    ws._watchedScenario = null;
    const room = this.rooms.get(key);
    if (!room) return;
    room.clients.delete(ws);
    if (room.clients.size === 0) {
      if (room.timer) clearTimeout(room.timer);
      for (const w of room.watchers) {
        try { w.close(); } catch {}
      }
      this.rooms.delete(key);
    }
  }

  _startWatchers(key, absDir, room) {
    const attachDir = (dirPath, prefix) => {
      if (!fs.existsSync(dirPath)) return;
      try {
        const w = fs.watch(dirPath, { persistent: false }, (_eventType, filename) => {
          if (!filename) return;
          const name = String(filename).replace(/\\/g, "/");
          if (name.startsWith(".") || name.includes(".hiztmp.") || !name.toLowerCase().endsWith(".json")) return;
          const rel = prefix ? `${prefix}/${name}` : name;
          room.dirtyFiles.add(rel);
          if (room.timer) clearTimeout(room.timer);
          room.timer = setTimeout(() => this._broadcast(key, room), 180);
        });
        w.on("error", () => {});
        room.watchers.push(w);
      } catch {}
    };
    attachDir(absDir, "");
    attachDir(path.join(absDir, "mazes"), "mazes");
  }

  async _broadcast(key, room) {
    room.timer = null;
    const changedFiles = Array.from(room.dirtyFiles);
    room.dirtyFiles.clear();
    if (changedFiles.length === 0 || room.clients.size === 0) return;

    let scenarioRevision = null;
    let latestHistory = null;
    try {
      const ov = await getEditorBridge().rpc("editor/overview", { scenarioPath: key });
      scenarioRevision = ov && ov.scenarioRevision ? ov.scenarioRevision : null;
      latestHistory = ov && Array.isArray(ov.history) && ov.history.length > 0 ? ov.history[0] : null;
    } catch {}

    const payload = {
      type: "scenario_changed",
      scenarioPath: key,
      changedFiles,
      scenarioRevision,
      latestHistory,
      timestamp: new Date().toISOString()
    };
    for (const client of room.clients) {
      try { client.sendJson(payload); } catch {}
    }
  }
}

const watchHub = new ScenarioWatchHub();

// ============================================================================
// Pure RFC 6455 WebSocket Implementation (Zero External Dependencies)
// ============================================================================

const WS_GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11";

function wsEncodeFrame(opcode, payloadBuf) {
  const len = payloadBuf.length;
  let header;
  if (len < 126) {
    header = Buffer.alloc(2);
    header[0] = 0x80 | (opcode & 0x0f);
    header[1] = len;
  } else if (len < 65536) {
    header = Buffer.alloc(4);
    header[0] = 0x80 | (opcode & 0x0f);
    header[1] = 126;
    header.writeUInt16BE(len, 2);
  } else {
    header = Buffer.alloc(10);
    header[0] = 0x80 | (opcode & 0x0f);
    header[1] = 127;
    header.writeBigUInt64BE(BigInt(len), 2);
  }
  return Buffer.concat([header, payloadBuf]);
}

function attachWebSocket(req, socket, head, onConnection) {
  const key = req.headers["sec-websocket-key"];
  if (!key) {
    socket.destroy();
    return;
  }
  const accept = crypto.createHash("sha1").update(key + WS_GUID).digest("base64");
  socket.write(
    "HTTP/1.1 101 Switching Protocols\r\n" +
    "Upgrade: websocket\r\n" +
    "Connection: Upgrade\r\n" +
    `Sec-WebSocket-Accept: ${accept}\r\n\r\n`
  );

  let buf = head && head.length > 0 ? Buffer.from(head) : Buffer.alloc(0);
  let closed = false;
  let msgHandler = null;
  let closeHandler = null;

  const ws = {
    sendJson(obj) {
      if (closed || socket.destroyed) return;
      const data = Buffer.from(JSON.stringify(obj), "utf8");
      socket.write(wsEncodeFrame(0x1, data));
    },
    onMessage(fn) { msgHandler = fn; },
    onClose(fn) { closeHandler = fn; },
    close() {
      if (closed) return;
      closed = true;
      try { socket.write(wsEncodeFrame(0x8, Buffer.alloc(0))); } catch {}
      try { socket.end(); } catch {}
    }
  };

  function processBuffer() {
    while (buf.length >= 2) {
      const b0 = buf[0];
      const b1 = buf[1];
      const opcode = b0 & 0x0f;
      const masked = (b1 & 0x80) !== 0;
      let payloadLen = b1 & 0x7f;
      let offset = 2;

      if (payloadLen === 126) {
        if (buf.length < offset + 2) return;
        payloadLen = buf.readUInt16BE(offset);
        offset += 2;
      } else if (payloadLen === 127) {
        if (buf.length < offset + 8) return;
        payloadLen = Number(buf.readBigUInt64BE(offset));
        offset += 8;
      }

      let maskKey = null;
      if (masked) {
        if (buf.length < offset + 4) return;
        maskKey = buf.subarray(offset, offset + 4);
        offset += 4;
      }

      if (buf.length < offset + payloadLen) return;
      const payload = Buffer.from(buf.subarray(offset, offset + payloadLen));
      buf = buf.subarray(offset + payloadLen);

      if (masked && maskKey) {
        for (let i = 0; i < payload.length; i++) {
          payload[i] ^= maskKey[i & 3];
        }
      }

      if (opcode === 0x8) {
        closed = true;
        if (closeHandler) closeHandler();
        socket.end();
        return;
      } else if (opcode === 0x9) {
        // Ping -> Pong
        socket.write(wsEncodeFrame(0xA, payload));
      } else if (opcode === 0x1) {
        if (msgHandler) msgHandler(payload.toString("utf8"));
      }
    }
  }

  socket.on("data", (chunk) => {
    buf = Buffer.concat([buf, chunk]);
    processBuffer();
  });
  socket.on("close", () => {
    if (!closed) {
      closed = true;
      if (closeHandler) closeHandler();
    }
  });
  socket.on("error", () => {
    if (!closed) {
      closed = true;
      if (closeHandler) closeHandler();
    }
  });

  onConnection(ws);
  if (buf.length > 0) processBuffer();
}

// ============================================================================
// HTTP Static & Asset File Server
// ============================================================================

const MIME_TYPES = {
  ".html": "text/html; charset=utf-8",
  ".css":  "text/css; charset=utf-8",
  ".js":   "application/javascript; charset=utf-8",
  ".json": "application/json; charset=utf-8",
  ".jpg":  "image/jpeg",
  ".jpeg": "image/jpeg",
  ".png":  "image/png",
  ".webp": "image/webp",
  ".svg":  "image/svg+xml",
  ".mp3":  "audio/mpeg",
  ".ogg":  "audio/ogg",
  ".wav":  "audio/wav",
  ".txt":  "text/plain; charset=utf-8"
};

function serveFileSafe(baseDir, relPath, req, res) {
  const cleanRel = decodeURIComponent(relPath).replace(/^\/+/, "");
  const resolved = path.resolve(baseDir, cleanRel);
  if (!resolved.startsWith(path.resolve(baseDir))) {
    res.writeHead(403);
    res.end("Forbidden");
    return;
  }
  fs.stat(resolved, (err, stat) => {
    if (err || !stat.isFile()) {
      res.writeHead(404);
      res.end("Not Found");
      return;
    }
    const ext = path.extname(resolved).toLowerCase();
    const mime = MIME_TYPES[ext] || "application/octet-stream";

    // Support Range requests for smooth HTML5 Audio playback/looping
    const range = req.headers.range;
    if (range) {
      const m = /^bytes=(\d*)-(\d*)$/.exec(range);
      if (m) {
        const start = m[1] ? parseInt(m[1], 10) : 0;
        const end = m[2] ? Math.min(parseInt(m[2], 10), stat.size - 1) : stat.size - 1;
        res.writeHead(206, {
          "Content-Type": mime,
          "Content-Range": `bytes ${start}-${end}/${stat.size}`,
          "Accept-Ranges": "bytes",
          "Content-Length": end - start + 1
        });
        fs.createReadStream(resolved, { start, end }).pipe(res);
        return;
      }
    }

    res.writeHead(200, {
      "Content-Type": mime,
      "Content-Length": stat.size,
      "Accept-Ranges": "bytes",
      "Cache-Control": "no-store, no-cache, must-revalidate, max-age=0",
      "Pragma": "no-cache",
      "Expires": "0"
    });
    fs.createReadStream(resolved).pipe(res);
  });
}

// Optional shared bridge for HTTP /api/rpc testing + active bridge for /api/pack-asset/*
let httpBridge = null;
let activePackBridge = null;

async function resolveAiFrames(ws, bridge, initialFrame) {
  let frame = initialFrame;
  for (let guard = 0; guard < 4 && frame && frame.aiRequest; guard++) {
    const aiReq = frame.aiRequest;
    if (ws) {
      ws.sendJson({
        type: "ai_thinking",
        npcId: aiReq.npcId || "",
        npcName: aiReq.npcName || "NPC",
        language: aiReq.language || "JPN"
      });
    }
    // Engine itself (hizardry-exe Engine.AiClient) performs the native HTTPS LLM request
    frame = await bridge.rpc("ui/ai_step", {});
  }
  return frame;
}

function readRequestBody(req) {
  return new Promise((resolve, reject) => {
    let body = "";
    req.on("data", (c) => { body += c.toString("utf8"); });
    req.on("end", () => resolve(body));
    req.on("error", reject);
  });
}

const server = http.createServer(async (req, res) => {
  const urlObj = new URL(req.url, `http://127.0.0.1:${PORT}`);
  const pathname = urlObj.pathname;

  // Local dev CORS for Vite dev server (http://127.0.0.1:5173 / http://localhost:5173)
  const origin = req.headers.origin;
  if (origin && /^https?:\/\/(127\.0\.0\.1|localhost)(:\d+)?$/i.test(origin)) {
    res.setHeader("Access-Control-Allow-Origin", origin);
    res.setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS");
    res.setHeader("Access-Control-Allow-Headers", "Content-Type");
    if (req.method === "OPTIONS") {
      res.writeHead(204);
      res.end();
      return;
    }
  }

  if (pathname === "/api/health") {
    res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
    res.end(JSON.stringify({ ok: true, exe: HIZARDRY_EXE, defaultScenario: DEFAULT_SCENARIO }));
    return;
  }

  if (pathname === "/api/scenarios") {
    res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
    res.end(JSON.stringify({ scenarios: listScenarios(), defaultScenario: DEFAULT_SCENARIO }));
    return;
  }

  if (pathname === "/api/editor/rpc" && req.method === "POST") {
    try {
      const raw = await readRequestBody(req);
      const body = JSON.parse(raw || "{}");
      if (!body.method || !String(body.method).startsWith("editor/")) {
        res.writeHead(400, { "Content-Type": "application/json; charset=utf-8" });
        res.end(JSON.stringify({
          jsonrpc: "2.0",
          id: body.id ?? 1,
          error: { code: -32600, message: "Editor RPC method must start with 'editor/'" }
        }));
        return;
      }
      const result = await getEditorBridge().rpc(body.method, body.params || {});
      res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
      res.end(JSON.stringify({ jsonrpc: "2.0", id: body.id ?? 1, result }));
    } catch (err) {
      if (err && err.rpcError) {
        res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
        res.end(JSON.stringify({ jsonrpc: "2.0", id: 1, error: err.rpcError }));
      } else {
        res.writeHead(500, { "Content-Type": "application/json; charset=utf-8" });
        res.end(JSON.stringify({
          jsonrpc: "2.0",
          id: 1,
          error: { code: -32000, message: err.message || "Editor bridge failure" }
        }));
      }
    }
    return;
  }

  if (pathname === "/api/rpc" && req.method === "POST") {
    try {
      const raw = await readRequestBody(req);
      const body = JSON.parse(raw || "{}");
      if (body.method === "ui/init") {
        if (httpBridge) httpBridge.close();
        const scPath = body.params && body.params.scenarioPath !== undefined
          ? body.params.scenarioPath
          : DEFAULT_SCENARIO;
        const scKey = (body.params && body.params.key) || DEFAULT_KEY;
        httpBridge = new HaskellBridge(scPath, scKey);
      }
      if (!httpBridge) {
        httpBridge = new HaskellBridge(DEFAULT_SCENARIO, DEFAULT_KEY);
      }
      activePackBridge = httpBridge;
      let result = await httpBridge.rpc(body.method, body.params || {});
      if (body.method !== "ui/ai_reply" && result && result.aiRequest) {
        result = await resolveAiFrames(null, httpBridge, result);
      }
      res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
      res.end(JSON.stringify({ jsonrpc: "2.0", id: body.id ?? 1, result }));
    } catch (err) {
      res.writeHead(500, { "Content-Type": "application/json; charset=utf-8" });
      res.end(JSON.stringify({ error: err.message }));
    }
    return;
  }

  if (pathname.startsWith("/api/pack-asset/")) {
    const relPath = decodeURIComponent(pathname.slice("/api/pack-asset/".length));
    const b = activePackBridge || httpBridge;
    if (!b || b.closed) {
      res.writeHead(404);
      res.end("No active scenario pack session");
      return;
    }
    try {
      const asset = await b.rpc("ui/asset", { path: relPath });
      const data = Buffer.from(asset.dataBase64 || "", "base64");
      const mime = asset.mime || "application/octet-stream";
      const range = req.headers.range;
      if (range) {
        const m = /^bytes=(\d*)-(\d*)$/.exec(range);
        if (m) {
          const start = m[1] ? parseInt(m[1], 10) : 0;
          const end = m[2] ? Math.min(parseInt(m[2], 10), data.length - 1) : data.length - 1;
          res.writeHead(206, {
            "Content-Type": mime,
            "Content-Range": `bytes ${start}-${end}/${data.length}`,
            "Accept-Ranges": "bytes",
            "Content-Length": end - start + 1
          });
          res.end(data.subarray(start, end + 1));
          return;
        }
      }
      res.writeHead(200, {
        "Content-Type": mime,
        "Content-Length": data.length,
        "Accept-Ranges": "bytes",
        "Cache-Control": "no-store"
      });
      res.end(data);
    } catch (err) {
      res.writeHead(404);
      res.end(err.message || "Asset not found");
    }
    return;
  }

  if (pathname.startsWith("/res/")) {
    serveFileSafe(RES_DIR, pathname.slice("/res/".length), req, res);
    return;
  }

  if (pathname.startsWith("/scenarios/")) {
    serveFileSafe(SCENARIOS_DIR, pathname.slice("/scenarios/".length), req, res);
    return;
  }

  if (pathname === "/editor") {
    res.writeHead(302, { Location: "/editor/" });
    res.end();
    return;
  }

  if (pathname.startsWith("/editor/")) {
    const sub = pathname.slice("/editor/".length) || "index.html";
    serveFileSafe(path.join(PUBLIC_DIR, "editor"), sub, req, res);
    return;
  }

  const target = pathname === "/" ? "index.html" : pathname.slice(1);
  serveFileSafe(PUBLIC_DIR, target, req, res);
});

// ============================================================================
// WebSocket Session Handler
// ============================================================================

server.on("upgrade", (req, socket, head) => {
  const urlObj = new URL(req.url, `http://127.0.0.1:${PORT}`);

  if (urlObj.pathname === "/ws/editor") {
    attachWebSocket(req, socket, head, (ws) => {
      ws.onMessage(async (raw) => {
        let msg;
        try { msg = JSON.parse(raw); } catch {
          ws.sendJson({ type: "error", message: "Invalid JSON" });
          return;
        }
        if (msg.type === "watch") {
          watchHub.subscribe(ws, msg.scenarioPath);
          ws.sendJson({ type: "watching", scenarioPath: msg.scenarioPath });
        } else if (msg.type === "unwatch") {
          watchHub.unsubscribe(ws);
        } else if (msg.type === "rpc") {
          try {
            const result = await getEditorBridge().rpc(msg.method, msg.params || {});
            ws.sendJson({ type: "rpc_result", id: msg.id, result });
          } catch (err) {
            ws.sendJson({
              type: "rpc_error",
              id: msg.id,
              error: err.rpcError || { code: -32000, message: err.message }
            });
          }
        }
      });
      ws.onClose(() => {
        watchHub.unsubscribe(ws);
      });
    });
    return;
  }

  if (urlObj.pathname !== "/ws") {
    socket.destroy();
    return;
  }

  attachWebSocket(req, socket, head, (ws) => {
    let bridge = null;
    let bridgeScenarioKey = null;

    function ensureBridge(scPath, scKey) {
      const normPath = normalizeScenarioPath(scPath);
      const k = `${normPath}::${scKey ?? ""}`;
      if (bridge && !bridge.closed && bridgeScenarioKey === k) {
        return bridge;
      }
      if (bridge) bridge.close();
      bridge = new HaskellBridge(normPath, scKey);
      bridgeScenarioKey = k;
      activePackBridge = bridge;
      return bridge;
    }

    ws.onMessage(async (raw) => {
      let msg;
      try { msg = JSON.parse(raw); } catch {
        ws.sendJson({ type: "error", message: "Invalid JSON" });
        return;
      }

      try {
        if (msg.type === "check_saves") {
          const scPath = msg.scenarioPath !== undefined ? msg.scenarioPath : DEFAULT_SCENARIO;
          const scKey = msg.key || DEFAULT_KEY;
          const b = ensureBridge(scPath, scKey);
          const info = await b.rpc("ui/check_saves", {});
          ws.sendJson({ type: "save_status", id: msg.id, scenarioPath: scPath, info });
          return;
        }

        if (msg.type === "start") {
          const scPath = msg.scenarioPath !== undefined ? msg.scenarioPath : DEFAULT_SCENARIO;
          const scKey = msg.key || DEFAULT_KEY;
          const b = ensureBridge(scPath, scKey);
          let frame = await b.rpc("ui/init", {
            clientUIModes: msg.clientUIModes || ["cui", "gui2d", "gui3d"],
            clientInputModes: msg.clientInputModes || ["direct_key", "cursor_menu"],
            preferredUI: msg.preferredUI || "gui3d",
            preferredInput: msg.preferredInput || "cursor_menu",
            language: msg.language || "JPN",
            startMode: msg.startMode || (msg.loadSave ? "load" : "new"),
            loadSave: Boolean(msg.loadSave),
            seed: msg.seed,
            playtest: msg.playtest || undefined
          });
          frame = await resolveAiFrames(ws, b, frame);
          ws.sendJson({ type: "frame", id: msg.id, frame });
          return;
        }

        if (!bridge) {
          ws.sendJson({ type: "error", id: msg.id, message: "Session not started" });
          return;
        }

        if (msg.type === "input") {
          let frame = await bridge.rpc("ui/input", { key: String(msg.key), raw: msg.raw });
          frame = await resolveAiFrames(ws, bridge, frame);
          ws.sendJson({ type: "frame", id: msg.id, frame });
        } else if (msg.type === "preferences") {
          const frame = await bridge.rpc("ui/set_preferences", msg.prefs || {});
          ws.sendJson({ type: "frame", id: msg.id, frame });
        } else if (msg.type === "save") {
          const frame = await bridge.rpc("ui/save_now", { slot: msg.slot || 0 });
          ws.sendJson({ type: "frame", id: msg.id, frame });
        } else if (msg.type === "reset") {
          let frame = await bridge.rpc("ui/reset", {
            loadSave: Boolean(msg.loadSave),
            language: msg.language,
            seed: msg.seed
          });
          frame = await resolveAiFrames(ws, bridge, frame);
          ws.sendJson({ type: "frame", id: msg.id, frame });
        } else if (msg.type === "rpc") {
          const result = await bridge.rpc(msg.method, msg.params || {});
          ws.sendJson({ type: "rpc_result", id: msg.id, result });
        }
      } catch (err) {
        ws.sendJson({ type: "error", id: msg.id, message: err.message });
      }
    });

    ws.onClose(() => {
      if (activePackBridge === bridge) activePackBridge = null;
      if (bridge) bridge.close();
      bridge = null;
    });
  });
});

process.on("SIGINT", () => {
  if (httpBridge) httpBridge.close();
  if (sharedEditorBridge) sharedEditorBridge.close();
  process.exit(0);
});

server.listen(PORT, "127.0.0.1", () => {
  console.log(`hizardry 2D/3D GUI Bridge listening on http://127.0.0.1:${PORT}/`);
  console.log(`hizardry Scenario Editor listening on http://127.0.0.1:${PORT}/editor/`);
  console.log(`Using engine binary: ${HIZARDRY_EXE}`);
  console.log(`Using editor binary: ${HIZARDRY_EDITOR_EXE || "(未ビルド - build.ps1 editor / all でビルド)"}`);
  if (DEFAULT_SCENARIO) console.log(`Default scenario: ${DEFAULT_SCENARIO}`);
});
