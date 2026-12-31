#!/usr/bin/env node
"use strict";

// Shadow-copy launcher for hizardry-mcp.exe on Windows.
// Copies the newest built hizardry-mcp.exe into .hizardry-live/bin/ before
// spawning it, so `stack build` never hits Windows file locks on .stack-work/.

const fs = require("fs");
const path = require("path");
const { spawn } = require("child_process");

const projectRoot = path.resolve(__dirname, "..");
const stackWorkDir = path.join(projectRoot, ".stack-work");
const shadowDir = path.join(projectRoot, ".hizardry-live", "bin");
const exeName = process.platform === "win32" ? "hizardry-mcp.exe" : "hizardry-mcp";

function collectCandidates() {
  const candidates = [];

  // 1. Explicit environment override or prebuilt release binary under bin/
  const envExe = process.env.HIZARDRY_MCP_EXE;
  if (envExe && fs.existsSync(envExe)) {
    return [{ path: envExe, mtimeMs: Number.MAX_SAFE_INTEGER }];
  }
  const releaseExe = path.join(projectRoot, "bin", exeName);
  if (fs.existsSync(releaseExe)) {
    candidates.push(releaseExe);
  }

  // 2. Local Stack build outputs
  const installDir = path.join(stackWorkDir, "install");
  if (fs.existsSync(installDir)) {
    for (const entry of fs.readdirSync(installDir, { withFileTypes: true })) {
      if (!entry.isDirectory()) continue;
      const p = path.join(installDir, entry.name, "bin", exeName);
      if (fs.existsSync(p)) candidates.push(p);
    }
  }

  const distDir = path.join(stackWorkDir, "dist");
  if (fs.existsSync(distDir)) {
    for (const entry of fs.readdirSync(distDir, { withFileTypes: true })) {
      if (!entry.isDirectory()) continue;
      const p = path.join(distDir, entry.name, "build", "hizardry-mcp", exeName);
      if (fs.existsSync(p)) candidates.push(p);
    }
  }

  return candidates
    .map((p) => ({ path: p, mtimeMs: fs.statSync(p).mtimeMs }))
    .sort((a, b) => b.mtimeMs - a.mtimeMs);
}

function cleanupOldShadows() {
  if (!fs.existsSync(shadowDir)) return;
  for (const name of fs.readdirSync(shadowDir)) {
    if (!name.startsWith("hizardry-mcp-run-")) continue;
    try {
      fs.unlinkSync(path.join(shadowDir, name));
    } catch (_) {
      // Ignore files currently in use by another running instance.
    }
  }
}

const candidates = collectCandidates();
if (candidates.length === 0) {
  console.error(
    `[run-mcp] ${exeName} not found under ${stackWorkDir}. Run \`chcp 65001 | stack build\` first.`
  );
  process.exit(1);
}

const sourceExe = candidates[0].path;
fs.mkdirSync(shadowDir, { recursive: true });
cleanupOldShadows();

const ext = process.platform === "win32" ? ".exe" : "";
const shadowExe = path.join(shadowDir, `hizardry-mcp-run-${process.pid}${ext}`);
fs.copyFileSync(sourceExe, shadowExe);

const child = spawn(shadowExe, process.argv.slice(2), {
  cwd: projectRoot,
  stdio: "inherit",
  windowsHide: true,
});

function cleanupSelf() {
  try {
    if (fs.existsSync(shadowExe)) fs.unlinkSync(shadowExe);
  } catch (_) {
    // Will be cleaned up on next launch.
  }
}

child.on("error", (err) => {
  console.error(`[run-mcp] Failed to start ${shadowExe}: ${err.message}`);
  cleanupSelf();
  process.exit(1);
});

child.on("exit", (code, signal) => {
  cleanupSelf();
  if (signal) {
    process.kill(process.pid, signal);
  } else {
    process.exit(code == null ? 0 : code);
  }
});

for (const sig of ["SIGINT", "SIGTERM"]) {
  process.on(sig, () => {
    try {
      child.kill(sig);
    } catch (_) {
      // Ignore if already exited.
    }
  });
}
