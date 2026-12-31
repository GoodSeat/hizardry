"use strict";

/**
 * Classic 2D First-Person Perspective Dungeon Renderer + Live 2D Automap
 * Consumes `frame.mazeView` directly from Haskell UI.Bridge.
 */
(function (global) {
  const texCache = new Map();
  let lastRenderArgs = null;

  function normUrl(raw) {
    if (!raw) return "";
    if (raw.startsWith("http://") || raw.startsWith("https://") || raw.startsWith("/")) return raw;
    return "/" + raw.replace(/^\/+/, "");
  }

  function getThemeImage(rawPath) {
    const url = normUrl(rawPath);
    if (!url) return null;
    const existing = texCache.get(url);
    if (existing) return existing.loaded ? existing.img : null;
    const entry = { loaded: false, img: new Image() };
    texCache.set(url, entry);
    entry.img.onload = () => {
      entry.loaded = true;
      if (lastRenderArgs) {
        renderMaze2D(lastRenderArgs.canvas, lastRenderArgs.mazeView);
      }
    };
    entry.img.onerror = () => {
      entry.loaded = false;
    };
    entry.img.src = url;
    return null;
  }

  function faceImageFor(theme, face) {
    if (!theme) return null;
    if (face === "Wall") return getThemeImage(theme.wall);
    if (face === "Door") return getThemeImage(theme.door);
    if (face === "SecretDoor") return getThemeImage(theme.secretDoor);
    return null;
  }

  function hexToRgb(hex) {
    const m = /^#?([0-9a-f]{6})$/i.exec(hex || "");
    if (!m) return { r: 12, g: 14, b: 22 };
    const n = parseInt(m[1], 16);
    return { r: (n >> 16) & 255, g: (n >> 8) & 255, b: n & 255 };
  }

  function mixColor(base, fog, t) {
    const c = Math.max(0, Math.min(1, t));
    const r = Math.round(base.r * (1 - c) + fog.r * c);
    const g = Math.round(base.g * (1 - c) + fog.g * c);
    const b = Math.round(base.b * (1 - c) + fog.b * c);
    return `rgb(${r},${g},${b})`;
  }

  // Perspective plane rectangle at depth d (0 = near camera, 4 = far horizon)
  function depthRect(W, H, d) {
    // Classic Wizardry exponential perspective scale
    const scales = [1.0, 0.62, 0.38, 0.23, 0.14];
    const s = scales[Math.min(d, scales.length - 1)];
    const w = W * s;
    const h = H * s;
    const x = (W - w) / 2;
    const y = (H - h) / 2;
    return { x, y, w, h };
  }

  function hash1(n) {
    const s = Math.sin(n * 127.1 + 311.7) * 43758.5453;
    return s - Math.floor(s);
  }

  function sketchMoveLine(ctx, x0, y0, x1, y1, seed, amp) {
    const dx = x1 - x0;
    const dy = y1 - y0;
    const len = Math.hypot(dx, dy);
    if (len < 4) {
      ctx.moveTo(x0, y0);
      ctx.lineTo(x1, y1);
      return;
    }
    const nx = -dy / len;
    const ny = dx / len;
    const steps = Math.max(2, Math.min(6, Math.round(len / 28)));
    ctx.moveTo(x0, y0);
    for (let i = 1; i < steps; i++) {
      const t = i / steps;
      const off = (hash1(seed + i * 17.3) - 0.5) * 2 * amp;
      ctx.lineTo(x0 + dx * t + nx * off, y0 + dy * t + ny * off);
    }
    ctx.lineTo(x1, y1);
  }

  function drawBrickPattern(ctx, x, y, w, h, lineColor, rows) {
    if (w < 8 || h < 8) return;
    ctx.strokeStyle = lineColor;
    ctx.lineWidth = 1.25;
    const stepY = h / rows;
    const amp = Math.min(1.6, Math.max(0.5, stepY * 0.045));
    const seedBase = Math.round(x * 0.3 + y * 0.7 + w * 0.1);
    ctx.beginPath();
    for (let r = 1; r < rows; r++) {
      const yy = y + r * stepY;
      sketchMoveLine(ctx, x, yy, x + w, yy, seedBase + r * 31, amp);
    }
    const cols = Math.max(2, Math.round(w / Math.max(18, stepY * 1.6)));
    for (let r = 0; r < rows; r++) {
      const y0 = y + r * stepY;
      const y1 = y0 + stepY;
      const shift = (r % 2) * 0.5;
      for (let c = 1; c < cols; c++) {
        const xx = x + ((c + shift) / cols) * w;
        if (xx > x + 2 && xx < x + w - 2) {
          sketchMoveLine(ctx, xx, y0, xx, y1, seedBase + r * 53 + c * 19, amp * 0.8);
        }
      }
    }
    // Subtle hand-drawn cross-hatching along bottom shadow edge
    if (w > 24 && h > 24) {
      const hxStep = Math.max(5, Math.min(9, w / 28));
      const hatchH = Math.min(stepY * 0.7, h * 0.18);
      for (let hx = x + 3; hx < x + w - 3; hx += hxStep) {
        const jitter = hash1(seedBase + hx) * 0.6 + 0.4;
        ctx.moveTo(hx, y + h);
        ctx.lineTo(hx - hatchH * 0.45, y + h - hatchH * jitter);
      }
    }
    ctx.stroke();
  }

  function drawFrontFace(ctx, face, x, y, w, h, fogFactor, fogRgb, theme) {
    if (face === "Passage") return;
    const texImg = faceImageFor(theme, face);
    if (texImg) {
      ctx.drawImage(texImg, x, y, w, h);
      const veil = Math.max(0, Math.min(0.92, fogFactor * 0.88));
      ctx.fillStyle = `rgba(${fogRgb.r},${fogRgb.g},${fogRgb.b},${veil.toFixed(3)})`;
      ctx.fillRect(x, y, w, h);
      ctx.strokeStyle = mixColor({ r: 42, g: 40, b: 38 }, fogRgb, fogFactor * 0.8);
      ctx.lineWidth = 1.2;
      ctx.strokeRect(x, y, w, h);
      return;
    }

    const wallBase = { r: 112, g: 108, b: 102 };
    const edgeBase = { r: 62, g: 58, b: 54 };
    const fillCol = mixColor(wallBase, fogRgb, fogFactor);
    const strokeCol = mixColor(edgeBase, fogRgb, fogFactor * 0.8);

    ctx.fillStyle = fillCol;
    ctx.fillRect(x, y, w, h);
    drawBrickPattern(ctx, x, y, w, h, strokeCol, 5);
    ctx.strokeStyle = strokeCol;
    ctx.lineWidth = 1.5;
    ctx.strokeRect(x, y, w, h);

    if (face === "Door" || face === "SecretDoor") {
      const dw = w * 0.54;
      const dh = h * 0.78;
      const dx = x + (w - dw) / 2;
      const dy = y + h - dh;
      const isSecret = face === "SecretDoor";
      const doorRgb = isSecret ? { r: 105, g: 148, b: 182 } : { r: 118, g: 78, b: 44 };
      const frameRgb = isSecret ? { r: 175, g: 225, b: 255 } : { r: 170, g: 138, b: 84 };

      ctx.fillStyle = mixColor(doorRgb, fogRgb, fogFactor * 0.85);
      ctx.fillRect(dx, dy, dw, dh);
      ctx.strokeStyle = mixColor(frameRgb, fogRgb, fogFactor * 0.75);
      ctx.lineWidth = Math.max(1.5, w * 0.015);
      ctx.strokeRect(dx, dy, dw, dh);

      // Door panels & metal knob
      if (dw > 16) {
        ctx.beginPath();
        ctx.moveTo(dx + dw * 0.5, dy + 2);
        ctx.lineTo(dx + dw * 0.5, dy + dh - 2);
        ctx.moveTo(dx + 2, dy + dh * 0.5);
        ctx.lineTo(dx + dw - 2, dy + dh * 0.5);
        ctx.stroke();

        ctx.fillStyle = mixColor({ r: 235, g: 198, b: 105 }, fogRgb, fogFactor * 0.7);
        ctx.beginPath();
        ctx.arc(dx + dw * 0.78, dy + dh * 0.54, Math.max(2, dw * 0.045), 0, Math.PI * 2);
        ctx.fill();
      }
    }
  }

  function drawSideFace(ctx, face, nearX, nearTop, nearBot, farX, farTop, farBot, fogNear, fogFar, fogRgb, theme) {
    if (face === "Passage") return;
    const texImg = faceImageFor(theme, face);
    if (texImg) {
      const slices = 24;
      const sw = texImg.width / slices;
      const sh = texImg.height;
      const lerp = (a, b, t) => a + (b - a) * t;
      for (let i = 0; i < slices; i++) {
        const t0 = i / slices;
        const t1 = (i + 1) / slices;
        const x0 = lerp(nearX, farX, t0);
        const x1 = lerp(nearX, farX, t1);
        const top = lerp(nearTop, farTop, (t0 + t1) * 0.5);
        const bot = lerp(nearBot, farBot, (t0 + t1) * 0.5);
        const leftX = Math.min(x0, x1);
        const colW = Math.abs(x1 - x0) + 0.7;
        ctx.drawImage(texImg, i * sw, 0, sw, sh, leftX, top, colW, bot - top);
      }
      // Smooth perspective fog & corner darkening over the textured trapezoid
      const fGrad = ctx.createLinearGradient(nearX, 0, farX, 0);
      const a0 = Math.max(0.08, Math.min(0.92, fogNear * 0.85 + 0.12));
      const a1 = Math.max(0.15, Math.min(0.95, fogFar * 0.90 + 0.12));
      fGrad.addColorStop(0, `rgba(${fogRgb.r},${fogRgb.g},${fogRgb.b},${a0.toFixed(3)})`);
      fGrad.addColorStop(1, `rgba(${fogRgb.r},${fogRgb.g},${fogRgb.b},${a1.toFixed(3)})`);
      ctx.beginPath();
      ctx.moveTo(nearX, nearTop);
      ctx.lineTo(farX, farTop);
      ctx.lineTo(farX, farBot);
      ctx.lineTo(nearX, nearBot);
      ctx.closePath();
      ctx.fillStyle = fGrad;
      ctx.fill();
      ctx.strokeStyle = mixColor({ r: 38, g: 36, b: 35 }, fogRgb, (fogNear + fogFar) * 0.5);
      ctx.lineWidth = 1.1;
      ctx.stroke();
      return;
    }

    const grad = ctx.createLinearGradient(nearX, 0, farX, 0);
    const sideBase = { r: 90, g: 87, b: 84 };
    grad.addColorStop(0, mixColor(sideBase, fogRgb, fogNear));
    grad.addColorStop(1, mixColor(sideBase, fogRgb, fogFar));

    ctx.beginPath();
    ctx.moveTo(nearX, nearTop);
    ctx.lineTo(farX, farTop);
    ctx.lineTo(farX, farBot);
    ctx.lineTo(nearX, nearBot);
    ctx.closePath();
    ctx.fillStyle = grad;
    ctx.fill();

    ctx.strokeStyle = mixColor({ r: 48, g: 45, b: 44 }, fogRgb, (fogNear + fogFar) * 0.5);
    ctx.lineWidth = 1.2;
    ctx.stroke();

    // Horizontal stone courses along perspective trapezoid
    ctx.beginPath();
    for (let i = 1; i < 5; i++) {
      const t = i / 5;
      ctx.moveTo(nearX, nearTop + (nearBot - nearTop) * t);
      ctx.lineTo(farX, farTop + (farBot - farTop) * t);
    }
    ctx.stroke();

    if (face === "Door" || face === "SecretDoor") {
      const t0 = 0.22;
      const t1 = 0.78;
      const lerp = (a, b, t) => a + (b - a) * t;
      const x0 = lerp(nearX, farX, t0);
      const x1 = lerp(nearX, farX, t1);
      const top0 = lerp(nearTop, farTop, t0);
      const bot0 = lerp(nearBot, farBot, t0);
      const top1 = lerp(nearTop, farTop, t1);
      const bot1 = lerp(nearBot, farBot, t1);

      const dTop0 = bot0 - (bot0 - top0) * 0.78;
      const dTop1 = bot1 - (bot1 - top1) * 0.78;
      const isSecret = face === "SecretDoor";
      const dRgb = isSecret ? { r: 95, g: 138, b: 170 } : { r: 105, g: 68, b: 38 };

      ctx.beginPath();
      ctx.moveTo(x0, dTop0);
      ctx.lineTo(x1, dTop1);
      ctx.lineTo(x1, bot1);
      ctx.lineTo(x0, bot0);
      ctx.closePath();
      ctx.fillStyle = mixColor(dRgb, fogRgb, (fogNear + fogFar) * 0.45);
      ctx.fill();
      ctx.strokeStyle = mixColor(isSecret ? { r: 168, g: 220, b: 255 } : { r: 162, g: 130, b: 78 }, fogRgb, fogNear);
      ctx.lineWidth = 1.4;
      ctx.stroke();
    }
  }

  function drawStairNotice(ctx, kind, nearRect, farRect, offset, fogFactor, fogRgb) {
    const nX0 = nearRect.x + offset * nearRect.w;
    const fX0 = farRect.x + offset * farRect.w;
    const isUp = kind === "Up";
    const yNear = isUp ? nearRect.y : nearRect.y + nearRect.h;
    const yFar = isUp ? farRect.y : farRect.y + farRect.h;

    const lerp = (a, b, t) => a + (b - a) * t;
    const xL0 = lerp(nX0 + nearRect.w * 0.25, fX0 + farRect.w * 0.25, 0.2);
    const xR0 = lerp(nX0 + nearRect.w * 0.75, fX0 + farRect.w * 0.75, 0.2);
    const xL1 = lerp(nX0 + nearRect.w * 0.25, fX0 + farRect.w * 0.25, 0.82);
    const xR1 = lerp(nX0 + nearRect.w * 0.75, fX0 + farRect.w * 0.75, 0.82);
    const y0 = lerp(yNear, yFar, 0.2);
    const y1 = lerp(yNear, yFar, 0.82);

    ctx.beginPath();
    ctx.moveTo(xL0, y0);
    ctx.lineTo(xR0, y0);
    ctx.lineTo(xR1, y1);
    ctx.lineTo(xL1, y1);
    ctx.closePath();

    const fill = isUp ? { r: 215, g: 200, b: 145 } : { r: 26, g: 28, b: 42 };
    ctx.fillStyle = mixColor(fill, fogRgb, fogFactor * 0.7);
    ctx.fill();
    ctx.strokeStyle = mixColor({ r: 220, g: 185, b: 110 }, fogRgb, fogFactor * 0.7);
    ctx.lineWidth = 1.5;
    ctx.stroke();

    // Stair rungs
    for (let r = 1; r <= 3; r++) {
      const t = r / 4;
      ctx.beginPath();
      ctx.moveTo(lerp(xL0, xL1, t), lerp(y0, y1, t));
      ctx.lineTo(lerp(xR0, xR1, t), lerp(y0, y1, t));
      ctx.stroke();
    }
  }

  function renderMaze2D(canvas, mazeView) {
    lastRenderArgs = { canvas, mazeView };
    const ctx = canvas.getContext("2d");
    const W = canvas.width;
    const H = canvas.height;
    ctx.clearRect(0, 0, W, H);

    if (!mazeView) return;

    const theme = mazeView.theme || {};
    const fogRgb = hexToRgb(theme.fogColor || "#0b0d13");
    const fogCss = `rgb(${fogRgb.r},${fogRgb.g},${fogRgb.b})`;

    // Dark zone or inside solid rock
    if (mazeView.inStone) {
      ctx.fillStyle = "#1d1a18";
      ctx.fillRect(0, 0, W, H);
      ctx.fillStyle = "#e05252";
      ctx.font = "bold 22px sans-serif";
      ctx.textAlign = "center";
      ctx.fillText("IN SOLID ROCK !!", W / 2, H / 2);
      return;
    }

    if (mazeView.inDark) {
      ctx.fillStyle = "#030407";
      ctx.fillRect(0, 0, W, H);
      ctx.fillStyle = "rgba(180, 190, 215, 0.45)";
      ctx.font = "15px sans-serif";
      ctx.textAlign = "center";
      ctx.fillText("— 暗闇 (DARK ZONE) —", W / 2, H / 2);
      return;
    }

    // Ceiling & floor perspective gradients
    const ceilGrad = ctx.createLinearGradient(0, 0, 0, H * 0.5);
    ceilGrad.addColorStop(0, mixColor({ r: 58, g: 60, b: 72 }, fogRgb, 0.25));
    ceilGrad.addColorStop(1, fogCss);
    ctx.fillStyle = ceilGrad;
    ctx.fillRect(0, 0, W, H * 0.5);

    const floorGrad = ctx.createLinearGradient(0, H, 0, H * 0.5);
    floorGrad.addColorStop(0, mixColor({ r: 66, g: 62, b: 56 }, fogRgb, 0.2));
    floorGrad.addColorStop(1, fogCss);
    ctx.fillStyle = floorGrad;
    ctx.fillRect(0, H * 0.5, W, H * 0.5);

    // Subtle floor tile grid lines
    ctx.strokeStyle = "rgba(255,255,255,0.06)";
    ctx.lineWidth = 1;
    const rFar = depthRect(W, H, 4);
    for (let i = -3; i <= 3; i++) {
      ctx.beginPath();
      ctx.moveTo(W / 2 + i * (W * 0.5), H);
      ctx.lineTo(W / 2 + i * (rFar.w * 0.5), rFar.y + rFar.h);
      ctx.stroke();
    }

    // Index relativeView by (depth, offset)
    const cellMap = new Map();
    for (const c of (mazeView.relativeView || [])) {
      cellMap.set(`${c.depth},${c.offset}`, c);
    }

    const maxD = mazeView.maxDepth ?? 1;
    const hasLight = Boolean(mazeView.onLight || mazeView.superLight);

    // Draw back-to-front so nearer walls properly occlude deeper corridors
    for (let d = maxD; d >= 0; d--) {
      const rNear = depthRect(W, H, d);
      const rNext = depthRect(W, H, d + 1);
      const fogNear = Math.min(0.88, (d / (hasLight ? 4.2 : 2.3)));
      const fogFar = Math.min(0.94, ((d + 1) / (hasLight ? 4.2 : 2.3)));

      // Draw outer side offsets inward toward center (0)
      const offsets = hasLight ? [-2, 2, -1, 1, 0] : [-1, 1, 0];
      for (const off of offsets) {
        const cell = cellMap.get(`${d},${off}`);
        if (!cell) continue;

        const fx = rNext.x + off * rNext.w;
        const nx = rNear.x + off * rNear.w;

        // Dark tile ahead blocks visibility cleanly
        if (cell.isDark) {
          ctx.fillStyle = "rgba(3, 4, 8, 0.94)";
          ctx.fillRect(fx, rNext.y, rNext.w, rNext.h);
          continue;
        }

        // Side walls of this cell (visible when facing into the cell)
        if (off <= 0 && cell.left && cell.left !== "Passage") {
          drawSideFace(
            ctx, cell.left,
            nx, rNear.y, rNear.y + rNear.h,
            fx, rNext.y, rNext.y + rNext.h,
            fogNear, fogFar, fogRgb, theme
          );
        }
        if (off >= 0 && cell.right && cell.right !== "Passage") {
          drawSideFace(
            ctx, cell.right,
            nx + rNear.w, rNear.y, rNear.y + rNear.h,
            fx + rNext.w, rNext.y, rNext.y + rNext.h,
            fogNear, fogFar, fogRgb, theme
          );
        }

        // Stairs up / down notices inside this cell
        if (Array.isArray(cell.notices)) {
          if (cell.notices.includes("Up")) drawStairNotice(ctx, "Up", rNear, rNext, off, fogNear, fogRgb);
          if (cell.notices.includes("Down")) drawStairNotice(ctx, "Down", rNear, rNext, off, fogNear, fogRgb);
        }

        // Front wall / door at far plane of this cell
        if (cell.front && cell.front !== "Passage") {
          drawFrontFace(ctx, cell.front, fx, rNext.y, rNext.w, rNext.h, fogFar, fogRgb, theme);
        }
      }
    }

    // Warm torchlight vignette
    const vig = ctx.createRadialGradient(W / 2, H / 2, H * (hasLight ? 0.28 : 0.14), W / 2, H / 2, W * 0.65);
    vig.addColorStop(0, hasLight ? "rgba(255, 224, 150, 0.05)" : "rgba(0,0,0,0)");
    vig.addColorStop(1, hasLight ? "rgba(0, 0, 0, 0.45)" : "rgba(0, 0, 0, 0.72)");
    ctx.fillStyle = vig;
    ctx.fillRect(0, 0, W, H);

    // Subtle HUD overlay (light indicator + infinite badge)
    ctx.font = "11px monospace";
    ctx.textAlign = "left";
    if (mazeView.superLight) {
      ctx.fillStyle = "#8ce0ff";
      ctx.fillText("✦ TRUE LIGHT", 10, 18);
    } else if (mazeView.onLight) {
      ctx.fillStyle = "#ffe29e";
      ctx.fillText("☀ LIGHT", 10, 18);
    }
    if (mazeView.isInfinite) {
      ctx.textAlign = "right";
      ctx.fillStyle = "#c4b5fd";
      ctx.fillText("∞ ENDLESS FLOOR", W - 10, 18);
    }
  }

  // Live 2D Automap Renderer (supports Normal/AlwaysN + finite & infinite floors)
  function renderMiniMap2D(canvas, mazeView, minimapType, fullMode = false) {
    const ctx = canvas.getContext("2d");
    const W = canvas.width;
    const H = canvas.height;
    ctx.fillStyle = "#080a10";
    ctx.fillRect(0, 0, W, H);

    if (!mazeView || !mazeView.position) {
      ctx.fillStyle = "#4d5672";
      ctx.font = "11px sans-serif";
      ctx.textAlign = "center";
      ctx.fillText("迷宮外", W / 2, H / 2 + 4);
      return;
    }

    if (!fullMode && minimapType === "Disable") {
      ctx.fillStyle = "#5a6380";
      ctx.font = "11px sans-serif";
      ctx.textAlign = "center";
      ctx.fillText("マップ非表示 (Mで切替)", W / 2, H / 2 + 4);
      return;
    }

    const pos = mazeView.position;
    const viewZ = (mazeView.z !== undefined && mazeView.z !== null) ? mazeView.z : pos.z;
    const vc = (fullMode && mazeView.viewCenter) ? mazeView.viewCenter : pos;
    const centerX = (vc.x !== undefined && vc.x !== null) ? vc.x : pos.x;
    const centerY = (vc.y !== undefined && vc.y !== null) ? vc.y : pos.y;
    const showMark = Boolean(fullMode && mazeView.showMark);
    const cells = mazeView.localCells || [];
    const cellSize = fullMode ? 22 : 16;
    const halfW = W / 2;
    const halfH = H / 2;

    const dirAngle = { N: 0, E: Math.PI / 2, S: Math.PI, W: -Math.PI / 2 }[pos.direction] || 0;
    const rotate = (!fullMode && minimapType === "Normal");

    ctx.save();
    ctx.translate(halfW, halfH);
    if (rotate) ctx.rotate(-dirAngle);

    for (const c of cells) {
      const isPlayer = (c.x === pos.x && c.y === pos.y && viewZ === pos.z);
      // Enforce classic Wizardry fog-of-war on BOTH minimap and full Dumapic map!
      if (!c.visited && !isPlayer) continue;

      const dx = (c.x - centerX) * cellSize;
      const dy = -(c.y - centerY) * cellSize; // +Y is North (up)
      const x0 = dx - cellSize / 2;
      const y0 = dy - cellSize / 2;

      // Floor tile fill
      const nts = c.notices || [];
      if (nts.includes("Stone")) {
        ctx.fillStyle = "#2b2420";
      } else if (nts.includes("Dark")) {
        ctx.fillStyle = "#161024";
      } else if (c.visited || isPlayer) {
        ctx.fillStyle = "#1c2438";
      } else {
        ctx.fillStyle = "#101420";
      }
      ctx.fillRect(x0 + 1, y0 + 1, cellSize - 2, cellSize - 2);

      // Stairs marker
      if (nts.includes("Up") || nts.includes("Down")) {
        ctx.fillStyle = nts.includes("Up") ? "#f0cf7b" : "#89b4fa";
        ctx.font = `bold ${Math.max(9, cellSize - 6)}px monospace`;
        ctx.textAlign = "center";
        ctx.textBaseline = "middle";
        ctx.fillText(nts.includes("Up") ? "▲" : "▼", dx, dy + 1);
      }

      // Draw edges (N, E, S, W)
      const drawEdge = (face, ax, ay, bx, by) => {
        if (!face || face === "Passage") return;
        ctx.strokeStyle = face === "Door" ? "#e6a83a" : face === "SecretDoor" ? "#67e8f9" : "#9aa8c7";
        ctx.lineWidth = face === "Door" || face === "SecretDoor" ? 2.4 : 1.6;
        ctx.beginPath();
        ctx.moveTo(ax, ay);
        ctx.lineTo(bx, by);
        ctx.stroke();
      };
      drawEdge(c.n, x0, y0, x0 + cellSize, y0);
      drawEdge(c.s, x0, y0 + cellSize, x0 + cellSize, y0 + cellSize);
      drawEdge(c.w, x0, y0, x0, y0 + cellSize);
      drawEdge(c.e, x0 + cellSize, y0, x0 + cellSize, y0 + cellSize);
    }

    ctx.restore();

    // Player directional triangle (drawn at player's screen offset on the current floor)
    if (viewZ === pos.z) {
      const pxScreen = rotate ? halfW : halfW + (pos.x - centerX) * cellSize;
      const pyScreen = rotate ? halfH : halfH - (pos.y - centerY) * cellSize;
      ctx.save();
      ctx.translate(pxScreen, pyScreen);
      if (!rotate) ctx.rotate(dirAngle);
      ctx.fillStyle = "#ffe29e";
      ctx.strokeStyle = "#080a10";
      ctx.lineWidth = 1.4;
      ctx.beginPath();
      ctx.moveTo(0, -cellSize * 0.38);
      ctx.lineTo(cellSize * 0.27, cellSize * 0.28);
      ctx.lineTo(0, cellSize * 0.14);
      ctx.lineTo(-cellSize * 0.27, cellSize * 0.28);
      ctx.closePath();
      ctx.fill();
      ctx.stroke();
      ctx.restore();
    }

    // Target reticle for Malor teleport (showMark) or subtle scroll center crosshair
    if (showMark) {
      ctx.save();
      ctx.translate(halfW, halfH);
      ctx.strokeStyle = "#f472b6";
      ctx.lineWidth = 2;
      ctx.strokeRect(-cellSize * 0.45, -cellSize * 0.45, cellSize * 0.9, cellSize * 0.9);
      ctx.fillStyle = "#f472b6";
      ctx.font = "bold 12px monospace";
      ctx.textAlign = "center";
      ctx.textBaseline = "middle";
      ctx.fillText("><", 0, 1);
      ctx.restore();
    } else if (fullMode && (centerX !== pos.x || centerY !== pos.y || viewZ !== pos.z)) {
      ctx.save();
      ctx.translate(halfW, halfH);
      ctx.strokeStyle = "rgba(148, 163, 184, 0.7)";
      ctx.lineWidth = 1.2;
      ctx.beginPath();
      ctx.moveTo(-6, 0); ctx.lineTo(6, 0);
      ctx.moveTo(0, -6); ctx.lineTo(0, 6);
      ctx.stroke();
      ctx.restore();
    }

    // North indicator on rotated minimap so orientation is always clear at a glance
    if (rotate) {
      const r = Math.min(halfW, halfH) - 12;
      const nx = halfW + Math.sin(-dirAngle) * r;
      const ny = halfH - Math.cos(-dirAngle) * r;
      ctx.fillStyle = "rgba(255, 110, 110, 0.9)";
      ctx.font = "bold 10px monospace";
      ctx.textAlign = "center";
      ctx.textBaseline = "middle";
      ctx.fillText("N", nx, ny);
    }

    // Coordinate footer (shows scrolled view center & floor in Dumapic/Malor fullMode)
    ctx.fillStyle = "rgba(220, 226, 242, 0.84)";
    ctx.font = "10px monospace";
    ctx.textAlign = "left";
    ctx.textBaseline = "alphabetic";
    if (fullMode) {
      const viewLabel = showMark
        ? `現在:(${pos.x},${pos.y}) B${pos.z + 1}F  →  移動先:(${centerX},${centerY}) B${viewZ + 1}F`
        : `現在:(${pos.x},${pos.y}) B${pos.z + 1}F   表示中心:(${centerX},${centerY}) B${viewZ + 1}F`;
      ctx.fillText(viewLabel, 8, H - 6);
    } else {
      ctx.fillText(`(${pos.x}, ${pos.y}) B${pos.z + 1}F`, 6, H - 5);
    }
  }

  global.HizardryMaze2D = { renderMaze2D, renderMiniMap2D };
})(window);
