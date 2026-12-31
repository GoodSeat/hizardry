"use strict";

/**
 * hizardry Zero-Dependency WebGL 3D Dungeon Renderer
 * - Builds real 3D dungeon geometry from `frame.mazeView.localCells` (works for finite AND infinite floors)
 * - Smooth 180ms cubic-eased camera movement, turning, subtle step bob, and wall-bump recoil
 * - Procedural stone/door/secret-door/floor/ceiling/stair textures + dynamic torchlight & floor-theme fog
 */
(function (global) {
  // Match 2D perspective distance: front wall at d=0 spans ~61% of viewport height (leaving ~78px of floor
  // right in front of the wall so enemies stand grounded on the floor instead of floating against a close wall!)
  const CELL = 2.2;
  const WALL_H = 1.50;
  const EYE_Y = 0.75;
  const CAM_BACK = 0.86;
  const FOV_DEG = 64;

  const DIR_YAW = {
    N: 0,
    E: -Math.PI / 2,
    S: Math.PI,
    W: Math.PI / 2
  };

  const VS_SRC = `
    attribute vec3 aPos;
    attribute vec3 aNorm;
    attribute vec2 aUv;
    attribute float aTexId;

    uniform mat4 uProj;
    uniform mat4 uView;

    varying vec3 vWorldPos;
    varying vec3 vNorm;
    varying vec2 vUv;
    varying float vTexId;

    void main() {
      vWorldPos = aPos;
      vNorm = aNorm;
      vUv = aUv;
      vTexId = aTexId;
      gl_Position = uProj * uView * vec4(aPos, 1.0);
    }
  `;

  // Atlas layout: 7 tiles horizontally (0:wall, 1:door, 2:secretDoor, 3:floor, 4:ceiling, 5:stairsUp, 6:stairsDown)
  const ATLAS_SLOTS = 7;
  const SLOT_SIZE = 256;

  const FS_SRC = `
    precision mediump float;

    uniform sampler2D uAtlas;
    uniform vec3 uCamPos;
    uniform vec3 uFogColor;
    uniform float uFogNear;
    uniform float uFogFar;
    uniform float uTorchPower;
    uniform vec3 uThemeTint;
    uniform float uFade;

    varying vec3 vWorldPos;
    varying vec3 vNorm;
    varying vec2 vUv;
    varying float vTexId;

    void main() {
      float idx = floor(vTexId + 0.5);
      vec2 tileUv = vec2((idx + clamp(vUv.x, 0.004, 0.996)) / 7.0, clamp(vUv.y, 0.004, 0.996));
      vec4 texCol = texture2D(uAtlas, tileUv);

      // Distance & directional torch shading
      vec3 toCam = uCamPos - vWorldPos;
      float dist = length(toCam);
      vec3 L = toCam / max(dist, 0.001);
      float ndl = max(dot(normalize(vNorm), L), 0.0);

      // Subtle directional bias so adjacent walls stay distinct at corners
      float orient = 0.86 + 0.14 * abs(vNorm.x) - 0.06 * abs(vNorm.y);

      float atten = 1.0 / (1.0 + 0.16 * dist + (0.14 / max(uTorchPower, 0.4)) * dist * dist);
      vec3 warmLight = vec3(1.06, 0.98, 0.86) * (0.28 + 0.92 * ndl) * atten * uTorchPower;
      vec3 ambient = mix(vec3(0.14, 0.15, 0.19), uFogColor * 0.55, 0.45);

      // Subtle corner-edge shading so adjacent wall tiles (d=0 vs d=1) read distinctly
      float edgeShade = 1.0;
      if (abs(vNorm.y) < 0.5) {
        float edgeDist = min(vUv.x, 1.0 - vUv.x);
        edgeShade = mix(0.76, 1.0, smoothstep(0.0, 0.045, edgeDist));
      }

      vec3 lit = texCol.rgb * uThemeTint * (ambient + warmLight) * orient * edgeShade;

      // Emissive rune shimmer on secret doors (texId == 2) or stair glow (texId == 5)
      if (abs(idx - 2.0) < 0.25) {
        lit += vec3(0.12, 0.30, 0.42) * atten;
      }

      // Smooth linear+exp fog driven by floor DungeonTheme
      float fogT = clamp((dist - uFogNear) / max(uFogFar - uFogNear, 0.5), 0.0, 1.0);
      fogT = fogT * fogT * (3.0 - 2.0 * fogT);
      vec3 finalCol = mix(lit, uFogColor, fogT) * uFade;

      gl_FragColor = vec4(finalCol, 1.0);
    }
  `;

  function hexToRgb01(hex) {
    const m = /^#?([0-9a-f]{6})$/i.exec(hex || "");
    if (!m) return [0.05, 0.06, 0.09];
    const n = parseInt(m[1], 16);
    return [((n >> 16) & 255) / 255, ((n >> 8) & 255) / 255, (n & 255) / 255];
  }

  // Deterministic pseudo-noise for crisp procedural masonry textures
  function hash2(x, y) {
    const s = Math.sin(x * 127.1 + y * 311.7) * 43758.5453;
    return s - Math.floor(s);
  }

  function buildProceduralAtlasCanvas() {
    const S = SLOT_SIZE;
    const cvs = document.createElement("canvas");
    cvs.width = S * ATLAS_SLOTS;
    cvs.height = S;
    const ctx = cvs.getContext("2d");

    // Helper: subtle grain noise
    function speckle(ox, count, alpha) {
      for (let i = 0; i < count; i++) {
        const px = ox + Math.floor(hash2(i, 1) * S);
        const py = Math.floor(hash2(i, 2) * S);
        const lum = hash2(i, 3) > 0.5 ? 255 : 0;
        ctx.fillStyle = `rgba(${lum},${lum},${lum},${alpha})`;
        ctx.fillRect(px, py, 2, 2);
      }
    }

    // Helper: hand-drawn wobbly ink line
    function inkLine(x0, y0, x1, y1, seed, amp) {
      const dx = x1 - x0;
      const dy = y1 - y0;
      const len = Math.hypot(dx, dy);
      if (len < 4) {
        ctx.beginPath();
        ctx.moveTo(x0, y0);
        ctx.lineTo(x1, y1);
        ctx.stroke();
        return;
      }
      const nx = -dy / len;
      const ny = dx / len;
      const steps = Math.max(3, Math.round(len / 20));
      ctx.beginPath();
      ctx.moveTo(x0, y0);
      for (let i = 1; i < steps; i++) {
        const t = i / steps;
        const off = (hash2(seed + i * 11.3, seed * 0.7) - 0.5) * 2 * amp;
        ctx.lineTo(x0 + dx * t + nx * off, y0 + dy * t + ny * off);
      }
      ctx.lineTo(x1, y1);
      ctx.stroke();
    }

    function inkRect(x, y, w, h, seed, amp) {
      inkLine(x, y, x + w, y, seed + 1, amp);
      inkLine(x + w, y, x + w, y + h, seed + 2, amp);
      inkLine(x + w, y + h, x, y + h, seed + 3, amp);
      inkLine(x, y + h, x, y, seed + 4, amp);
    }

    function hatchRegion(x, y, w, h, spacing, seed, alpha) {
      ctx.save();
      ctx.beginPath();
      ctx.rect(x, y, w, h);
      ctx.clip();
      ctx.strokeStyle = `rgba(12,10,9,${alpha})`;
      ctx.lineWidth = 1;
      for (let d = -h; d < w + h; d += spacing) {
        const j = (hash2(seed + d, d * 0.3) - 0.5) * 2.2;
        ctx.beginPath();
        ctx.moveTo(x + d + j, y);
        ctx.lineTo(x + d - h * 0.45 + j, y + h);
        ctx.stroke();
      }
      ctx.restore();
    }

    // 0: Hand-drawn Stone Masonry Wall
    {
      const ox = 0;
      ctx.fillStyle = "#3a3531";
      ctx.fillRect(ox, 0, S, S);
      const rows = 4;
      const rh = S / rows;
      for (let r = 0; r < rows; r++) {
        const y = r * rh;
        const cols = 2;
        const cw = S / cols;
        const shift = (r % 2) * (cw * 0.5);
        for (let c = -1; c <= cols; c++) {
          const x = ox + c * cw + shift;
          const v = Math.floor(74 + hash2(r + 7, c + 13) * 26);
          const bx = Math.max(ox, x + 2);
          const bw = cw - 4;
          const bh = rh - 4;
          ctx.fillStyle = `rgb(${v + 6},${v + 1},${v - 5})`;
          ctx.fillRect(bx, y + 2, bw, bh);
          // Hand-inked inner cross-hatching on lower portion of each stone
          hatchRegion(bx, y + bh * 0.62, bw, bh * 0.42, 7, r * 31 + c * 17, 0.22);
          // Subtle parchment/watercolor highlight on top
          ctx.fillStyle = "rgba(235,220,195,0.10)";
          ctx.fillRect(bx, y + 2, bw, 3);
          // Wobbly black ink outline
          ctx.strokeStyle = "#161311";
          ctx.lineWidth = 2.2;
          inkRect(bx, y + 2, bw, bh, r * 19 + c * 7 + 5, 1.6);
        }
      }
      speckle(ox, 280, 0.08);
    }

    // 1: Heavy Hand-drawn Wooden & Iron Door set in Stone Frame
    {
      const ox = S;
      ctx.drawImage(cvs, 0, 0, S, S, ox, 0, S, S);
      const dw = S * 0.62, dh = S * 0.84;
      const dx = ox + (S - dw) / 2, dy = S - dh;
      // Stone lintel frame
      ctx.fillStyle = "#453e38";
      ctx.fillRect(dx - 8, dy - 8, dw + 16, dh + 8);
      ctx.strokeStyle = "#14110f";
      ctx.lineWidth = 2.6;
      inkRect(dx - 8, dy - 8, dw + 16, dh + 8, 91, 1.8);
      // Wood planks
      ctx.fillStyle = "#5b3820";
      ctx.fillRect(dx, dy, dw, dh);
      hatchRegion(dx, dy + dh * 0.65, dw, dh * 0.35, 6, 113, 0.26);
      ctx.strokeStyle = "#1e120a";
      ctx.lineWidth = 2;
      for (let p = 1; p < 5; p++) {
        const px = dx + (dw * p) / 5;
        inkLine(px, dy, px, dy + dh, 130 + p * 11, 1.4);
      }
      // Iron cross bands & rivets
      ctx.fillStyle = "#30333a";
      ctx.fillRect(dx, dy + dh * 0.22, dw, 8);
      ctx.fillRect(dx, dy + dh * 0.72, dw, 8);
      ctx.strokeStyle = "#12100e";
      ctx.lineWidth = 2;
      inkRect(dx, dy + dh * 0.22, dw, 8, 201, 0.9);
      inkRect(dx, dy + dh * 0.72, dw, 8, 202, 0.9);
      ctx.strokeStyle = "#9c7c44";
      ctx.lineWidth = 2.2;
      inkRect(dx, dy, dw, dh, 203, 1.2);
      // Brass ring handle
      ctx.beginPath();
      ctx.arc(dx + dw * 0.78, dy + dh * 0.5, 5.5, 0, Math.PI * 2);
      ctx.stroke();
      speckle(ox, 160, 0.06);
    }

    // 2: Revealed Secret Door (Stone wall with luminous cyan-gold arcane seam)
    {
      const ox = S * 2;
      ctx.drawImage(cvs, 0, 0, S, S, ox, 0, S, S);
      const dw = S * 0.62, dh = S * 0.84;
      const dx = ox + (S - dw) / 2, dy = S - dh;
      ctx.fillStyle = "rgba(85, 195, 235, 0.22)";
      ctx.fillRect(dx, dy, dw, dh);
      ctx.strokeStyle = "#8ce8ff";
      ctx.lineWidth = 3;
      ctx.strokeRect(dx, dy, dw, dh);
      // Arcane diamond sigil
      ctx.beginPath();
      ctx.moveTo(dx + dw / 2, dy + dh * 0.25);
      ctx.lineTo(dx + dw * 0.72, dy + dh * 0.5);
      ctx.lineTo(dx + dw / 2, dy + dh * 0.75);
      ctx.lineTo(dx + dw * 0.28, dy + dh * 0.5);
      ctx.closePath();
      ctx.stroke();
    }

    // 3: Hand-drawn Flagstone Floor
    {
      const ox = S * 3;
      ctx.fillStyle = "#35312d";
      ctx.fillRect(ox, 0, S, S);
      const n = 2;
      const sz = S / n;
      for (let r = 0; r < n; r++) {
        for (let c = 0; c < n; c++) {
          const v = Math.floor(58 + hash2(r + 31, c + 17) * 20);
          const bx = ox + c * sz + 3;
          const by = r * sz + 3;
          ctx.fillStyle = `rgb(${v + 4},${v + 1},${v - 3})`;
          ctx.fillRect(bx, by, sz - 6, sz - 6);
          hatchRegion(bx, by + sz * 0.65, sz - 6, sz * 0.3, 8, 300 + r * 17 + c * 9, 0.2);
          ctx.strokeStyle = "#171412";
          ctx.lineWidth = 2.2;
          inkRect(bx, by, sz - 6, sz - 6, 350 + r * 13 + c * 7, 1.5);
        }
      }
      speckle(ox, 280, 0.09);
    }

    // 4: Hand-drawn Vaulted Stone Ceiling
    {
      const ox = S * 4;
      ctx.fillStyle = "#2d2e35";
      ctx.fillRect(ox, 0, S, S);
      hatchRegion(ox, 0, S, S, 11, 410, 0.14);
      ctx.strokeStyle = "#14151a";
      ctx.lineWidth = 3;
      inkRect(ox + 3, 3, S - 6, S - 6, 420, 1.8);
      inkLine(ox, 0, ox + S, S, 421, 1.8);
      inkLine(ox + S, 0, ox, S, 422, 1.8);
      speckle(ox, 180, 0.07);
    }

    // 5: Stairs Up (Ceiling hatch)
    {
      const ox = S * 5;
      ctx.fillStyle = "#2b2c35";
      ctx.fillRect(ox, 0, S, S);
      ctx.strokeStyle = "#d9b468";
      ctx.lineWidth = 6;
      ctx.strokeRect(ox + 14, 14, S - 28, S - 28);
      for (let i = 0; i < 6; i++) {
        const shade = 115 + i * 20;
        ctx.fillStyle = `rgb(${shade},${shade - 6},${shade - 16})`;
        ctx.fillRect(ox + 26, 26 + i * 34, S - 52, 24);
      }
    }

    // 6: Stairs Down (Floor pit)
    {
      const ox = S * 6;
      ctx.fillStyle = "#161822";
      ctx.fillRect(ox, 0, S, S);
      ctx.strokeStyle = "#8aa8d6";
      ctx.lineWidth = 6;
      ctx.strokeRect(ox + 14, 14, S - 28, S - 28);
      for (let i = 0; i < 6; i++) {
        const shade = 95 - i * 11;
        ctx.fillStyle = `rgb(${shade},${shade + 4},${shade + 14})`;
        ctx.fillRect(ox + 26, 26 + i * 34, S - 52, 24);
      }
    }

    return cvs;
  }

  function createAtlasTexture(gl, cvs) {
    const tex = gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D, tex);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, cvs);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
    return tex;
  }

  function normalizeTexUrl(raw) {
    if (!raw) return "";
    if (raw.startsWith("http://") || raw.startsWith("https://") || raw.startsWith("/")) return raw;
    return "/" + raw.replace(/^\/+/, "");
  }

  function compileShader(gl, type, src) {
    const sh = gl.createShader(type);
    gl.shaderSource(sh, src);
    gl.compileShader(sh);
    if (!gl.getShaderParameter(sh, gl.COMPILE_STATUS)) {
      console.error("WebGL shader error:", gl.getShaderInfoLog(sh));
      gl.deleteShader(sh);
      return null;
    }
    return sh;
  }

  function mat4Perspective(fovRad, aspect, near, far) {
    const f = 1.0 / Math.tan(fovRad / 2);
    const nf = 1 / (near - far);
    return new Float32Array([
      f / aspect, 0, 0, 0,
      0, f, 0, 0,
      0, 0, (far + near) * nf, -1,
      0, 0, (2 * far * near) * nf, 0
    ]);
  }

  function mat4View(camX, camY, camZ, yaw, pitch) {
    const cy = Math.cos(-yaw), sy = Math.sin(-yaw);
    const cp = Math.cos(-pitch), sp = Math.sin(-pitch);
    // R = Rx(-pitch) * Ry(-yaw), T = -cam
    const r00 = cy,      r01 = 0,   r02 = sy;
    const r10 = sp * sy, r11 = cp,  r12 = -sp * cy;
    const r20 = -cp * sy, r21 = sp, r22 = cp * cy;
    const tx = -(r00 * camX + r01 * camY + r02 * camZ);
    const ty = -(r10 * camX + r11 * camY + r12 * camZ);
    const tz = -(r20 * camX + r21 * camY + r22 * camZ);
    // Column-major for WebGL
    return new Float32Array([
      r00, r10, r20, 0,
      r01, r11, r21, 0,
      r02, r12, r22, 0,
      tx,  ty,  tz,  1
    ]);
  }

  function shortestAngleDelta(from, to) {
    let d = (to - from) % (Math.PI * 2);
    if (d > Math.PI) d -= Math.PI * 2;
    if (d < -Math.PI) d += Math.PI * 2;
    return d;
  }

  function pushQuad(verts, p0, p1, p2, p3, nx, ny, nz, texId) {
    // 2 triangles: (p0,p1,p2) and (p0,p2,p3), each vertex = 9 floats (pos3, norm3, uv2, texId1)
    const v = [
      p0[0], p0[1], p0[2], nx, ny, nz, 0, 1, texId,
      p1[0], p1[1], p1[2], nx, ny, nz, 1, 1, texId,
      p2[0], p2[1], p2[2], nx, ny, nz, 1, 0, texId,
      p0[0], p0[1], p0[2], nx, ny, nz, 0, 1, texId,
      p2[0], p2[1], p2[2], nx, ny, nz, 1, 0, texId,
      p3[0], p3[1], p3[2], nx, ny, nz, 0, 0, texId
    ];
    for (let i = 0; i < v.length; i++) verts.push(v[i]);
  }

  function faceTexId(face) {
    if (face === "Door") return 1;
    if (face === "SecretDoor") return 2;
    return 0;
  }

  function buildMazeGeometry(mazeView) {
    const verts = [];
    const cells = (mazeView && mazeView.localCells) || [];
    const half = CELL / 2;

    for (const c of cells) {
      const cx = c.x * CELL;
      const cz = -c.y * CELL;
      const nts = c.notices || [];
      const isStone = nts.includes("Stone");
      if (isStone) continue;

      const hasUp = nts.includes("Up");
      const hasDown = nts.includes("Down");

      // Floor (y = 0)
      pushQuad(
        verts,
        [cx - half, 0, cz + half],
        [cx + half, 0, cz + half],
        [cx + half, 0, cz - half],
        [cx - half, 0, cz - half],
        0, 1, 0,
        hasDown ? 6 : 3
      );

      // Ceiling (y = WALL_H)
      pushQuad(
        verts,
        [cx - half, WALL_H, cz - half],
        [cx + half, WALL_H, cz - half],
        [cx + half, WALL_H, cz + half],
        [cx - half, WALL_H, cz + half],
        0, -1, 0,
        hasUp ? 5 : 4
      );

      // North wall (z = cz - half, facing +Z into cell)
      if (c.n && c.n !== "Passage") {
        pushQuad(
          verts,
          [cx - half, 0,      cz - half],
          [cx + half, 0,      cz - half],
          [cx + half, WALL_H, cz - half],
          [cx - half, WALL_H, cz - half],
          0, 0, 1,
          faceTexId(c.n)
        );
      }

      // South wall (z = cz + half, facing -Z into cell)
      if (c.s && c.s !== "Passage") {
        pushQuad(
          verts,
          [cx + half, 0,      cz + half],
          [cx - half, 0,      cz + half],
          [cx - half, WALL_H, cz + half],
          [cx + half, WALL_H, cz + half],
          0, 0, -1,
          faceTexId(c.s)
        );
      }

      // West wall (x = cx - half, facing +X into cell)
      if (c.w && c.w !== "Passage") {
        pushQuad(
          verts,
          [cx - half, 0,      cz + half],
          [cx - half, 0,      cz - half],
          [cx - half, WALL_H, cz - half],
          [cx - half, WALL_H, cz + half],
          1, 0, 0,
          faceTexId(c.w)
        );
      }

      // East wall (x = cx + half, facing -X into cell)
      if (c.e && c.e !== "Passage") {
        pushQuad(
          verts,
          [cx + half, 0,      cz - half],
          [cx + half, 0,      cz + half],
          [cx + half, WALL_H, cz + half],
          [cx + half, WALL_H, cz - half],
          -1, 0, 0,
          faceTexId(c.e)
        );
      }
    }
    return new Float32Array(verts);
  }

  class Maze3DRenderer {
    constructor() {
      this.canvas = null;
      this.gl = null;
      this.prog = null;
      this.atlas = null;
      this.baseAtlasCanvas = null;
      this.atlasCanvas = null;
      this.imageCache = new Map();
      this.lastThemeKey = null;
      this.vbo = null;
      this.vertCount = 0;
      this.rafId = null;

      this.mazeView = null;
      this.fromCam = null;
      this.toCam = null;
      this.animStart = 0;
      this.animDuration = 180;
      this.shakeFx = 0;
      this.shakeFy = 0;
      this.stairsSy = 0;
      this.fadeStart = 0;
      this.lastGridKey = null;
    }

    init(canvas) {
      if (this.gl && this.canvas === canvas) return true;
      const gl = canvas.getContext("webgl", { antialias: true, alpha: false })
              || canvas.getContext("experimental-webgl", { antialias: true, alpha: false });
      if (!gl) return false;

      const vs = compileShader(gl, gl.VERTEX_SHADER, VS_SRC);
      const fs = compileShader(gl, gl.FRAGMENT_SHADER, FS_SRC);
      if (!vs || !fs) return false;

      const prog = gl.createProgram();
      gl.attachShader(prog, vs);
      gl.attachShader(prog, fs);
      gl.linkProgram(prog);
      if (!gl.getProgramParameter(prog, gl.LINK_STATUS)) {
        console.error("WebGL link error:", gl.getProgramInfoLog(prog));
        return false;
      }

      this.canvas = canvas;
      this.gl = gl;
      this.prog = prog;
      this.baseAtlasCanvas = buildProceduralAtlasCanvas();
      this.atlasCanvas = document.createElement("canvas");
      this.atlasCanvas.width = this.baseAtlasCanvas.width;
      this.atlasCanvas.height = this.baseAtlasCanvas.height;
      this.atlasCanvas.getContext("2d").drawImage(this.baseAtlasCanvas, 0, 0);
      this.atlas = createAtlasTexture(gl, this.atlasCanvas);
      this.vbo = gl.createBuffer();

      this.loc = {
        aPos: gl.getAttribLocation(prog, "aPos"),
        aNorm: gl.getAttribLocation(prog, "aNorm"),
        aUv: gl.getAttribLocation(prog, "aUv"),
        aTexId: gl.getAttribLocation(prog, "aTexId"),
        uProj: gl.getUniformLocation(prog, "uProj"),
        uView: gl.getUniformLocation(prog, "uView"),
        uAtlas: gl.getUniformLocation(prog, "uAtlas"),
        uCamPos: gl.getUniformLocation(prog, "uCamPos"),
        uFogColor: gl.getUniformLocation(prog, "uFogColor"),
        uFogNear: gl.getUniformLocation(prog, "uFogNear"),
        uFogFar: gl.getUniformLocation(prog, "uFogFar"),
        uTorchPower: gl.getUniformLocation(prog, "uTorchPower"),
        uThemeTint: gl.getUniformLocation(prog, "uThemeTint"),
        uFade: gl.getUniformLocation(prog, "uFade")
      };

      gl.enable(gl.DEPTH_TEST);
      gl.enable(gl.CULL_FACE);
      gl.cullFace(gl.BACK);
      return true;
    }

    syncThemeTextures(theme) {
      const t = theme || {};
      const urls = [
        normalizeTexUrl(t.wall),
        normalizeTexUrl(t.door),
        normalizeTexUrl(t.secretDoor),
        normalizeTexUrl(t.floor),
        normalizeTexUrl(t.ceiling),
        normalizeTexUrl(t.stairsUp),
        normalizeTexUrl(t.stairsDown)
      ];
      const key = urls.join("|");
      if (key === this.lastThemeKey) return;
      this.lastThemeKey = key;

      const redrawAndUpload = () => {
        if (!this.gl || !this.atlasCanvas || !this.baseAtlasCanvas) return;
        const ctx = this.atlasCanvas.getContext("2d");
        ctx.drawImage(this.baseAtlasCanvas, 0, 0);
        for (let i = 0; i < ATLAS_SLOTS; i++) {
          const u = urls[i];
          if (!u) continue;
          const entry = this.imageCache.get(u);
          if (entry && entry.loaded && entry.img) {
            ctx.drawImage(entry.img, i * SLOT_SIZE, 0, SLOT_SIZE, SLOT_SIZE);
          }
        }
        const gl = this.gl;
        gl.bindTexture(gl.TEXTURE_2D, this.atlas);
        gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, this.atlasCanvas);
      };

      redrawAndUpload();

      for (let i = 0; i < ATLAS_SLOTS; i++) {
        const u = urls[i];
        if (!u || this.imageCache.has(u)) continue;
        const entry = { loaded: false, img: new Image() };
        this.imageCache.set(u, entry);
        entry.img.onload = () => {
          entry.loaded = true;
          if (this.lastThemeKey === key) redrawAndUpload();
        };
        entry.img.onerror = () => {
          entry.loaded = false;
        };
        entry.img.src = u;
      }
    }

    updateFrame(canvas, mazeView, effects = null) {
      if (!this.init(canvas) || !mazeView || !mazeView.position) return false;
      this.mazeView = mazeView;
      this.syncThemeTextures(mazeView.theme);

      const fOff = (effects && Array.isArray(effects.frame)) ? effects.frame : [0, 0];
      const sOff = (effects && Array.isArray(effects.scene)) ? effects.scene : [0, 0];
      this.shakeFx = Number(fOff[0]) || 0;
      this.shakeFy = Number(fOff[1]) || 0;
      const isStairs = (this.shakeFx === 0 && this.shakeFy === 0 && (Number(sOff[1]) || 0) !== 0);
      this.stairsSy = isStairs ? (Number(sOff[1]) || 0) : 0;

      const pos = mazeView.position;
      const target = {
        x: pos.x * CELL,
        z: -pos.y * CELL,
        yaw: DIR_YAW[pos.direction] ?? 0,
        gx: pos.x,
        gy: pos.y,
        gz: pos.z
      };

      const now = performance.now();
      if (!this.toCam) {
        this.fromCam = { ...target };
        this.toCam = { ...target };
        this.animStart = now;
        this.fadeStart = now;
      } else {
        const cur = this.sampleCamera(now);
        const sameFloor = this.toCam.gz === target.gz;
        const dist = Math.abs(this.toCam.gx - target.gx) + Math.abs(this.toCam.gy - target.gy);
        if (!sameFloor || dist > 2) {
          // Floor change or teleport: snap cleanly; during stairs scroll-in skip black fade so slide is crisp
          this.fromCam = { ...target };
          this.toCam = { ...target };
          this.animStart = now;
          this.fadeStart = isStairs ? (now - 1000) : now;
        } else if (this.toCam.gx !== target.gx || this.toCam.gy !== target.gy || this.toCam.yaw !== target.yaw) {
          // Use unshifted cell-center baseX/baseZ/baseYaw so CAM_BACK & shake are NEVER baked in!
          this.fromCam = { x: cur.baseX, z: cur.baseZ, yaw: cur.baseYaw, gx: this.toCam.gx, gy: this.toCam.gy, gz: this.toCam.gz };
          this.toCam = { ...target };
          this.animStart = now;
          this.animDuration = 180;
        }
      }

      // Rebuild VBO when position/floor/cells change
      const geom = buildMazeGeometry(mazeView);
      const gl = this.gl;
      gl.bindBuffer(gl.ARRAY_BUFFER, this.vbo);
      gl.bufferData(gl.ARRAY_BUFFER, geom, gl.DYNAMIC_DRAW);
      this.vertCount = geom.length / 9;

      this.ensureLoop();
      return true;
    }

    sampleCamera(now) {
      if (!this.toCam) return { x: 0, y: EYE_Y, z: 0, baseX: 0, baseZ: 0, baseYaw: 0, yaw: 0, pitch: 0 };
      const rawT = Math.min(1, Math.max(0, (now - this.animStart) / Math.max(1, this.animDuration)));
      // Cubic ease-out
      const t = 1 - Math.pow(1 - rawT, 3);
      const baseX = this.fromCam.x + (this.toCam.x - this.fromCam.x) * t;
      const baseZ = this.fromCam.z + (this.toCam.z - this.fromCam.z) * t;
      const baseYaw = this.fromCam.yaw + shortestAngleDelta(this.fromCam.yaw, this.toCam.yaw) * t;

      const moved = (this.fromCam.x !== this.toCam.x || this.fromCam.z !== this.toCam.z);
      const bob = moved && rawT < 1 ? Math.sin(rawT * Math.PI) * 0.042 : 0;

      // Crisp 1:1 synced wall-bump / hit recoil (ends immediately when engine clears frameTrans ~80ms!)
      let yaw = baseYaw;
      let pitch = 0;
      let bumpBack = 0;
      if (this.shakeFx !== 0 || this.shakeFy !== 0) {
        bumpBack = 0.045;
        yaw += this.shakeFx * 0.012;
        pitch += this.shakeFy * 0.014;
      } else if (this.stairsSy !== 0) {
        // Subtle vertical pitch tilt during stairs climb/descent
        pitch = Math.max(-0.12, Math.min(0.12, (this.stairsSy / 20) * 0.12));
      }

      const fwdX = -Math.sin(yaw);
      const fwdZ = -Math.cos(yaw);
      const back = CAM_BACK + bumpBack;
      return {
        x: baseX - fwdX * back,
        y: EYE_Y + bob,
        z: baseZ - fwdZ * back,
        baseX,
        baseZ,
        baseYaw,
        yaw,
        pitch
      };
    }

    ensureLoop() {
      if (this.rafId !== null) return;
      const tick = (now) => {
        if (!this.gl || !this.mazeView) {
          this.rafId = null;
          return;
        }
        this.draw(now);
        this.rafId = requestAnimationFrame(tick);
      };
      this.rafId = requestAnimationFrame(tick);
    }

    stop() {
      if (this.rafId !== null) {
        cancelAnimationFrame(this.rafId);
        this.rafId = null;
      }
      // Clear cached camera pose so re-entering a dungeon snaps cleanly to entry direction without spinning
      this.fromCam = null;
      this.toCam = null;
      this.mazeView = null;
      this.shakeFx = 0;
      this.shakeFy = 0;
      this.stairsSy = 0;
    }

    draw(now) {
      const gl = this.gl;
      const mv = this.mazeView;
      const W = this.canvas.width;
      const H = this.canvas.height;
      gl.viewport(0, 0, W, H);

      const theme = mv.theme || {};
      const fogRgb = mv.inDark ? [0.01, 0.012, 0.02] : hexToRgb01(theme.fogColor || "#0b0d13");

      gl.clearColor(fogRgb[0], fogRgb[1], fogRgb[2], 1.0);
      gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);

      if (mv.inStone || mv.inDark || this.vertCount === 0) return;

      const cam = this.sampleCamera(now);
      const hasLight = Boolean(mv.onLight || mv.superLight);
      const flicker = 0.97 + 0.03 * Math.sin(now * 0.007) * Math.cos(now * 0.013);
      const torchPower = (hasLight ? 2.25 : 1.3) * flicker;
      const cellScale = CELL / 2.0;
      const fogNear = (theme.fogNear ?? 1.4) * cellScale * (hasLight ? 1.55 : 0.95) + CAM_BACK;
      const fogFar = (theme.fogFar ?? 5.5) * cellScale * (hasLight ? 1.75 : 0.92) + CAM_BACK;

      // Bright misty themes (like B6F Boundless Field #dde5ef) get pale ethereal wall tint
      const fogLum = 0.299 * fogRgb[0] + 0.587 * fogRgb[1] + 0.114 * fogRgb[2];
      const themeTint = fogLum > 0.55
        ? [1.18, 1.22, 1.28]
        : [0.92 + fogRgb[0] * 0.45, 0.92 + fogRgb[1] * 0.45, 0.92 + fogRgb[2] * 0.45];

      const fade = Math.min(1.0, (now - this.fadeStart) / 220);

      gl.useProgram(this.prog);
      gl.bindBuffer(gl.ARRAY_BUFFER, this.vbo);

      const stride = 9 * 4;
      gl.enableVertexAttribArray(this.loc.aPos);
      gl.vertexAttribPointer(this.loc.aPos, 3, gl.FLOAT, false, stride, 0);
      gl.enableVertexAttribArray(this.loc.aNorm);
      gl.vertexAttribPointer(this.loc.aNorm, 3, gl.FLOAT, false, stride, 12);
      gl.enableVertexAttribArray(this.loc.aUv);
      gl.vertexAttribPointer(this.loc.aUv, 2, gl.FLOAT, false, stride, 24);
      gl.enableVertexAttribArray(this.loc.aTexId);
      gl.vertexAttribPointer(this.loc.aTexId, 1, gl.FLOAT, false, stride, 32);

      gl.activeTexture(gl.TEXTURE0);
      gl.bindTexture(gl.TEXTURE_2D, this.atlas);
      gl.uniform1i(this.loc.uAtlas, 0);

      const proj = mat4Perspective((FOV_DEG * Math.PI) / 180, W / H, 0.08, 36.0);
      const view = mat4View(cam.x, cam.y, cam.z, cam.yaw, cam.pitch);
      gl.uniformMatrix4fv(this.loc.uProj, false, proj);
      gl.uniformMatrix4fv(this.loc.uView, false, view);
      gl.uniform3f(this.loc.uCamPos, cam.x, cam.y, cam.z);
      gl.uniform3f(this.loc.uFogColor, fogRgb[0], fogRgb[1], fogRgb[2]);
      gl.uniform1f(this.loc.uFogNear, fogNear);
      gl.uniform1f(this.loc.uFogFar, fogFar);
      gl.uniform1f(this.loc.uTorchPower, torchPower);
      gl.uniform3f(this.loc.uThemeTint, themeTint[0], themeTint[1], themeTint[2]);
      gl.uniform1f(this.loc.uFade, fade);

      gl.drawArrays(gl.TRIANGLES, 0, this.vertCount);
    }
  }

  const instance = new Maze3DRenderer();
  let webglSupportedCache = null;

  global.HizardryMaze3D = {
    isSupported() {
      if (webglSupportedCache !== null) return webglSupportedCache;
      try {
        const c = document.createElement("canvas");
        const gl = c.getContext("webgl") || c.getContext("experimental-webgl");
        webglSupportedCache = Boolean(gl);
        if (gl) {
          const ext = gl.getExtension("WEBGL_lose_context");
          if (ext) ext.loseContext();
        }
        return webglSupportedCache;
      } catch {
        webglSupportedCache = false;
        return false;
      }
    },
    updateFrame(canvas, mazeView, effects) {
      return instance.updateFrame(canvas, mazeView, effects);
    },
    stop() {
      instance.stop();
    }
  };
})(window);
