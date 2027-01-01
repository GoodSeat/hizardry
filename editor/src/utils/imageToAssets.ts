export type AaPaletteId = "hizardry" | "classic" | "detailed";

export interface PngProcessOptions {
  removeBlackBg: boolean;
  blackThreshold: number; // default 20
  featherRange: number;   // default 32
  maxSize: number;        // default 512
  cropMargin: boolean;    // default true
}

export interface AaGenerateOptions {
  palette: AaPaletteId;
  cols: number;           // default 75
  maxRows: number;        // default 32
  charAspect: number;     // default 0.5 (width / height of monospace glyph)
  contrast: number;       // default 1.15 (0.5 .. 2.5)
  gamma: number;          // default 1.0 (0.4 .. 2.2)
  autoNormalize: boolean; // default true
  invert: boolean;        // default false
  alphaThreshold: number; // default 40
}

export const AA_PALETTES: Record<AaPaletteId, { label: string; chars: string }> = {
  hizardry: {
    label: "Hizardry 標準風（高精細）",
    chars: " .,:;-~=+*?vzoruwXZH#M@"
  },
  classic: {
    label: "シンプル ASCII（10階調）",
    chars: " .:-=+*#%@"
  },
  detailed: {
    label: "超高階調（細密）",
    chars: " .'`^\",:;Il!i><~+_-?][}{1)(|/tfjrxnuvczXYUJCLQ0OZmwqpdbkhao*#MW&8%B@$"
  }
};

export const DEFAULT_PNG_OPTIONS: PngProcessOptions = {
  removeBlackBg: true,
  blackThreshold: 20,
  featherRange: 32,
  maxSize: 512,
  cropMargin: true
};

export const DEFAULT_AA_OPTIONS: AaGenerateOptions = {
  palette: "hizardry",
  cols: 75,
  maxRows: 32,
  charAspect: 0.5,
  contrast: 1.15,
  gamma: 1.0,
  autoNormalize: true,
  invert: false,
  alphaThreshold: 40
};

export function loadImageFromFile(file: File): Promise<HTMLImageElement> {
  return new Promise((resolve, reject) => {
    const url = URL.createObjectURL(file);
    const img = new Image();
    img.onload = () => {
      URL.revokeObjectURL(url);
      resolve(img);
    };
    img.onerror = () => {
      URL.revokeObjectURL(url);
      reject(new Error(`画像を読み込めませんでした: ${file.name}`));
    };
    img.src = url;
  });
}

/**
 * Deterministic browser Canvas port of tools/import-torio-pictures.ps1:
 *  - Detects whether borders already contain alpha transparency
 *  - Exterior 4-neighbor BFS flood-fill from image borders for black background
 *  - Isolated 1px JPEG compression speck removal
 *  - Smooth anti-aliased edge feathering + un-premultiply (eliminates dark halo)
 *  - Tight non-transparent bounding box crop + resize down to maxSize
 */
export function processImageToCanvas(
  img: HTMLImageElement,
  opts: PngProcessOptions
): HTMLCanvasElement {
  const w = img.naturalWidth || img.width;
  const h = img.naturalHeight || img.height;

  const srcCanvas = document.createElement("canvas");
  srcCanvas.width = w;
  srcCanvas.height = h;
  const sctx = srcCanvas.getContext("2d", { willReadFrequently: true });
  if (!sctx) throw new Error("Canvas 2D context unavailable");
  sctx.drawImage(img, 0, 0, w, h);

  const imgData = sctx.getImageData(0, 0, w, h);
  const buf = imgData.data; // RGBA

  if (opts.removeBlackBg) {
    // 1. Check whether border already has alpha transparency
    let borderTotal = 0;
    let borderTransparent = 0;
    for (let x = 0; x < w; x++) {
      borderTotal += 2;
      if (buf[x * 4 + 3] < 245) borderTransparent++;
      if (buf[((h - 1) * w + x) * 4 + 3] < 245) borderTransparent++;
    }
    for (let y = 1; y < h - 1; y++) {
      borderTotal += 2;
      if (buf[y * w * 4 + 3] < 245) borderTransparent++;
      if (buf[(y * w + (w - 1)) * 4 + 3] < 245) borderTransparent++;
    }

    const alreadyTransparent = borderTotal > 0 && borderTransparent * 5 >= borderTotal;

    if (!alreadyTransparent) {
      const blackThreshold = Math.max(0, Math.min(255, opts.blackThreshold));
      const featherRange = Math.max(1, opts.featherRange);
      const isBg = new Uint8Array(w * h);
      const queue = new Int32Array(w * h);
      let qHead = 0;
      let qTail = 0;

      const trySeed = (sx: number, sy: number) => {
        const p = sy * w + sx;
        if (isBg[p]) return;
        const off = p * 4;
        const vmax = Math.max(buf[off], buf[off + 1], buf[off + 2]);
        if (vmax <= blackThreshold) {
          isBg[p] = 1;
          queue[qTail++] = p;
        }
      };

      for (let x = 0; x < w; x++) {
        trySeed(x, 0);
        trySeed(x, h - 1);
      }
      for (let y = 1; y < h - 1; y++) {
        trySeed(0, y);
        trySeed(w - 1, y);
      }

      while (qHead < qTail) {
        const cur = queue[qHead++];
        const cx = cur % w;
        const cy = (cur - cx) / w;
        if (cx > 0) trySeed(cx - 1, cy);
        if (cx + 1 < w) trySeed(cx + 1, cy);
        if (cy > 0) trySeed(cx, cy - 1);
        if (cy + 1 < h) trySeed(cx, cy + 1);
      }

      // Remove isolated 1px JPEG specks adjacent to >=3 bg pixels
      const speckLimit = blackThreshold + 12;
      for (let y = 1; y < h - 1; y++) {
        const row = y * w;
        for (let x = 1; x < w - 1; x++) {
          const p = row + x;
          if (isBg[p]) continue;
          const bgN = isBg[p - 1] + isBg[p + 1] + isBg[p - w] + isBg[p + w];
          if (bgN >= 3) {
            const off = p * 4;
            const vmax = Math.max(buf[off], buf[off + 1], buf[off + 2]);
            if (vmax <= speckLimit) isBg[p] = 1;
          }
        }
      }

      // Apply alpha=0 to background and smooth anti-aliased feathering on rim
      const softCap = blackThreshold + featherRange;
      for (let y = 0; y < h; y++) {
        const row = y * w;
        for (let x = 0; x < w; x++) {
          const p = row + x;
          const off = p * 4;
          if (isBg[p]) {
            buf[off] = 0;
            buf[off + 1] = 0;
            buf[off + 2] = 0;
            buf[off + 3] = 0;
            continue;
          }

          const touchesBg =
            (x > 0 && isBg[p - 1]) ||
            (x + 1 < w && isBg[p + 1]) ||
            (y > 0 && isBg[p - w]) ||
            (y + 1 < h && isBg[p + w]);

          if (touchesBg) {
            const r = buf[off];
            const g = buf[off + 1];
            const b = buf[off + 2];
            const vmax = Math.max(r, g, b);
            if (vmax < softCap) {
              let t = (vmax - blackThreshold) / featherRange;
              if (t < 0) t = 0;
              if (t > 1) t = 1;
              const a = Math.round(t * 255);
              buf[off + 3] = a;
              if (a > 8 && a < 255) {
                const inv = 255 / a;
                buf[off] = Math.min(255, Math.round(r * inv));
                buf[off + 1] = Math.min(255, Math.round(g * inv));
                buf[off + 2] = Math.min(255, Math.round(b * inv));
              } else if (a <= 8) {
                buf[off] = 0;
                buf[off + 1] = 0;
                buf[off + 2] = 0;
                buf[off + 3] = 0;
              }
            }
          }
        }
      }
      sctx.putImageData(imgData, 0, 0);
    }
  }

  // Tight bounding box crop
  let minX = 0;
  let minY = 0;
  let maxX = w - 1;
  let maxY = h - 1;

  if (opts.cropMargin) {
    minX = w;
    minY = h;
    maxX = -1;
    maxY = -1;
    for (let y = 0; y < h; y++) {
      const row = y * w;
      for (let x = 0; x < w; x++) {
        if (buf[(row + x) * 4 + 3] > 12) {
          if (x < minX) minX = x;
          if (x > maxX) maxX = x;
          if (y < minY) minY = y;
          if (y > maxY) maxY = y;
        }
      }
    }
    if (maxX < minX || maxY < minY) {
      minX = 0;
      minY = 0;
      maxX = w - 1;
      maxY = h - 1;
    } else {
      const pad = 4;
      minX = Math.max(0, minX - pad);
      minY = Math.max(0, minY - pad);
      maxX = Math.min(w - 1, maxX + pad);
      maxY = Math.min(h - 1, maxY + pad);
    }
  }

  const cropW = maxX - minX + 1;
  const cropH = maxY - minY + 1;
  const maxSize = Math.max(32, opts.maxSize || 512);
  const scale = Math.min(1, maxSize / Math.max(cropW, cropH));
  const outW = Math.max(1, Math.round(cropW * scale));
  const outH = Math.max(1, Math.round(cropH * scale));

  const outCanvas = document.createElement("canvas");
  outCanvas.width = outW;
  outCanvas.height = outH;
  const octx = outCanvas.getContext("2d");
  if (!octx) throw new Error("Canvas 2D context unavailable");
  octx.imageSmoothingEnabled = true;
  octx.imageSmoothingQuality = "high";
  octx.clearRect(0, 0, outW, outH);
  octx.drawImage(srcCanvas, minX, minY, cropW, cropH, 0, 0, outW, outH);
  return outCanvas;
}

/**
 * Convert an RGBA canvas (transparent background) into Hizardry 75-col CUI ASCII art.
 * Transparent pixels map to `' '` (CUI transparent); opaque pixels map across the
 * selected luminance ramp with optional contrast, gamma, and auto-normalization.
 */
export function generateAsciiFromCanvas(
  canvas: HTMLCanvasElement,
  opts: AaGenerateOptions
): string {
  const cols = Math.max(20, Math.min(100, Math.round(opts.cols || 75)));
  const maxRows = Math.max(8, Math.min(40, Math.round(opts.maxRows || 32)));
  const charAspect = Math.max(0.25, Math.min(1.0, opts.charAspect || 0.5));
  const ramp = (AA_PALETTES[opts.palette]?.chars || AA_PALETTES.hizardry.chars);

  const srcW = canvas.width;
  const srcH = canvas.height;
  if (srcW <= 0 || srcH <= 0) return "";

  // Fit inside (cols - 4) x maxRows while preserving aspect ratio for monospace glyphs
  const usableCols = Math.max(10, cols - 4);
  const imgAspect = srcW / srcH;
  // In character cells, cellAspect = (targetCols * charAspect) / targetRows == imgAspect
  // => targetCols / targetRows = imgAspect / charAspect
  const targetRatio = imgAspect / charAspect;

  let drawCols = usableCols;
  let drawRows = Math.round(drawCols / targetRatio);
  if (drawRows > maxRows) {
    drawRows = maxRows;
    drawCols = Math.max(1, Math.round(drawRows * targetRatio));
  }
  drawCols = Math.min(usableCols, Math.max(1, drawCols));
  drawRows = Math.min(maxRows, Math.max(1, drawRows));

  // Downsample onto a small sampling canvas (area-averaged via high-quality smoothing)
  const sampleCanvas = document.createElement("canvas");
  sampleCanvas.width = drawCols;
  sampleCanvas.height = drawRows;
  const sctx = sampleCanvas.getContext("2d", { willReadFrequently: true });
  if (!sctx) return "";
  sctx.imageSmoothingEnabled = true;
  sctx.imageSmoothingQuality = "high";
  sctx.clearRect(0, 0, drawCols, drawRows);
  sctx.drawImage(canvas, 0, 0, srcW, srcH, 0, 0, drawCols, drawRows);

  const data = sctx.getImageData(0, 0, drawCols, drawRows).data;
  const total = drawCols * drawRows;
  const lum = new Float32Array(total);
  const alpha = new Uint8Array(total);

  let minLum = 1.0;
  let maxLum = 0.0;
  for (let i = 0; i < total; i++) {
    const off = i * 4;
    const a = data[off + 3];
    alpha[i] = a;
    if (a < opts.alphaThreshold) {
      lum[i] = -1;
      continue;
    }
    const r = data[off] / 255;
    const g = data[off + 1] / 255;
    const b = data[off + 2] / 255;
    // Perceptual luminance weighted slightly by alpha
    const y = (0.299 * r + 0.587 * g + 0.114 * b) * (a / 255);
    lum[i] = y;
    if (y < minLum) minLum = y;
    if (y > maxLum) maxLum = y;
  }

  const span = maxLum - minLum;
  const leftPad = Math.max(0, Math.floor((cols - drawCols) / 2));
  const rightPad = Math.max(0, cols - drawCols - leftPad);
  const padL = " ".repeat(leftPad);
  const padR = " ".repeat(rightPad);
  const rampMax = ramp.length - 1;

  const lines: string[] = [];
  for (let r = 0; r < drawRows; r++) {
    let rowStr = padL;
    for (let c = 0; c < drawCols; c++) {
      const idx = r * drawCols + c;
      if (alpha[idx] < opts.alphaThreshold) {
        rowStr += " ";
        continue;
      }
      let v = lum[idx];
      if (opts.autoNormalize && span > 0.05) {
        v = (v - minLum) / span;
      }
      if (opts.invert) {
        v = 1 - v;
      }
      // Apply gamma & contrast around 0.5
      v = Math.pow(Math.max(0, Math.min(1, v)), opts.gamma);
      v = (v - 0.5) * opts.contrast + 0.5;
      v = Math.max(0, Math.min(1, v));

      // Keep opaque silhouette visible (at least index 1 when non-transparent)
      const ci = Math.max(1, Math.min(rampMax, Math.round(v * rampMax)));
      rowStr += ramp[ci];
    }
    rowStr += padR;
    lines.push(rowStr);
  }

  // Trim completely empty top/bottom lines (engine bottom-aligns to 40 rows automatically)
  while (lines.length > 1 && lines[0].trim() === "") lines.shift();
  while (lines.length > 1 && lines[lines.length - 1].trim() === "") lines.pop();

  return lines.join("\n") + "\n";
}

export function utf8ToBase64(str: string): string {
  const bytes = new TextEncoder().encode(str);
  let bin = "";
  for (let i = 0; i < bytes.length; i++) {
    bin += String.fromCharCode(bytes[i]);
  }
  return btoa(bin);
}
