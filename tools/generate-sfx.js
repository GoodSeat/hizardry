#!/usr/bin/env node
"use strict";

/**
 * Hizardry Original Procedural Sound Effects & Fanfare Generator
 * - 100% original DSP synthesis (zero external samples, zero npm dependencies)
 * - Generates warm 16-bit orchestral / classic Wizardry-style WAV assets in res/se/
 * - Run: node tools/generate-sfx.js
 */

const fs = require("fs");
const path = require("path");

const SAMPLE_RATE = 44100;
const OUT_DIR = path.resolve(__dirname, "..", "res", "se");
fs.mkdirSync(OUT_DIR, { recursive: true });

// Deterministic PRNG (Mulberry32) so output is 100% reproducible
function makeRng(seed) {
  let s = seed >>> 0;
  return () => {
    s = (s + 0x6d2b79f5) >>> 0;
    let t = Math.imul(s ^ (s >>> 15), 1 | s);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// MIDI note number -> Hz (A4 = 69 = 440 Hz)
function midiToHz(m) {
  return 440 * Math.pow(2, (m - 69) / 12);
}

const NOTE_BASE = { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 };
function note(name) {
  const m = /^([A-G])([#b]?)(-?\d)$/.exec(name);
  if (!m) throw new Error("Bad note: " + name);
  let n = NOTE_BASE[m[1]];
  if (m[2] === "#") n += 1;
  if (m[2] === "b") n -= 1;
  return (parseInt(m[3], 10) + 1) * 12 + n;
}

// ============================================================================
// Stereo Buffer & DSP Utilities
// ============================================================================

class StereoBuf {
  constructor(durationSec) {
    this.len = Math.ceil(durationSec * SAMPLE_RATE);
    this.L = new Float64Array(this.len);
    this.R = new Float64Array(this.len);
  }

  addSample(idx, l, r) {
    if (idx >= 0 && idx < this.len) {
      this.L[idx] += l;
      this.R[idx] += r;
    }
  }

  addMono(idx, v, pan = 0) {
    if (idx >= 0 && idx < this.len) {
      const a = (pan + 1) * 0.25 * Math.PI;
      this.L[idx] += v * Math.cos(a);
      this.R[idx] += v * Math.sin(a);
    }
  }
}

// Biquad filter (lowpass / bandpass / highpass)
class Biquad {
  constructor() {
    this.x1 = 0; this.x2 = 0; this.y1 = 0; this.y2 = 0;
    this.b0 = 1; this.b1 = 0; this.b2 = 0; this.a1 = 0; this.a2 = 0;
  }

  setLowpass(freq, q = 0.707) {
    const f = Math.max(20, Math.min(SAMPLE_RATE * 0.45, freq));
    const w0 = (2 * Math.PI * f) / SAMPLE_RATE;
    const c = Math.cos(w0), s = Math.sin(w0);
    const alpha = s / (2 * q);
    const a0 = 1 + alpha;
    this.b0 = ((1 - c) / 2) / a0;
    this.b1 = (1 - c) / a0;
    this.b2 = ((1 - c) / 2) / a0;
    this.a1 = (-2 * c) / a0;
    this.a2 = (1 - alpha) / a0;
  }

  setBandpass(freq, q = 1.0) {
    const f = Math.max(20, Math.min(SAMPLE_RATE * 0.45, freq));
    const w0 = (2 * Math.PI * f) / SAMPLE_RATE;
    const c = Math.cos(w0), s = Math.sin(w0);
    const alpha = s / (2 * q);
    const a0 = 1 + alpha;
    this.b0 = alpha / a0;
    this.b1 = 0;
    this.b2 = -alpha / a0;
    this.a1 = (-2 * c) / a0;
    this.a2 = (1 - alpha) / a0;
  }

  setHighpass(freq, q = 0.707) {
    const f = Math.max(20, Math.min(SAMPLE_RATE * 0.45, freq));
    const w0 = (2 * Math.PI * f) / SAMPLE_RATE;
    const c = Math.cos(w0), s = Math.sin(w0);
    const alpha = s / (2 * q);
    const a0 = 1 + alpha;
    this.b0 = ((1 + c) / 2) / a0;
    this.b1 = -(1 + c) / a0;
    this.b2 = ((1 + c) / 2) / a0;
    this.a1 = (-2 * c) / a0;
    this.a2 = (1 - alpha) / a0;
  }

  process(x) {
    const y = this.b0 * x + this.b1 * this.x1 + this.b2 * this.x2 - this.a1 * this.y1 - this.a2 * this.y2;
    this.x2 = this.x1; this.x1 = x;
    this.y2 = this.y1; this.y1 = y;
    return y;
  }
}

// Additive band-limited sawtooth (warm, zero aliasing)
function warmSaw(phase, maxHarmonics) {
  let sum = 0;
  for (let h = 1; h <= maxHarmonics; h++) {
    sum += Math.sin(phase * h) / h;
  }
  return sum * (2 / Math.PI);
}

// Schroeder stereo hall reverb
function applyHallReverb(buf, wet = 0.25, decay = 0.72, damp = 0.35) {
  const combDelaysL = [1116, 1188, 1277, 1356, 1422, 1491];
  const combDelaysR = [1139, 1211, 1300, 1379, 1445, 1514];
  const apDelaysL = [225, 556];
  const apDelaysR = [248, 579];

  function processChannel(input, combDelays, apDelays) {
    const n = input.length;
    const out = new Float64Array(n);
    const combs = combDelays.map(d => ({
      buf: new Float64Array(d),
      idx: 0,
      store: 0,
    }));
    const aps = apDelays.map(d => ({
      buf: new Float64Array(d),
      idx: 0,
    }));

    for (let i = 0; i < n; i++) {
      const x = input[i];
      let acc = 0;
      for (let c = 0; c < combs.length; c++) {
        const cm = combs[c];
        const y = cm.buf[cm.idx];
        cm.store = y * (1 - damp) + cm.store * damp;
        cm.buf[cm.idx] = x + cm.store * decay;
        cm.idx = (cm.idx + 1) % cm.buf.length;
        acc += y;
      }
      let y = acc / combs.length;
      for (let a = 0; a < aps.length; a++) {
        const ap = aps[a];
        const bufOut = ap.buf[ap.idx];
        const v = -y + bufOut;
        ap.buf[ap.idx] = y + bufOut * 0.5;
        ap.idx = (ap.idx + 1) % ap.buf.length;
        y = v;
      }
      out[i] = x * (1 - wet * 0.35) + y * wet;
    }
    return out;
  }

  buf.L = processChannel(buf.L, combDelaysL, apDelaysL);
  buf.R = processChannel(buf.R, combDelaysR, apDelaysR);
}

// Normalize & soft-limit to clean target peak with gentle tail fade
function masterBuffer(buf, targetPeak = 0.88, fadeOutMs = 15) {
  // Remove DC offset
  let meanL = 0, meanR = 0;
  for (let i = 0; i < buf.len; i++) { meanL += buf.L[i]; meanR += buf.R[i]; }
  meanL /= buf.len; meanR /= buf.len;
  for (let i = 0; i < buf.len; i++) { buf.L[i] -= meanL; buf.R[i] -= meanR; }

  // Soft-clip gentle saturation for warmth
  let peak = 0;
  for (let i = 0; i < buf.len; i++) {
    peak = Math.max(peak, Math.abs(buf.L[i]), Math.abs(buf.R[i]));
  }
  if (peak > 1e-6) {
    const scale = targetPeak / peak;
    for (let i = 0; i < buf.len; i++) {
      buf.L[i] = Math.tanh(buf.L[i] * scale * 1.12) / Math.tanh(1.12);
      buf.R[i] = Math.tanh(buf.R[i] * scale * 1.12) / Math.tanh(1.12);
    }
  }

  // Final micro fade-out to prevent click
  const fadeSamples = Math.min(buf.len, Math.floor((fadeOutMs / 1000) * SAMPLE_RATE));
  for (let i = 0; i < fadeSamples; i++) {
    const g = i / fadeSamples;
    const idx = buf.len - 1 - i;
    buf.L[idx] *= g;
    buf.R[idx] *= g;
  }
}

function writeWav(filename, buf) {
  const numChannels = 2;
  const bitsPerSample = 16;
  const blockAlign = (numChannels * bitsPerSample) / 8;
  const byteRate = SAMPLE_RATE * blockAlign;
  const dataSize = buf.len * blockAlign;
  const header = Buffer.alloc(44);

  header.write("RIFF", 0);
  header.writeUInt32LE(36 + dataSize, 4);
  header.write("WAVE", 8);
  header.write("fmt ", 12);
  header.writeUInt32LE(16, 16);
  header.writeUInt16LE(1, 20); // PCM
  header.writeUInt16LE(numChannels, 22);
  header.writeUInt32LE(SAMPLE_RATE, 24);
  header.writeUInt32LE(byteRate, 28);
  header.writeUInt16LE(blockAlign, 32);
  header.writeUInt16LE(bitsPerSample, 34);
  header.write("data", 36);
  header.writeUInt32LE(dataSize, 40);

  const data = Buffer.alloc(dataSize);
  let off = 0;
  for (let i = 0; i < buf.len; i++) {
    const l = Math.max(-1, Math.min(1, buf.L[i]));
    const r = Math.max(-1, Math.min(1, buf.R[i]));
    data.writeInt16LE(Math.round(l * 32767), off);
    data.writeInt16LE(Math.round(r * 32767), off + 2);
    off += 4;
  }

  const outPath = path.join(OUT_DIR, filename);
  fs.writeFileSync(outPath, Buffer.concat([header, data]));
  return { outPath, bytes: 44 + dataSize };
}

// ============================================================================
// Instrument Voices (16-bit Orchestral / Fantasy RPG Palette)
// ============================================================================

// Warm orchestral brass (French horn / trumpet blend with dynamic filter bloom)
function addBrassNote(buf, startSec, durSec, midi, amp = 0.25, opts = {}) {
  const {
    pan = 0,
    attack = 0.045,
    release = 0.22,
    bright = 1.0,
    vibratoDepth = 0.004,
    vibratoDelay = 0.16,
  } = opts;

  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const totalSec = durSec + release;
  const n = Math.floor(totalSec * SAMPLE_RATE);
  const detunes = [-0.0038, 0.0, 0.0042];
  const phases = [0, 0.7, 1.9];
  const maxH = Math.max(4, Math.min(14, Math.floor((SAMPLE_RATE * 0.32) / f0)));
  const lpf = new Biquad();

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    // Amplitude envelope
    let env;
    if (t < attack) {
      env = Math.pow(t / attack, 0.8);
    } else if (t < durSec) {
      env = 1.0 - 0.12 * ((t - attack) / Math.max(0.05, durSec - attack));
    } else {
      const rt = (t - durSec) / release;
      env = 0.88 * Math.pow(Math.max(0, 1 - rt), 1.8);
    }

    // Brass filter bloom (starts mellow, opens brightly on lip bite, settles warm)
    const bloom = t < attack * 1.4
      ? 0.25 + 0.75 * (t / (attack * 1.4))
      : 0.78 + 0.22 * Math.exp(-(t - attack * 1.4) * 5.0);
    const cutoff = Math.min(9500, f0 * (1.8 + 5.2 * bright * bloom));
    lpf.setLowpass(cutoff, 0.95);

    const vibAmt = t > vibratoDelay ? Math.min(1, (t - vibratoDelay) / 0.15) * vibratoDepth : 0;
    const vib = 1 + vibAmt * Math.sin(2 * Math.PI * 5.4 * t);

    let s = 0;
    for (let d = 0; d < detunes.length; d++) {
      phases[d] += (2 * Math.PI * f0 * (1 + detunes[d]) * vib) / SAMPLE_RATE;
      s += warmSaw(phases[d], maxH);
    }
    // Add warm fundamental reinforcement (horn body)
    s = s / detunes.length + 0.35 * Math.sin(phases[1]);

    const y = lpf.process(s) * env * amp;
    buf.addMono(startIdx + i, y, pan);
  }
}

// Orchestral Timpani hit (pitched kettle drum)
function addTimpani(buf, startSec, durSec, midi, amp = 0.45, pan = 0) {
  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor(durSec * SAMPLE_RATE);
  const rng = makeRng(Math.floor(startSec * 10000) + midi * 31);
  let p1 = 0, p2 = 0, p3 = 0;
  const malletF = new Biquad();
  malletF.setBandpass(f0 * 3.2, 1.2);

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    const pitchDrop = 1 + 0.32 * Math.exp(-t * 38);
    const f = f0 * pitchDrop;
    p1 += (2 * Math.PI * f) / SAMPLE_RATE;
    p2 += (2 * Math.PI * f * 1.50) / SAMPLE_RATE;
    p3 += (2 * Math.PI * f * 1.98) / SAMPLE_RATE;

    const env1 = Math.exp(-t * (2.6 / Math.max(0.4, durSec)));
    const env2 = Math.exp(-t * 7.5);
    const env3 = Math.exp(-t * 14.0);
    const atk = Math.min(1, t / 0.004);
    const mallet = malletF.process((rng() * 2 - 1) * Math.exp(-t * 65)) * 0.6;

    const y = atk * (
      0.85 * Math.sin(p1) * env1 +
      0.32 * Math.sin(p2) * env2 +
      0.16 * Math.sin(p3) * env3 +
      mallet
    ) * amp;
    buf.addMono(startIdx + i, y, pan);
  }
}

// Sparkling Celesta / Fantasy Bell (FM synthesis)
function addCelestaNote(buf, startSec, durSec, midi, amp = 0.22, pan = 0, shimmer = 1.0) {
  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor(durSec * SAMPLE_RATE);
  let pc = 0, pm1 = 0, pm2 = 0;

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    const atk = Math.min(1, t / 0.003);
    const env = Math.exp(-t * (3.2 / Math.max(0.35, durSec)));
    const modEnv1 = Math.exp(-t * 14.0) * 1.35 * shimmer;
    const modEnv2 = Math.exp(-t * 28.0) * 0.65 * shimmer;

    pc += (2 * Math.PI * f0) / SAMPLE_RATE;
    pm1 += (2 * Math.PI * f0 * 2.0) / SAMPLE_RATE;
    pm2 += (2 * Math.PI * f0 * 3.5) / SAMPLE_RATE;

    const y = atk * env * (
      Math.sin(pc + modEnv1 * Math.sin(pm1) + modEnv2 * Math.sin(pm2)) +
      0.18 * Math.sin(pc * 2) * Math.exp(-t * 6)
    ) * amp;
    buf.addMono(startIdx + i, y, pan);
  }
}

// Plucked Fantasy Harp
function addHarpNote(buf, startSec, durSec, midi, amp = 0.2, pan = 0) {
  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor(durSec * SAMPLE_RATE);
  const lpf = new Biquad();
  let p = 0;

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    const atk = Math.min(1, t / 0.004);
    const env = Math.exp(-t * (2.8 / Math.max(0.4, durSec)));
    const cutoff = Math.min(8000, f0 * (1.6 + 6.5 * Math.exp(-t * 9.0)));
    lpf.setLowpass(cutoff, 0.75);

    p += (2 * Math.PI * f0) / SAMPLE_RATE;
    const raw =
      0.65 * Math.sin(p) +
      0.32 * Math.sin(2 * p) +
      0.18 * Math.sin(3 * p) +
      0.09 * Math.sin(4 * p) +
      0.05 * Math.sin(5 * p);
    const y = lpf.process(raw) * atk * env * amp;
    buf.addMono(startIdx + i, y, pan);
  }
}

// Warm Strings / Woodwind Pad (for gentle melodic sustain)
function addWarmPadNote(buf, startSec, durSec, midi, amp = 0.16, pan = 0, attack = 0.06, release = 0.35) {
  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor((durSec + release) * SAMPLE_RATE);
  const lpf = new Biquad();
  lpf.setLowpass(Math.min(3800, f0 * 3.8), 0.7);
  let p1 = 0, p2 = 0.5;

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    let env;
    if (t < attack) env = t / attack;
    else if (t < durSec) env = 1.0;
    else env = Math.pow(Math.max(0, 1 - (t - durSec) / release), 1.7);

    const vib = 1 + 0.003 * Math.sin(2 * Math.PI * 5.0 * t);
    p1 += (2 * Math.PI * f0 * 0.997 * vib) / SAMPLE_RATE;
    p2 += (2 * Math.PI * f0 * 1.003 * vib) / SAMPLE_RATE;
    const raw = 0.5 * (warmSaw(p1, 8) + warmSaw(p2, 8)) + 0.35 * Math.sin(p1);
    buf.addMono(startIdx + i, lpf.process(raw) * env * amp, pan);
  }
}

// ============================================================================
// 11 Sound Effects & Fanfares
// ============================================================================

// 1. encounter.wav (~1.65s) — Dark dungeon monster encounter orchestral sting
function genEncounter() {
  const buf = new StereoBuf(1.70);
  // Dramatic 2-hit ominous brass + timpani sting (minor / tritone tension)
  // Hit 1 (pickup shock at 0.00s)
  addTimpani(buf, 0.00, 0.45, note("A2"), 0.55, -0.15);
  addBrassNote(buf, 0.00, 0.16, note("Eb3"), 0.24, { pan: -0.25, attack: 0.015, release: 0.14, bright: 1.35 });
  addBrassNote(buf, 0.00, 0.16, note("A2"),  0.26, { pan:  0.20, attack: 0.015, release: 0.14, bright: 1.2 });
  addBrassNote(buf, 0.00, 0.16, note("C4"),  0.18, { pan:  0.30, attack: 0.015, release: 0.14, bright: 1.3 });

  // Hit 2 (heavy ominous sustained chord at 0.22s)
  addTimpani(buf, 0.22, 1.35, note("D2"), 0.72, 0.0);
  addTimpani(buf, 0.22, 0.90, note("A2"), 0.32, 0.2);
  addBrassNote(buf, 0.22, 0.85, note("D2"),  0.30, { pan: -0.10, attack: 0.022, release: 0.55, bright: 1.25 });
  addBrassNote(buf, 0.22, 0.85, note("A2"),  0.26, { pan:  0.15, attack: 0.022, release: 0.55, bright: 1.25 });
  addBrassNote(buf, 0.22, 0.85, note("D3"),  0.25, { pan: -0.28, attack: 0.022, release: 0.55, bright: 1.35 });
  addBrassNote(buf, 0.22, 0.82, note("F3"),  0.22, { pan:  0.28, attack: 0.025, release: 0.52, bright: 1.35 });
  addBrassNote(buf, 0.22, 0.78, note("Ab3"), 0.19, { pan: -0.35, attack: 0.028, release: 0.50, bright: 1.45 });

  // Metallic tension shimmer on the main impact
  const rng = makeRng(101);
  const hpf = new Biquad();
  hpf.setBandpass(2400, 1.6);
  const s0 = Math.floor(0.22 * SAMPLE_RATE);
  for (let i = 0; i < Math.floor(0.45 * SAMPLE_RATE); i++) {
    const t = i / SAMPLE_RATE;
    const env = Math.min(1, t / 0.008) * Math.exp(-t * 9.5);
    buf.addMono(s0 + i, hpf.process(rng() * 2 - 1) * env * 0.18, 0.1);
  }

  applyHallReverb(buf, 0.30, 0.74, 0.40);
  masterBuffer(buf, 0.88, 25);
  return buf;
}

// 2. fanfare1.wav (~2.55s) — Triumphant Battle Victory Fanfare
function genFanfare1() {
  const buf = new StereoBuf(2.60);
  // Heroic original C-major / Bb-major orchestral brass fanfare (in C major)
  // Melody: G4(0.13) - G4(0.13) - G4(0.13) -> C5(0.26) - B4(0.13) - C5(0.13) - D5(0.22) -> E5(held) + G5 harmony
  const lead = [
    [0.00, 0.11, "G4", 0.26],
    [0.13, 0.11, "G4", 0.26],
    [0.26, 0.11, "G4", 0.28],
    [0.40, 0.24, "C5", 0.32],
    [0.66, 0.11, "B4", 0.26],
    [0.79, 0.11, "C5", 0.28],
    [0.92, 0.22, "D5", 0.31],
    [1.16, 0.92, "E5", 0.34],
  ];
  for (const [t, d, n, a] of lead) {
    addBrassNote(buf, t, d, note(n), a, { pan: 0.12, attack: 0.022, release: d > 0.5 ? 0.48 : 0.09, bright: 1.25 });
  }

  // Upper trumpet harmony on final resolution
  addBrassNote(buf, 1.16, 0.92, note("G5"), 0.22, { pan: 0.32, attack: 0.030, release: 0.48, bright: 1.30 });

  // Warm French horn mid harmony
  const horns = [
    [0.00, 0.11, "D4"],
    [0.13, 0.11, "D4"],
    [0.26, 0.11, "D4"],
    [0.40, 0.48, "G4"],
    [0.92, 0.22, "G4"],
    [1.16, 0.92, "C5"],
    [1.16, 0.92, "G4"],
  ];
  for (const [t, d, n] of horns) {
    addBrassNote(buf, t, d, note(n), 0.19, { pan: -0.25, attack: 0.028, release: d > 0.5 ? 0.45 : 0.10, bright: 0.95 });
  }

  // Low brass bass
  addBrassNote(buf, 0.00, 0.36, note("G3"), 0.22, { pan: -0.15, attack: 0.03, release: 0.12, bright: 0.85 });
  addBrassNote(buf, 0.40, 0.48, note("C3"), 0.24, { pan: -0.10, attack: 0.03, release: 0.14, bright: 0.85 });
  addBrassNote(buf, 0.92, 0.22, note("G3"), 0.23, { pan: -0.10, attack: 0.025, release: 0.10, bright: 0.90 });
  addBrassNote(buf, 1.16, 0.92, note("C3"), 0.28, { pan: -0.08, attack: 0.03, release: 0.48, bright: 0.90 });

  // Timpani punctuation
  addTimpani(buf, 0.00, 0.35, note("G2"), 0.36, -0.2);
  addTimpani(buf, 0.40, 0.48, note("C3"), 0.46, 0.0);
  addTimpani(buf, 0.92, 0.32, note("G2"), 0.40, -0.15);
  addTimpani(buf, 1.16, 1.10, note("C3"), 0.56, 0.0);

  // Sparkling victory chime on resolution
  addCelestaNote(buf, 1.16, 1.25, note("C6"), 0.16, -0.35, 1.1);
  addCelestaNote(buf, 1.22, 1.20, note("E6"), 0.13,  0.35, 1.1);
  addCelestaNote(buf, 1.28, 1.15, note("G6"), 0.11,  0.00, 1.0);

  applyHallReverb(buf, 0.28, 0.72, 0.35);
  masterBuffer(buf, 0.88, 30);
  return buf;
}

// 3. fanfare2.wav (~1.95s) — Noble Event / Quest Clear Flourish
function genFanfare2() {
  const buf = new StereoBuf(2.00);
  // Crisp majestic brass chord progression: Gmaj -> Amin -> Dmaj7 -> Gmaj! (or F -> G -> C)
  const chords = [
    [0.00, 0.18, ["F3", "C4", "F4", "A4"], 0.20],
    [0.21, 0.18, ["G3", "D4", "G4", "B4"], 0.22],
    [0.42, 0.16, ["A3", "E4", "A4", "C5"], 0.21],
    [0.61, 0.88, ["C3", "G3", "C4", "E4", "G4", "C5"], 0.24],
  ];
  for (const [t, d, notes, amp] of chords) {
    notes.forEach((n, idx) => {
      const pan = ((idx / Math.max(1, notes.length - 1)) * 2 - 1) * 0.38;
      addBrassNote(buf, t, d, note(n), amp, {
        pan,
        attack: 0.025,
        release: d > 0.5 ? 0.46 : 0.10,
        bright: idx === notes.length - 1 ? 1.25 : 0.95,
      });
    });
  }

  addTimpani(buf, 0.00, 0.32, note("F2"), 0.32, -0.2);
  addTimpani(buf, 0.21, 0.32, note("G2"), 0.36,  0.15);
  addTimpani(buf, 0.61, 1.05, note("C3"), 0.52,  0.0);

  // Sparkling harp + celesta flourish on final chord
  const arp = ["C5", "E5", "G5", "C6"];
  arp.forEach((n, i) => {
    addCelestaNote(buf, 0.61 + i * 0.055, 1.15 - i * 0.05, note(n), 0.16, (i - 1.5) * 0.25, 1.0);
  });

  applyHallReverb(buf, 0.30, 0.73, 0.35);
  masterBuffer(buf, 0.88, 30);
  return buf;
}

// Acoustic Karplus-Strong plucked concert harp (physical string model — warm & organic)
function addAcousticHarp(buf, startSec, durSec, midi, amp = 0.24, pan = 0, bright = 0.72) {
  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor(durSec * SAMPLE_RATE);
  const delayLen = Math.max(8, Math.round(SAMPLE_RATE / f0));
  const line = new Float64Array(delayLen);
  const rng = makeRng(Math.floor(startSec * 10000) + midi * 97 + 13);

  // Soft finger-plucked excitation (low-pass smoothed noise burst — no harsh pick click)
  const initF = new Biquad();
  initF.setLowpass(Math.min(6000, f0 * (2.5 + 5.0 * bright)), 0.7);
  let mean = 0;
  for (let k = 0; k < delayLen; k++) {
    const w = Math.sin((Math.PI * k) / delayLen);
    line[k] = initF.process((rng() * 2 - 1) * w);
    mean += line[k];
  }
  mean /= delayLen;
  for (let k = 0; k < delayLen; k++) line[k] -= mean;

  // Harp soundboard body warmth filter
  const bodyLpf = new Biquad();
  bodyLpf.setLowpass(Math.min(5500, f0 * 6.5), 0.7);
  const damp = 0.9965 - (1 - bright) * 0.0025;
  let ptr = 0;
  let prev = 0;

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    const cur = line[ptr];
    const next = line[(ptr + 1) % delayLen];
    // Classic KS averaging low-pass feedback
    const filtered = damp * (0.52 * cur + 0.48 * next);
    line[ptr] = filtered;
    ptr = (ptr + 1) % delayLen;

    const atk = Math.min(1, t / 0.005);
    const tail = Math.exp(-t * (1.8 / Math.max(0.5, durSec)));
    const y = bodyLpf.process(0.65 * cur + 0.35 * prev) * atk * tail * amp * 2.4;
    prev = cur;
    buf.addMono(startIdx + i, y, pan);
  }
}

// Acoustic Bowed Chamber Strings (cello / viola / violin section with wood-body resonance & bow rosin)
function addChamberString(buf, startSec, durSec, midi, amp = 0.20, opts = {}) {
  const {
    pan = 0,
    attack = 0.11,
    release = 0.45,
    warmth = 1.0,
    vibDepth = 0.0055,
    vibRate = 5.3,
  } = opts;

  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor((durSec + release) * SAMPLE_RATE);
  const rng = makeRng(Math.floor(startSec * 1000) + midi * 53);

  // 4-player chamber ensemble with subtle human pitch & phase spread
  const detunes = [-0.0052, -0.0018, 0.0019, 0.0055];
  const phases = [0.1, 1.3, 2.7, 4.1];
  const maxH = Math.max(4, Math.min(12, Math.floor((SAMPLE_RATE * 0.26) / f0)));

  const lpf = new Biquad();
  const body1 = new Biquad(); body1.setBandpass(280, 1.6); // cello/viola wood chest
  const body2 = new Biquad(); body2.setBandpass(640, 1.4); // upper wood formant
  const bowF  = new Biquad(); bowF.setBandpass(Math.min(3400, f0 * 4.5 + 800), 1.8);

  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    let env;
    if (t < attack) {
      env = Math.sin(0.5 * Math.PI * (t / attack));
    } else if (t < durSec) {
      // Gentle expressive bow swell
      const u = (t - attack) / Math.max(0.05, durSec - attack);
      env = 0.94 + 0.06 * Math.sin(Math.PI * u);
    } else {
      const rt = (t - durSec) / release;
      env = 0.94 * Math.pow(Math.max(0, 1 - rt), 1.9);
    }

    const vibFade = Math.min(1, Math.max(0, (t - 0.12) / 0.18));
    const vib = 1 + vibDepth * vibFade * Math.sin(2 * Math.PI * vibRate * t);

    // Dynamic bow brightness (softer on attack & tail)
    const cutoff = Math.min(4200, f0 * (2.2 + 2.8 * warmth * env));
    lpf.setLowpass(cutoff, 0.72);

    let s = 0;
    for (let d = 0; d < detunes.length; d++) {
      phases[d] += (2 * Math.PI * f0 * (1 + detunes[d]) * vib) / SAMPLE_RATE;
      // Bowed string waveform (softened sawtooth + fundamental)
      s += warmSaw(phases[d], maxH) * 0.78 + Math.sin(phases[d]) * 0.32;
    }
    s /= detunes.length;

    // Subtle acoustic bow rosin noise during bow stroke
    const bowNoise = bowF.process(rng() * 2 - 1) * 0.045 * (t < durSec ? 1 : 0.25);
    const filtered = lpf.process(s + bowNoise);
    const woody = filtered * 0.78 + body1.process(filtered) * 0.26 + body2.process(filtered) * 0.16;

    buf.addMono(startIdx + i, woody * env * amp, pan);
  }
}

// Acoustic Wooden/Tubular Chime (pure natural struck bar/bell partials, felt mallet — zero FM buzz)
function addAcousticChime(buf, startSec, durSec, midi, amp = 0.16, pan = 0) {
  const f0 = midiToHz(midi);
  const startIdx = Math.floor(startSec * SAMPLE_RATE);
  const n = Math.floor(durSec * SAMPLE_RATE);
  const rng = makeRng(Math.floor(startSec * 10000) + midi * 41);
  const malletF = new Biquad();
  malletF.setBandpass(Math.min(4500, f0 * 2.4), 1.5);

  // Natural struck chime overtone ratios (fundamental, soft octave, gentle 2.756 bar mode)
  let p1 = 0, p2 = 0, p3 = 0;
  for (let i = 0; i < n; i++) {
    const t = i / SAMPLE_RATE;
    const atk = Math.min(1, t / 0.004);
    p1 += (2 * Math.PI * f0) / SAMPLE_RATE;
    p2 += (2 * Math.PI * f0 * 2.0) / SAMPLE_RATE;
    p3 += (2 * Math.PI * f0 * 2.756) / SAMPLE_RATE;

    const e1 = Math.exp(-t * (2.2 / Math.max(0.4, durSec)));
    const e2 = Math.exp(-t * 7.5);
    const e3 = Math.exp(-t * 16.0);
    const mallet = malletF.process((rng() * 2 - 1) * Math.exp(-t * 90)) * 0.22;

    const y = atk * (
      0.82 * Math.sin(p1) * e1 +
      0.22 * Math.sin(p2) * e2 +
      0.08 * Math.sin(p3) * e3 +
      mallet
    ) * amp;
    buf.addMono(startIdx + i, y, pan);
  }
}

// 4. getItem.wav (~3.30s) — Classical dark chamber-orchestra relic discovery (FC Wizardry vibe)
function genGetItem() {
  const buf = new StereoBuf(3.35);

  // Classical acoustic harp & solo viola/cello playing the eerie D-harmonic-minor / tritone motif
  const melody = [
    [0.00, 0.24, "D4",  0.22],
    [0.21, 0.24, "F4",  0.23],
    [0.42, 0.24, "E4",  0.22],
    [0.63, 0.34, "Ab4", 0.25], // eerie tritone mystery
    [0.96, 0.24, "G4",  0.23],
    [1.18, 0.24, "Bb4", 0.24],
    [1.40, 0.26, "A4",  0.23],
    [1.64, 0.28, "C#5", 0.25], // haunting harmonic-minor tension
    [1.90, 1.15, "D5",  0.26], // dark classical resolution
  ];
  for (const [t, d, n, a] of melody) {
    // Organic Karplus-Strong concert harp lead
    addAcousticHarp(buf, t, d + 0.65, note(n), a * 0.88, 0.16, 0.68);
    // Warm bowed viola doubling the melody softly
    addChamberString(buf, t, d * 0.92, note(n), a * 0.56, {
      pan: -0.14,
      attack: d > 0.5 ? 0.09 : 0.055,
      release: d > 0.5 ? 0.55 : 0.16,
      warmth: 0.82,
    });
  }

  // Dark acoustic cello & double-bass chamber harmony
  addChamberString(buf, 0.00, 0.62, note("D3"),  0.22, { pan: -0.26, attack: 0.08, release: 0.28, warmth: 0.72 });
  addChamberString(buf, 0.00, 0.62, note("A2"),  0.18, { pan:  0.24, attack: 0.08, release: 0.28, warmth: 0.68 });
  addAcousticHarp(buf,  0.00, 0.80, note("D3"),  0.16, -0.30, 0.50);

  addChamberString(buf, 0.63, 0.54, note("Eb3"), 0.20, { pan: -0.28, attack: 0.08, release: 0.26, warmth: 0.72 });
  addChamberString(buf, 0.63, 0.54, note("Ab2"), 0.17, { pan:  0.26, attack: 0.08, release: 0.26, warmth: 0.65 });
  addAcousticHarp(buf,  0.63, 0.75, note("Ab2"), 0.15,  0.28, 0.48);

  addChamberString(buf, 1.18, 0.46, note("G2"),  0.20, { pan: -0.24, attack: 0.07, release: 0.24, warmth: 0.70 });
  addChamberString(buf, 1.18, 0.46, note("Bb2"), 0.17, { pan:  0.22, attack: 0.07, release: 0.24, warmth: 0.70 });

  addChamberString(buf, 1.64, 0.26, note("A2"),  0.21, { pan: -0.18, attack: 0.06, release: 0.20, warmth: 0.75 });
  addChamberString(buf, 1.64, 0.26, note("G3"),  0.15, { pan:  0.20, attack: 0.06, release: 0.20, warmth: 0.75 });

  // Haunting sustained chamber chord: D minor (add9) + gentle timpani + warm acoustic bell
  addTimpani(buf, 1.90, 1.15, note("D2"), 0.26, 0.0);
  addChamberString(buf, 1.90, 0.92, note("D2"), 0.22, { pan: -0.18, attack: 0.09, release: 0.62, warmth: 0.65 });
  addChamberString(buf, 1.90, 0.92, note("A2"), 0.19, { pan:  0.20, attack: 0.09, release: 0.62, warmth: 0.70 });
  addChamberString(buf, 1.90, 0.92, note("F3"), 0.18, { pan: -0.26, attack: 0.10, release: 0.62, warmth: 0.76 });
  addChamberString(buf, 1.90, 0.92, note("E4"), 0.12, { pan:  0.28, attack: 0.12, release: 0.62, warmth: 0.72 });

  // Quiet harp arpeggio & felt-mallet bell resonance on final dark chord
  addAcousticHarp(buf,  1.90, 1.30, note("D3"), 0.16, -0.32, 0.55);
  addAcousticHarp(buf,  1.97, 1.25, note("A3"), 0.15,  0.28, 0.58);
  addAcousticHarp(buf,  2.04, 1.20, note("F4"), 0.14, -0.20, 0.60);
  addAcousticChime(buf, 1.90, 1.35, note("D5"), 0.13,  0.24);
  addAcousticChime(buf, 2.06, 1.20, note("A5"), 0.08, -0.24);

  applyHallReverb(buf, 0.36, 0.76, 0.42);
  masterBuffer(buf, 0.86, 45);
  return buf;
}

// 5. lvup.wav (~1.55s) — Understated, brief, austere FC-Wizardry-style Level Up chime
// (No pompous joy — just a quiet, classical "something quietly changed / next level reached")
function genLvUp() {
  const buf = new StereoBuf(1.60);

  // Brief, matter-of-fact medieval Dorian/open-fifth 5-note inflection on acoustic harp + soft bell:
  // D4 -> E4 -> F4 -> A4 -> D5 (calm, dignified, understated)
  const notes = [
    [0.00, 0.32, "D4", 0.22],
    [0.11, 0.32, "E4", 0.22],
    [0.22, 0.34, "F4", 0.23],
    [0.34, 0.38, "A4", 0.24],
    [0.48, 0.98, "D5", 0.26],
  ];
  notes.forEach(([t, d, n, a], i) => {
    const pan = -0.22 + (i / 4) * 0.44;
    addAcousticHarp(buf, t, d + 0.35, note(n), a * 0.95, pan, 0.66);
    addAcousticChime(buf, t, d + 0.35, note(n), a * 0.42, -pan * 0.5);
  });

  // Quiet, restrained chamber-string fifth (D3 + A3 + D4) — solemn, no brass fanfare
  addChamberString(buf, 0.46, 0.65, note("D3"), 0.17, { pan: -0.22, attack: 0.09, release: 0.46, warmth: 0.68 });
  addChamberString(buf, 0.46, 0.65, note("A3"), 0.16, { pan:  0.22, attack: 0.09, release: 0.46, warmth: 0.72 });
  addAcousticHarp(buf,  0.48, 0.95, note("D3"), 0.18, -0.15, 0.52);
  addAcousticHarp(buf,  0.54, 0.90, note("A3"), 0.15,  0.18, 0.56);

  applyHallReverb(buf, 0.30, 0.70, 0.42);
  masterBuffer(buf, 0.84, 35);
  return buf;
}

// 6. hit1.wav (~0.42s) — Solid, heavy, clearly audible low stone-wall / blunt impact
function genHit1() {
  const buf = new StereoBuf(0.42);
  const rng = makeRng(201);
  const bodyF = new Biquad();
  bodyF.setBandpass(180, 0.85);
  const punchF = new Biquad();
  punchF.setBandpass(460, 0.95);
  const outLpf = new Biquad();
  outLpf.setLowpass(1150, 0.72);

  let p1 = 0, p2 = 0;
  for (let i = 0; i < buf.len; i++) {
    const t = i / SAMPLE_RATE;
    // Audible deep thud (120Hz -> 58Hz) with rich 2nd harmonic so laptop speakers play it loudly
    const f = 58 + 62 * Math.exp(-t * 32);
    p1 += (2 * Math.PI * f) / SAMPLE_RATE;
    p2 += (2 * Math.PI * f * 2.0) / SAMPLE_RATE;
    const thud = (Math.sin(p1) * 0.90 + Math.sin(p2) * 0.52) * Math.exp(-t * 13.0);

    // Weighty low-mid stony impact body
    const n1 = rng() * 2 - 1;
    const body = bodyF.process(n1) * Math.exp(-t * 16) * 1.15;
    const punch = punchF.process(n1) * Math.exp(-t * 26) * 0.95;

    const atk = Math.min(1, t / 0.002);
    const y = outLpf.process(atk * (thud + body + punch));
    buf.addSample(i, y, y * 0.97);
  }
  applyHallReverb(buf, 0.14, 0.44, 0.62);
  masterBuffer(buf, 0.94, 15);
  return buf;
}

// 7. hit2.wav (~0.36s) — Crisp weapon strike / enemy hit
function genHit2() {
  const buf = new StereoBuf(0.38);
  const rng = makeRng(202);
  const slashF = new Biquad();
  const crackF = new Biquad();
  crackF.setBandpass(2200, 1.3);

  let p = 0, pm = 0;
  for (let i = 0; i < buf.len; i++) {
    const t = i / SAMPLE_RATE;
    // Tight punchy impact (210Hz -> 62Hz)
    const f = 62 + 150 * Math.exp(-t * 48);
    p += (2 * Math.PI * f) / SAMPLE_RATE;
    const punch = Math.sin(p) * Math.exp(-t * 18) * 0.78;

    // Metallic blade transient sweep (4800Hz -> 1100Hz)
    slashF.setBandpass(1100 + 3700 * Math.exp(-t * 45), 1.8);
    const n1 = rng() * 2 - 1;
    const slash = slashF.process(n1) * Math.exp(-t * 26) * 1.15;
    const crack = crackF.process(n1) * Math.exp(-t * 42) * 0.85;

    // Subtle steel ring
    pm += (2 * Math.PI * 1680) / SAMPLE_RATE;
    const ring = Math.sin(pm) * Math.exp(-t * 32) * 0.12;

    const atk = Math.min(1, t / 0.0015);
    const y = atk * (punch + slash + crack + ring);
    buf.addSample(i, y * 0.97, y);
  }
  applyHallReverb(buf, 0.14, 0.44, 0.48);
  masterBuffer(buf, 0.90, 12);
  return buf;
}

// 8. kickDoor.wav (~0.50s) — Heavy wooden dungeon door kick & iron latch rattle
function genKickDoor() {
  const buf = new StereoBuf(0.52);
  const rng = makeRng(301);
  const wood1 = new Biquad(); wood1.setBandpass(115, 2.2);
  const wood2 = new Biquad(); wood2.setBandpass(230, 2.0);
  const wood3 = new Biquad(); wood3.setBandpass(460, 1.5);
  const latchF = new Biquad(); latchF.setBandpass(2600, 3.2);

  let p = 0;
  for (let i = 0; i < buf.len; i++) {
    const t = i / SAMPLE_RATE;
    const f = 46 + 90 * Math.exp(-t * 42);
    p += (2 * Math.PI * f) / SAMPLE_RATE;
    const kick = Math.sin(p) * Math.exp(-t * 16) * 0.85;

    const n1 = rng() * 2 - 1;
    // Initial heavy wooden panel slam
    const slamEnv = Math.exp(-t * 22);
    const panel = (
      wood1.process(n1) * 1.4 +
      wood2.process(n1) * 1.0 +
      wood3.process(n1) * 0.65
    ) * slamEnv;

    // Slight secondary wooden bounce + iron latch clack at 0.055s
    const t2 = t - 0.055;
    const clack = t2 > 0
      ? latchF.process(rng() * 2 - 1) * Math.exp(-t2 * 38) * 0.55
      : 0;

    const atk = Math.min(1, t / 0.002);
    const y = atk * (kick + panel + clack);
    buf.addSample(i, y, y * 0.94);
  }
  applyHallReverb(buf, 0.20, 0.55, 0.52);
  masterBuffer(buf, 0.90, 15);
  return buf;
}

// 9. spell1.wav (~0.78s) — Single bold pluck of a thick, deep contrabass/harp bass string echoing in stone hall
function genSpell1() {
  const buf = new StereoBuf(0.80);

  // One big, thick, resonant low string plucked boldly (D2 = 73.4Hz, plus natural octave/fifth string body)
  // Zero synth filter-sweep, zero LFO wobble — pure organic acoustic bass-string resonance
  addAcousticHarp(buf, 0.000, 0.76, note("D2"), 0.56, -0.06, 0.58);
  addAcousticHarp(buf, 0.003, 0.74, note("D3"), 0.34,  0.08, 0.48); // warm harmonic body for clear PC speaker playback
  addAcousticHarp(buf, 0.006, 0.70, note("A2"), 0.22,  0.14, 0.42); // subtle sympathetic fifth resonance

  // Warm wooden soundboard chest reinforcement on the pluck
  const f0 = midiToHz(note("D2"));
  let p1 = 0, p2 = 0;
  for (let i = 0; i < Math.floor(0.60 * SAMPLE_RATE); i++) {
    const t = i / SAMPLE_RATE;
    const atk = Math.min(1, t / 0.006);
    const env = atk * Math.exp(-t * 5.2);
    p1 += (2 * Math.PI * f0) / SAMPLE_RATE;
    p2 += (2 * Math.PI * f0 * 2.0) / SAMPLE_RATE;
    const body = (0.65 * Math.sin(p1) + 0.45 * Math.sin(p2)) * env * 0.28;
    buf.addSample(i, body, body * 0.96);
  }

  // Rich stone-hall reverberation
  applyHallReverb(buf, 0.34, 0.74, 0.45);
  masterBuffer(buf, 0.90, 35);
  return buf;
}

// 10. spell2.wav (~0.92s) — Deeper arcane / resonant mystical wave
function genSpell2() {
  const buf = new StereoBuf(0.95);
  const rng = makeRng(402);
  // Deep mysterious resonant FM drone-wave with sweeping filter & subtle eerie shimmer
  const freqs = [midiToHz(note("D3")), midiToHz(note("A3")), midiToHz(note("E4")), midiToHz(note("F4"))];
  const phases = freqs.map(() => 0);
  const lpf = new Biquad();
  const windF = new Biquad();

  for (let i = 0; i < buf.len; i++) {
    const t = i / SAMPLE_RATE;
    const atk = Math.min(1, t / 0.04);
    const env = atk * Math.exp(-t * 3.0);
    const pulse = 0.72 + 0.28 * Math.sin(2 * Math.PI * 11.5 * t);
    lpf.setLowpass(360 + 2000 * Math.exp(-t * 2.5) * pulse, 2.1);

    let s = 0;
    for (let k = 0; k < freqs.length; k++) {
      const vib = 1 + 0.014 * Math.sin(2 * Math.PI * (6.5 + k * 1.1) * t);
      phases[k] += (2 * Math.PI * freqs[k] * vib) / SAMPLE_RATE;
      s += Math.sin(phases[k] + 1.15 * Math.exp(-t * 3.2) * Math.sin(phases[k] * 2.0)) * (1 / (1 + k * 0.35));
    }
    const core = lpf.process(s / freqs.length) * env * 0.68;

    windF.setBandpass(550 + 1600 * Math.exp(-t * 2.2), 2.4);
    const wind = windF.process(rng() * 2 - 1) * Math.min(1, t / 0.05) * Math.exp(-t * 3.8) * 0.28;

    buf.addMono(i, core + wind, 0.20 * Math.sin(2 * Math.PI * 4.0 * t));
  }

  applyHallReverb(buf, 0.34, 0.74, 0.34);
  masterBuffer(buf, 0.86, 25);
  return buf;
}

// 11. walk.wav (~0.11s) — Clearly audible, low-pitched leather boot step on stone
function genWalk() {
  const buf = new StereoBuf(0.11);
  const rng = makeRng(501);
  const tapF = new Biquad();
  tapF.setBandpass(520, 0.95);
  const lowF = new Biquad();
  lowF.setBandpass(190, 0.9);
  const outLpf = new Biquad();
  outLpf.setLowpass(1100, 0.72);

  let p1 = 0, p2 = 0;
  for (let i = 0; i < buf.len; i++) {
    const t = i / SAMPLE_RATE;
    // Audible low boot thud (115Hz -> 64Hz) + warm 2nd harmonic
    const f = 64 + 51 * Math.exp(-t * 58);
    p1 += (2 * Math.PI * f) / SAMPLE_RATE;
    p2 += (2 * Math.PI * f * 2.0) / SAMPLE_RATE;
    const heel = (Math.sin(p1) * 0.85 + Math.sin(p2) * 0.48) * Math.exp(-t * 42);

    const n1 = rng() * 2 - 1;
    const tap = tapF.process(n1) * Math.exp(-t * 62) * 0.85;
    const body = lowF.process(n1) * Math.exp(-t * 44) * 0.95;

    const atk = Math.min(1, t / 0.002);
    const y = outLpf.process(atk * (heel + tap + body));
    buf.addSample(i, y, y * 0.97);
  }
  masterBuffer(buf, 0.86, 10);
  return buf;
}

// ============================================================================
// Main
// ============================================================================

const TRACKS = [
  ["encounter.wav", genEncounter],
  ["fanfare1.wav",  genFanfare1],
  ["fanfare2.wav",  genFanfare2],
  ["getItem.wav",   genGetItem],
  ["lvup.wav",      genLvUp],
  ["hit1.wav",      genHit1],
  ["hit2.wav",      genHit2],
  ["kickDoor.wav",  genKickDoor],
  ["spell1.wav",    genSpell1],
  ["spell2.wav",    genSpell2],
  ["walk.wav",      genWalk],
];

for (const [name, fn] of TRACKS) {
  const buf = fn();
  const res = writeWav(name, buf);
  const dur = (buf.len / SAMPLE_RATE).toFixed(2);
  console.log(`Generated ${name.padEnd(15)} (${dur}s, ${(res.bytes / 1024).toFixed(1)} KB)`);
}
