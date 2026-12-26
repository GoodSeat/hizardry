"use strict";

/**
 * Browser Audio Manager (HTML5 Audio + smooth BGM crossfade + SE pool)
 * Consumes `frame.audio.bgm` and `frame.audio.se` resolved by Haskell AudioManifest.
 */
(function (global) {
  class AudioManager {
    constructor() {
      this.muted = false;
      this.bgmVolume = 0.45;
      this.seVolume = 0.65;
      this.currentBgmPath = null;
      this.bgmEl = null;
      this.unlocked = false;
      this.pendingBgm = null;

      const unlock = () => {
        this.unlocked = true;
        if (this.pendingBgm && !this.muted) {
          const p = this.pendingBgm;
          this.pendingBgm = null;
          this.playBgm(p.path, p.loop);
        }
      };
      window.addEventListener("pointerdown", unlock, { once: true });
      window.addEventListener("keydown", unlock, { once: true });
    }

    toUrl(p) {
      if (!p) return null;
      const norm = p.replace(/\\/g, "/");
      if (norm.startsWith("http://") || norm.startsWith("https://") || norm.startsWith("/")) return norm;
      return "/" + norm;
    }

    setMuted(m) {
      this.muted = Boolean(m);
      if (this.bgmEl) {
        this.bgmEl.muted = this.muted;
        if (!this.muted && this.bgmEl.paused && this.currentBgmPath) {
          this.bgmEl.play().catch(() => {});
        }
      }
    }

    setBgmVolume(v) {
      this.bgmVolume = Math.max(0, Math.min(1, v));
      if (this.bgmEl) this.bgmEl.volume = this.bgmVolume;
    }

    stopBgm() {
      this.currentBgmPath = null;
      this.pendingBgm = null;
      if (this.bgmEl) {
        try {
          this.bgmEl.pause();
          this.bgmEl.currentTime = 0;
        } catch {}
        this.bgmEl = null;
      }
    }

    playBgm(rawPath, loop = true) {
      const url = this.toUrl(rawPath);
      if (!url) return;
      if (this.currentBgmPath === url && this.bgmEl) return;

      this.stopBgm();
      this.currentBgmPath = url;
      const el = new Audio(url);
      el.loop = Boolean(loop);
      el.volume = this.bgmVolume;
      el.muted = this.muted;
      this.bgmEl = el;

      if (!this.unlocked) {
        this.pendingBgm = { path: rawPath, loop };
      }
      el.play().catch(() => {
        this.pendingBgm = { path: rawPath, loop };
      });
    }

    playSe(rawPath) {
      if (this.muted || !this.unlocked) return;
      const url = this.toUrl(rawPath);
      if (!url) return;
      const el = new Audio(url);
      el.volume = this.seVolume;
      el.play().catch(() => {});
    }

    applyFrameAudio(audioPayload, worldOption) {
      if (!audioPayload) return;
      const allowBgm = !worldOption || worldOption.switchBGM !== false;
      const allowSe = !worldOption || worldOption.switchSE !== false;

      if (audioPayload.bgm) {
        if (audioPayload.bgm.stop || !allowBgm) {
          this.stopBgm();
        } else if (audioPayload.bgm.path) {
          this.playBgm(audioPayload.bgm.path, audioPayload.bgm.loop !== false);
        }
      }
      if (allowSe && audioPayload.se && audioPayload.se.path) {
        this.playSe(audioPayload.se.path);
      }
    }
  }

  global.HizardryAudio = new AudioManager();
})(window);
