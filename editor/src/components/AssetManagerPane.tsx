import React, { useMemo, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { MazeHeaderInfo, ScenarioAssetsCatalog } from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import { AssetsManifestEditor, AudioManifestEditor } from "./ManifestEditors";

interface AssetManagerPaneProps {
  scenarioPath: string;
  assets: ScenarioAssetsCatalog | null;
  mazes?: MazeHeaderInfo[];
  refs?: DbReferenceBundle;
  onRefresh: () => Promise<void>;
  onNotify: (kind: "info" | "warn" | "error", text: string) => void;
}

const TEXTURE_SLOTS = [
  { key: "wall", label: "壁 (wall)" },
  { key: "floor", label: "床 (floor)" },
  { key: "ceiling", label: "天井 (ceiling)" },
  { key: "door", label: "扉 (door)" },
  { key: "secret_door", label: "隠し扉 (secret_door)" },
  { key: "stairs_up", label: "上り階段 (stairs_up)" },
  { key: "stairs_down", label: "下り階段 (stairs_down)" }
];

async function fileToBase64(file: File): Promise<string> {
  return new Promise((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(String(reader.result || ""));
    reader.onerror = () => reject(new Error("ファイル読込に失敗しました"));
    reader.readAsDataURL(file);
  });
}

export const AssetManagerPane: React.FC<AssetManagerPaneProps> = ({
  scenarioPath,
  assets,
  mazes = [],
  refs = { enemies: [], items: [], spells: [], jobs: [], races: [] },
  onRefresh,
  onNotify
}) => {
  const [tab, setTab] = useState<"pictures" | "textures" | "audio" | "assets_json" | "audio_json">("pictures");
  const [picFilter, setPicFilter] = useState<"all" | "scenario" | "enemy" | "undetermined" | "general">("all");
  const [picQuery, setPicQuery] = useState("");
  const [picSlotId, setPicSlotId] = useState("1900");
  const [themeName, setThemeName] = useState("default");
  const [newTheme, setNewTheme] = useState("");
  const [busy, setBusy] = useState(false);

  const picFileRef = useRef<HTMLInputElement | null>(null);
  const audioFileRef = useRef<HTMLInputElement | null>(null);

  const filteredPics = useMemo(() => {
    const list = assets?.pictures || [];
    const q = picQuery.trim().toLowerCase();
    return list.filter((p) => {
      if (picFilter === "scenario" && !p.scenarioImage && !p.hasScenarioAA) return false;
      if (picFilter !== "all" && picFilter !== "scenario" && p.category !== picFilter) return false;
      if (q && !p.slot.toLowerCase().includes(q)) return false;
      return true;
    });
  }, [assets, picFilter, picQuery]);

  const themeNames = useMemo(() => {
    const keys = Object.keys(assets?.textures || {});
    if (!keys.includes("default")) keys.unshift("default");
    if (themeName && !keys.includes(themeName)) keys.push(themeName);
    return keys;
  }, [assets, themeName]);

  const uploadPicture = async (file: File) => {
    const slot = picSlotId.trim();
    if (!slot) {
      onNotify("warn", "PictureID / スロット名を入力してください");
      return;
    }
    const ext = file.name.includes(".") ? file.name.slice(file.name.lastIndexOf(".")).toLowerCase() : ".png";
    setBusy(true);
    try {
      const dataBase64 = await fileToBase64(file);
      const r = await editorClient.uploadAsset({
        scenarioPath,
        kind: "picture",
        fileName: `${slot}${ext}`,
        dataBase64
      });
      await onRefresh();
      onNotify("info", `画像を登録しました: ${r.relPath}`);
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const uploadTextureSlot = async (slot: string, file: File) => {
    const ext = file.name.includes(".") ? file.name.slice(file.name.lastIndexOf(".")).toLowerCase() : ".png";
    setBusy(true);
    try {
      const dataBase64 = await fileToBase64(file);
      const r = await editorClient.uploadAsset({
        scenarioPath,
        kind: "texture",
        theme: themeName,
        fileName: `${slot}${ext}`,
        dataBase64
      });
      await onRefresh();
      onNotify("info", `テクスチャを登録しました: ${r.relPath}`);
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const uploadAudioFile = async (file: File) => {
    setBusy(true);
    try {
      const dataBase64 = await fileToBase64(file);
      const r = await editorClient.uploadAsset({
        scenarioPath,
        kind: "audio",
        fileName: file.name,
        dataBase64
      });
      await onRefresh();
      onNotify("info", `音声ファイルを登録しました: ${r.relPath}`);
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const curThemeData = assets?.textures?.[themeName] || { scenario: {}, rtp: {} };

  return (
    <div className="asset-workspace">
      <div className="asset-header">
        <div>
          <strong>素材管理（1-ID 規約 / 迷宮テクスチャ / BGM・SE）</strong>
          <div className="muted-note">
            配置した素材はそのままシナリオフォルダに保存され、2D / 3D プレイ画面・`.hizpack` に自動反映されます。
          </div>
        </div>
        <div className="seg-group">
          <button type="button" className={`seg-btn ${tab === "pictures" ? "active" : ""}`} onClick={() => setTab("pictures")}>
            画像 / PictureID ({assets?.pictures.length ?? 0})
          </button>
          <button type="button" className={`seg-btn ${tab === "textures" ? "active" : ""}`} onClick={() => setTab("textures")}>
            迷宮テクスチャ ({themeNames.length})
          </button>
          <button type="button" className={`seg-btn ${tab === "audio" ? "active" : ""}`} onClick={() => setTab("audio")}>
            BGM / SE ({assets?.audio.length ?? 0})
          </button>
          <button
            type="button"
            className={`seg-btn ${tab === "assets_json" ? "active" : ""}`}
            onClick={() => setTab("assets_json")}
          >
            🎨 背景・テーマ (assets.json)
          </button>
          <button
            type="button"
            className={`seg-btn ${tab === "audio_json" ? "active" : ""}`}
            onClick={() => setTab("audio_json")}
          >
            🎵 曲割当 (audio.json)
          </button>
        </div>
      </div>

      {tab === "pictures" && (
        <div className="asset-body">
          <div className="picker-toolbar">
            <div className="seg-group">
              {(
                [
                  ["all", "すべて"],
                  ["scenario", "シナリオ独自"],
                  ["enemy", "敵 (1000~)"],
                  ["undetermined", "不確定 (2000~)"],
                  ["general", "汎用 (~999)"]
                ] as const
              ).map(([k, label]) => (
                <button
                  key={k}
                  type="button"
                  className={`seg-btn ${picFilter === k ? "active" : ""}`}
                  onClick={() => setPicFilter(k)}
                >
                  {label}
                </button>
              ))}
            </div>
            <input
              type="text"
              className="text-input"
              placeholder="ID 検索..."
              value={picQuery}
              onChange={(e) => setPicQuery(e.target.value)}
            />
          </div>

          <div className="picker-upload-bar">
            <span>シナリオ独自画像 / AA を登録 (`pictures/&lt;ID&gt;.png` 等):</span>
            <input
              type="text"
              className="text-input"
              style={{ width: 110 }}
              value={picSlotId}
              onChange={(e) => setPicSlotId(e.target.value)}
              placeholder="例: 1332"
            />
            <input
              ref={picFileRef}
              type="file"
              accept=".png,.webp,.jpg,.jpeg,.svg,.txt"
              style={{ display: "none" }}
              onChange={(e) => {
                const f = e.target.files?.[0];
                if (f) void uploadPicture(f);
                e.target.value = "";
              }}
            />
            <button
              type="button"
              className="btn btn-primary"
              disabled={busy}
              onClick={() => picFileRef.current?.click()}
            >
              ファイルを選択して配置
            </button>
          </div>

          <div className="asset-pic-grid">
            {filteredPics.slice(0, 200).map((p) => (
              <div key={p.slot} className="pic-tile static-tile">
                <div className="pic-thumb-box">
                  {p.effectiveUrl ? (
                    <img src={p.effectiveUrl} alt={p.slot} loading="lazy" />
                  ) : (
                    <span className="muted-note">AA (.txt)</span>
                  )}
                </div>
                <div className="pic-tile-foot">
                  <span className="mono-text">#{p.slot}</span>
                  {p.scenarioImage && <span className="mini-tag tag-custom">独自</span>}
                  {!p.scenarioImage && p.rtpImage && <span className="mini-tag">RTP</span>}
                  {p.hasScenarioAA && <span className="mini-tag tag-aa">AA</span>}
                </div>
              </div>
            ))}
          </div>
          {filteredPics.length > 200 && (
            <div className="muted-note">全 {filteredPics.length} 件中 200 件を表示しています（検索で絞り込めます）。</div>
          )}
        </div>
      )}

      {tab === "textures" && (
        <div className="asset-body">
          <div className="picker-toolbar">
            <label className="inline-field">
              <span>テーマ選択:</span>
              <select
                className="select-input"
                value={themeName}
                onChange={(e) => setThemeName(e.target.value)}
              >
                {themeNames.map((t) => (
                  <option key={t} value={t}>
                    {t}
                  </option>
                ))}
              </select>
            </label>
            <div className="inline-field">
              <input
                type="text"
                className="text-input"
                placeholder="新テーマ名 (例: ice_cavern)"
                value={newTheme}
                onChange={(e) => setNewTheme(e.target.value)}
              />
              <button
                type="button"
                className="btn"
                onClick={() => {
                  const clean = newTheme.trim();
                  if (clean) {
                    setThemeName(clean);
                    setNewTheme("");
                  }
                }}
              >
                テーマ追加
              </button>
            </div>
          </div>

          <div className="texture-slot-grid">
            {TEXTURE_SLOTS.map((sl) => {
              const scUrl = curThemeData.scenario[sl.key];
              const rtpUrl = curThemeData.rtp[sl.key];
              const eff = scUrl || rtpUrl;
              return (
                <div key={sl.key} className="texture-card">
                  <div className="texture-card-head">
                    <strong>{sl.label}</strong>
                    {scUrl ? (
                      <span className="mini-tag tag-custom">シナリオ独自</span>
                    ) : rtpUrl ? (
                      <span className="mini-tag">RTP</span>
                    ) : (
                      <span className="mini-tag">プロシージャル</span>
                    )}
                  </div>
                  <div className="texture-preview-box">
                    {eff ? <img src={eff} alt={sl.key} /> : <span className="muted-note">標準プロシージャル描画</span>}
                  </div>
                  <label className="btn btn-upload-label">
                    <span>画像を差し替え</span>
                    <input
                      type="file"
                      accept=".png,.webp,.jpg,.jpeg"
                      disabled={busy}
                      style={{ display: "none" }}
                      onChange={(e) => {
                        const f = e.target.files?.[0];
                        if (f) void uploadTextureSlot(sl.key, f);
                        e.target.value = "";
                      }}
                    />
                  </label>
                </div>
              );
            })}
          </div>
        </div>
      )}

      {tab === "audio" && (
        <div className="asset-body">
          <div className="picker-upload-bar">
            <span>シナリオ独自 BGM / SE をアップロード (`audio/*.ogg / .mp3 / .wav`):</span>
            <input
              ref={audioFileRef}
              type="file"
              accept=".ogg,.mp3,.wav"
              style={{ display: "none" }}
              onChange={(e) => {
                const f = e.target.files?.[0];
                if (f) void uploadAudioFile(f);
                e.target.value = "";
              }}
            />
            <button
              type="button"
              className="btn btn-primary"
              disabled={busy}
              onClick={() => audioFileRef.current?.click()}
            >
              音声ファイルを配置
            </button>
          </div>

          <div className="audio-list">
            {(assets?.audio || []).map((a) => (
              <div key={a.file} className="audio-row">
                <div className="audio-info">
                  <span className={`mini-tag ${a.scope === "scenario" ? "tag-custom" : ""}`}>
                    {a.scope === "scenario" ? "独自" : a.kind.toUpperCase()}
                  </span>
                  <code className="audio-path">{a.file}</code>
                </div>
                <audio controls preload="none" src={a.url} className="audio-player" />
              </div>
            ))}
          </div>
        </div>
      )}

      {tab === "assets_json" && (
        <div className="asset-body">
          <AssetsManifestEditor scenarioPath={scenarioPath} assets={assets} onNotify={onNotify} />
        </div>
      )}

      {tab === "audio_json" && (
        <div className="asset-body">
          <AudioManifestEditor
            scenarioPath={scenarioPath}
            assets={assets}
            mazes={mazes}
            refs={refs}
            onNotify={onNotify}
          />
        </div>
      )}
    </div>
  );
};
