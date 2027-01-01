import React, { useEffect, useMemo, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { MazeHeaderInfo, ScenarioAssetsCatalog } from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import { AssetsManifestEditor, AudioManifestEditor } from "./ManifestEditors";
import { BulkPictureImporterModal } from "./BulkPictureImporterModal";
import { clearPictureAaCache, PictureAaViewer, PictureInspectModal } from "./PictureAaViewer";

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
  const [picScopeFilter, setPicScopeFilter] = useState<"all" | "scenario" | "rtp">("all");
  const [picMinId, setPicMinId] = useState("");
  const [picMaxId, setPicMaxId] = useState("");
  const [picQuery, setPicQuery] = useState("");
  const [picPage, setPicPage] = useState(1);
  const [picDisplayMode, setPicDisplayMode] = useState<"image" | "aa">("image");
  const [inspectPic, setInspectPic] = useState<{ id: number; url?: string | null; title?: string } | null>(null);
  const [showBulkImporter, setShowBulkImporter] = useState(false);
  const [themeName, setThemeName] = useState("default");
  const [newTheme, setNewTheme] = useState("");
  const [busy, setBusy] = useState(false);

  const PAGE_SIZE = 100;

  useEffect(() => {
    setPicPage(1);
  }, [picScopeFilter, picMinId, picMaxId, picQuery, scenarioPath]);

  const audioFileRef = useRef<HTMLInputElement | null>(null);

  const filteredPics = useMemo(() => {
    const list = assets?.pictures || [];
    const q = picQuery.trim().toLowerCase();
    const minVal = picMinId.trim() !== "" ? Number(picMinId.trim()) : null;
    const maxVal = picMaxId.trim() !== "" ? Number(picMaxId.trim()) : null;
    return list.filter((p) => {
      if (picScopeFilter === "scenario" && !p.scenarioImage && !p.hasScenarioAA) return false;
      if (picScopeFilter === "rtp" && !p.rtpImage && !p.hasRtpAA) return false;
      if (minVal !== null && Number.isFinite(minVal)) {
        if (p.numericId === null || p.numericId < minVal) return false;
      }
      if (maxVal !== null && Number.isFinite(maxVal)) {
        if (p.numericId === null || p.numericId > maxVal) return false;
      }
      if (q && !p.slot.toLowerCase().includes(q)) return false;
      return true;
    });
  }, [assets, picScopeFilter, picMinId, picMaxId, picQuery]);

  const themeNames = useMemo(() => {
    const keys = Object.keys(assets?.textures || {});
    if (!keys.includes("default")) keys.unshift("default");
    if (themeName && !keys.includes(themeName)) keys.push(themeName);
    return keys;
  }, [assets, themeName]);

  const deletePictureAsset = async (
    slot: string,
    hasScenario: boolean,
    hasRtp: boolean
  ) => {
    const kind = hasScenario ? "picture" : "rtp_picture";
    const scopeLabel = hasScenario ? `シナリオ独自 (${scenarioPath}/pictures/)` : "共通 RTP (res/pictures/)";
    if (!hasScenario && !hasRtp) return;
    if (!window.confirm(`PictureID #${slot} の ${scopeLabel} の画像および AA (.txt) を削除しますか？`)) {
      return;
    }
    setBusy(true);
    try {
      const r = await editorClient.deleteAsset({
        scenarioPath,
        kind,
        fileName: slot,
        target: "both"
      });
      clearPictureAaCache(scenarioPath);
      await onRefresh();
      onNotify("info", `素材を削除しました (#${slot}: ${r.deletedCount} ファイル)`);
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const deleteTextureSlot = async (slot: string, isScenario: boolean) => {
    const scopeLabel = isScenario
      ? `シナリオ独自 (${scenarioPath}/textures/${themeName}/)`
      : `共通 RTP (res/textures/${themeName}/)`;
    if (!window.confirm(`テクスチャ "${slot}" (${scopeLabel}) を削除しますか？`)) {
      return;
    }
    setBusy(true);
    try {
      await editorClient.deleteAsset({
        scenarioPath,
        kind: isScenario ? "texture" : "rtp_texture",
        theme: themeName,
        fileName: slot
      });
      await onRefresh();
      onNotify("info", `テクスチャを削除しました: ${themeName}/${slot}`);
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const deleteAudioFile = async (a: { file: string; name: string; scope: string; kind: string }) => {
    const kind =
      a.scope === "scenario" ? "audio" : a.kind === "bgm" ? "rtp_bgm" : "rtp_se";
    if (!window.confirm(`音声ファイル "${a.file}" を削除しますか？`)) {
      return;
    }
    setBusy(true);
    try {
      await editorClient.deleteAsset({
        scenarioPath,
        kind,
        fileName: a.name
      });
      await onRefresh();
      onNotify("info", `音声ファイルを削除しました: ${a.file}`);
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
                  ["rtp", "共通 RTP"]
                ] as const
              ).map(([k, label]) => (
                <button
                  key={k}
                  type="button"
                  className={`seg-btn ${picScopeFilter === k ? "active" : ""}`}
                  onClick={() => setPicScopeFilter(k)}
                >
                  {label}
                </button>
              ))}
            </div>
            <div className="id-range-filter">
              <input
                type="number"
                className="text-input id-range-input"
                placeholder="最小ID"
                value={picMinId}
                onChange={(e) => setPicMinId(e.target.value)}
              />
              <span className="muted-note">〜</span>
              <input
                type="number"
                className="text-input id-range-input"
                placeholder="最大ID"
                value={picMaxId}
                onChange={(e) => setPicMaxId(e.target.value)}
              />
              {(picMinId !== "" || picMaxId !== "" || picQuery !== "") && (
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() => {
                    setPicMinId("");
                    setPicMaxId("");
                    setPicQuery("");
                  }}
                >
                  クリア
                </button>
              )}
            </div>
            <input
              type="text"
              className="text-input"
              placeholder="ID 検索..."
              value={picQuery}
              onChange={(e) => setPicQuery(e.target.value)}
            />
            <div className="seg-group">
              <button
                type="button"
                className={`seg-btn ${picDisplayMode === "image" ? "active" : ""}`}
                onClick={() => setPicDisplayMode("image")}
              >
                画像表示
              </button>
              <button
                type="button"
                className={`seg-btn ${picDisplayMode === "aa" ? "active" : ""}`}
                onClick={() => setPicDisplayMode("aa")}
              >
                AA表示
              </button>
            </div>
          </div>

          <div className="picker-upload-bar">
            <button
              type="button"
              className="btn btn-primary"
              disabled={busy}
              title="フォルダまたは複数画像から透過PNGとCUI用AA(.txt)を一括生成"
              onClick={() => setShowBulkImporter(true)}
            >
              📦 一括インポート (PNG+AA自動生成)
            </button>
            <span className="muted-note">
              各タイルをクリックすると画像と AA を並べて確認できます。右下の 🗑 から削除できます。
            </span>
          </div>

          {(() => {
            const totalPages = Math.max(1, Math.ceil(filteredPics.length / PAGE_SIZE));
            const curPage = Math.min(picPage, totalPages);
            const startIdx = (curPage - 1) * PAGE_SIZE;
            const pageItems = filteredPics.slice(startIdx, startIdx + PAGE_SIZE);
            const pager = (
              <div className="asset-pager">
                <button
                  type="button"
                  className="mini-btn"
                  disabled={curPage <= 1}
                  onClick={() => setPicPage((p) => Math.max(1, p - 1))}
                >
                  ◀ 前のページ
                </button>
                <span className="muted-note">
                  ページ <strong>{curPage}</strong> / {totalPages}（全 {filteredPics.length} 件中{" "}
                  {filteredPics.length === 0 ? 0 : startIdx + 1}〜{startIdx + pageItems.length} 件表示・クリックで画像/AA拡大）
                </span>
                <button
                  type="button"
                  className="mini-btn"
                  disabled={curPage >= totalPages}
                  onClick={() => setPicPage((p) => Math.min(totalPages, p + 1))}
                >
                  次のページ ▶
                </button>
              </div>
            );
            return (
              <>
                {pager}
                <div className="asset-pic-grid">
                  {pageItems.map((p) => (
                    <div
                      key={p.slot}
                      className="pic-tile static-tile aa-clickable"
                      title="クリックして画像とAAを並べて確認"
                      onClick={() => {
                        if (p.numericId !== null) {
                          setInspectPic({
                            id: p.numericId,
                            url: p.effectiveUrl,
                            title: `PictureID #${p.slot}`
                          });
                        }
                      }}
                    >
                      <div className="pic-thumb-box">
                        {picDisplayMode === "aa" && p.numericId !== null ? (
                          <PictureAaViewer scenarioPath={scenarioPath} pictureId={p.numericId} size="thumb" />
                        ) : p.effectiveUrl ? (
                          <img src={p.effectiveUrl} alt={p.slot} loading="lazy" />
                        ) : p.numericId !== null ? (
                          <PictureAaViewer scenarioPath={scenarioPath} pictureId={p.numericId} size="thumb" />
                        ) : (
                          <span className="muted-note">AA (.txt)</span>
                        )}
                      </div>
                      <div className="pic-tile-foot">
                        <span className="mono-text">#{p.slot}</span>
                        {p.scenarioImage && <span className="mini-tag tag-custom">独自</span>}
                        {!p.scenarioImage && p.rtpImage && <span className="mini-tag">RTP</span>}
                        {p.hasScenarioAA && <span className="mini-tag tag-aa">独自AA</span>}
                        {!p.hasScenarioAA && p.hasRtpAA && <span className="mini-tag">AA</span>}
                        <button
                          type="button"
                          className="pic-del-btn"
                          disabled={busy}
                          title={
                            p.scenarioImage || p.hasScenarioAA
                              ? "このシナリオ独自の画像 / AA を削除"
                              : "この共通 RTP の画像 / AA を削除"
                          }
                          onClick={(e) => {
                            e.stopPropagation();
                            void deletePictureAsset(
                              p.slot,
                              Boolean(p.scenarioImage || p.hasScenarioAA),
                              Boolean(p.rtpImage || p.hasRtpAA)
                            );
                          }}
                        >
                          🗑
                        </button>
                      </div>
                    </div>
                  ))}
                </div>
                {totalPages > 1 && pager}
              </>
            );
          })()}

          {inspectPic && (
            <PictureInspectModal
              scenarioPath={scenarioPath}
              pictureId={inspectPic.id}
              imageUrl={inspectPic.url}
              title={inspectPic.title}
              onClose={() => setInspectPic(null)}
            />
          )}

          {showBulkImporter && (
            <BulkPictureImporterModal
              scenarioPath={scenarioPath}
              assets={assets}
              onClose={() => setShowBulkImporter(false)}
              onCompleted={async () => {
                clearPictureAaCache(scenarioPath);
                await onRefresh();
              }}
              onNotify={onNotify}
            />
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
                  <div className="texture-card-actions">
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
                    {(scUrl || rtpUrl) && (
                      <button
                        type="button"
                        className="btn btn-danger"
                        disabled={busy}
                        title={scUrl ? "シナリオ独自テクスチャを削除" : "共通 RTP テクスチャを削除"}
                        onClick={() => void deleteTextureSlot(sl.key, Boolean(scUrl))}
                      >
                        削除
                      </button>
                    )}
                  </div>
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
                <button
                  type="button"
                  className="mini-btn btn-danger"
                  disabled={busy}
                  title={`${a.file} を削除`}
                  onClick={() => void deleteAudioFile(a)}
                >
                  🗑 削除
                </button>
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
