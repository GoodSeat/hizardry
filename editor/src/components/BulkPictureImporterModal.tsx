import React, { useEffect, useMemo, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import torioPictureMap from "../data/torioPictureMap.json";
import type { ScenarioAssetsCatalog } from "../types";
import {
  AA_PALETTES,
  DEFAULT_AA_OPTIONS,
  DEFAULT_PNG_OPTIONS,
  generateAsciiFromCanvas,
  loadImageFromFile,
  processImageToCanvas,
  utf8ToBase64,
  type AaGenerateOptions,
  type AaPaletteId,
  type PngProcessOptions
} from "../utils/imageToAssets";

type MappingMode = "torio" | "filename" | "sequential" | "custom_map";
type TargetScope = "scenario" | "rtp";

interface BulkPictureImporterModalProps {
  scenarioPath: string;
  assets: ScenarioAssetsCatalog | null;
  onClose: () => void;
  onCompleted: () => Promise<void>;
  onNotify: (kind: "info" | "warn" | "error", text: string) => void;
}

interface MatchedItem {
  id: number;
  file: File;
  sourceLabel: string;
  existsPng: boolean;
  existsAa: boolean;
}

const IMAGE_EXTS = new Set([".png", ".jpg", ".jpeg", ".webp", ".bmp", ".gif"]);

function isImageFile(file: File): boolean {
  const name = file.name.toLowerCase();
  const dot = name.lastIndexOf(".");
  if (dot < 0) return false;
  return IMAGE_EXTS.has(name.slice(dot));
}

function fileStem(name: string): string {
  const dot = name.lastIndexOf(".");
  return dot >= 0 ? name.slice(0, dot) : name;
}

export const BulkPictureImporterModal: React.FC<BulkPictureImporterModalProps> = ({
  scenarioPath,
  assets,
  onClose,
  onCompleted,
  onNotify
}) => {
  const [files, setFiles] = useState<File[]>([]);
  const [scope, setScope] = useState<TargetScope>("scenario");
  const [mappingMode, setMappingMode] = useState<MappingMode>("filename");
  const [startId, setStartId] = useState<number>(3000);
  const [customMap, setCustomMap] = useState<Record<string, string> | null>(null);
  const [customMapName, setCustomMapName] = useState<string>("");

  const [genPng, setGenPng] = useState<boolean>(true);
  const [genAa, setGenAa] = useState<boolean>(true);
  const [overwrite, setOverwrite] = useState<boolean>(false);

  const [pngOpts, setPngOpts] = useState<PngProcessOptions>({ ...DEFAULT_PNG_OPTIONS });
  const [aaOpts, setAaOpts] = useState<AaGenerateOptions>({ ...DEFAULT_AA_OPTIONS });

  const [previewId, setPreviewId] = useState<number | null>(null);
  const [previewPngUrl, setPreviewPngUrl] = useState<string>("");
  const [previewAa, setPreviewAa] = useState<string>("");
  const [previewBusy, setPreviewBusy] = useState<boolean>(false);

  const [running, setRunning] = useState<boolean>(false);
  const [progress, setProgress] = useState<{ done: number; total: number; skipped: number; errors: number; current: string }>({
    done: 0,
    total: 0,
    skipped: 0,
    errors: 0,
    current: ""
  });
  const [errorLogs, setErrorLogs] = useState<string[]>([]);
  const cancelRef = useRef<boolean>(false);

  const folderInputRef = useRef<HTMLInputElement | null>(null);
  const filesInputRef = useRef<HTMLInputElement | null>(null);
  const mapInputRef = useRef<HTMLInputElement | null>(null);

  // Existing slots for skip/overwrite checks
  const existingMap = useMemo(() => {
    const map = new Map<number, { png: boolean; aa: boolean }>();
    for (const p of assets?.pictures || []) {
      if (p.numericId === null) continue;
      if (scope === "scenario") {
        map.set(p.numericId, {
          png: Boolean(p.scenarioImage),
          aa: Boolean(p.hasScenarioAA)
        });
      } else {
        map.set(p.numericId, {
          png: Boolean(p.rtpImage),
          aa: Boolean(p.hasRtpAA)
        });
      }
    }
    return map;
  }, [assets, scope]);

  // Match selected files -> PictureIDs according to selected mappingMode
  const matchedItems = useMemo<MatchedItem[]>(() => {
    const imgs = files
      .filter(isImageFile)
      .sort((a, b) => a.name.localeCompare(b.name, undefined, { numeric: true, sensitivity: "base" }));
    if (imgs.length === 0) return [];

    const result: MatchedItem[] = [];
    const seenIds = new Set<number>();

    if (mappingMode === "torio" || mappingMode === "custom_map") {
      const activeMap: Record<string, string> =
        mappingMode === "torio"
          ? (torioPictureMap as Record<string, string>)
          : customMap || {};

      const fileIndex = new Map<string, File>();
      for (const f of imgs) {
        const keyFull = f.name.toLowerCase();
        const keyStem = fileStem(f.name).toLowerCase();
        if (!fileIndex.has(keyFull)) fileIndex.set(keyFull, f);
        if (!fileIndex.has(keyStem)) fileIndex.set(keyStem, f);
      }

      const entries = Object.entries(activeMap)
        .map(([k, v]) => [Number(k), String(v)] as const)
        .filter(([id]) => Number.isInteger(id) && id >= 0)
        .sort((a, b) => a[0] - b[0]);

      for (const [id, name] of entries) {
        const hit = fileIndex.get(name.toLowerCase());
        if (!hit || seenIds.has(id)) continue;
        seenIds.add(id);
        const ex = existingMap.get(id) || { png: false, aa: false };
        result.push({
          id,
          file: hit,
          sourceLabel: `${hit.name} (${name})`,
          existsPng: ex.png,
          existsAa: ex.aa
        });
      }
      return result;
    }

    if (mappingMode === "filename") {
      for (const f of imgs) {
        const stem = fileStem(f.name).trim();
        // Accept exact numeric stem (e.g. "3001") or leading digits before "_" / "-" / space (e.g. "3001_goblin")
        const m = /^(\d+)(?:$|[_\-\s])/.exec(stem);
        if (!m) continue;
        const id = Number(m[1]);
        if (!Number.isInteger(id) || seenIds.has(id)) continue;
        seenIds.add(id);
        const ex = existingMap.get(id) || { png: false, aa: false };
        result.push({
          id,
          file: f,
          sourceLabel: f.name,
          existsPng: ex.png,
          existsAa: ex.aa
        });
      }
      return result.sort((a, b) => a.id - b.id);
    }

    // sequential
    let cur = Math.max(0, Math.floor(startId || 3000));
    for (const f of imgs) {
      const id = cur++;
      const ex = existingMap.get(id) || { png: false, aa: false };
      result.push({
        id,
        file: f,
        sourceLabel: f.name,
        existsPng: ex.png,
        existsAa: ex.aa
      });
    }
    return result;
  }, [files, mappingMode, startId, customMap, existingMap]);

  // Keep previewId pointed at a valid matched item
  useEffect(() => {
    if (matchedItems.length === 0) {
      setPreviewId(null);
      setPreviewPngUrl("");
      setPreviewAa("");
      return;
    }
    if (previewId === null || !matchedItems.some((m) => m.id === previewId)) {
      setPreviewId(matchedItems[0].id);
    }
  }, [matchedItems, previewId]);

  const previewItem = useMemo(
    () => matchedItems.find((m) => m.id === previewId) || null,
    [matchedItems, previewId]
  );

  // Live preview generation (debounced slightly for smooth sliders)
  useEffect(() => {
    if (!previewItem) return;
    let cancelled = false;
    const timer = window.setTimeout(async () => {
      setPreviewBusy(true);
      try {
        const img = await loadImageFromFile(previewItem.file);
        if (cancelled) return;
        const canvas = processImageToCanvas(img, pngOpts);
        if (cancelled) return;
        setPreviewPngUrl(canvas.toDataURL("image/png"));
        setPreviewAa(generateAsciiFromCanvas(canvas, aaOpts));
      } catch (err) {
        if (!cancelled) {
          setPreviewPngUrl("");
          setPreviewAa(`(プレビューエラー: ${err instanceof Error ? err.message : String(err)})`);
        }
      } finally {
        if (!cancelled) setPreviewBusy(false);
      }
    }, 90);
    return () => {
      cancelled = true;
      window.clearTimeout(timer);
    };
  }, [previewItem, pngOpts, aaOpts]);

  const handleFilesSelected = (list: FileList | null) => {
    if (!list || list.length === 0) return;
    const arr = Array.from(list).filter(isImageFile);
    setFiles(arr);
    // Smart default: if many files match Torio map, auto-suggest Torio mode!
    if (arr.length > 0) {
      const torioNames = new Set(Object.values(torioPictureMap as Record<string, string>).map((v) => v.toLowerCase()));
      let torioHits = 0;
      let numericHits = 0;
      for (const f of arr) {
        const stem = fileStem(f.name).toLowerCase();
        if (torioNames.has(stem) || torioNames.has(f.name.toLowerCase())) torioHits++;
        if (/^\d+(?:$|[_\-\s])/.test(stem)) numericHits++;
      }
      if (torioHits >= 5 && torioHits >= numericHits) {
        setMappingMode("torio");
        setScope("rtp");
      } else if (numericHits >= Math.ceil(arr.length * 0.5)) {
        setMappingMode("filename");
      } else {
        setMappingMode("sequential");
      }
    }
  };

  const handleCustomMapUpload = async (file: File) => {
    try {
      const txt = await file.text();
      const parsed = JSON.parse(txt);
      if (!parsed || typeof parsed !== "object" || Array.isArray(parsed)) {
        throw new Error('JSON オブジェクト形式（例: {"1001": "Goblin"}）を指定してください');
      }
      setCustomMap(parsed as Record<string, string>);
      setCustomMapName(file.name);
      setMappingMode("custom_map");
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    }
  };

  const runBatch = async () => {
    if (!genPng && !genAa) {
      onNotify("warn", "PNG または AA (.txt) の少なくとも一方を有効にしてください");
      return;
    }
    if (matchedItems.length === 0) {
      onNotify("warn", "対象画像がありません。画像またはフォルダを選択してください");
      return;
    }

    cancelRef.current = false;
    setRunning(true);
    setErrorLogs([]);
    const kind = scope === "rtp" ? "rtp_picture" : "picture";
    const total = matchedItems.length;
    let done = 0;
    let skipped = 0;
    let errors = 0;
    const errs: string[] = [];
    setProgress({ done: 0, total, skipped: 0, errors: 0, current: "" });

    for (const item of matchedItems) {
      if (cancelRef.current) break;
      const needPng = genPng && (overwrite || !item.existsPng);
      const needAa = genAa && (overwrite || !item.existsAa);
      if (!needPng && !needAa) {
        skipped++;
        done++;
        setProgress({ done, total, skipped, errors, current: `スキップ: #${item.id}` });
        continue;
      }

      setProgress({ done, total, skipped, errors, current: `処理中: #${item.id} (${item.file.name})` });
      try {
        const img = await loadImageFromFile(item.file);
        const canvas = processImageToCanvas(img, pngOpts);
        if (needPng) {
          const dataUrl = canvas.toDataURL("image/png");
          await editorClient.uploadAsset({
            scenarioPath,
            kind,
            fileName: `${item.id}.png`,
            dataBase64: dataUrl
          });
        }
        if (needAa) {
          const aaText = generateAsciiFromCanvas(canvas, aaOpts);
          await editorClient.uploadAsset({
            scenarioPath,
            kind,
            fileName: `${item.id}.txt`,
            dataBase64: utf8ToBase64(aaText)
          });
        }
      } catch (err) {
        errors++;
        const msg = `#${item.id} (${item.file.name}): ${err instanceof Error ? err.message : String(err)}`;
        errs.push(msg);
        if (errs.length <= 30) setErrorLogs([...errs]);
      }
      done++;
      setProgress({ done, total, skipped, errors, current: `#${item.id}` });
    }

    setRunning(false);
    await onCompleted();
    const generated = done - skipped - errors;
    if (cancelRef.current) {
      onNotify("warn", `一括生成を中断しました（生成: ${generated} / スキップ: ${skipped} / エラー: ${errors}）`);
    } else if (errors > 0) {
      onNotify("warn", `一括生成完了（生成: ${generated} / スキップ: ${skipped} / エラー: ${errors}）`);
    } else {
      onNotify("info", `一括生成完了！ 生成: ${generated} 件 / スキップ: ${skipped} 件`);
    }
  };

  return (
    <div className="modal-backdrop" onClick={() => !running && onClose()}>
      <div className="modal-card bulk-importer-modal" onClick={(e) => e.stopPropagation()}>
        <div className="panel-header-row" style={{ marginBottom: 10 }}>
          <div>
            <strong>📦 画像一括インポート（透過 PNG ＋ CUI 用 AA 自動生成）</strong>
            <div className="muted-note">
              ローカル画像フォルダを読み込み、ブラウザ上で黒背景透過 PNG と 75×40 CUI アスキーアート（.txt）を一括生成します（外部ツール不要）。
            </div>
          </div>
          <button type="button" className="mini-btn" disabled={running} onClick={onClose}>
            ✕ 閉じる
          </button>
        </div>

        {/* Hidden inputs */}
        <input
          ref={folderInputRef}
          type="file"
          multiple
          webkitdirectory=""
          style={{ display: "none" }}
          onChange={(e) => {
            handleFilesSelected(e.target.files);
            e.target.value = "";
          }}
        />
        <input
          ref={filesInputRef}
          type="file"
          multiple
          accept=".png,.jpg,.jpeg,.webp,.bmp,.gif"
          style={{ display: "none" }}
          onChange={(e) => {
            handleFilesSelected(e.target.files);
            e.target.value = "";
          }}
        />
        <input
          ref={mapInputRef}
          type="file"
          accept=".json"
          style={{ display: "none" }}
          onChange={(e) => {
            const f = e.target.files?.[0];
            if (f) void handleCustomMapUpload(f);
            e.target.value = "";
          }}
        />

        {/* Source & Target Controls */}
        <div
          className="bulk-dropzone"
          onDragOver={(e) => {
            e.preventDefault();
          }}
          onDrop={(e) => {
            e.preventDefault();
            handleFilesSelected(e.dataTransfer.files);
          }}
        >
          <div className="inline-field" style={{ flexWrap: "wrap", gap: 8 }}>
            <button type="button" className="btn btn-primary" disabled={running} onClick={() => folderInputRef.current?.click()}>
              📁 フォルダを選択（一括）
            </button>
            <button type="button" className="btn" disabled={running} onClick={() => filesInputRef.current?.click()}>
              🖼️ 画像ファイルを選択（複数可）
            </button>
            <span className="muted-note">
              選択済み画像: <strong>{files.length}</strong> 件 → ID マッチ: <strong>{matchedItems.length}</strong> 件
              （ここへドラッグ＆ドロップも可）
            </span>
          </div>
        </div>

        <div className="bulk-config-grid">
          <div className="bulk-section">
            <div className="sub-title">1. 保存先 &amp; ID 割当方式</div>
            <label className="form-field">
              <span>保存先フォルダ</span>
              <select
                className="select-input"
                disabled={running}
                value={scope}
                onChange={(e) => setScope(e.target.value as TargetScope)}
              >
                <option value="scenario">シナリオ独自 ({scenarioPath}/pictures/) — .hizpack 同梱</option>
                <option value="rtp">共通 RTP (res/pictures/) — 全シナリオ共通のローカル素材</option>
              </select>
            </label>

            <label className="form-field">
              <span>PictureID 割当方式</span>
              <select
                className="select-input"
                disabled={running}
                value={mappingMode}
                onChange={(e) => setMappingMode(e.target.value as MappingMode)}
              >
                <option value="filename">ファイル名から数値 ID 自動認識（例: 3001.png / 1001_goblin.jpg）</option>
                <option value="sequential">連番自動割当（ファイル名昇順で開始 ID から連番）</option>
                <option value="torio">とり夫氏フリー素材パック自動対応表（標準 608 種: 1001〜2999）</option>
                <option value="custom_map">カスタム JSON 対応表（&#123;&quot;1001&quot;: &quot;画像名&quot;&#125;）</option>
              </select>
            </label>

            {mappingMode === "sequential" && (
              <label className="form-field">
                <span>開始 PictureID（シナリオ独自は 3000 以降推奨）</span>
                <input
                  type="number"
                  min={0}
                  className="text-input"
                  disabled={running}
                  value={startId}
                  onChange={(e) => setStartId(Number(e.target.value))}
                />
              </label>
            )}

            {mappingMode === "custom_map" && (
              <div className="inline-field">
                <button type="button" className="mini-btn" disabled={running} onClick={() => mapInputRef.current?.click()}>
                  JSON 対応表を読み込む
                </button>
                <span className="muted-note">
                  {customMapName ? `${customMapName} (${Object.keys(customMap || {}).length} 件)` : "未選択"}
                </span>
              </div>
            )}

            <div className="inline-field" style={{ flexWrap: "wrap", gap: 12, marginTop: 6 }}>
              <label className="chk-label">
                <input type="checkbox" disabled={running} checked={genPng} onChange={(e) => setGenPng(e.target.checked)} />
                <span>PNG を生成・保存</span>
              </label>
              <label className="chk-label">
                <input type="checkbox" disabled={running} checked={genAa} onChange={(e) => setGenAa(e.target.checked)} />
                <span>AA (.txt) を自動生成</span>
              </label>
              <label className="chk-label">
                <input type="checkbox" disabled={running} checked={overwrite} onChange={(e) => setOverwrite(e.target.checked)} />
                <span>既存を上書き</span>
              </label>
            </div>
          </div>

          <div className="bulk-section">
            <div className="sub-title">2. PNG 透過 &amp; リサイズ設定</div>
            <div className="inline-field" style={{ flexWrap: "wrap", gap: 12 }}>
              <label className="chk-label">
                <input
                  type="checkbox"
                  disabled={running}
                  checked={pngOpts.removeBlackBg}
                  onChange={(e) => setPngOpts({ ...pngOpts, removeBlackBg: e.target.checked })}
                />
                <span>外周の黒背景を透過（BFS フラッドフィル）</span>
              </label>
              <label className="chk-label">
                <input
                  type="checkbox"
                  disabled={running}
                  checked={pngOpts.cropMargin}
                  onChange={(e) => setPngOpts({ ...pngOpts, cropMargin: e.target.checked })}
                />
                <span>余白自動トリミング</span>
              </label>
            </div>
            <div className="form-grid-3" style={{ marginTop: 6 }}>
              <label className="form-field">
                <span>黒しきい値 ({pngOpts.blackThreshold})</span>
                <input
                  type="range"
                  min={0}
                  max={80}
                  disabled={running || !pngOpts.removeBlackBg}
                  value={pngOpts.blackThreshold}
                  onChange={(e) => setPngOpts({ ...pngOpts, blackThreshold: Number(e.target.value) })}
                />
              </label>
              <label className="form-field">
                <span>境界フェザー ({pngOpts.featherRange})</span>
                <input
                  type="range"
                  min={1}
                  max={80}
                  disabled={running || !pngOpts.removeBlackBg}
                  value={pngOpts.featherRange}
                  onChange={(e) => setPngOpts({ ...pngOpts, featherRange: Number(e.target.value) })}
                />
              </label>
              <label className="form-field">
                <span>最大辺 (px)</span>
                <input
                  type="number"
                  min={64}
                  max={1024}
                  className="text-input"
                  disabled={running}
                  value={pngOpts.maxSize}
                  onChange={(e) => setPngOpts({ ...pngOpts, maxSize: Number(e.target.value) })}
                />
              </label>
            </div>

            <div className="sub-title" style={{ marginTop: 10 }}>3. CUI アスキーアート生成設定</div>
            <div className="form-grid-2">
              <label className="form-field">
                <span>文字パレット</span>
                <select
                  className="select-input"
                  disabled={running || !genAa}
                  value={aaOpts.palette}
                  onChange={(e) => setAaOpts({ ...aaOpts, palette: e.target.value as AaPaletteId })}
                >
                  {(Object.entries(AA_PALETTES) as [AaPaletteId, { label: string }][]).map(([k, v]) => (
                    <option key={k} value={k}>
                      {v.label}
                    </option>
                  ))}
                </select>
              </label>
              <div className="inline-field" style={{ alignItems: "flex-end", gap: 10 }}>
                <label className="chk-label">
                  <input
                    type="checkbox"
                    disabled={running || !genAa}
                    checked={aaOpts.autoNormalize}
                    onChange={(e) => setAaOpts({ ...aaOpts, autoNormalize: e.target.checked })}
                  />
                  <span>輝度自動補正</span>
                </label>
                <label className="chk-label">
                  <input
                    type="checkbox"
                    disabled={running || !genAa}
                    checked={aaOpts.invert}
                    onChange={(e) => setAaOpts({ ...aaOpts, invert: e.target.checked })}
                  />
                  <span>明暗反転</span>
                </label>
              </div>
            </div>
            <div className="form-grid-3" style={{ marginTop: 6 }}>
              <label className="form-field">
                <span>コントラスト ({aaOpts.contrast.toFixed(2)})</span>
                <input
                  type="range"
                  min={0.5}
                  max={2.4}
                  step={0.05}
                  disabled={running || !genAa}
                  value={aaOpts.contrast}
                  onChange={(e) => setAaOpts({ ...aaOpts, contrast: Number(e.target.value) })}
                />
              </label>
              <label className="form-field">
                <span>ガンマ ({aaOpts.gamma.toFixed(2)})</span>
                <input
                  type="range"
                  min={0.4}
                  max={2.2}
                  step={0.05}
                  disabled={running || !genAa}
                  value={aaOpts.gamma}
                  onChange={(e) => setAaOpts({ ...aaOpts, gamma: Number(e.target.value) })}
                />
              </label>
              <label className="form-field">
                <span>最大行数 ({aaOpts.maxRows} 行)</span>
                <input
                  type="range"
                  min={16}
                  max={38}
                  step={1}
                  disabled={running || !genAa}
                  value={aaOpts.maxRows}
                  onChange={(e) => setAaOpts({ ...aaOpts, maxRows: Number(e.target.value) })}
                />
              </label>
            </div>
          </div>
        </div>

        {/* Matched Queue + Live Side-by-Side Preview */}
        <div className="bulk-preview-split">
          <div className="bulk-queue-list">
            <div className="sub-title">対象一覧 ({matchedItems.length} 件 / クリックでプレビュー)</div>
            {matchedItems.length === 0 ? (
              <div className="muted-note" style={{ padding: 8 }}>
                {files.length === 0
                  ? "上のボタンからフォルダまたは画像ファイルを選択してください。"
                  : "選択された画像と現在の ID 割当方式に一致する項目がありません。割当方式を変更してください。"}
              </div>
            ) : (
              <div className="bulk-queue-scroll">
                {matchedItems.slice(0, 700).map((item) => {
                  const willSkip =
                    (!genPng || (!overwrite && item.existsPng)) &&
                    (!genAa || (!overwrite && item.existsAa));
                  return (
                    <button
                      key={item.id}
                      type="button"
                      className={`bulk-queue-row ${previewId === item.id ? "active" : ""} ${willSkip ? "muted" : ""}`}
                      onClick={() => setPreviewId(item.id)}
                    >
                      <span className="bulk-id">#{item.id}</span>
                      <span className="bulk-name" title={item.sourceLabel}>
                        {item.sourceLabel}
                      </span>
                      <span className="bulk-badges">
                        {item.existsPng && <span className="mini-tag">PNG済</span>}
                        {item.existsAa && <span className="mini-tag">AA済</span>}
                      </span>
                    </button>
                  );
                })}
              </div>
            )}
          </div>

          <div className="bulk-live-preview">
            <div className="sub-title">
              リアルタイムプレビュー {previewItem ? `— #${previewItem.id} (${previewItem.file.name})` : ""}
              {previewBusy && " (計算中...)"}
            </div>
            <div className="bulk-preview-boxes">
              <div className="bulk-preview-png">
                <div className="muted-note" style={{ marginBottom: 4 }}>透過 PNG プレビュー</div>
                {previewPngUrl ? (
                  <div className="checker-box">
                    <img src={previewPngUrl} alt="PNG preview" />
                  </div>
                ) : (
                  <div className="muted-note">(未選択)</div>
                )}
              </div>
              <div className="bulk-preview-aa">
                <div className="muted-note" style={{ marginBottom: 4 }}>生成 CUI AA (75列) プレビュー</div>
                <pre className="aa-preview-pre bulk-aa-pre">{previewAa || "(未選択)"}</pre>
              </div>
            </div>
          </div>
        </div>

        {/* Progress & Actions */}
        {(running || progress.total > 0) && (
          <div className="bulk-progress-box">
            <div className="panel-header-row">
              <span className="muted-note">
                進捗: <strong>{progress.done}</strong> / {progress.total}（スキップ: {progress.skipped} / エラー: {progress.errors}）
                {progress.current ? ` — ${progress.current}` : ""}
              </span>
              <span className="muted-note">
                {progress.total > 0 ? Math.round((progress.done / progress.total) * 100) : 0}%
              </span>
            </div>
            <div className="bulk-progress-bar">
              <div
                className="bulk-progress-fill"
                style={{ width: `${progress.total > 0 ? (progress.done / progress.total) * 100 : 0}%` }}
              />
            </div>
          </div>
        )}

        {errorLogs.length > 0 && (
          <div className="error-strip" style={{ maxHeight: 90, overflowY: "auto", marginTop: 6 }}>
            {errorLogs.map((e, i) => (
              <div key={i}>{e}</div>
            ))}
          </div>
        )}

        <div className="modal-actions" style={{ marginTop: 12 }}>
          {running ? (
            <button
              type="button"
              className="btn btn-danger"
              onClick={() => {
                cancelRef.current = true;
              }}
            >
              ■ 中断する
            </button>
          ) : (
            <button type="button" className="btn" onClick={onClose}>
              閉じる
            </button>
          )}
          <button
            type="button"
            className="btn btn-primary"
            disabled={running || matchedItems.length === 0 || (!genPng && !genAa)}
            onClick={() => void runBatch()}
          >
            🚀 {matchedItems.length} 件を一括生成して保存
          </button>
        </div>
      </div>
    </div>
  );
};
