import React, { useMemo, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { PictureAssetEntry } from "../types";

interface PicturePickerModalProps {
  scenarioPath: string;
  pictures: PictureAssetEntry[];
  currentId: number | null;
  defaultFilter?: "all" | "enemy" | "undetermined" | "general" | "scenario";
  onSelect: (id: number) => void;
  onAssetUploaded: () => Promise<void>;
  onClose: () => void;
}

export const PicturePickerModal: React.FC<PicturePickerModalProps> = ({
  scenarioPath,
  pictures,
  currentId,
  defaultFilter = "all",
  onSelect,
  onAssetUploaded,
  onClose
}) => {
  const [filter, setFilter] = useState<"all" | "enemy" | "undetermined" | "general" | "scenario">(
    defaultFilter
  );
  const [query, setQuery] = useState("");
  const [uploadId, setUploadId] = useState(currentId != null ? String(currentId) : "1900");
  const [uploading, setUploading] = useState(false);
  const [uploadMsg, setUploadMsg] = useState<string | null>(null);
  const fileRef = useRef<HTMLInputElement | null>(null);

  const filtered = useMemo(() => {
    const q = query.trim().toLowerCase();
    return pictures.filter((p) => {
      if (p.numericId === null) return false;
      if (filter === "scenario" && !p.scenarioImage && !p.hasScenarioAA) return false;
      if (filter !== "all" && filter !== "scenario" && p.category !== filter) return false;
      if (q && !p.slot.toLowerCase().includes(q)) return false;
      return true;
    });
  }, [pictures, filter, query]);

  const handleFileUpload = async (file: File) => {
    const idNum = Number(uploadId.trim());
    if (!Number.isInteger(idNum) || idNum < 0) {
      setUploadMsg("数値の PictureID（0以上）を指定してください。");
      return;
    }
    const ext = file.name.includes(".") ? file.name.slice(file.name.lastIndexOf(".")).toLowerCase() : ".png";
    setUploading(true);
    setUploadMsg(null);
    try {
      const dataBase64 = await new Promise<string>((resolve, reject) => {
        const reader = new FileReader();
        reader.onload = () => resolve(String(reader.result || ""));
        reader.onerror = () => reject(new Error("ファイル読込に失敗しました"));
        reader.readAsDataURL(file);
      });
      await editorClient.uploadAsset({
        scenarioPath,
        kind: "picture",
        fileName: `${idNum}${ext}`,
        dataBase64
      });
      await onAssetUploaded();
      setUploadMsg(`pictures/${idNum}${ext} を登録しました`);
      onSelect(idNum);
    } catch (err) {
      setUploadMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setUploading(false);
    }
  };

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-card modal-wide" onClick={(e) => e.stopPropagation()}>
        <div className="panel-header-row">
          <h3>PictureID ピッカー（1-ID 共通規約）</h3>
          <button type="button" className="mini-btn" onClick={onClose}>
            ✕ 閉じる
          </button>
        </div>

        <div className="picker-toolbar">
          <div className="seg-group">
            {(
              [
                ["all", "すべて"],
                ["enemy", "敵 (1000~)"],
                ["undetermined", "不確定 (2000~)"],
                ["general", "汎用 (~999)"],
                ["scenario", "シナリオ独自"]
              ] as const
            ).map(([k, label]) => (
              <button
                key={k}
                type="button"
                className={`seg-btn ${filter === k ? "active" : ""}`}
                onClick={() => setFilter(k)}
              >
                {label}
              </button>
            ))}
          </div>

          <input
            type="text"
            className="text-input"
            placeholder="PictureID で絞り込み (例: 1332)"
            value={query}
            onChange={(e) => setQuery(e.target.value)}
          />
        </div>

        <div className="picker-upload-bar">
          <span>独自画像を ID 指定でアップロード:</span>
          <input
            type="number"
            className="num-input"
            style={{ width: 84 }}
            value={uploadId}
            onChange={(e) => setUploadId(e.target.value)}
            title="登録先 PictureID"
          />
          <input
            ref={fileRef}
            type="file"
            accept=".png,.webp,.jpg,.jpeg,.svg,.txt"
            style={{ display: "none" }}
            onChange={(e) => {
              const f = e.target.files?.[0];
              if (f) void handleFileUpload(f);
              e.target.value = "";
            }}
          />
          <button
            type="button"
            className="btn btn-primary"
            disabled={uploading}
            onClick={() => fileRef.current?.click()}
          >
            {uploading ? "アップロード中..." : "画像 / AA (.txt) を追加"}
          </button>
          {uploadMsg && <span className="muted-note">{uploadMsg}</span>}
        </div>

        <div className="picker-grid">
          {filtered.slice(0, 240).map((p) => (
            <button
              key={p.slot}
              type="button"
              className={`pic-tile ${p.numericId === currentId ? "active" : ""}`}
              onClick={() => {
                if (p.numericId !== null) {
                  onSelect(p.numericId);
                  onClose();
                }
              }}
            >
              <div className="pic-thumb-box">
                {p.effectiveUrl ? (
                  <img src={p.effectiveUrl} alt={p.slot} loading="lazy" />
                ) : (
                  <span className="muted-note">AA</span>
                )}
              </div>
              <div className="pic-tile-foot">
                <span className="mono-text">#{p.slot}</span>
                {p.scenarioImage && <span className="mini-tag tag-custom">独自</span>}
                {!p.scenarioImage && p.rtpImage && <span className="mini-tag">RTP</span>}
              </div>
            </button>
          ))}
        </div>
        {filtered.length > 240 && (
          <div className="muted-note">
            全 {filtered.length} 件中 240 件を表示しています。ID 検索で絞り込んでください。
          </div>
        )}
      </div>
    </div>
  );
};
