import React, { useEffect, useState } from "react";
import { editorClient } from "../api/editorClient";

type AaResult = { id: number; source: "scenario" | "builtin" | "none"; ascii: string };

const aaCache = new Map<string, AaResult>();

export function clearPictureAaCache(scenarioPath?: string): void {
  if (!scenarioPath) {
    aaCache.clear();
    return;
  }
  for (const k of Array.from(aaCache.keys())) {
    if (k.startsWith(`${scenarioPath}::`)) aaCache.delete(k);
  }
}

export const PictureAaViewer: React.FC<{
  scenarioPath: string;
  pictureId: number;
  size?: "thumb" | "large";
  onClick?: () => void;
}> = ({ scenarioPath, pictureId, size = "thumb", onClick }) => {
  const cacheKey = `${scenarioPath}::${pictureId}`;
  const [data, setData] = useState<AaResult | null>(() => aaCache.get(cacheKey) ?? null);
  const [loading, setLoading] = useState<boolean>(() => !aaCache.has(cacheKey));

  useEffect(() => {
    if (!Number.isInteger(pictureId)) {
      setData(null);
      setLoading(false);
      return;
    }
    const cached = aaCache.get(cacheKey);
    if (cached) {
      setData(cached);
      setLoading(false);
      return;
    }
    let cancelled = false;
    setLoading(true);
    editorClient
      .getPictureAa(scenarioPath, pictureId)
      .then((res) => {
        aaCache.set(cacheKey, res);
        if (!cancelled) setData(res);
      })
      .catch(() => {
        if (!cancelled) setData({ id: pictureId, source: "none", ascii: "" });
      })
      .finally(() => {
        if (!cancelled) setLoading(false);
      });
    return () => {
      cancelled = true;
    };
  }, [scenarioPath, pictureId, cacheKey]);

  if (loading) {
    return <div className={`aa-box aa-${size} muted-note`}>AA読込中...</div>;
  }
  if (!data || data.source === "none" || !data.ascii.trim()) {
    return <div className={`aa-box aa-${size} muted-note`}>AAなし (#{pictureId})</div>;
  }

  return (
    <div
      className={`aa-box aa-${size} ${onClick ? "aa-clickable" : ""}`}
      title={onClick ? "クリックで拡大表示" : undefined}
      onClick={onClick}
    >
      <pre className="aa-pre">{data.ascii}</pre>
      <span className="aa-source-badge">
        {data.source === "scenario" ? "独自AA" : "組込AA"}
      </span>
    </div>
  );
};

export const PictureInspectModal: React.FC<{
  scenarioPath: string;
  pictureId: number;
  imageUrl?: string | null;
  title?: string;
  onClose: () => void;
}> = ({ scenarioPath, pictureId, imageUrl, title, onClose }) => (
  <div className="modal-backdrop" onClick={onClose}>
    <div className="modal-card modal-wide" onClick={(e) => e.stopPropagation()}>
      <div className="panel-header-row" style={{ marginBottom: 10 }}>
        <h3 style={{ margin: 0 }}>
          {title || `PictureID #${pictureId}`}（画像 &amp; CUI AA プレビュー）
        </h3>
        <button type="button" className="mini-btn" onClick={onClose}>
          ✕ 閉じる
        </button>
      </div>
      <div className="pic-inspect-split">
        <div className="pic-inspect-col">
          <div className="panel-title">GUI 画像 (2D / 3D)</div>
          <div className="pic-inspect-img-box">
            {imageUrl ? (
              <img src={imageUrl} alt={`#${pictureId}`} />
            ) : (
              <span className="muted-note">GUI画像未登録（CUI AAにフォールバック）</span>
            )}
          </div>
        </div>
        <div className="pic-inspect-col">
          <div className="panel-title">CUI アスキーアート (75×40)</div>
          <PictureAaViewer scenarioPath={scenarioPath} pictureId={pictureId} size="large" />
        </div>
      </div>
    </div>
  </div>
);
