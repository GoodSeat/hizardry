import React from "react";
import type { HistoryEntry } from "../types";

interface HistorySidebarProps {
  entries: HistoryEntry[];
  busy: boolean;
  onRollback: (historyId: string) => Promise<void>;
}

export const HistorySidebar: React.FC<HistorySidebarProps> = ({
  entries,
  busy,
  onRollback
}) => {
  return (
    <div className="panel-card history-card">
      <div className="panel-title">編集履歴 (AI / Human 同期ログ)</div>
      {entries.length === 0 ? (
        <div className="muted-note">まだ履歴がありません。GUI または MCP で編集するとここに記録されます。</div>
      ) : (
        <div className="history-list">
          {entries.map((h) => {
            const isAi = h.actor.toLowerCase() === "ai";
            return (
              <div key={h.id} className="history-item">
                <div className="history-row-top">
                  <span className={`actor-badge ${isAi ? "actor-ai" : "actor-human"}`}>
                    {isAi ? "AI" : "HUMAN"}
                  </span>
                  <span className="history-file">{h.file}</span>
                  <button
                    type="button"
                    className="mini-btn"
                    disabled={busy}
                    onClick={() => onRollback(h.id)}
                    title="この変更の直前の状態へロールバック"
                  >
                    元に戻す
                  </button>
                </div>
                <div className="history-summary">{h.summary}</div>
                <div className="history-time">{h.timestamp.replace("T", " ").replace("Z", " UTC")}</div>
              </div>
            );
          })}
        </div>
      )}
    </div>
  );
};
