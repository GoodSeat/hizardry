import React, { useEffect, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { AiApplyResult, AiAssistantStatus } from "../types";

interface ChatMessage {
  id: number;
  role: "user" | "assistant";
  content: string;
  operations?: Record<string, unknown>[];
  applied?: boolean;
  applyResult?: AiApplyResult;
  modelLabel?: string;
}

interface AiAssistantPaneProps {
  scenarioPath: string;
  focusContext: Record<string, unknown>;
  warningCount: number;
  onOperationsApplied: (scenarioRevision: string) => Promise<void>;
  onRollbackHistory: (historyId: string) => Promise<void>;
  onCopyExternalPrompt: (userDraft?: string) => void;
}

function summarizeOp(op: Record<string, unknown>): string {
  const kind = String(op.op || "unknown");
  const sum = typeof op.summary === "string" && op.summary ? ` — ${op.summary}` : "";
  if (kind === "patch_maze_floor" || kind === "create_maze_floor") {
    return `${kind} (${String(op.file || "")})${sum}`;
  }
  if (kind === "patch_scenario_meta") {
    return `scenario.json 更新${sum}`;
  }
  if (kind === "patch_db_entity") {
    const scope = op.all
      ? "全件"
      : Array.isArray(op.ids)
      ? `#${(op.ids as unknown[]).join(",#")}`
      : `#${String(op.id ?? "?")}`;
    return `${String(op.category || "")} 部分更新 (${scope})${sum}`;
  }
  if (kind === "upsert_db_entity" || kind === "delete_db_entity") {
    const id =
      op.id !== undefined
        ? op.id
        : op.entity && typeof op.entity === "object"
        ? (op.entity as Record<string, unknown>).id
        : "?";
    return `${kind} (${String(op.category || "")} #${String(id)})${sum}`;
  }
  if (kind === "upsert_event" || kind === "delete_event") {
    return `${kind} (Event #${String(op.id ?? "?")})${sum}`;
  }
  return `${kind}${sum}`;
}

export const AiAssistantPane: React.FC<AiAssistantPaneProps> = ({
  scenarioPath,
  focusContext,
  warningCount,
  onOperationsApplied,
  onRollbackHistory,
  onCopyExternalPrompt
}) => {
  const [status, setStatus] = useState<AiAssistantStatus | null>(null);
  const [messages, setMessages] = useState<ChatMessage[]>([]);
  const [input, setInput] = useState("");
  const [autoApply, setAutoApply] = useState(false);
  const [sending, setSending] = useState(false);
  const [applyingId, setApplyingId] = useState<number | null>(null);
  const msgIdRef = useRef(1);
  const listRef = useRef<HTMLDivElement | null>(null);

  useEffect(() => {
    void (async () => {
      try {
        const st = await editorClient.getAiStatus();
        setStatus(st);
      } catch {
        setStatus(null);
      }
    })();
  }, []);

  useEffect(() => {
    if (listRef.current) {
      listRef.current.scrollTop = listRef.current.scrollHeight;
    }
  }, [messages, sending]);

  const sendMessage = async (overrideText?: string) => {
    const text = (overrideText ?? input).trim();
    if (!text || !scenarioPath || sending) return;

    const userMsg: ChatMessage = { id: msgIdRef.current++, role: "user", content: text };
    const nextHistory = [...messages, userMsg];
    setMessages(nextHistory);
    if (!overrideText) setInput("");
    setSending(true);

    try {
      const recentTurns = nextHistory.slice(-10).map((m) => ({
        role: m.role,
        content: m.content
      }));
      const res = await editorClient.aiChat({
        scenarioPath,
        focus: focusContext,
        messages: recentTurns,
        autoApply
      });

      const assistantMsg: ChatMessage = {
        id: msgIdRef.current++,
        role: "assistant",
        content: res.reply || res.error || "(応答なし)",
        operations: res.operations || [],
        applied: res.applied,
        applyResult: res.applyResult,
        modelLabel: res.provider && res.model ? `${res.provider}/${res.model}` : undefined
      };
      setMessages((prev) => [...prev, assistantMsg]);

      if (res.applied && res.applyResult) {
        await onOperationsApplied(res.applyResult.scenarioRevision);
      }
    } catch (err) {
      const errMsg: ChatMessage = {
        id: msgIdRef.current++,
        role: "assistant",
        content: `通信エラー: ${err instanceof Error ? err.message : String(err)}`
      };
      setMessages((prev) => [...prev, errMsg]);
    } finally {
      setSending(false);
    }
  };

  const applyPendingOps = async (msgId: number, ops: Record<string, unknown>[]) => {
    if (!scenarioPath || ops.length === 0) return;
    setApplyingId(msgId);
    try {
      const appRes = await editorClient.applyAiOps({ scenarioPath, operations: ops });
      setMessages((prev) =>
        prev.map((m) => (m.id === msgId ? { ...m, applied: true, applyResult: appRes } : m))
      );
      await onOperationsApplied(appRes.scenarioRevision);
    } catch (err) {
      setMessages((prev) => [
        ...prev,
        {
          id: msgIdRef.current++,
          role: "assistant",
          content: `適用エラー: ${err instanceof Error ? err.message : String(err)}`
        }
      ]);
    } finally {
      setApplyingId(null);
    }
  };

  const focusKind = String(focusContext.kind || "");

  return (
    <div className="ai-pane">
      <div className="ai-status-card">
        <div className="panel-header-row">
          <div className="panel-title">🤖 内蔵 AI アシスタント</div>
          <button
            type="button"
            className="mini-btn"
            onClick={() => setMessages([])}
            disabled={messages.length === 0}
          >
            履歴クリア
          </button>
        </div>
        {status ? (
          <div className={`ai-status-line ${status.enabled ? "ai-ok" : "ai-off"}`}>
            <span>● {status.enabled ? `${status.provider} / ${status.model}` : "AI 未設定"}</span>
          </div>
        ) : (
          <div className="muted-note">ai_config.json を確認中...</div>
        )}
        {status && !status.enabled && (
          <div className="muted-note" style={{ marginTop: 4 }}>
            {status.message}
          </div>
        )}

        <div className="ai-options-row">
          <label className="chk-label" title="ONにすると提案確認を挟まず即座にファイルへ反映します（すべて履歴から元に戻せます）">
            <input
              type="checkbox"
              checked={autoApply}
              onChange={(e) => setAutoApply(e.target.checked)}
            />
            <span>編集案を自動適用</span>
          </label>
          <button
            type="button"
            className="mini-btn"
            title="現在開いている画面・座標・警告を整形してコピーし、外部AI（Antigravity / Claude Desktop / Gemini CLI等）へ貼り付けられます"
            onClick={() => onCopyExternalPrompt(input.trim() || undefined)}
          >
            📋 外部AIへ依頼コピー
          </button>
        </div>
      </div>

      {/* Quick Prompts */}
      <div className="ai-quick-chips">
        {warningCount > 0 && (
          <button
            type="button"
            className="chip-btn chip-on"
            disabled={sending || !status?.enabled}
            onClick={() => void sendMessage("現在のバリデーション警告を確認して、すべて解消する修正案を作成してください。")}
          >
            ⚠ 警告を修正
          </button>
        )}
        {focusKind === "maze" && (
          <>
            <button
              type="button"
              className="chip-btn"
              disabled={sending || !status?.enabled}
              onClick={() => void sendMessage("現在選択中の座標の近くに、扉付きの玄室と玄室戦闘を追加してください。")}
            >
              + 玄室を追加
            </button>
            <button
              type="button"
              className="chip-btn"
              disabled={sending || !status?.enabled}
              onClick={() => void sendMessage("現在選択中のマスに、フラグで扉が開く謎解きイベントを作成して配置してください。")}
            >
              + 謎解きイベント
            </button>
          </>
        )}
        {focusKind === "db" && (
          <button
            type="button"
            className="chip-btn"
            disabled={sending || !status?.enabled}
            onClick={() => void sendMessage("このシナリオの雰囲気に合う新しい敵モンスターを1体追加してください。")}
          >
            + 新規モンスター案
          </button>
        )}
      </div>

      {/* Chat Messages */}
      <div className="ai-msg-list" ref={listRef}>
        {messages.length === 0 && (
          <div className="muted-note" style={{ padding: "8px 4px", lineHeight: 1.5 }}>
            現在開いている画面（フロア・選択マス・DB・イベント・警告）は自動で AI に共有されます。
            <br />
            例：「(2,1) の北に隠し扉を置いて」「小霊廟の番人の HP を少し上げて」「この階に老騎士の AI-NPC を作って」
          </div>
        )}
        {messages.map((m) => (
          <div key={m.id} className={`ai-bubble ai-bubble-${m.role}`}>
            <div className="ai-bubble-head">
              <strong>{m.role === "user" ? "あなた" : "AI"}</strong>
              {m.modelLabel && <span className="muted-note">{m.modelLabel}</span>}
            </div>
            <div className="ai-bubble-text">{m.content}</div>

            {m.operations && m.operations.length > 0 && (
              <div className="ai-ops-box">
                <div className="ai-ops-title">
                  編集操作 ({m.operations.length} 件){m.applied ? " — 適用済み" : " — 未適用"}
                </div>
                <ul className="ai-ops-list">
                  {m.operations.map((op, i) => {
                    const res = m.applyResult?.results[i];
                    return (
                      <li key={i} className={res && !res.ok ? "op-err" : ""}>
                        <span>{summarizeOp(op)}</span>
                        {res && res.ok && res.historyId && (
                          <button
                            type="button"
                            className="mini-btn"
                            style={{ marginLeft: 6 }}
                            onClick={() => void onRollbackHistory(res.historyId!)}
                          >
                            元に戻す
                          </button>
                        )}
                        {res && !res.ok && <div className="op-err-msg">エラー: {res.error}</div>}
                      </li>
                    );
                  })}
                </ul>
                {!m.applied && (
                  <button
                    type="button"
                    className="btn btn-primary"
                    style={{ width: "100%", justifyContent: "center", marginTop: 6 }}
                    disabled={applyingId === m.id}
                    onClick={() => void applyPendingOps(m.id, m.operations!)}
                  >
                    {applyingId === m.id
                      ? "適用中..."
                      : `✓ この編集案を適用 (${m.operations.length} 件)`}
                  </button>
                )}
              </div>
            )}
          </div>
        ))}
        {sending && <div className="muted-note">AI がシナリオ構成を考えています...</div>}
      </div>

      {/* Input Box */}
      <form
        className="ai-input-form"
        onSubmit={(e) => {
          e.preventDefault();
          void sendMessage();
        }}
      >
        <textarea
          className="text-input ai-textarea"
          rows={2}
          placeholder={
            status?.enabled
              ? "修正したい内容を入力 (Ctrl+Enter で送信)..."
              : "ai_config.json 未設定（右上の「外部AIへ依頼コピー」はそのまま使えます）"
          }
          value={input}
          onChange={(e) => setInput(e.target.value)}
          onKeyDown={(e) => {
            if ((e.ctrlKey || e.metaKey) && e.key === "Enter") {
              e.preventDefault();
              void sendMessage();
            }
          }}
        />
        <button
          type="submit"
          className="btn btn-primary"
          disabled={sending || !input.trim() || !status?.enabled}
        >
          {sending ? "送信中..." : "送信"}
        </button>
      </form>
    </div>
  );
};
