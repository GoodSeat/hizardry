import React, { useEffect, useState } from "react";

interface JsonFileEditorProps {
  file: string;
  revision: string;
  rawText: string;
  saving: boolean;
  onDirtyChange: (dirty: boolean) => void;
  onSave: (parsed: unknown, summary: string) => Promise<void>;
  onBackToForm?: () => void;
}

export const JsonFileEditor: React.FC<JsonFileEditorProps> = ({
  file,
  revision,
  rawText,
  saving,
  onDirtyChange,
  onSave,
  onBackToForm
}) => {
  const [text, setText] = useState(rawText);
  const [parseErr, setParseErr] = useState<string | null>(null);
  const [summary, setSummary] = useState("");

  useEffect(() => {
    setText(rawText);
    setParseErr(null);
    onDirtyChange(false);
  }, [file, revision, rawText, onDirtyChange]);

  const handleChange = (next: string) => {
    setText(next);
    onDirtyChange(next !== rawText);
    try {
      JSON.parse(next);
      setParseErr(null);
    } catch (e) {
      setParseErr(e instanceof Error ? e.message : "Invalid JSON");
    }
  };

  const handleFormat = () => {
    try {
      const parsed = JSON.parse(text);
      const formatted = JSON.stringify(parsed, null, 2) + "\n";
      setText(formatted);
      setParseErr(null);
      onDirtyChange(formatted !== rawText);
    } catch (e) {
      setParseErr(e instanceof Error ? e.message : "Invalid JSON");
    }
  };

  const handleSaveClick = async () => {
    try {
      const parsed = JSON.parse(text);
      setParseErr(null);
      await onSave(parsed, summary.trim() || `GUI JSON edit: ${file}`);
      setSummary("");
    } catch (e) {
      setParseErr(e instanceof Error ? e.message : "Invalid JSON");
    }
  };

  const dirty = text !== rawText;

  return (
    <div className="json-editor-wrap">
      <div className="json-toolbar">
        <div className="json-meta">
          {onBackToForm && (
            <button
              type="button"
              className="mini-btn"
              onClick={() => {
                if (dirty && !window.confirm("未保存の JSON 変更を破棄してフォーム編集に戻りますか？")) {
                  return;
                }
                onDirtyChange(false);
                onBackToForm();
              }}
            >
              ← フォーム編集に戻る
            </button>
          )}
          <strong>{file}</strong>
          <span className="rev-pill" title="ファイルリビジョン (ETag)">
            rev: {revision.slice(0, 10)}
          </span>
          {dirty && <span className="dirty-pill">未保存</span>}
        </div>
        <div className="json-actions">
          <input
            type="text"
            className="text-input summary-input"
            placeholder="変更メモ (履歴に記録)"
            value={summary}
            onChange={(e) => setSummary(e.target.value)}
          />
          <button type="button" className="btn" onClick={handleFormat}>
            整形
          </button>
          <button
            type="button"
            className="btn btn-primary"
            disabled={saving || Boolean(parseErr) || !dirty}
            onClick={handleSaveClick}
          >
            {saving ? "保存中..." : "保存 (ETag保護)"}
          </button>
        </div>
      </div>

      {parseErr && <div className="error-strip">JSON 構文エラー: {parseErr}</div>}

      <textarea
        className="json-textarea"
        value={text}
        onChange={(e) => handleChange(e.target.value)}
        spellCheck={false}
      />
    </div>
  );
};
