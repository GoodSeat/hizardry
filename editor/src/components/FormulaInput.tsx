import React, { useEffect, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import {
  getFormulaScopeSpec,
  getFormulaVarDoc,
  type FormulaScope
} from "../formulaCatalog";
import type { FormulaEvalResult } from "../types";

interface FormulaInputProps {
  value: string;
  onChange: (next: string) => void;
  placeholder?: string;
  vars?: Record<string, number>;
  scope?: FormulaScope;
  compact?: boolean;
}

export const FormulaInput: React.FC<FormulaInputProps> = ({
  value,
  onChange,
  placeholder,
  vars,
  scope,
  compact = false
}) => {
  const inputRef = useRef<HTMLInputElement | null>(null);
  const [res, setRes] = useState<FormulaEvalResult | null>(null);
  const [simVars, setSimVars] = useState<Record<string, number>>({});
  const [rollSamples, setRollSamples] = useState<number[] | null>(null);
  const [rolling, setRolling] = useState(false);
  const [showHelp, setShowHelp] = useState(false);

  const propVarsKey = JSON.stringify(vars || {});
  const simVarsKey = JSON.stringify(simVars);

  useEffect(() => {
    const trimmed = value.trim();
    if (!trimmed) {
      setRes(null);
      setRollSamples(null);
      return;
    }
    let cancelled = false;
    const t = window.setTimeout(async () => {
      try {
        const parsedPropVars = JSON.parse(propVarsKey) as Record<string, number>;
        const parsedSimVars = JSON.parse(simVarsKey) as Record<string, number>;
        const merged = { ...parsedPropVars, ...parsedSimVars };
        const r = await editorClient.evalFormula(trimmed, merged);
        if (!cancelled) {
          setRes(r);
          // Clear previous manual roll strip when expression or parameters change
          setRollSamples(null);
        }
      } catch {
        // ignore transient network errors
      }
    }, 200);
    return () => {
      cancelled = true;
      window.clearTimeout(t);
    };
  }, [value, propVarsKey, simVarsKey]);

  const handleTryRoll = async () => {
    const trimmed = value.trim();
    if (!trimmed) return;
    setRolling(true);
    try {
      const parsedPropVars = JSON.parse(propVarsKey) as Record<string, number>;
      const merged = { ...parsedPropVars, ...simVars };
      const freshSeed = Math.floor(Math.random() * 2_000_000_000) + 1;
      const r = await editorClient.evalFormula(trimmed, merged, freshSeed);
      setRes(r);
      if (r.valid && Array.isArray(r.samples) && r.samples.length > 0) {
        setRollSamples(r.samples);
      }
    } catch {
      // ignore
    } finally {
      setRolling(false);
    }
  };

  const handleInsertVar = (varName: string) => {
    const el = inputRef.current;
    if (!el) {
      onChange(value ? `${value}${varName}` : varName);
      return;
    }
    const start = el.selectionStart ?? value.length;
    const end = el.selectionEnd ?? value.length;
    const next = value.slice(0, start) + varName + value.slice(end);
    onChange(next);
    window.requestAnimationFrame(() => {
      el.focus();
      const pos = start + varName.length;
      el.setSelectionRange(pos, pos);
    });
  };

  const scopeSpec = getFormulaScopeSpec(scope);
  const activeVars = res?.valid ? res.vars : [];
  const hasSimOverrides = activeVars.some((v) => v in simVars);

  return (
    <div className={`formula-input-wrap ${compact ? "formula-compact" : ""}`}>
      <div className="formula-input-row">
        <input
          ref={inputRef}
          type="text"
          className={`text-input mono-input ${res && !res.valid ? "input-error" : ""}`}
          value={value}
          placeholder={placeholder || "例: 2d6+4"}
          onChange={(e) => onChange(e.target.value)}
        />
        <button
          type="button"
          className={`formula-help-btn ${showHelp ? "active" : ""}`}
          title="使える変数・書式を表示"
          onClick={() => setShowHelp((s) => !s)}
        >
          ? 変数
        </button>
      </div>

      {showHelp && (
        <div className="formula-help-box">
          <div className="formula-help-title">{scopeSpec.title}</div>
          {scopeSpec.note && <div className="formula-help-note">{scopeSpec.note}</div>}
          {scopeSpec.groups.map((grp) => (
            <div key={grp.heading} className="formula-help-group">
              <span className="formula-help-heading">{grp.heading}:</span>
              <div className="formula-var-chips">
                {grp.vars.map((v) => (
                  <button
                    key={v.name}
                    type="button"
                    className="formula-var-chip"
                    title={`${v.name}（${v.label}）を式に挿入`}
                    onClick={() => handleInsertVar(v.name)}
                  >
                    <code>{v.name}</code>
                    <span>{v.label}</span>
                  </button>
                ))}
              </div>
            </div>
          ))}
          <div className="formula-help-syntax">
            書式: <code>2d6</code> / <code>(lv)d8</code> / <code>min(a,b)</code> /{" "}
            <code>max(a,b)</code> / <code>+ - * / %</code> / <code>= &lt; &lt;= &gt; &gt;=</code>{" "}
            (真=1, 偽=0)
          </div>
        </div>
      )}

      {res && (
        <div className={`formula-preview ${res.valid ? "formula-ok" : "formula-err"}`}>
          {res.valid ? (
            <div className="formula-preview-body">
              <div className="formula-stats-row">
                {res.hasDice ? (
                  <span>
                    最小 <strong>{res.min}</strong> / 平均 <strong>{res.avg}</strong> / 最大{" "}
                    <strong>{res.max}</strong>
                  </span>
                ) : (
                  <span>
                    算出値: <strong>{res.min}</strong>
                  </span>
                )}
                {res.hasDice && (
                  <button
                    type="button"
                    className="formula-roll-btn"
                    disabled={rolling}
                    title="現在のパラメータで乱数を試しに算出します"
                    onClick={() => void handleTryRoll()}
                  >
                    🎲 試算
                  </button>
                )}
              </div>

              {rollSamples && rollSamples.length > 0 && (
                <div className="formula-roll-strip">
                  <span className="formula-roll-main">
                    試算: <strong>{rollSamples[0]}</strong>
                  </span>
                  <span className="formula-roll-list" title="10回分の試算サンプル">
                    10回例: [{rollSamples.join(", ")}]
                  </span>
                </div>
              )}

              {activeVars.length > 0 && (
                <div className="formula-var-controls">
                  {activeVars.map((v) => {
                    const doc = getFormulaVarDoc(v);
                    const curVal =
                      v in simVars
                        ? simVars[v]
                        : res.usedVars && v in res.usedVars
                          ? res.usedVars[v]
                          : doc.defaultVal;
                    return (
                      <label
                        key={v}
                        className="formula-var-sim"
                        title={`${v}（${doc.label}）の試算値`}
                      >
                        <span className="formula-var-name">{v}</span>
                        <input
                          type="number"
                          className="formula-var-num"
                          value={curVal}
                          onChange={(e) => {
                            const n = Number(e.target.value);
                            if (Number.isFinite(n)) {
                              setSimVars((prev) => ({ ...prev, [v]: Math.trunc(n) }));
                            }
                          }}
                        />
                      </label>
                    );
                  })}
                  {hasSimOverrides && (
                    <button
                      type="button"
                      className="formula-var-reset"
                      title="試算パラメータを既定値に戻す"
                      onClick={() => setSimVars({})}
                    >
                      ↺
                    </button>
                  )}
                </div>
              )}
            </div>
          ) : (
            <span>式エラー: {res.error}</span>
          )}
        </div>
      )}
    </div>
  );
};
