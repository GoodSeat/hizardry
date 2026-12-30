import React, { useEffect, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { FormulaEvalResult } from "../types";

interface FormulaInputProps {
  value: string;
  onChange: (next: string) => void;
  placeholder?: string;
  vars?: Record<string, number>;
  compact?: boolean;
}

export const FormulaInput: React.FC<FormulaInputProps> = ({
  value,
  onChange,
  placeholder,
  vars,
  compact = false
}) => {
  const [res, setRes] = useState<FormulaEvalResult | null>(null);
  const [simLv, setSimLv] = useState<number>(5);

  const varsKey = JSON.stringify(vars || {});

  useEffect(() => {
    const trimmed = value.trim();
    if (!trimmed) {
      setRes(null);
      return;
    }
    let cancelled = false;
    const t = window.setTimeout(async () => {
      try {
        const parsedVars = JSON.parse(varsKey) as Record<string, number>;
        const r = await editorClient.evalFormula(trimmed, { lv: simLv, ...parsedVars });
        if (!cancelled) setRes(r);
      } catch {
        // ignore transient network errors
      }
    }, 220);
    return () => {
      cancelled = true;
      window.clearTimeout(t);
    };
  }, [value, varsKey, simLv]);

  const usesLv = Boolean(res?.valid && res.vars.includes("lv"));

  return (
    <div className={`formula-input-wrap ${compact ? "formula-compact" : ""}`}>
      <input
        type="text"
        className={`text-input mono-input ${res && !res.valid ? "input-error" : ""}`}
        value={value}
        placeholder={placeholder || "例: 2d6+4"}
        onChange={(e) => onChange(e.target.value)}
      />
      {res && (
        <div className={`formula-preview ${res.valid ? "formula-ok" : "formula-err"}`}>
          {res.valid ? (
            <>
              <span>
                最小 <strong>{res.min}</strong> / 平均 <strong>{res.avg}</strong> / 最大{" "}
                <strong>{res.max}</strong>
              </span>
              {usesLv && (
                <label className="formula-lv-sim">
                  <span>LV:{simLv}</span>
                  <input
                    type="range"
                    min={1}
                    max={20}
                    value={simLv}
                    onChange={(e) => setSimLv(Number(e.target.value))}
                  />
                </label>
              )}
              {res.vars.length > 0 && !usesLv && (
                <span className="formula-vars">変数: {res.vars.join(", ")}</span>
              )}
            </>
          ) : (
            <span>式エラー: {res.error}</span>
          )}
        </div>
      )}
    </div>
  );
};
