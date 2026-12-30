import React, { useEffect, useState } from "react";
import type { FormulaScope } from "../formulaCatalog";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import { FormulaInput } from "./FormulaInput";

interface ScenarioMetaEditorProps {
  revision: string;
  content: Record<string, unknown>;
  refs: DbReferenceBundle;
  busy: boolean;
  onDirtyChange: (dirty: boolean) => void;
  onSave: (updated: Record<string, unknown>, summary: string) => Promise<void>;
  onOpenRawJson: () => void;
}

const FORMULA_KEYS: Array<{ key: string; label: string; def: string; scope: FormulaScope }> = [
  { key: "invokeTrapInspectProb", label: "罠調査時の誤作動率 (%)", def: "max(5, 80 - agi * 3)", scope: "character" },
  { key: "invokeTrapDisarmProb", label: "罠解除時の誤作動率 (%)", def: "max(5, 70 - agi * 2 - luk)", scope: "character" },
  { key: "fleeSucceedProb", label: "逃走成功率 (%)", def: "min(85, max(15, 40 + (partyLvSum - enemyLvSum) * 2))", scope: "party" },
  { key: "changeAlignmentProb", label: "友好敵による性格変化率 (%)", def: "15", scope: "character" }
];

export const ScenarioMetaEditor: React.FC<ScenarioMetaEditorProps> = ({
  revision,
  content,
  refs,
  busy,
  onDirtyChange,
  onSave,
  onOpenRawJson
}) => {
  const [draft, setDraft] = useState<Record<string, unknown>>(content);
  const [origStr, setOrigStr] = useState<string>(JSON.stringify(content));
  const [addShopItemId, setAddShopItemId] = useState<string>("");

  useEffect(() => {
    const clone = JSON.parse(JSON.stringify(content)) as Record<string, unknown>;
    setDraft(clone);
    setOrigStr(JSON.stringify(clone));
    onDirtyChange(false);
    if (!addShopItemId && refs.items.length > 0) {
      setAddShopItemId(String(refs.items[0].id));
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [revision]);

  const update = (fn: (cur: Record<string, unknown>) => Record<string, unknown>) => {
    setDraft((prev) => {
      const next = fn({ ...prev });
      onDirtyChange(JSON.stringify(next) !== origStr);
      return next;
    });
  };

  const dirty = JSON.stringify(draft) !== origStr;
  const caps = (draft.capabilities && typeof draft.capabilities === "object"
    ? draft.capabilities
    : {}) as Record<string, unknown>;
  const uiModes = Array.isArray(caps.uiModes) ? (caps.uiModes as string[]) : ["cui", "gui2d", "gui3d"];
  const inputModes = Array.isArray(caps.inputModes)
    ? (caps.inputModes as string[])
    : ["direct_key", "cursor_menu"];
  const options = (draft.options && typeof draft.options === "object"
    ? draft.options
    : {}) as Record<string, unknown>;
  const shopItems = (draft.shopItems && typeof draft.shopItems === "object"
    ? draft.shopItems
    : {}) as Record<string, number>;
  const formulas = (draft.formulas && typeof draft.formulas === "object"
    ? draft.formulas
    : {}) as Record<string, string>;

  const toggleArr = (arr: string[], val: string) =>
    arr.includes(val) ? arr.filter((x) => x !== val) : [...arr, val];

  return (
    <div className="db-workspace">
      <div className="db-topbar">
        <div className="db-title-row">
          <strong>シナリオ基本設定 (scenario.json)</strong>
          <span className="rev-pill">rev:{revision.slice(0, 8)}</span>
          {dirty && <span className="dirty-pill">未保存</span>}
        </div>
        <div className="db-top-actions">
          <button type="button" className="mini-btn" onClick={onOpenRawJson}>
            JSON 直接編集
          </button>
          <button
            type="button"
            className="btn btn-primary"
            disabled={busy || !dirty}
            onClick={() => void onSave(draft, "Update scenario.json settings")}
          >
            {busy ? "保存中..." : "設定を保存"}
          </button>
        </div>
      </div>

      <div className="meta-scroll">
        <div className="form-sections">
          <div className="form-card">
            <div className="panel-title">メタ情報</div>
            <div className="form-grid-2">
              <label className="form-field">
                <span>シナリオ ID</span>
                <input
                  className="text-input mono-input"
                  value={String(draft.id ?? "")}
                  onChange={(e) => update((c) => ({ ...c, id: e.target.value }))}
                />
              </label>
              <label className="form-field">
                <span>セーブ暗号化キー (encKey, 任意)</span>
                <input
                  className="text-input mono-input"
                  value={String(draft.encKey ?? "")}
                  onChange={(e) => update((c) => ({ ...c, encKey: e.target.value }))}
                />
              </label>
            </div>
            <label className="form-field" style={{ marginTop: 10 }}>
              <span>迷宮入場メッセージ (enteringMazeMessage)</span>
              <textarea
                className="text-input mono-input"
                rows={3}
                value={String(draft.enteringMazeMessage ?? "")}
                onChange={(e) => update((c) => ({ ...c, enteringMazeMessage: e.target.value }))}
              />
            </label>
          </div>

          <div className="form-card">
            <div className="panel-title">対応 UI / 入力能力 (capabilities) & オプション</div>
            <div className="form-grid-2">
              <div className="form-field">
                <span>対応 UI モード</span>
                <div className="flag-chips">
                  {(["cui", "gui2d", "gui3d"] as const).map((m) => (
                    <label key={m} className="chk-label">
                      <input
                        type="checkbox"
                        checked={uiModes.includes(m)}
                        onChange={() =>
                          update((c) => ({
                            ...c,
                            capabilities: { ...caps, uiModes: toggleArr(uiModes, m) }
                          }))
                        }
                      />
                      <span>{m}</span>
                    </label>
                  ))}
                </div>
              </div>

              <label className="form-field">
                <span>既定 UI モード (defaultUI)</span>
                <select
                  className="select-input"
                  value={String(caps.defaultUI ?? "gui3d")}
                  onChange={(e) =>
                    update((c) => ({ ...c, capabilities: { ...caps, defaultUI: e.target.value } }))
                  }
                >
                  <option value="gui3d">gui3d</option>
                  <option value="gui2d">gui2d</option>
                  <option value="cui">cui</option>
                </select>
              </label>

              <div className="form-field">
                <span>対応入力方式</span>
                <div className="flag-chips">
                  {(["cursor_menu", "direct_key"] as const).map((m) => (
                    <label key={m} className="chk-label">
                      <input
                        type="checkbox"
                        checked={inputModes.includes(m)}
                        onChange={() =>
                          update((c) => ({
                            ...c,
                            capabilities: { ...caps, inputModes: toggleArr(inputModes, m) }
                          }))
                        }
                      />
                      <span>{m}</span>
                    </label>
                  ))}
                </div>
              </div>

              <div className="form-field">
                <span>図鑑機能</span>
                <div className="flag-chips">
                  <label className="chk-label">
                    <input
                      type="checkbox"
                      checked={options.itemCompendium !== false}
                      onChange={(e) =>
                        update((c) => ({ ...c, options: { ...options, itemCompendium: e.target.checked } }))
                      }
                    />
                    <span>アイテム図鑑</span>
                  </label>
                  <label className="chk-label">
                    <input
                      type="checkbox"
                      checked={options.enemyCompendium !== false}
                      onChange={(e) =>
                        update((c) => ({ ...c, options: { ...options, enemyCompendium: e.target.checked } }))
                      }
                    />
                    <span>モンスター図鑑</span>
                  </label>
                </div>
              </div>
            </div>
          </div>

          <div className="form-card">
            <div className="panel-header-row">
              <div className="panel-title">ボルタック商店 初期在庫 (shopItems)</div>
              <div className="inline-field">
                <select
                  className="select-input"
                  value={addShopItemId}
                  onChange={(e) => setAddShopItemId(e.target.value)}
                >
                  {refs.items.map((it) => (
                    <option key={it.id} value={String(it.id)}>
                      #{it.id} {it.label}
                    </option>
                  ))}
                </select>
                <button
                  type="button"
                  className="mini-btn"
                  disabled={!addShopItemId}
                  onClick={() =>
                    update((c) => ({
                      ...c,
                      shopItems: { ...shopItems, [addShopItemId]: shopItems[addShopItemId] ?? 5 }
                    }))
                  }
                >
                  + 在庫追加
                </button>
              </div>
            </div>
            <div className="sublist">
              {Object.entries(shopItems).map(([itemId, qty]) => {
                const label = refs.items.find((x) => String(x.id) === itemId)?.label || "(不明ID)";
                return (
                  <div key={itemId} className="subrow">
                    <span style={{ flex: 1 }}>
                      <code>#{itemId}</code> {label}
                    </span>
                    <label className="inline-field">
                      <span>在庫 (-1=無限)</span>
                      <input
                        type="number"
                        className="num-input"
                        value={qty}
                        onChange={(e) =>
                          update((c) => ({
                            ...c,
                            shopItems: { ...shopItems, [itemId]: Number(e.target.value) }
                          }))
                        }
                      />
                    </label>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() =>
                        update((c) => {
                          const next = { ...shopItems };
                          delete next[itemId];
                          return { ...c, shopItems: next };
                        })
                      }
                    >
                      ✕
                    </button>
                  </div>
                );
              })}
            </div>
          </div>

          <div className="form-card">
            <div className="panel-title">ルール計算式の上書き (formulas, 空欄で既定値)</div>
            <div className="form-grid-2">
              {FORMULA_KEYS.map((fk) => (
                <div key={fk.key} className="form-field">
                  <span>{fk.label}</span>
                  <FormulaInput
                    scope={fk.scope}
                    value={formulas[fk.key] ?? ""}
                    placeholder={`既定: ${fk.def}`}
                    onChange={(v) =>
                      update((c) => {
                        const next = { ...formulas };
                        if (v.trim()) next[fk.key] = v;
                        else delete next[fk.key];
                        return { ...c, formulas: next };
                      })
                    }
                  />
                </div>
              ))}
            </div>
          </div>
        </div>
      </div>
    </div>
  );
};
