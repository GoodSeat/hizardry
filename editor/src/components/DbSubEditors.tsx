import React from "react";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import { FormulaInput } from "./FormulaInput";

export const SIMPLE_STATUSES = [
  "Silence",
  "Sleep",
  "Paralysis",
  "Stoned",
  "Dead",
  "Ash",
  "Lost"
] as const;

export const PARAM_STATUSES = ["Poison", "Fear", "Drain"] as const;

const STATUS_LABELS: Record<string, string> = {
  Silence: "沈黙 (Silence)",
  Sleep: "睡眠 (Sleep)",
  Paralysis: "麻痺 (Paralysis)",
  Stoned: "石化 (Stoned)",
  Dead: "死亡 (Dead)",
  Ash: "灰 (Ash)",
  Lost: "消失 (Lost)",
  Poison: "毒 (Poison)",
  Fear: "恐怖 (Fear)",
  Drain: "エナジードレイン (Drain)"
};

export function statusKindOf(s: unknown): string {
  if (typeof s === "string") return s;
  if (s && typeof s === "object" && typeof (s as Record<string, unknown>).kind === "string") {
    return String((s as Record<string, unknown>).kind);
  }
  return "Sleep";
}

export function statusParamOf(s: unknown): number {
  if (s && typeof s === "object") {
    const o = s as Record<string, unknown>;
    if (typeof o.level === "number") return o.level;
    if (typeof o.turns === "number") return o.turns;
  }
  return 1;
}

export function buildStatusValue(kind: string, param = 1): unknown {
  if (kind === "Poison") return { kind: "Poison", level: Math.max(1, param) };
  if (kind === "Fear") return { kind: "Fear", turns: Math.max(1, param) };
  if (kind === "Drain") return { kind: "Drain", level: Math.max(1, param) };
  return kind;
}

export const StatusErrorSelector: React.FC<{
  value: unknown;
  onChange: (next: unknown) => void;
}> = ({ value, onChange }) => {
  const kind = statusKindOf(value);
  const param = statusParamOf(value);
  const isParam = kind === "Poison" || kind === "Fear" || kind === "Drain";
  return (
    <div className="inline-field">
      <select
        className="select-input"
        value={kind}
        onChange={(e) => onChange(buildStatusValue(e.target.value, 1))}
      >
        {[...SIMPLE_STATUSES, ...PARAM_STATUSES].map((k) => (
          <option key={k} value={k}>
            {STATUS_LABELS[k] || k}
          </option>
        ))}
      </select>
      {isParam && (
        <input
          type="number"
          min={1}
          className="num-input"
          style={{ width: 52 }}
          title={kind === "Fear" ? "持続ターン数" : "強度 / レベル"}
          value={param}
          onChange={(e) => onChange(buildStatusValue(kind, Number(e.target.value)))}
        />
      )}
    </div>
  );
};

/* ==================== ResistError List ==================== */

export const ResistErrorListEditor: React.FC<{
  title?: string;
  entries: Array<{ status: unknown; prob: string }>;
  onChange: (next: Array<{ status: unknown; prob: string }>) => void;
}> = ({ title = "状態異常耐性 (resistError)", entries, onChange }) => (
  <div className="form-field">
    <div className="panel-header-row">
      <span>
        {title} ({entries.length})
      </span>
      <button
        type="button"
        className="mini-btn"
        onClick={() => onChange([...entries, { status: "Sleep", prob: "50" }])}
      >
        + 耐性追加
      </button>
    </div>
    <div className="sublist">
      {entries.map((ent, idx) => (
        <div key={idx} className="subrow" style={{ alignItems: "flex-start" }}>
          <StatusErrorSelector
            value={ent.status}
            onChange={(st) => onChange(entries.map((x, i) => (i === idx ? { ...x, status: st } : x)))}
          />
          <div style={{ flex: 1 }}>
            <FormulaInput
              compact
              scope="actor_vs_target"
              value={String(ent.prob ?? "50")}
              placeholder="耐性率% 式 (例: 50)"
              onChange={(v) => onChange(entries.map((x, i) => (i === idx ? { ...x, prob: v } : x)))}
            />
          </div>
          <button
            type="button"
            className="mini-btn"
            onClick={() => onChange(entries.filter((_, i) => i !== idx))}
          >
            ✕
          </button>
        </div>
      ))}
    </div>
  </div>
);

/* ==================== VsEffectLabels List ==================== */

export const VsEffectListEditor: React.FC<{
  title?: string;
  entries: Array<{ label: string; formula: string }>;
  onChange: (next: Array<{ label: string; formula: string }>) => void;
}> = ({ title = "属性耐性・補正 (vsEffectLabels, value=元の値)", entries, onChange }) => (
  <div className="form-field">
    <div className="panel-header-row">
      <span>
        {title} ({entries.length})
      </span>
      <button
        type="button"
        className="mini-btn"
        onClick={() => onChange([...entries, { label: "fire", formula: "value/2" }])}
      >
        + 属性補正追加
      </button>
    </div>
    <div className="sublist">
      {entries.map((ent, idx) => (
        <div key={idx} className="subrow" style={{ alignItems: "flex-start" }}>
          <input
            className="text-input mono-input"
            style={{ width: 120 }}
            placeholder="属性 (fire/cold/mage)"
            value={ent.label}
            onChange={(e) =>
              onChange(entries.map((x, i) => (i === idx ? { ...x, label: e.target.value } : x)))
            }
          />
          <div style={{ flex: 1 }}>
            <FormulaInput
              compact
              scope="actor_vs_target"
              value={String(ent.formula ?? "value/2")}
              placeholder="補正後式 (例: value/2, 0)"
              onChange={(v) =>
                onChange(entries.map((x, i) => (i === idx ? { ...x, formula: v } : x)))
              }
            />
          </div>
          <button
            type="button"
            className="mini-btn"
            onClick={() => onChange(entries.filter((_, i) => i !== idx))}
          >
            ✕
          </button>
        </div>
      ))}
    </div>
  </div>
);

/* ==================== AddStatusErrors List ==================== */

export interface AddStatusErrorEntry {
  prob: string;
  status: unknown;
  labels?: string[];
}

export const AddStatusErrorListEditor: React.FC<{
  title?: string;
  entries: AddStatusErrorEntry[];
  onChange: (next: AddStatusErrorEntry[]) => void;
}> = ({ title = "追加状態異常 (addStatusErrors)", entries, onChange }) => (
  <div className="form-field">
    <div className="panel-header-row">
      <span>
        {title} ({entries.length})
      </span>
      <button
        type="button"
        className="mini-btn"
        onClick={() =>
          onChange([...entries, { prob: "25", status: { kind: "Poison", level: 1 }, labels: ["poison"] }])
        }
      >
        + 状態異常追加
      </button>
    </div>
    <div className="sublist">
      {entries.map((ent, idx) => (
        <div key={idx} className="subrow" style={{ alignItems: "flex-start", flexWrap: "wrap" }}>
          <StatusErrorSelector
            value={ent.status}
            onChange={(st) => onChange(entries.map((x, i) => (i === idx ? { ...x, status: st } : x)))}
          />
          <div style={{ flex: 1, minWidth: 160 }}>
            <FormulaInput
              compact
              scope="actor_vs_target"
              value={String(ent.prob ?? "25")}
              placeholder="付与率% 式"
              onChange={(v) => onChange(entries.map((x, i) => (i === idx ? { ...x, prob: v } : x)))}
            />
          </div>
          <input
            className="text-input mono-input"
            style={{ width: 120 }}
            placeholder="属性タグ (poison)"
            value={Array.isArray(ent.labels) ? ent.labels.join(", ") : ""}
            onChange={(e) =>
              onChange(
                entries.map((x, i) =>
                  i === idx
                    ? {
                        ...x,
                        labels: e.target.value
                          .split(",")
                          .map((s) => s.trim())
                          .filter(Boolean)
                      }
                    : x
                )
              )
            }
          />
          <button
            type="button"
            className="mini-btn"
            onClick={() => onChange(entries.filter((_, i) => i !== idx))}
          >
            ✕
          </button>
        </div>
      ))}
    </div>
  </div>
);

/* ==================== Weapon Detail Editor (Items Weapon & Jobs baseWeapon) ==================== */

const ENEMY_LINES = ["L1", "L2", "L3", "L4"] as const;

export const WeaponDetailEditor: React.FC<{
  value: Record<string, unknown>;
  onChange: (next: Record<string, unknown>) => void;
  hideDamage?: boolean;
}> = ({ value, onChange, hideDamage = false }) => {
  const targetF = Array.isArray(value.targetF) ? (value.targetF as string[]) : ["L1", "L2"];
  const targetB = Array.isArray(value.targetB) ? (value.targetB as string[]) : [];
  const doubleLabels = Array.isArray(value.doubleLabels) ? (value.doubleLabels as string[]) : [];
  const attrLabels = Array.isArray(value.attrLabels) ? (value.attrLabels as string[]) : [];
  const addStatuses = Array.isArray(value.addStatusErrors)
    ? (value.addStatusErrors as AddStatusErrorEntry[])
    : [];
  const atkMsgs = (value.attackMessages && typeof value.attackMessages === "object"
    ? value.attackMessages
    : { en: ["strikes"], jp: ["攻撃した"] }) as { en?: string[]; jp?: string[] };

  const toggleLine = (list: string[], line: string) =>
    list.includes(line) ? list.filter((x) => x !== line) : [...list, line];

  return (
    <div className="form-sections" style={{ gap: 8 }}>
      {!hideDamage && (
        <div className="form-field">
          <span>攻撃ダメージ式 (damage)</span>
          <FormulaInput
            scope="actor_vs_target"
            value={String(value.damage ?? "1d4")}
            placeholder="例: 1d8+1"
            onChange={(v) => onChange({ ...value, damage: v })}
          />
        </div>
      )}

      <div className="form-grid-3">
        <div className="form-field">
          <span>前衛から攻撃可能列 (targetF)</span>
          <div className="flag-chips">
            {ENEMY_LINES.map((ln) => (
              <label key={ln} className="chk-label">
                <input
                  type="checkbox"
                  checked={targetF.includes(ln)}
                  onChange={() => onChange({ ...value, targetF: toggleLine(targetF, ln) })}
                />
                <span>{ln}</span>
              </label>
            ))}
          </div>
        </div>

        <div className="form-field">
          <span>後衛から攻撃可能列 (targetB)</span>
          <div className="flag-chips">
            {ENEMY_LINES.map((ln) => (
              <label key={ln} className="chk-label">
                <input
                  type="checkbox"
                  checked={targetB.includes(ln)}
                  onChange={() => onChange({ ...value, targetB: toggleLine(targetB, ln) })}
                />
                <span>{ln}</span>
              </label>
            ))}
          </div>
        </div>

        <label className="form-field">
          <span>攻撃対象範囲 (targetRange)</span>
          <select
            className="select-input"
            value={String(value.targetRange ?? "ToSingle")}
            onChange={(e) => onChange({ ...value, targetRange: e.target.value })}
          >
            <option value="ToSingle">単体 (ToSingle)</option>
            <option value="ToGroup">1グループ (ToGroup)</option>
            <option value="ToAll">敵全体 (ToAll)</option>
          </select>
        </label>
      </div>

      <div className="form-grid-2">
        <label className="form-field">
          <span>倍打種族タグ (doubleLabels, カンマ区切り)</span>
          <input
            className="text-input mono-input"
            placeholder="undead, dragon, demon"
            value={doubleLabels.join(", ")}
            onChange={(e) =>
              onChange({
                ...value,
                doubleLabels: e.target.value
                  .split(",")
                  .map((s) => s.trim())
                  .filter(Boolean)
              })
            }
          />
        </label>
        <label className="form-field">
          <span>攻撃属性タグ (attrLabels, カンマ区切り)</span>
          <input
            className="text-input mono-input"
            placeholder="slash, fire, silver"
            value={attrLabels.join(", ")}
            onChange={(e) =>
              onChange({
                ...value,
                attrLabels: e.target.value
                  .split(",")
                  .map((s) => s.trim())
                  .filter(Boolean)
              })
            }
          />
        </label>
      </div>

      <div className="form-grid-2">
        <label className="form-field">
          <span>攻撃動詞メッセージ 日本語 (カンマ区切り)</span>
          <input
            className="text-input"
            placeholder="斬りつけた, 切り裂いた"
            value={(atkMsgs.jp || []).join(", ")}
            onChange={(e) =>
              onChange({
                ...value,
                attackMessages: {
                  en: atkMsgs.en || ["strikes"],
                  jp: e.target.value
                    .split(",")
                    .map((s) => s.trim())
                    .filter(Boolean)
                }
              })
            }
          />
        </label>
        <label className="form-field">
          <span>Attack Verbs English (comma separated)</span>
          <input
            className="text-input"
            placeholder="slashes, strikes"
            value={(atkMsgs.en || []).join(", ")}
            onChange={(e) =>
              onChange({
                ...value,
                attackMessages: {
                  jp: atkMsgs.jp || ["攻撃した"],
                  en: e.target.value
                    .split(",")
                    .map((s) => s.trim())
                    .filter(Boolean)
                }
              })
            }
          />
        </label>
      </div>

      <AddStatusErrorListEditor
        entries={addStatuses}
        onChange={(next) => onChange({ ...value, addStatusErrors: next })}
      />
    </div>
  );
};

/* ==================== Item Use / SP Effect Editor ==================== */

export const ItemUseEffectEditor: React.FC<{
  title: string;
  value: Record<string, unknown> | null;
  refs: DbReferenceBundle;
  eventIds: number[];
  onChange: (next: Record<string, unknown> | null) => void;
}> = ({ title, value, refs, eventIds, onChange }) => {
  const kind = String(value?.kind ?? "EqSpell");
  const isChangeTo =
    value?.whenBroken && typeof value.whenBroken === "object" && "itemId" in (value.whenBroken as object);
  const brokenObj = isChangeTo ? (value!.whenBroken as { itemId: number; identified?: boolean }) : null;

  return (
    <div className="form-card">
      <div className="panel-header-row">
        <div className="panel-title">{title}</div>
        <label className="chk-label">
          <input
            type="checkbox"
            checked={Boolean(value)}
            onChange={(e) =>
              onChange(
                e.target.checked
                  ? {
                      kind: "EqSpell",
                      spellId: refs.spells[0]?.id ?? 112,
                      breakProb: 100,
                      whenBroken: "Lost"
                    }
                  : null
              )
            }
          />
          <span>効果を有効にする</span>
        </label>
      </div>

      {value && (
        <div className="form-grid-4" style={{ marginTop: 8 }}>
          <label className="form-field">
            <span>効果種別 (kind)</span>
            <select
              className="select-input"
              value={kind}
              onChange={(e) => {
                const k = e.target.value;
                const base: Record<string, unknown> = {
                  kind: k,
                  breakProb: Number(value.breakProb ?? 100),
                  whenBroken: value.whenBroken ?? "Lost"
                };
                if (k === "EqSpell") base.spellId = refs.spells[0]?.id ?? 112;
                else base.eventId = eventIds[0] ?? 1;
                onChange(base);
              }}
            >
              <option value="EqSpell">呪文発動 (EqSpell)</option>
              <option value="Happens">イベント発生 (Happens)</option>
            </select>
          </label>

          {kind === "EqSpell" ? (
            <label className="form-field">
              <span>発動呪文 (spellId)</span>
              <select
                className="select-input"
                value={Number(value.spellId ?? 0)}
                onChange={(e) => onChange({ ...value, kind: "EqSpell", spellId: Number(e.target.value) })}
              >
                {refs.spells.map((sp) => (
                  <option key={sp.id} value={sp.id}>
                    #{sp.id} {sp.label}
                  </option>
                ))}
              </select>
            </label>
          ) : (
            <label className="form-field">
              <span>発生イベント ID (eventId)</span>
              <input
                type="number"
                className="text-input"
                list="item-effect-event-ids"
                value={Number(value.eventId ?? 1)}
                onChange={(e) => onChange({ ...value, kind: "Happens", eventId: Number(e.target.value) })}
              />
              <datalist id="item-effect-event-ids">
                {eventIds.map((id) => (
                  <option key={id} value={id} />
                ))}
              </datalist>
            </label>
          )}

          <label className="form-field">
            <span>破損確率 % (breakProb)</span>
            <input
              type="number"
              min={0}
              max={100}
              className="text-input"
              value={Number(value.breakProb ?? 0)}
              onChange={(e) => onChange({ ...value, breakProb: Number(e.target.value) })}
            />
          </label>

          <label className="form-field">
            <span>破損時の処理 (whenBroken)</span>
            <select
              className="select-input"
              value={isChangeTo ? "ChangeTo" : "Lost"}
              onChange={(e) =>
                onChange({
                  ...value,
                  whenBroken:
                    e.target.value === "ChangeTo"
                      ? { itemId: refs.items[0]?.id ?? 1, identified: true }
                      : "Lost"
                })
              }
            >
              <option value="Lost">消滅 (Lost)</option>
              <option value="ChangeTo">別アイテムに変化 (ChangeTo)</option>
            </select>
          </label>
        </div>
      )}

      {value && brokenObj && (
        <div className="subrow" style={{ marginTop: 8 }}>
          <span className="muted-note">変化先アイテム:</span>
          <select
            className="select-input"
            style={{ flex: 1 }}
            value={brokenObj.itemId}
            onChange={(e) =>
              onChange({
                ...value,
                whenBroken: { ...brokenObj, itemId: Number(e.target.value) }
              })
            }
          >
            {refs.items.map((it) => (
              <option key={it.id} value={it.id}>
                #{it.id} {it.label}
              </option>
            ))}
          </select>
          <label className="chk-label">
            <input
              type="checkbox"
              checked={brokenObj.identified !== false}
              onChange={(e) =>
                onChange({
                  ...value,
                  whenBroken: { ...brokenObj, identified: e.target.checked }
                })
              }
            />
            <span>鑑定済</span>
          </label>
        </div>
      )}
    </div>
  );
};
