import React, { useEffect, useMemo, useState } from "react";
import type {
  DbCategory,
  DbCategoryData,
  PictureAssetEntry
} from "../types";
import { FormulaInput } from "./FormulaInput";
import { PicturePickerModal } from "./PicturePickerModal";

export interface DbReferenceBundle {
  enemies: Array<{ id: number; label: string }>;
  items: Array<{ id: number; label: string }>;
  spells: Array<{ id: number; label: string }>;
  jobs: Array<{ id: string; label: string }>;
  races: Array<{ id: string; label: string }>;
}

interface DatabaseEditorPaneProps {
  scenarioPath: string;
  category: DbCategory;
  data: DbCategoryData;
  refs: DbReferenceBundle;
  pictures: PictureAssetEntry[];
  busy: boolean;
  onDirtyChange: (dirty: boolean) => void;
  onSelectId?: (id: string) => void;
  onUpsert: (entity: Record<string, unknown>, summary?: string) => Promise<void>;
  onDelete: (id: number | string) => Promise<void>;
  onOpenRawJson: () => void;
  onRefreshAssets: () => Promise<void>;
}

const CATEGORY_TITLE: Record<DbCategory, string> = {
  enemies: "敵モンスター (enemies.json)",
  items: "アイテム・装備 (items.json)",
  spells: "呪文 (spells.json)",
  jobs: "職業 (jobs.json)",
  races: "種族 (races.json)"
};

const EQUIP_SLOTS = ["Weapon", "Armour", "Shield", "Helmet", "Gauntlet", "Accessory"];
const SPELL_TARGETS = [
  "OpponentSingle",
  "OpponentGroup",
  "OpponentAll",
  "AllyOwn",
  "AllySingle",
  "AllyGroup",
  "AllyAll",
  "Party"
];
const SPELL_ENABLE_IN = ["InBattle", "InCamp", "InCastle"];
const SPELL_EFFECT_KINDS = [
  "Damage",
  "Cure",
  "Resurrection",
  "ChangeParam",
  "AddStatusError",
  "AddLight",
  "CheckLocation",
  "MoveLocation",
  "IdentifyTrap",
  "Event"
];
const ITEM_ATTRS = ["Cursed", "CantDrop"];
const STAT_KEYS = ["str", "iq", "pie", "vit", "agi", "luk"] as const;

function getLang(obj: unknown, key: "jp" | "en"): string {
  if (!obj || typeof obj !== "object") return "";
  const rec = obj as Record<string, unknown>;
  return typeof rec[key] === "string" ? (rec[key] as string) : "";
}

function setLang(obj: unknown, key: "jp" | "en", val: string): Record<string, string> {
  const cur = obj && typeof obj === "object" ? (obj as Record<string, unknown>) : {};
  return {
    en: typeof cur.en === "string" ? cur.en : "",
    jp: typeof cur.jp === "string" ? cur.jp : "",
    [key]: val
  };
}

function getEntryDisplayName(cat: DbCategory, e: Record<string, unknown>): string {
  if (cat === "spells") {
    return typeof e.name === "string" ? e.name : "(unnamed)";
  }
  return getLang(e.name, "jp") || getLang(e.name, "en") || String(e.id ?? "");
}

function nextNumericId(entries: Record<string, unknown>[]): number {
  let maxId = 0;
  for (const e of entries) {
    const n = Number(e.id);
    if (Number.isInteger(n) && n > maxId) maxId = n;
  }
  return maxId + 1;
}

function createTemplate(cat: DbCategory, entries: Record<string, unknown>[]): Record<string, unknown> {
  if (cat === "enemies") {
    const id = nextNumericId(entries);
    return {
      id,
      name: { en: `New Enemy ${id}`, jp: `新規モンスター${id}` },
      nameUndetermined: { en: "MONSTER?", jp: "正体不明の怪物?" },
      pic: 1001,
      picUndetermined: 2129,
      lv: 1,
      hpFormula: "2d6+2",
      ac: 8,
      exp: 150,
      numOfOccurrences: "1d3",
      actions: [{ kind: "Fight", count: 1, damage: "1d6", target: "1d3" }],
      withBackProb: 0,
      backEnemyID: "0",
      dropGold: "3d10",
      dropItem: [],
      attrLabels: ["humanoid"],
      enableRun: true
    };
  }
  if (cat === "items") {
    const id = nextNumericId(entries);
    return {
      id,
      name: { en: `NEW ITEM ${id}`, jp: `新規アイテム${id}` },
      nameUndetermined: { en: "ITEM?", jp: "アイテム?" },
      itemType: "Equip",
      equip: { slot: "Weapon", damage: "1d6", targetF: ["L1", "L2"] },
      enableToEquip: "All",
      enableToUse: "All",
      attributes: [],
      valueInShop: 100,
      itemLv: 1,
      description: { en: "A newly forged item.", jp: "新しく作られたアイテム。" }
    };
  }
  if (cat === "spells") {
    const id = nextNumericId(entries);
    return {
      id,
      name: `spell_${id}`,
      kind: "M",
      lv: 1,
      attrLabels: ["mage"],
      target: "OpponentSingle",
      effect: { kind: "Damage", formula: "2d6" },
      enableIn: ["InBattle"],
      information: { en: "Deals magical damage.", jp: "魔法ダメージを与える。" }
    };
  }
  if (cat === "jobs") {
    const id = `CustomJob${entries.length + 1}`;
    return {
      id,
      name: { en: id, jp: `新規職業${entries.length + 1}` },
      alignments: ["G", "N", "E"],
      battleCommands: ["Fight", "Parry", "UseItem", "Run"],
      needParam: { str: 10 },
      fightTryCount: "min(lv/5+1,10)",
      fightHitBonus: "lv/3+1",
      baseAC: "10",
      lvupExps: [1000, 1500, 2200, 3300, 5000],
      hpFormula: "(lv)d8",
      mpMage: ["0", "0", "0", "0", "0", "0", "0"],
      mpPriest: ["0", "0", "0", "0", "0", "0", "0"],
      learningSpells: []
    };
  }
  const id = `CustomRace${entries.length + 1}`;
  return {
    id,
    name: { en: id, jp: `新規種族${entries.length + 1}` },
    initialParam: { str: 8, iq: 8, pie: 8, vit: 8, agi: 8, luk: 8 },
    maxParam: { str: 18, iq: 18, pie: 18, vit: 18, agi: 18, luk: 18 },
    initialBonus: "1d8+4"
  };
}

export const DatabaseEditorPane: React.FC<DatabaseEditorPaneProps> = ({
  scenarioPath,
  category,
  data,
  refs,
  pictures,
  busy,
  onDirtyChange,
  onSelectId,
  onUpsert,
  onDelete,
  onOpenRawJson,
  onRefreshAssets
}) => {
  const [search, setSearch] = useState("");
  const [selectedKey, setSelectedKey] = useState<string>("");
  const [draft, setDraft] = useState<Record<string, unknown> | null>(null);
  const [origJson, setOrigJson] = useState<string>("");
  const [showAdvancedJson, setShowAdvancedJson] = useState(false);
  const [advancedText, setAdvancedText] = useState("");
  const [advancedErr, setAdvancedErr] = useState<string | null>(null);
  const [pickerTarget, setPickerTarget] = useState<{
    field: "pic" | "picUndetermined" | "picture";
    defaultFilter: "enemy" | "undetermined" | "general" | "all";
  } | null>(null);

  const picUrlById = useMemo(() => {
    const map = new Map<number, string>();
    for (const p of pictures) {
      if (p.numericId !== null && p.effectiveUrl) map.set(p.numericId, p.effectiveUrl);
    }
    return map;
  }, [pictures]);

  // Select first item when switching category or when selected disappears
  useEffect(() => {
    const match = data.entries.find((e) => String(e.id) === selectedKey);
    const chosen = match || data.entries[0] || null;
    if (chosen) {
      const k = String(chosen.id);
      setSelectedKey(k);
      onSelectId?.(k);
      const clone = JSON.parse(JSON.stringify(chosen)) as Record<string, unknown>;
      const s = JSON.stringify(clone);
      setDraft(clone);
      setOrigJson(s);
      setAdvancedText(JSON.stringify(clone, null, 2));
      setAdvancedErr(null);
      onDirtyChange(false);
    } else {
      setSelectedKey("");
      setDraft(null);
      setOrigJson("");
      onDirtyChange(false);
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [category, data.revision]);

  const selectEntry = (e: Record<string, unknown>) => {
    const clone = JSON.parse(JSON.stringify(e)) as Record<string, unknown>;
    const s = JSON.stringify(clone);
    setSelectedKey(String(e.id));
    onSelectId?.(String(e.id));
    setDraft(clone);
    setOrigJson(s);
    setAdvancedText(JSON.stringify(clone, null, 2));
    setAdvancedErr(null);
    onDirtyChange(false);
  };

  const updateDraft = (updater: (cur: Record<string, unknown>) => Record<string, unknown>) => {
    setDraft((prev) => {
      if (!prev) return prev;
      const next = updater({ ...prev });
      const nextStr = JSON.stringify(next);
      onDirtyChange(nextStr !== origJson);
      setAdvancedText(JSON.stringify(next, null, 2));
      setAdvancedErr(null);
      return next;
    });
  };

  const filteredEntries = useMemo(() => {
    const q = search.trim().toLowerCase();
    if (!q) return data.entries;
    return data.entries.filter((e) => {
      const idStr = String(e.id ?? "").toLowerCase();
      const nm = getEntryDisplayName(category, e).toLowerCase();
      const en = getLang(e.name, "en").toLowerCase();
      return idStr.includes(q) || nm.includes(q) || en.includes(q);
    });
  }, [data.entries, search, category]);

  const dirty = draft !== null && JSON.stringify(draft) !== origJson;

  const handleCreateNew = () => {
    const tpl = createTemplate(category, data.entries);
    setSelectedKey(String(tpl.id));
    setDraft(tpl);
    setOrigJson("");
    setAdvancedText(JSON.stringify(tpl, null, 2));
    onDirtyChange(true);
  };

  const handleDuplicate = () => {
    if (!draft) return;
    const clone = JSON.parse(JSON.stringify(draft)) as Record<string, unknown>;
    if (category === "enemies" || category === "items" || category === "spells") {
      clone.id = nextNumericId(data.entries);
    } else {
      clone.id = `${String(clone.id)}_copy`;
    }
    setSelectedKey(String(clone.id));
    setDraft(clone);
    setOrigJson("");
    setAdvancedText(JSON.stringify(clone, null, 2));
    onDirtyChange(true);
  };

  const handleSave = async () => {
    if (!draft) return;
    await onUpsert(draft);
  };

  return (
    <div className="db-workspace">
      <div className="db-topbar">
        <div className="db-title-row">
          <strong>{CATEGORY_TITLE[category]}</strong>
          <span className="rev-pill">
            {data.count} 件 · rev:{data.revision.slice(0, 8)}
          </span>
          {dirty && <span className="dirty-pill">未保存</span>}
        </div>
        <div className="db-top-actions">
          <button type="button" className="mini-btn" onClick={onOpenRawJson}>
            ファイル全体 JSON
          </button>
          <button type="button" className="btn" onClick={handleCreateNew}>
            + 新規作成
          </button>
          <button type="button" className="btn" disabled={!draft} onClick={handleDuplicate}>
            複製
          </button>
          <button
            type="button"
            className="btn btn-primary"
            disabled={busy || !draft || !dirty || Boolean(advancedErr)}
            onClick={() => void handleSave()}
          >
            {busy ? "保存中..." : "この項目を保存"}
          </button>
        </div>
      </div>

      <div className="db-split">
        {/* Left List */}
        <div className="db-list-col">
          <input
            type="text"
            className="text-input db-search"
            placeholder="ID / 名前で検索..."
            value={search}
            onChange={(e) => setSearch(e.target.value)}
          />
          <div className="db-list">
            {filteredEntries.map((e) => {
              const k = String(e.id);
              const active = k === selectedKey;
              const picId = typeof e.pic === "number" ? e.pic : null;
              const thumb = picId !== null ? picUrlById.get(picId) : undefined;
              return (
                <button
                  key={k}
                  type="button"
                  className={`db-list-item ${active ? "active" : ""}`}
                  onClick={() => selectEntry(e)}
                >
                  {category === "enemies" && (
                    <div className="db-mini-thumb">
                      {thumb ? <img src={thumb} alt="" loading="lazy" /> : <span>#{picId ?? "-"}</span>}
                    </div>
                  )}
                  <div className="db-list-text">
                    <div className="db-list-name">
                      <span className="db-id-tag">#{k}</span> {getEntryDisplayName(category, e)}
                    </div>
                    <div className="db-list-sub">
                      {category === "enemies" && `LV${e.lv ?? 1} / AC${e.ac ?? 10} / EXP ${e.exp ?? 0}`}
                      {category === "items" &&
                        `${String(e.itemType || "Misc")} / ${String(e.valueInShop ?? 0)}G`}
                      {category === "spells" &&
                        `${e.kind === "P" ? "僧侶" : "魔術"} Lv${e.lv ?? 1} · ${String(e.target || "")}`}
                      {category === "jobs" && getLang(e.name, "en")}
                      {category === "races" && getLang(e.name, "en")}
                    </div>
                  </div>
                </button>
              );
            })}
          </div>
        </div>

        {/* Right Detail Form */}
        <div className="db-form-col">
          {!draft ? (
            <div className="muted-note" style={{ padding: 20 }}>
              左の一覧から項目を選択するか、「+ 新規作成」を押してください。
            </div>
          ) : (
            <div className="db-form">
              {category === "enemies" && (
                <EnemyForm
                  draft={draft}
                  refs={refs}
                  picUrlById={picUrlById}
                  onChange={updateDraft}
                  onOpenPicker={(field, defaultFilter) => setPickerTarget({ field, defaultFilter })}
                />
              )}
              {category === "items" && (
                <ItemForm
                  draft={draft}
                  refs={refs}
                  picUrlById={picUrlById}
                  onChange={updateDraft}
                  onOpenPicker={() => setPickerTarget({ field: "picture", defaultFilter: "general" })}
                />
              )}
              {category === "spells" && <SpellForm draft={draft} onChange={updateDraft} />}
              {category === "jobs" && <JobForm draft={draft} refs={refs} onChange={updateDraft} />}
              {category === "races" && <RaceForm draft={draft} onChange={updateDraft} />}

              {/* Lossless Advanced JSON Toggle + Delete */}
              <div className="db-footer-section">
                <div className="panel-header-row">
                  <button
                    type="button"
                    className="mini-btn"
                    onClick={() => setShowAdvancedJson((v) => !v)}
                  >
                    {showAdvancedJson ? "▾ 詳細 JSON を閉じる" : "▸ 詳細 JSON を直接編集 (耐性・特効等)"}
                  </button>
                  {origJson && (
                    <button
                      type="button"
                      className="btn btn-danger"
                      disabled={busy}
                      onClick={() => {
                        if (window.confirm(`ID #${String(draft.id)} を削除しますか？`)) {
                          void onDelete(draft.id as number | string);
                        }
                      }}
                    >
                      この項目を削除
                    </button>
                  )}
                </div>

                {showAdvancedJson && (
                  <div className="advanced-json-box">
                    {advancedErr && <div className="error-strip">{advancedErr}</div>}
                    <textarea
                      className="json-textarea advanced-textarea"
                      spellCheck={false}
                      value={advancedText}
                      onChange={(e) => {
                        setAdvancedText(e.target.value);
                        try {
                          const parsed = JSON.parse(e.target.value);
                          if (parsed && typeof parsed === "object" && !Array.isArray(parsed)) {
                            setDraft(parsed as Record<string, unknown>);
                            setAdvancedErr(null);
                            onDirtyChange(JSON.stringify(parsed) !== origJson);
                          } else {
                            setAdvancedErr("JSON オブジェクトである必要があります");
                          }
                        } catch (err) {
                          setAdvancedErr(err instanceof Error ? err.message : "Invalid JSON");
                        }
                      }}
                    />
                  </div>
                )}
              </div>
            </div>
          )}
        </div>
      </div>

      {pickerTarget && draft && (
        <PicturePickerModal
          scenarioPath={scenarioPath}
          pictures={pictures}
          currentId={
            typeof draft[pickerTarget.field] === "number"
              ? (draft[pickerTarget.field] as number)
              : null
          }
          defaultFilter={pickerTarget.defaultFilter}
          onSelect={(id) => updateDraft((c) => ({ ...c, [pickerTarget.field]: id }))}
          onAssetUploaded={onRefreshAssets}
          onClose={() => setPickerTarget(null)}
        />
      )}
    </div>
  );
};

/* ==================== Enemy Form ==================== */

const EnemyForm: React.FC<{
  draft: Record<string, unknown>;
  refs: DbReferenceBundle;
  picUrlById: Map<number, string>;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
  onOpenPicker: (field: "pic" | "picUndetermined", def: "enemy" | "undetermined") => void;
}> = ({ draft, refs, picUrlById, onChange, onOpenPicker }) => {
  const actions = Array.isArray(draft.actions) ? (draft.actions as Record<string, unknown>[]) : [];
  const drops = Array.isArray(draft.dropItem) ? (draft.dropItem as Record<string, unknown>[]) : [];
  const attrs = Array.isArray(draft.attrLabels) ? (draft.attrLabels as string[]) : [];
  const picId = typeof draft.pic === "number" ? draft.pic : 0;
  const unidId = typeof draft.picUndetermined === "number" ? draft.picUndetermined : 0;

  return (
    <div className="form-sections">
      <div className="form-card">
        <div className="panel-title">基本情報・グラフィック</div>
        <div className="form-grid-3">
          <label className="form-field">
            <span>敵 ID</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.id ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, id: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>名前 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "jp")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "jp", e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>Name (English)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "en")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "en", e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>不確定名 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.nameUndetermined, "jp")}
              onChange={(e) =>
                onChange((c) => ({
                  ...c,
                  nameUndetermined: setLang(c.nameUndetermined, "jp", e.target.value)
                }))
              }
            />
          </label>
          <label className="form-field">
            <span>Undetermined (EN)</span>
            <input
              className="text-input"
              value={getLang(draft.nameUndetermined, "en")}
              onChange={(e) =>
                onChange((c) => ({
                  ...c,
                  nameUndetermined: setLang(c.nameUndetermined, "en", e.target.value)
                }))
              }
            />
          </label>
          <label className="form-field">
            <span>属性タグ (カンマ区切り)</span>
            <input
              className="text-input"
              value={attrs.join(", ")}
              placeholder="undead, humanoid"
              onChange={(e) =>
                onChange((c) => ({
                  ...c,
                  attrLabels: e.target.value
                    .split(",")
                    .map((s) => s.trim())
                    .filter(Boolean)
                }))
              }
            />
          </label>
        </div>

        <div className="pic-pair-row">
          <div className="pic-picker-box">
            <div className="pic-preview-lg">
              {picUrlById.get(picId) ? <img src={picUrlById.get(picId)} alt="" /> : <span>#{picId}</span>}
            </div>
            <div className="pic-picker-meta">
              <span>確定画像 PictureID</span>
              <div className="inline-field">
                <input
                  type="number"
                  className="num-input"
                  style={{ width: 80 }}
                  value={picId}
                  onChange={(e) => onChange((c) => ({ ...c, pic: Number(e.target.value) }))}
                />
                <button type="button" className="mini-btn" onClick={() => onOpenPicker("pic", "enemy")}>
                  画像を選ぶ
                </button>
              </div>
            </div>
          </div>

          <div className="pic-picker-box">
            <div className="pic-preview-lg">
              {picUrlById.get(unidId) ? <img src={picUrlById.get(unidId)} alt="" /> : <span>#{unidId}</span>}
            </div>
            <div className="pic-picker-meta">
              <span>不確定シルエット ID</span>
              <div className="inline-field">
                <input
                  type="number"
                  className="num-input"
                  style={{ width: 80 }}
                  value={unidId}
                  onChange={(e) => onChange((c) => ({ ...c, picUndetermined: Number(e.target.value) }))}
                />
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() => onOpenPicker("picUndetermined", "undetermined")}
                >
                  シルエットを選ぶ
                </button>
              </div>
            </div>
          </div>
        </div>
      </div>

      <div className="form-card">
        <div className="panel-title">戦闘ステータス・出現・報酬</div>
        <div className="form-grid-4">
          <label className="form-field">
            <span>レベル (LV)</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.lv ?? 1)}
              onChange={(e) => onChange((c) => ({ ...c, lv: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>アーマークラス (AC)</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.ac ?? 10)}
              onChange={(e) => onChange((c) => ({ ...c, ac: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>経験値 (EXP)</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.exp ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, exp: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>毎ターン回復 (healPerTurn)</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.healPerTurn ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, healPerTurn: Number(e.target.value) }))}
            />
          </label>
        </div>

        <div className="form-grid-3" style={{ marginTop: 10 }}>
          <div className="form-field">
            <span>HP 計算式 (hpFormula)</span>
            <FormulaInput
              scope="none"
              value={String(draft.hpFormula ?? "1d6")}
              onChange={(v) => onChange((c) => ({ ...c, hpFormula: v }))}
            />
          </div>
          <div className="form-field">
            <span>出現数 (numOfOccurrences)</span>
            <FormulaInput
              scope="none"
              value={String(draft.numOfOccurrences ?? "1d3")}
              onChange={(v) => onChange((c) => ({ ...c, numOfOccurrences: v }))}
            />
          </div>
          <div className="form-field">
            <span>ドロップゴールド (dropGold)</span>
            <FormulaInput
              scope="none"
              value={String(draft.dropGold ?? "1d10")}
              onChange={(v) => onChange((c) => ({ ...c, dropGold: v }))}
            />
          </div>
        </div>

        <div className="form-grid-3" style={{ marginTop: 10 }}>
          <label className="form-field">
            <span>後続グループ確率 (%)</span>
            <input
              type="number"
              min={0}
              max={100}
              className="text-input"
              value={Number(draft.withBackProb ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, withBackProb: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>後続の敵 ID (backEnemyID)</span>
            <select
              className="select-input"
              value={String(draft.backEnemyID ?? "0")}
              onChange={(e) => onChange((c) => ({ ...c, backEnemyID: e.target.value }))}
            >
              <option value="0">なし (0)</option>
              {refs.enemies.map((en) => (
                <option key={en.id} value={String(en.id)}>
                  #{en.id} {en.label}
                </option>
              ))}
            </select>
          </label>
          <label className="form-field">
            <span>友好確率 (%) / 逃走可</span>
            <div className="inline-field">
              <input
                type="number"
                min={0}
                max={100}
                className="num-input"
                value={Number(draft.friendlyProb ?? 0)}
                onChange={(e) => onChange((c) => ({ ...c, friendlyProb: Number(e.target.value) }))}
              />
              <label className="chk-label">
                <input
                  type="checkbox"
                  checked={draft.enableRun !== false}
                  onChange={(e) => onChange((c) => ({ ...c, enableRun: e.target.checked }))}
                />
                <span>逃走可能</span>
              </label>
            </div>
          </label>
        </div>
      </div>

      {/* Actions Editor */}
      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">行動パターン ({actions.length})</div>
          <button
            type="button"
            className="mini-btn"
            onClick={() =>
              onChange((c) => ({
                ...c,
                actions: [...actions, { kind: "Fight", count: 1, damage: "1d6", target: "1d3" }]
              }))
            }
          >
            + 行動を追加
          </button>
        </div>

        <div className="sublist">
          {actions.map((act, idx) => {
            const kind = String(act.kind || "Fight");
            const updateAct = (patch: Record<string, unknown>) => {
              const next = actions.map((a, i) => (i === idx ? { ...a, ...patch } : a));
              onChange((c) => ({ ...c, actions: next }));
            };
            const setKind = (nextKind: string) => {
              let base: Record<string, unknown> = { kind: nextKind };
              if (nextKind === "Fight") base = { kind: "Fight", count: 1, damage: "1d6", target: "1d3" };
              else if (nextKind === "Spelling")
                base = { kind: "Spelling", spellId: String(refs.spells[0]?.id ?? 11) };
              else if (nextKind === "Breath") base = { kind: "Breath", damage: "2d6", labels: ["fire"] };
              else if (nextKind === "CallBackup") base = { kind: "CallBackup", prob: "50" };
              const next = actions.map((a, i) => (i === idx ? base : a));
              onChange((c) => ({ ...c, actions: next }));
            };
            return (
              <div key={idx} className="subrow">
                <select className="select-input" value={kind} onChange={(e) => setKind(e.target.value)}>
                  <option value="Fight">直接攻撃 (Fight)</option>
                  <option value="Spelling">呪文 (Spelling)</option>
                  <option value="Breath">ブレス (Breath)</option>
                  <option value="CallBackup">仲間を呼ぶ (CallBackup)</option>
                  <option value="Run">逃走 (Run)</option>
                </select>

                {kind === "Fight" && (
                  <>
                    <label className="inline-field">
                      <span>回数</span>
                      <input
                        type="number"
                        min={1}
                        className="num-input"
                        value={Number(act.count ?? 1)}
                        onChange={(e) => updateAct({ count: Number(e.target.value) })}
                      />
                    </label>
                    <div style={{ flex: 1 }}>
                      <FormulaInput
                        compact
                        scope="actor_vs_target"
                        value={String(act.damage ?? "1d6")}
                        placeholder="ダメージ式"
                        onChange={(v) => updateAct({ damage: v })}
                      />
                    </div>
                    <input
                      className="text-input"
                      style={{ width: 76 }}
                      title="ターゲット列式 (例: 1d3)"
                      value={String(act.target ?? "1d3")}
                      onChange={(e) => updateAct({ target: e.target.value })}
                    />
                  </>
                )}

                {kind === "Spelling" && (
                  <select
                    className="select-input"
                    style={{ flex: 1 }}
                    value={String(act.spellId ?? "")}
                    onChange={(e) => updateAct({ spellId: e.target.value })}
                  >
                    {refs.spells.map((sp) => (
                      <option key={sp.id} value={String(sp.id)}>
                        #{sp.id} {sp.label}
                      </option>
                    ))}
                  </select>
                )}

                {kind === "Breath" && (
                  <>
                    <div style={{ flex: 1 }}>
                      <FormulaInput
                        compact
                        scope="actor_vs_target"
                        value={String(act.damage ?? "2d6")}
                        onChange={(v) => updateAct({ damage: v })}
                      />
                    </div>
                    <input
                      className="text-input"
                      style={{ width: 110 }}
                      title="ブレス属性ラベル (カンマ区切り、例: fire)"
                      placeholder="属性 (fire)"
                      value={
                        Array.isArray(act.labels)
                          ? (act.labels as string[]).join(", ")
                          : typeof act.attr === "string"
                            ? act.attr
                            : "fire"
                      }
                      onChange={(e) => {
                        const labels = e.target.value
                          .split(",")
                          .map((s) => s.trim())
                          .filter(Boolean);
                        const next = actions.map((a, i) => {
                          if (i !== idx) return a;
                          const copy: Record<string, unknown> = { ...a, labels };
                          delete copy.attr;
                          return copy;
                        });
                        onChange((c) => ({ ...c, actions: next }));
                      }}
                    />
                  </>
                )}

                {kind === "CallBackup" && (
                  <input
                    className="text-input"
                    style={{ flex: 1 }}
                    placeholder="成功確率式 (例: 50)"
                    value={String(act.prob ?? "50")}
                    onChange={(e) => updateAct({ prob: e.target.value })}
                  />
                )}

                <button
                  type="button"
                  className="mini-btn"
                  onClick={() => onChange((c) => ({ ...c, actions: actions.filter((_, i) => i !== idx) }))}
                >
                  ✕
                </button>
              </div>
            );
          })}
        </div>
      </div>

      {/* Drop Items Editor */}
      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">ドロップアイテム ({drops.length})</div>
          <button
            type="button"
            className="mini-btn"
            onClick={() =>
              onChange((c) => ({
                ...c,
                dropItem: [...drops, { prob: 10, itemId: String(refs.items[0]?.id ?? 1) }]
              }))
            }
          >
            + ドロップ追加
          </button>
        </div>
        <div className="sublist">
          {drops.map((d, idx) => (
            <div key={idx} className="subrow">
              <label className="inline-field">
                <span>確率 %</span>
                <input
                  type="number"
                  min={0}
                  max={100}
                  className="num-input"
                  value={Number(d.prob ?? 10)}
                  onChange={(e) => {
                    const next = drops.map((x, i) => (i === idx ? { ...x, prob: Number(e.target.value) } : x));
                    onChange((c) => ({ ...c, dropItem: next }));
                  }}
                />
              </label>
              <select
                className="select-input"
                style={{ flex: 1 }}
                value={String(d.itemId ?? "")}
                onChange={(e) => {
                  const next = drops.map((x, i) => (i === idx ? { ...x, itemId: e.target.value } : x));
                  onChange((c) => ({ ...c, dropItem: next }));
                }}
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
                onClick={() => onChange((c) => ({ ...c, dropItem: drops.filter((_, i) => i !== idx) }))}
              >
                ✕
              </button>
            </div>
          ))}
        </div>
      </div>
    </div>
  );
};

/* ==================== Item Form ==================== */

const ItemForm: React.FC<{
  draft: Record<string, unknown>;
  refs: DbReferenceBundle;
  picUrlById: Map<number, string>;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
  onOpenPicker: () => void;
}> = ({ draft, refs, picUrlById, onChange, onOpenPicker }) => {
  const isEquip = draft.itemType === "Equip";
  const equip = (draft.equip && typeof draft.equip === "object"
    ? draft.equip
    : {}) as Record<string, unknown>;
  const usingEffect =
    draft.usingEffect && typeof draft.usingEffect === "object"
      ? (draft.usingEffect as Record<string, unknown>)
      : null;
  const attrs = Array.isArray(draft.attributes) ? (draft.attributes as string[]) : [];
  const picId = typeof draft.picture === "number" ? draft.picture : null;

  const toggleJobList = (field: "enableToEquip" | "enableToUse", jobId: string) => {
    const cur = draft[field];
    const allIds = refs.jobs.map((j) => j.id);
    const list = Array.isArray(cur) ? (cur as string[]) : allIds;
    const next = list.includes(jobId) ? list.filter((x) => x !== jobId) : [...list, jobId];
    onChange((c) => ({ ...c, [field]: next.length === allIds.length ? "All" : next }));
  };

  return (
    <div className="form-sections">
      <div className="form-card">
        <div className="panel-title">アイテム基本情報</div>
        <div className="form-grid-3">
          <label className="form-field">
            <span>アイテム ID</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.id ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, id: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>名前 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "jp")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "jp", e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>Name (English)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "en")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "en", e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>不確定名 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.nameUndetermined, "jp")}
              onChange={(e) =>
                onChange((c) => ({
                  ...c,
                  nameUndetermined: setLang(c.nameUndetermined, "jp", e.target.value)
                }))
              }
            />
          </label>
          <label className="form-field">
            <span>価格 (valueInShop)</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.valueInShop ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, valueInShop: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>アイテムレベル (itemLv)</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.itemLv ?? 1)}
              onChange={(e) => onChange((c) => ({ ...c, itemLv: Number(e.target.value) }))}
            />
          </label>
        </div>

        <div className="form-grid-2" style={{ marginTop: 10 }}>
          <label className="form-field">
            <span>説明 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.description, "jp")}
              onChange={(e) =>
                onChange((c) => ({ ...c, description: setLang(c.description, "jp", e.target.value) }))
              }
            />
          </label>
          <label className="form-field">
            <span>Description (English)</span>
            <input
              className="text-input"
              value={getLang(draft.description, "en")}
              onChange={(e) =>
                onChange((c) => ({ ...c, description: setLang(c.description, "en", e.target.value) }))
              }
            />
          </label>
        </div>

        <div className="form-grid-3" style={{ marginTop: 10 }}>
          <label className="form-field">
            <span>種別 (itemType)</span>
            <select
              className="select-input"
              value={String(draft.itemType ?? "Misc")}
              onChange={(e) => {
                const nextType = e.target.value;
                onChange((c) =>
                  nextType === "Equip"
                    ? { ...c, itemType: "Equip", equip: c.equip || { slot: "Weapon", damage: "1d6" } }
                    : { ...c, itemType: "Misc" }
                );
              }}
            >
              <option value="Equip">装備品 (Equip)</option>
              <option value="Misc">道具・その他 (Misc)</option>
            </select>
          </label>

          <div className="form-field">
            <span>属性フラグ</span>
            <div className="flag-chips">
              {ITEM_ATTRS.map((a) => (
                <label key={a} className="chk-label">
                  <input
                    type="checkbox"
                    checked={attrs.includes(a)}
                    onChange={(e) =>
                      onChange((c) => ({
                        ...c,
                        attributes: e.target.checked ? [...attrs, a] : attrs.filter((x) => x !== a)
                      }))
                    }
                  />
                  <span>{a}</span>
                </label>
              ))}
            </div>
          </div>

          <div className="form-field">
            <span>画像 PictureID (任意)</span>
            <div className="inline-field">
              {picId !== null && picUrlById.get(picId) && (
                <img src={picUrlById.get(picId)} alt="" style={{ width: 28, height: 28, objectFit: "contain" }} />
              )}
              <input
                type="number"
                className="num-input"
                style={{ width: 76 }}
                value={picId ?? ""}
                placeholder="なし"
                onChange={(e) =>
                  onChange((c) => ({ ...c, picture: e.target.value === "" ? null : Number(e.target.value) }))
                }
              />
              <button type="button" className="mini-btn" onClick={onOpenPicker}>
                選択
              </button>
            </div>
          </div>
        </div>
      </div>

      {isEquip && (
        <div className="form-card">
          <div className="panel-title">装備パラメータ</div>
          <div className="form-grid-3">
            <label className="form-field">
              <span>装備部位 (slot)</span>
              <select
                className="select-input"
                value={String(equip.slot ?? "Weapon")}
                onChange={(e) => onChange((c) => ({ ...c, equip: { ...equip, slot: e.target.value } }))}
              >
                {EQUIP_SLOTS.map((s) => (
                  <option key={s} value={s}>
                    {s}
                  </option>
                ))}
              </select>
            </label>
            <div className="form-field">
              <span>攻撃ダメージ式 (damage)</span>
              <FormulaInput
                scope="actor_vs_target"
                value={String(equip.damage ?? "")}
                placeholder="武器の場合: 1d8+1"
                onChange={(v) =>
                  onChange((c) => {
                    const next = { ...equip };
                    if (v.trim()) next.damage = v;
                    else delete next.damage;
                    return { ...c, equip: next };
                  })
                }
              />
            </div>
            <label className="form-field">
              <span>AC 補正 (例: -2)</span>
              <input
                className="text-input mono-input"
                value={String(equip.ac ?? "")}
                placeholder="-2"
                onChange={(e) =>
                  onChange((c) => {
                    const next = { ...equip };
                    if (e.target.value.trim()) next.ac = e.target.value;
                    else delete next.ac;
                    return { ...c, equip: next };
                  })
                }
              />
            </label>
          </div>

          <div className="form-field" style={{ marginTop: 10 }}>
            <span>装備可能職業 (enableToEquip)</span>
            <div className="flag-chips">
              <button
                type="button"
                className={`chip-btn ${draft.enableToEquip === "All" || !draft.enableToEquip ? "chip-on" : ""}`}
                onClick={() => onChange((c) => ({ ...c, enableToEquip: "All" }))}
              >
                全職業 (All)
              </button>
              {refs.jobs.map((j) => {
                const enabled =
                  draft.enableToEquip === "All" ||
                  !draft.enableToEquip ||
                  (Array.isArray(draft.enableToEquip) && (draft.enableToEquip as string[]).includes(j.id));
                return (
                  <button
                    key={j.id}
                    type="button"
                    className={`chip-btn ${enabled ? "chip-on" : ""}`}
                    onClick={() => toggleJobList("enableToEquip", j.id)}
                  >
                    {j.label}
                  </button>
                );
              })}
            </div>
          </div>
        </div>
      )}

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">使用効果 (usingEffect)</div>
          <label className="chk-label">
            <input
              type="checkbox"
              checked={Boolean(usingEffect)}
              onChange={(e) =>
                onChange((c) => {
                  const next = { ...c };
                  if (e.target.checked) {
                    next.usingEffect = {
                      kind: "EqSpell",
                      spellId: refs.spells[0]?.id ?? 112,
                      breakProb: 100,
                      whenBroken: "Lost"
                    };
                  } else {
                    delete next.usingEffect;
                  }
                  return next;
                })
              }
            />
            <span>使用効果あり</span>
          </label>
        </div>

        {usingEffect && (
          <div className="form-grid-3">
            <label className="form-field">
              <span>発動呪文 (spellId)</span>
              <select
                className="select-input"
                value={Number(usingEffect.spellId ?? 0)}
                onChange={(e) =>
                  onChange((c) => ({
                    ...c,
                    usingEffect: { ...usingEffect, kind: "EqSpell", spellId: Number(e.target.value) }
                  }))
                }
              >
                {refs.spells.map((sp) => (
                  <option key={sp.id} value={sp.id}>
                    #{sp.id} {sp.label}
                  </option>
                ))}
              </select>
            </label>
            <label className="form-field">
              <span>破損確率 % (breakProb)</span>
              <input
                type="number"
                min={0}
                max={100}
                className="text-input"
                value={Number(usingEffect.breakProb ?? 100)}
                onChange={(e) =>
                  onChange((c) => ({
                    ...c,
                    usingEffect: { ...usingEffect, breakProb: Number(e.target.value) }
                  }))
                }
              />
            </label>
            <label className="form-field">
              <span>破損時 (whenBroken)</span>
              <select
                className="select-input"
                value={String(usingEffect.whenBroken ?? "Lost")}
                onChange={(e) =>
                  onChange((c) => ({
                    ...c,
                    usingEffect: { ...usingEffect, whenBroken: e.target.value }
                  }))
                }
              >
                <option value="Lost">消滅 (Lost)</option>
                <option value="Broken">壊れたアイテム化 (Broken)</option>
                <option value="Keep">そのまま (Keep)</option>
              </select>
            </label>
          </div>
        )}
      </div>
    </div>
  );
};

/* ==================== Spell Form ==================== */

const SpellForm: React.FC<{
  draft: Record<string, unknown>;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
}> = ({ draft, onChange }) => {
  const enableIn = Array.isArray(draft.enableIn) ? (draft.enableIn as string[]) : [];
  const attrs = Array.isArray(draft.attrLabels) ? (draft.attrLabels as string[]) : [];
  const effect = (draft.effect && typeof draft.effect === "object"
    ? draft.effect
    : { kind: "Damage", formula: "1d8" }) as Record<string, unknown>;

  return (
    <div className="form-sections">
      <div className="form-card">
        <div className="panel-title">呪文基本情報</div>
        <div className="form-grid-4">
          <label className="form-field">
            <span>呪文 ID</span>
            <input
              type="number"
              className="text-input"
              value={Number(draft.id ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, id: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>詠唱名 (name)</span>
            <input
              className="text-input mono-input"
              value={String(draft.name ?? "")}
              onChange={(e) => onChange((c) => ({ ...c, name: e.target.value }))}
            />
          </label>
          <label className="form-field">
            <span>系統 (kind)</span>
            <select
              className="select-input"
              value={String(draft.kind ?? "M")}
              onChange={(e) => onChange((c) => ({ ...c, kind: e.target.value }))}
            >
              <option value="M">魔術師 (M)</option>
              <option value="P">僧侶 (P)</option>
            </select>
          </label>
          <label className="form-field">
            <span>呪文レベル (1..7)</span>
            <input
              type="number"
              min={1}
              max={7}
              className="text-input"
              value={Number(draft.lv ?? 1)}
              onChange={(e) => onChange((c) => ({ ...c, lv: Number(e.target.value) }))}
            />
          </label>
        </div>

        <div className="form-grid-3" style={{ marginTop: 10 }}>
          <label className="form-field">
            <span>対象 (target)</span>
            <select
              className="select-input"
              value={String(draft.target ?? "OpponentSingle")}
              onChange={(e) => onChange((c) => ({ ...c, target: e.target.value }))}
            >
              {SPELL_TARGETS.map((t) => (
                <option key={t} value={t}>
                  {t}
                </option>
              ))}
            </select>
          </label>

          <div className="form-field">
            <span>使用可能シーン (enableIn)</span>
            <div className="flag-chips">
              {SPELL_ENABLE_IN.map((sc) => (
                <label key={sc} className="chk-label">
                  <input
                    type="checkbox"
                    checked={enableIn.includes(sc)}
                    onChange={(e) =>
                      onChange((c) => ({
                        ...c,
                        enableIn: e.target.checked
                          ? [...enableIn, sc]
                          : enableIn.filter((x) => x !== sc)
                      }))
                    }
                  />
                  <span>{sc}</span>
                </label>
              ))}
            </div>
          </div>

          <label className="form-field">
            <span>属性タグ (attrLabels)</span>
            <input
              className="text-input"
              value={attrs.join(", ")}
              onChange={(e) =>
                onChange((c) => ({
                  ...c,
                  attrLabels: e.target.value
                    .split(",")
                    .map((s) => s.trim())
                    .filter(Boolean)
                }))
              }
            />
          </label>
        </div>

        <div className="form-grid-2" style={{ marginTop: 10 }}>
          <label className="form-field">
            <span>説明 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.information, "jp")}
              onChange={(e) =>
                onChange((c) => ({ ...c, information: setLang(c.information, "jp", e.target.value) }))
              }
            />
          </label>
          <label className="form-field">
            <span>Information (English)</span>
            <input
              className="text-input"
              value={getLang(draft.information, "en")}
              onChange={(e) =>
                onChange((c) => ({ ...c, information: setLang(c.information, "en", e.target.value) }))
              }
            />
          </label>
        </div>
      </div>

      <div className="form-card">
        <div className="panel-title">効果定義 (effect)</div>
        <div className="form-grid-2">
          <label className="form-field">
            <span>効果種別 (effect.kind)</span>
            <select
              className="select-input"
              value={String(effect.kind ?? "Damage")}
              onChange={(e) => onChange((c) => ({ ...c, effect: { ...effect, kind: e.target.value } }))}
            >
              {SPELL_EFFECT_KINDS.map((k) => (
                <option key={k} value={k}>
                  {k}
                </option>
              ))}
            </select>
          </label>

          {(effect.kind === "Damage" || effect.kind === "Cure" || typeof effect.formula === "string") && (
            <div className="form-field">
              <span>効果計算式 (effect.formula)</span>
              <FormulaInput
                scope="actor_vs_target"
                value={String(effect.formula ?? "1d8")}
                onChange={(v) => onChange((c) => ({ ...c, effect: { ...effect, formula: v } }))}
              />
            </div>
          )}
        </div>
      </div>
    </div>
  );
};

/* ==================== Job Form ==================== */

const JobForm: React.FC<{
  draft: Record<string, unknown>;
  refs: DbReferenceBundle;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
}> = ({ draft, refs, onChange }) => {
  const aligns = Array.isArray(draft.alignments) ? (draft.alignments as string[]) : [];
  const needParam = (draft.needParam && typeof draft.needParam === "object"
    ? draft.needParam
    : {}) as Record<string, number>;
  const lvupExps = Array.isArray(draft.lvupExps) ? (draft.lvupExps as number[]) : [];
  const learning = Array.isArray(draft.learningSpells)
    ? (draft.learningSpells as Array<{ formula: string; spells: number[] }>)
    : [];

  return (
    <div className="form-sections">
      <div className="form-card">
        <div className="panel-title">職業基本設定</div>
        <div className="form-grid-3">
          <label className="form-field">
            <span>職業 ID</span>
            <input
              className="text-input mono-input"
              value={String(draft.id ?? "")}
              onChange={(e) => onChange((c) => ({ ...c, id: e.target.value }))}
            />
          </label>
          <label className="form-field">
            <span>名前 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "jp")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "jp", e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>Name (English)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "en")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "en", e.target.value) }))}
            />
          </label>
        </div>

        <div className="form-field" style={{ marginTop: 10 }}>
          <span>許容アライメント</span>
          <div className="flag-chips">
            {(["G", "N", "E"] as const).map((al) => (
              <label key={al} className="chk-label">
                <input
                  type="checkbox"
                  checked={aligns.includes(al)}
                  onChange={(e) =>
                    onChange((c) => ({
                      ...c,
                      alignments: e.target.checked ? [...aligns, al] : aligns.filter((x) => x !== al)
                    }))
                  }
                />
                <span>{al === "G" ? "善 (G)" : al === "N" ? "中立 (N)" : "悪 (E)"}</span>
              </label>
            ))}
          </div>
        </div>

        <div className="form-field" style={{ marginTop: 10 }}>
          <span>転職必要ステータス (needParam)</span>
          <div className="stat-grid-6">
            {STAT_KEYS.map((sk) => (
              <label key={sk} className="form-field">
                <span>{sk.toUpperCase()}</span>
                <input
                  type="number"
                  min={0}
                  max={25}
                  className="text-input"
                  value={needParam[sk] ?? 0}
                  onChange={(e) => {
                    const v = Number(e.target.value);
                    const next = { ...needParam };
                    if (v > 0) next[sk] = v;
                    else delete next[sk];
                    onChange((c) => ({ ...c, needParam: next }));
                  }}
                />
              </label>
            ))}
          </div>
        </div>
      </div>

      <div className="form-card">
        <div className="panel-title">成長・戦闘計算式</div>
        <div className="form-grid-2">
          <div className="form-field">
            <span>HP 成長式 (hpFormula)</span>
            <FormulaInput
              scope="character"
              value={String(draft.hpFormula ?? "(lv)d8")}
              onChange={(v) => onChange((c) => ({ ...c, hpFormula: v }))}
            />
          </div>
          <div className="form-field">
            <span>攻撃回数式 (fightTryCount)</span>
            <FormulaInput
              scope="character"
              value={String(draft.fightTryCount ?? "1")}
              onChange={(v) => onChange((c) => ({ ...c, fightTryCount: v }))}
            />
          </div>
          <div className="form-field">
            <span>命中補正 (fightHitBonus)</span>
            <FormulaInput
              scope="character"
              value={String(draft.fightHitBonus ?? "lv/3")}
              onChange={(v) => onChange((c) => ({ ...c, fightHitBonus: v }))}
            />
          </div>
          <div className="form-field">
            <span>基本 AC (baseAC)</span>
            <FormulaInput
              scope="character_base"
              value={String(draft.baseAC ?? "10")}
              onChange={(v) => onChange((c) => ({ ...c, baseAC: v }))}
            />
          </div>
        </div>

        <label className="form-field" style={{ marginTop: 10 }}>
          <span>レベルアップ経験値テーブル (lvupExps, カンマ区切り)</span>
          <input
            className="text-input mono-input"
            value={lvupExps.join(", ")}
            onChange={(e) => {
              const nums = e.target.value
                .split(",")
                .map((s) => Number(s.trim()))
                .filter((n) => Number.isFinite(n) && n > 0);
              onChange((c) => ({ ...c, lvupExps: nums }));
            }}
          />
        </label>
      </div>

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">習得呪文グループ ({learning.length})</div>
          <button
            type="button"
            className="mini-btn"
            onClick={() =>
              onChange((c) => ({
                ...c,
                learningSpells: [...learning, { formula: "max(1,lv*2-4)", spells: [] }]
              }))
            }
          >
            + グループ追加
          </button>
        </div>
        <div className="sublist">
          {learning.map((grp, idx) => (
            <div key={idx} className="subcard">
              <div className="subrow">
                <input
                  className="text-input mono-input"
                  style={{ flex: 1 }}
                  value={grp.formula}
                  onChange={(e) => {
                    const next = learning.map((g, i) => (i === idx ? { ...g, formula: e.target.value } : g));
                    onChange((c) => ({ ...c, learningSpells: next }));
                  }}
                />
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() =>
                    onChange((c) => ({ ...c, learningSpells: learning.filter((_, i) => i !== idx) }))
                  }
                >
                  ✕
                </button>
              </div>
              <div className="flag-chips" style={{ marginTop: 6 }}>
                {refs.spells.map((sp) => {
                  const has = grp.spells.includes(sp.id);
                  return (
                    <button
                      key={sp.id}
                      type="button"
                      className={`chip-btn ${has ? "chip-on" : ""}`}
                      onClick={() => {
                        const nextSp = has ? grp.spells.filter((x) => x !== sp.id) : [...grp.spells, sp.id];
                        const next = learning.map((g, i) => (i === idx ? { ...g, spells: nextSp } : g));
                        onChange((c) => ({ ...c, learningSpells: next }));
                      }}
                    >
                      #{sp.id} {sp.label}
                    </button>
                  );
                })}
              </div>
            </div>
          ))}
        </div>
      </div>
    </div>
  );
};

/* ==================== Race Form ==================== */

const RaceForm: React.FC<{
  draft: Record<string, unknown>;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
}> = ({ draft, onChange }) => {
  const initP = (draft.initialParam && typeof draft.initialParam === "object"
    ? draft.initialParam
    : {}) as Record<string, number>;
  const maxP = (draft.maxParam && typeof draft.maxParam === "object"
    ? draft.maxParam
    : {}) as Record<string, number>;

  return (
    <div className="form-sections">
      <div className="form-card">
        <div className="panel-title">種族基本情報</div>
        <div className="form-grid-3">
          <label className="form-field">
            <span>種族 ID</span>
            <input
              className="text-input mono-input"
              value={String(draft.id ?? "")}
              onChange={(e) => onChange((c) => ({ ...c, id: e.target.value }))}
            />
          </label>
          <label className="form-field">
            <span>名前 (日本語)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "jp")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "jp", e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>Name (English)</span>
            <input
              className="text-input"
              value={getLang(draft.name, "en")}
              onChange={(e) => onChange((c) => ({ ...c, name: setLang(c.name, "en", e.target.value) }))}
            />
          </label>
        </div>

        <div className="form-field" style={{ marginTop: 10 }}>
          <span>初期パラメータ (initialParam)</span>
          <div className="stat-grid-6">
            {STAT_KEYS.map((sk) => (
              <label key={sk} className="form-field">
                <span>{sk.toUpperCase()}</span>
                <input
                  type="number"
                  className="text-input"
                  value={initP[sk] ?? 8}
                  onChange={(e) =>
                    onChange((c) => ({ ...c, initialParam: { ...initP, [sk]: Number(e.target.value) } }))
                  }
                />
              </label>
            ))}
          </div>
        </div>

        <div className="form-field" style={{ marginTop: 10 }}>
          <span>最大パラメータ (maxParam)</span>
          <div className="stat-grid-6">
            {STAT_KEYS.map((sk) => (
              <label key={sk} className="form-field">
                <span>{sk.toUpperCase()}</span>
                <input
                  type="number"
                  className="text-input"
                  value={maxP[sk] ?? 18}
                  onChange={(e) =>
                    onChange((c) => ({ ...c, maxParam: { ...maxP, [sk]: Number(e.target.value) } }))
                  }
                />
              </label>
            ))}
          </div>
        </div>

        <div className="form-field" style={{ marginTop: 10 }}>
          <span>初期ボーナスポイント式 (initialBonus)</span>
          <FormulaInput
            scope="none"
            value={String(draft.initialBonus ?? "1d8+4")}
            onChange={(v) => onChange((c) => ({ ...c, initialBonus: v }))}
          />
        </div>
      </div>
    </div>
  );
};
