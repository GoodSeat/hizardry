import React, { useEffect, useMemo, useState } from "react";
import type {
  DbCategory,
  DbCategoryData,
  PictureAssetEntry
} from "../types";
import {
  AddStatusErrorListEditor,
  ItemUseEffectEditor,
  ResistErrorListEditor,
  SIMPLE_STATUSES,
  StatusErrorSelector,
  VsEffectListEditor,
  WeaponDetailEditor,
  type AddStatusErrorEntry
} from "./DbSubEditors";
import { FormulaInput } from "./FormulaInput";
import { PictureAaViewer, PictureInspectModal } from "./PictureAaViewer";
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
  eventIds?: number[];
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
  eventIds = [],
  busy,
  onDirtyChange,
  onSelectId,
  onUpsert,
  onDelete,
  onOpenRawJson,
  onRefreshAssets
}) => {
  const [search, setSearch] = useState("");
  // Category-specific sidebar filters
  const [itemTypeFilter, setItemTypeFilter] = useState<string>("all");
  const [itemJobFilter, setItemJobFilter] = useState<string>("all");
  const [itemTraitFilter, setItemTraitFilter] = useState<string>("all");
  const [itemSort, setItemSort] = useState<string>("id");
  const [spellKindFilter, setSpellKindFilter] = useState<string>("all");
  const [spellLvFilter, setSpellLvFilter] = useState<string>("all");
  const [spellEffectFilter, setSpellEffectFilter] = useState<string>("all");
  const [spellSceneFilter, setSpellSceneFilter] = useState<string>("all");
  const [enemyLabelFilter, setEnemyLabelFilter] = useState<string>("all");
  const [enemyTraitFilter, setEnemyTraitFilter] = useState<string>("all");
  const [enemyLvFilter, setEnemyLvFilter] = useState<string>("all");
  const [enemySort, setEnemySort] = useState<string>("id");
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

  // Reset filters when switching category
  useEffect(() => {
    setSearch("");
    setItemTypeFilter("all");
    setItemJobFilter("all");
    setItemTraitFilter("all");
    setItemSort("id");
    setSpellKindFilter("all");
    setSpellLvFilter("all");
    setSpellEffectFilter("all");
    setSpellSceneFilter("all");
    setEnemyLabelFilter("all");
    setEnemyTraitFilter("all");
    setEnemyLvFilter("all");
    setEnemySort("id");
  }, [category]);

  const enemyLabelOptions = useMemo(() => {
    if (category !== "enemies") return [];
    const set = new Set<string>();
    for (const e of data.entries) {
      if (Array.isArray(e.attrLabels)) {
        for (const l of e.attrLabels) {
          if (typeof l === "string" && l.trim()) set.add(l.trim());
        }
      }
    }
    return Array.from(set).sort((a, b) => a.localeCompare(b));
  }, [category, data.entries]);

  const hasActiveFilter =
    search.trim() !== "" ||
    (category === "items" &&
      (itemTypeFilter !== "all" || itemJobFilter !== "all" || itemTraitFilter !== "all" || itemSort !== "id")) ||
    (category === "spells" &&
      (spellKindFilter !== "all" ||
        spellLvFilter !== "all" ||
        spellEffectFilter !== "all" ||
        spellSceneFilter !== "all")) ||
    (category === "enemies" &&
      (enemyLabelFilter !== "all" || enemyTraitFilter !== "all" || enemyLvFilter !== "all" || enemySort !== "id"));

  const resetFilters = () => {
    setSearch("");
    setItemTypeFilter("all");
    setItemJobFilter("all");
    setItemTraitFilter("all");
    setItemSort("id");
    setSpellKindFilter("all");
    setSpellLvFilter("all");
    setSpellEffectFilter("all");
    setSpellSceneFilter("all");
    setEnemyLabelFilter("all");
    setEnemyTraitFilter("all");
    setEnemyLvFilter("all");
    setEnemySort("id");
  };

  const filteredEntries = useMemo(() => {
    const q = search.trim().toLowerCase();
    const list = data.entries.filter((e) => {
      if (q) {
        const idStr = String(e.id ?? "").toLowerCase();
        const nm = getEntryDisplayName(category, e).toLowerCase();
        const en = getLang(e.name, "en").toLowerCase();
        if (!idStr.includes(q) && !nm.includes(q) && !en.includes(q)) return false;
      }

      if (category === "items") {
        const itType = String(e.itemType || "Misc");
        if (itemTypeFilter !== "all" && itType !== itemTypeFilter) return false;
        if (itemJobFilter !== "all") {
          const eq = e.enableToEquip;
          const isAll = eq === "All" || !eq;
          if (itemJobFilter === "__All__") {
            if (!isAll) return false;
          } else {
            const jobArr = Array.isArray(eq)
              ? (eq as string[])
              : eq && typeof eq === "object" && Array.isArray((eq as Record<string, unknown>).only)
                ? ((eq as Record<string, unknown>).only as string[])
                : [];
            if (!isAll && !jobArr.includes(itemJobFilter)) return false;
          }
        }
        if (itemTraitFilter !== "all") {
          const attrs = Array.isArray(e.attributes) ? e.attributes : [];
          const hasAttr = (name: string) =>
            attrs.some((a) => a === name || (a && typeof a === "object" && (a as Record<string, unknown>).kind === name));
          if (itemTraitFilter === "cursed" && !hasAttr("Cursed")) return false;
          if (itemTraitFilter === "cantDrop" && !hasAttr("CantDrop")) return false;
          if (itemTraitFilter === "use" && !(e.usingEffect && typeof e.usingEffect === "object")) return false;
          if (itemTraitFilter === "sp" && !(e.spEffect && typeof e.spEffect === "object")) return false;
          if (itemTraitFilter === "equip" && itType === "Misc") return false;
        }
      } else if (category === "spells") {
        if (spellKindFilter !== "all" && String(e.kind || "M") !== spellKindFilter) return false;
        if (spellLvFilter !== "all" && String(e.lv ?? 1) !== spellLvFilter) return false;
        if (spellEffectFilter !== "all") {
          const effKind =
            e.effect && typeof e.effect === "object" ? String((e.effect as Record<string, unknown>).kind || "") : "";
          if (effKind !== spellEffectFilter) return false;
        }
        if (spellSceneFilter !== "all") {
          const sc = Array.isArray(e.enableIn) ? (e.enableIn as string[]) : [];
          if (!sc.includes(spellSceneFilter)) return false;
        }
      } else if (category === "enemies") {
        if (enemyLabelFilter !== "all") {
          const lbls = Array.isArray(e.attrLabels) ? (e.attrLabels as string[]) : [];
          if (!lbls.includes(enemyLabelFilter)) return false;
        }
        if (enemyLvFilter !== "all") {
          const lv = Number(e.lv ?? 1);
          if (enemyLvFilter === "1-3" && (lv < 1 || lv > 3)) return false;
          if (enemyLvFilter === "4-6" && (lv < 4 || lv > 6)) return false;
          if (enemyLvFilter === "7-10" && (lv < 7 || lv > 10)) return false;
          if (enemyLvFilter === "11+" && lv < 11) return false;
        }
        if (enemyTraitFilter !== "all") {
          const acts = Array.isArray(e.actions) ? (e.actions as Array<Record<string, unknown>>) : [];
          if (enemyTraitFilter === "noRun" && e.enableRun !== false) return false;
          if (enemyTraitFilter === "friendly" && !(Number(e.friendlyProb ?? 0) > 0)) return false;
          if (enemyTraitFilter === "spell" && !acts.some((a) => a.kind === "Spelling")) return false;
          if (enemyTraitFilter === "breath" && !acts.some((a) => a.kind === "Breath")) return false;
          if (enemyTraitFilter === "backup" && !acts.some((a) => a.kind === "CallBackup")) return false;
          if (
            enemyTraitFilter === "status" &&
            !acts.some((a) => a.kind === "Fight" && Array.isArray(a.addStatusErrors) && a.addStatusErrors.length > 0)
          ) {
            return false;
          }
          if (enemyTraitFilter === "drop" && !(Array.isArray(e.dropItem) && e.dropItem.length > 0)) return false;
        }
      }
      return true;
    });

    if (category === "items" && itemSort !== "id") {
      return [...list].sort((a, b) => {
        if (itemSort === "lvAsc") return Number(a.itemLv ?? 0) - Number(b.itemLv ?? 0) || Number(a.id ?? 0) - Number(b.id ?? 0);
        if (itemSort === "priceDesc") return Number(b.valueInShop ?? 0) - Number(a.valueInShop ?? 0);
        return Number(a.id ?? 0) - Number(b.id ?? 0);
      });
    }
    if (category === "enemies" && enemySort !== "id") {
      return [...list].sort((a, b) => {
        if (enemySort === "lvAsc") return Number(a.lv ?? 0) - Number(b.lv ?? 0) || Number(a.id ?? 0) - Number(b.id ?? 0);
        if (enemySort === "lvDesc") return Number(b.lv ?? 0) - Number(a.lv ?? 0) || Number(a.id ?? 0) - Number(b.id ?? 0);
        if (enemySort === "expDesc") return Number(b.exp ?? 0) - Number(a.exp ?? 0);
        return Number(a.id ?? 0) - Number(b.id ?? 0);
      });
    }
    return list;
  }, [
    data.entries,
    search,
    category,
    itemTypeFilter,
    itemJobFilter,
    itemTraitFilter,
    itemSort,
    spellKindFilter,
    spellLvFilter,
    spellEffectFilter,
    spellSceneFilter,
    enemyLabelFilter,
    enemyTraitFilter,
    enemyLvFilter,
    enemySort
  ]);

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
          {(category === "items" || category === "spells" || category === "enemies") && (
            <div className="db-filter-box">
              {category === "items" && (
                <div className="db-filter-grid">
                  <select
                    className="select-input db-filter-select"
                    title="アイテム種別で絞り込み"
                    value={itemTypeFilter}
                    onChange={(e) => setItemTypeFilter(e.target.value)}
                  >
                    <option value="all">種別: すべて</option>
                    <option value="Weapon">武器 (Weapon)</option>
                    <option value="Armour">鎧 (Armour)</option>
                    <option value="Shield">盾 (Shield)</option>
                    <option value="Helmet">兜 (Helmet)</option>
                    <option value="Gauntlet">小手 (Gauntlet)</option>
                    <option value="Accessory">装飾品 (Accessory)</option>
                    <option value="Misc">道具 (Misc)</option>
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="装備可能職業で絞り込み"
                    value={itemJobFilter}
                    onChange={(e) => setItemJobFilter(e.target.value)}
                  >
                    <option value="all">職業: すべて</option>
                    <option value="__All__">全職業装備可のみ</option>
                    {refs.jobs.map((j) => (
                      <option key={j.id} value={j.id}>
                        {j.label}
                      </option>
                    ))}
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="特性・効果で絞り込み"
                    value={itemTraitFilter}
                    onChange={(e) => setItemTraitFilter(e.target.value)}
                  >
                    <option value="all">特性: すべて</option>
                    <option value="equip">装備品のみ</option>
                    <option value="use">使用効果あり</option>
                    <option value="sp">SP解放あり</option>
                    <option value="cursed">呪い (Cursed)</option>
                    <option value="cantDrop">破棄不可</option>
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="並び順"
                    value={itemSort}
                    onChange={(e) => setItemSort(e.target.value)}
                  >
                    <option value="id">並び: ID順</option>
                    <option value="lvAsc">並び: Lv昇順</option>
                    <option value="priceDesc">並び: 価格降順</option>
                  </select>
                </div>
              )}

              {category === "spells" && (
                <div className="db-filter-grid">
                  <select
                    className="select-input db-filter-select"
                    title="系統で絞り込み"
                    value={spellKindFilter}
                    onChange={(e) => setSpellKindFilter(e.target.value)}
                  >
                    <option value="all">系統: すべて</option>
                    <option value="M">魔術師 (M)</option>
                    <option value="P">僧侶 (P)</option>
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="呪文Lvで絞り込み"
                    value={spellLvFilter}
                    onChange={(e) => setSpellLvFilter(e.target.value)}
                  >
                    <option value="all">Lv: すべて</option>
                    {[1, 2, 3, 4, 5, 6, 7].map((lv) => (
                      <option key={lv} value={String(lv)}>
                        Lv {lv}
                      </option>
                    ))}
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="効果種別で絞り込み"
                    value={spellEffectFilter}
                    onChange={(e) => setSpellEffectFilter(e.target.value)}
                  >
                    <option value="all">効果: すべて</option>
                    {SPELL_EFFECT_KINDS.map((k) => (
                      <option key={k} value={k}>
                        {k}
                      </option>
                    ))}
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="使用場面で絞り込み"
                    value={spellSceneFilter}
                    onChange={(e) => setSpellSceneFilter(e.target.value)}
                  >
                    <option value="all">場面: すべて</option>
                    <option value="InBattle">戦闘中</option>
                    <option value="InCamp">キャンプ</option>
                    <option value="InCastle">城</option>
                  </select>
                </div>
              )}

              {category === "enemies" && (
                <div className="db-filter-grid">
                  <select
                    className="select-input db-filter-select"
                    title="種族・属性ラベルで絞り込み"
                    value={enemyLabelFilter}
                    onChange={(e) => setEnemyLabelFilter(e.target.value)}
                  >
                    <option value="all">種族: すべて</option>
                    {enemyLabelOptions.map((l) => (
                      <option key={l} value={l}>
                        {l}
                      </option>
                    ))}
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="能力・特性で絞り込み"
                    value={enemyTraitFilter}
                    onChange={(e) => setEnemyTraitFilter(e.target.value)}
                  >
                    <option value="all">特性: すべて</option>
                    <option value="noRun">逃走不可</option>
                    <option value="friendly">友好あり</option>
                    <option value="spell">呪文使用</option>
                    <option value="breath">ブレス使用</option>
                    <option value="backup">仲間呼び</option>
                    <option value="status">状態異常攻撃</option>
                    <option value="drop">ドロップあり</option>
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="Lv帯で絞り込み"
                    value={enemyLvFilter}
                    onChange={(e) => setEnemyLvFilter(e.target.value)}
                  >
                    <option value="all">Lv: すべて</option>
                    <option value="1-3">Lv 1〜3</option>
                    <option value="4-6">Lv 4〜6</option>
                    <option value="7-10">Lv 7〜10</option>
                    <option value="11+">Lv 11+</option>
                  </select>
                  <select
                    className="select-input db-filter-select"
                    title="並び順"
                    value={enemySort}
                    onChange={(e) => setEnemySort(e.target.value)}
                  >
                    <option value="id">並び: ID順</option>
                    <option value="lvAsc">並び: Lv昇順</option>
                    <option value="lvDesc">並び: Lv降順</option>
                    <option value="expDesc">並び: EXP降順</option>
                  </select>
                </div>
              )}

              <div className="db-filter-status">
                <span>
                  表示: {filteredEntries.length} / {data.entries.length} 件
                </span>
                {hasActiveFilter && (
                  <button type="button" className="mini-btn" onClick={resetFilters}>
                    解除
                  </button>
                )}
              </div>
            </div>
          )}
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
                  scenarioPath={scenarioPath}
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
                  eventIds={eventIds}
                  picUrlById={picUrlById}
                  onChange={updateDraft}
                  onOpenPicker={() => setPickerTarget({ field: "picture", defaultFilter: "general" })}
                />
              )}
              {category === "spells" && (
                <SpellForm draft={draft} eventIds={eventIds} onChange={updateDraft} />
              )}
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
  scenarioPath: string;
  draft: Record<string, unknown>;
  refs: DbReferenceBundle;
  picUrlById: Map<number, string>;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
  onOpenPicker: (field: "pic" | "picUndetermined", def: "enemy" | "undetermined") => void;
}> = ({ scenarioPath, draft, refs, picUrlById, onChange, onOpenPicker }) => {
  const [picViewMode, setPicViewMode] = useState<"both" | "image" | "aa">("both");
  const [inspectPic, setInspectPic] = useState<{ id: number; url?: string; title: string } | null>(null);
  const actions = Array.isArray(draft.actions) ? (draft.actions as Record<string, unknown>[]) : [];
  const drops = Array.isArray(draft.dropItem) ? (draft.dropItem as Record<string, unknown>[]) : [];
  const attrs = Array.isArray(draft.attrLabels) ? (draft.attrLabels as string[]) : [];
  const enemyParam = (draft.param && typeof draft.param === "object"
    ? draft.param
    : {}) as Record<string, number>;
  const resistError = Array.isArray(draft.resistError)
    ? (draft.resistError as Array<{ status: unknown; prob: string }>)
    : [];
  const vsEffects = Array.isArray(draft.vsEffectLabels)
    ? (draft.vsEffectLabels as Array<{ label: string; formula: string }>)
    : [];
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

        <div className="panel-header-row" style={{ marginTop: 10 }}>
          <span className="muted-note">グラフィックプレビュー（クリックで拡大）</span>
          <div className="seg-group">
            <button
              type="button"
              className={`seg-btn ${picViewMode === "both" ? "active" : ""}`}
              onClick={() => setPicViewMode("both")}
            >
              画像 + AA
            </button>
            <button
              type="button"
              className={`seg-btn ${picViewMode === "image" ? "active" : ""}`}
              onClick={() => setPicViewMode("image")}
            >
              画像のみ
            </button>
            <button
              type="button"
              className={`seg-btn ${picViewMode === "aa" ? "active" : ""}`}
              onClick={() => setPicViewMode("aa")}
            >
              AAのみ
            </button>
          </div>
        </div>

        <div className="pic-pair-row">
          <div className="pic-picker-box">
            {(picViewMode === "both" || picViewMode === "image") && (
              <div
                className="pic-preview-lg aa-clickable"
                title="クリックして画像とAAを拡大確認"
                onClick={() =>
                  setInspectPic({ id: picId, url: picUrlById.get(picId), title: `確定グラフィック #${picId}` })
                }
              >
                {picUrlById.get(picId) ? <img src={picUrlById.get(picId)} alt="" /> : <span>#{picId}</span>}
              </div>
            )}
            {(picViewMode === "both" || picViewMode === "aa") && (
              <PictureAaViewer
                scenarioPath={scenarioPath}
                pictureId={picId}
                size="thumb"
                onClick={() =>
                  setInspectPic({ id: picId, url: picUrlById.get(picId), title: `確定グラフィック #${picId}` })
                }
              />
            )}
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
            {(picViewMode === "both" || picViewMode === "image") && (
              <div
                className="pic-preview-lg aa-clickable"
                title="クリックして画像とAAを拡大確認"
                onClick={() =>
                  setInspectPic({
                    id: unidId,
                    url: picUrlById.get(unidId),
                    title: `不確定シルエット #${unidId}`
                  })
                }
              >
                {picUrlById.get(unidId) ? <img src={picUrlById.get(unidId)} alt="" /> : <span>#{unidId}</span>}
              </div>
            )}
            {(picViewMode === "both" || picViewMode === "aa") && (
              <PictureAaViewer
                scenarioPath={scenarioPath}
                pictureId={unidId}
                size="thumb"
                onClick={() =>
                  setInspectPic({
                    id: unidId,
                    url: picUrlById.get(unidId),
                    title: `不確定シルエット #${unidId}`
                  })
                }
              />
            )}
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
        {inspectPic && (
          <PictureInspectModal
            scenarioPath={scenarioPath}
            pictureId={inspectPic.id}
            imageUrl={inspectPic.url}
            title={inspectPic.title}
            onClose={() => setInspectPic(null)}
          />
        )}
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
        <div className="form-grid-3" style={{ marginTop: 10 }}>
          <label className="form-field">
            <span>前進確率 % (moveFrontProb)</span>
            <input
              type="number"
              min={0}
              max={100}
              className="text-input"
              value={Number(draft.moveFrontProb ?? 0)}
              onChange={(e) => onChange((c) => ({ ...c, moveFrontProb: Number(e.target.value) }))}
            />
          </label>
          <label className="form-field">
            <span>専用戦闘 BGM ID (enemyBGM, 任意)</span>
            <input
              className="text-input mono-input"
              placeholder="空欄で既定BGM"
              value={typeof draft.enemyBGM === "string" ? draft.enemyBGM : ""}
              onChange={(e) =>
                onChange((c) => {
                  const next = { ...c };
                  if (e.target.value.trim()) next.enemyBGM = e.target.value.trim();
                  else delete next.enemyBGM;
                  return next;
                })
              }
            />
          </label>
          <div className="form-field">
            <span>能力値 (param: 任意上書き)</span>
            <div className="stat-grid-6">
              {STAT_KEYS.map((sk) => (
                <label key={sk} className="form-field">
                  <span>{sk.toUpperCase()}</span>
                  <input
                    type="number"
                    className="text-input"
                    value={enemyParam[sk] ?? 10}
                    onChange={(e) =>
                      onChange((c) => ({
                        ...c,
                        param: { ...enemyParam, [sk]: Number(e.target.value) }
                      }))
                    }
                  />
                </label>
              ))}
            </div>
          </div>
        </div>
      </div>

      {/* Resistances & Element Modifiers */}
      <div className="form-card">
        <div className="panel-title">状態異常耐性・属性補正</div>
        <div className="form-sections" style={{ gap: 10 }}>
          <ResistErrorListEditor
            entries={resistError}
            onChange={(next) => onChange((c) => ({ ...c, resistError: next }))}
          />
          <VsEffectListEditor
            entries={vsEffects}
            onChange={(next) => onChange((c) => ({ ...c, vsEffectLabels: next }))}
          />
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
            const actAddStatuses = Array.isArray(act.addStatusErrors)
              ? (act.addStatusErrors as AddStatusErrorEntry[])
              : [];
            return (
              <div key={idx} className="subcard">
                <div className="subrow" style={{ alignItems: "flex-start" }}>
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
                    <div style={{ flex: 1 }}>
                      <FormulaInput
                        compact
                        scope="actor_vs_target"
                        placeholder="成功確率式 (例: 50)"
                        value={String(act.prob ?? "50")}
                        onChange={(v) => updateAct({ prob: v })}
                      />
                    </div>
                  )}

                  <button
                    type="button"
                    className="mini-btn"
                    onClick={() => onChange((c) => ({ ...c, actions: actions.filter((_, i) => i !== idx) }))}
                  >
                    ✕
                  </button>
                </div>

                {kind === "Fight" && (
                  <div style={{ marginTop: 6 }}>
                    <AddStatusErrorListEditor
                      title="攻撃時の追加状態異常"
                      entries={actAddStatuses}
                      onChange={(next) => updateAct({ addStatusErrors: next })}
                    />
                  </div>
                )}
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
  eventIds: number[];
  picUrlById: Map<number, string>;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
  onOpenPicker: () => void;
}> = ({ draft, refs, eventIds, picUrlById, onChange, onOpenPicker }) => {
  const isEquip = draft.itemType === "Equip";
  const equip = (draft.equip && typeof draft.equip === "object"
    ? draft.equip
    : {}) as Record<string, unknown>;
  const usingEffect =
    draft.usingEffect && typeof draft.usingEffect === "object"
      ? (draft.usingEffect as Record<string, unknown>)
      : null;
  const spEffect =
    draft.spEffect && typeof draft.spEffect === "object"
      ? (draft.spEffect as Record<string, unknown>)
      : null;
  const rawAttrs = Array.isArray(draft.attributes) ? (draft.attributes as unknown[]) : [];
  const hasAttrFlag = (flag: string) =>
    rawAttrs.some((a) => a === flag || (a && typeof a === "object" && (a as Record<string, unknown>).kind === flag));
  const healAttr = rawAttrs.find(
    (a) => a && typeof a === "object" && (a as Record<string, unknown>).kind === "Heal"
  ) as { kind: "Heal"; amount: number; onlyWhenEquip?: boolean } | undefined;

  const setAttrFlag = (flag: string, on: boolean) => {
    const filtered = rawAttrs.filter(
      (a) => !(a === flag || (a && typeof a === "object" && (a as Record<string, unknown>).kind === flag))
    );
    onChange((c) => ({ ...c, attributes: on ? [...filtered, flag] : filtered }));
  };

  const setHealAttr = (next: { kind: "Heal"; amount: number; onlyWhenEquip: boolean } | null) => {
    const filtered = rawAttrs.filter(
      (a) => !(a && typeof a === "object" && (a as Record<string, unknown>).kind === "Heal")
    );
    onChange((c) => ({ ...c, attributes: next ? [...filtered, next] : filtered }));
  };

  const picId = typeof draft.picture === "number" ? draft.picture : null;

  const toggleJobList = (field: "enableToEquip" | "enableToUse", jobId: string) => {
    const cur = draft[field];
    const allIds = refs.jobs.map((j) => j.id);
    const list = Array.isArray(cur) ? (cur as string[]) : allIds;
    const next = list.includes(jobId) ? list.filter((x) => x !== jobId) : [...list, jobId];
    onChange((c) => ({ ...c, [field]: next.length === allIds.length ? "All" : next }));
  };

  const equipSlot = String(equip.slot ?? "Weapon");
  const eqResistLabels = Array.isArray(equip.resistLabels) ? (equip.resistLabels as string[]) : [];
  const eqResistError = Array.isArray(equip.resistError)
    ? (equip.resistError as Array<{ status: unknown; prob: string }>)
    : [];
  const eqVsEffects = Array.isArray(equip.vsEffectLabels)
    ? (equip.vsEffectLabels as Array<{ label: string; formula: string }>)
    : [];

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
            <span>属性フラグ (attributes)</span>
            <div className="flag-chips">
              {ITEM_ATTRS.map((a) => (
                <label key={a} className="chk-label">
                  <input
                    type="checkbox"
                    checked={hasAttrFlag(a)}
                    onChange={(e) => setAttrFlag(a, e.target.checked)}
                  />
                  <span>{a === "Cursed" ? "呪い (Cursed)" : "破棄不可 (CantDrop)"}</span>
                </label>
              ))}
              <label className="chk-label">
                <input
                  type="checkbox"
                  checked={Boolean(healAttr)}
                  onChange={(e) =>
                    setHealAttr(e.target.checked ? { kind: "Heal", amount: 1, onlyWhenEquip: true } : null)
                  }
                />
                <span>自動回復 (Heal)</span>
              </label>
            </div>
            {healAttr && (
              <div className="inline-field" style={{ marginTop: 4 }}>
                <span>回復量</span>
                <input
                  type="number"
                  className="num-input"
                  value={Number(healAttr.amount ?? 1)}
                  onChange={(e) =>
                    setHealAttr({
                      kind: "Heal",
                      amount: Number(e.target.value),
                      onlyWhenEquip: healAttr.onlyWhenEquip !== false
                    })
                  }
                />
                <label className="chk-label">
                  <input
                    type="checkbox"
                    checked={healAttr.onlyWhenEquip !== false}
                    onChange={(e) =>
                      setHealAttr({
                        kind: "Heal",
                        amount: Number(healAttr.amount ?? 1),
                        onlyWhenEquip: e.target.checked
                      })
                    }
                  />
                  <span>装備時のみ</span>
                </label>
              </div>
            )}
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

        <div className="form-field" style={{ marginTop: 10 }}>
          <span>使用可能職業 (enableToUse)</span>
          <div className="flag-chips">
            <button
              type="button"
              className={`chip-btn ${draft.enableToUse === "All" || !draft.enableToUse ? "chip-on" : ""}`}
              onClick={() => onChange((c) => ({ ...c, enableToUse: "All" }))}
            >
              全職業 (All)
            </button>
            {refs.jobs.map((j) => {
              const enabled =
                draft.enableToUse === "All" ||
                !draft.enableToUse ||
                (Array.isArray(draft.enableToUse) && (draft.enableToUse as string[]).includes(j.id));
              return (
                <button
                  key={j.id}
                  type="button"
                  className={`chip-btn ${enabled ? "chip-on" : ""}`}
                  onClick={() => toggleJobList("enableToUse", j.id)}
                >
                  {j.label}
                </button>
              );
            })}
          </div>
        </div>
      </div>

      {isEquip && (
        <div className="form-card">
          <div className="panel-title">装備パラメータ</div>
          <div className="form-grid-4">
            <label className="form-field">
              <span>装備部位 (slot)</span>
              <select
                className="select-input"
                value={equipSlot}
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
              <span>AC 補正 (ac, 例: -2)</span>
              <FormulaInput
                compact
                scope="character_base"
                value={String(equip.ac ?? "")}
                placeholder="0"
                onChange={(v) =>
                  onChange((c) => {
                    const next = { ...equip };
                    if (v.trim()) next.ac = v;
                    else delete next.ac;
                    return { ...c, equip: next };
                  })
                }
              />
            </div>
            <div className="form-field">
              <span>命中補正 (st)</span>
              <FormulaInput
                compact
                scope="actor_vs_target"
                value={String(equip.st ?? "")}
                placeholder="0"
                onChange={(v) =>
                  onChange((c) => {
                    const next = { ...equip };
                    if (v.trim()) next.st = v;
                    else delete next.st;
                    return { ...c, equip: next };
                  })
                }
              />
            </div>
            <div className="form-field">
              <span>追加攻撃回数 (at)</span>
              <FormulaInput
                compact
                scope="actor_vs_target"
                value={String(equip.at ?? "")}
                placeholder="0"
                onChange={(v) =>
                  onChange((c) => {
                    const next = { ...equip };
                    if (v.trim()) next.at = v;
                    else delete next.at;
                    return { ...c, equip: next };
                  })
                }
              />
            </div>
          </div>

          {equipSlot === "Weapon" && (
            <div style={{ marginTop: 10, paddingTop: 10, borderTop: "1px solid var(--border)" }}>
              <div className="panel-title" style={{ marginBottom: 6 }}>
                武器詳細設定
              </div>
              <WeaponDetailEditor
                value={equip}
                onChange={(nextEq) => onChange((c) => ({ ...c, equip: nextEq }))}
              />
            </div>
          )}

          <div style={{ marginTop: 10, paddingTop: 10, borderTop: "1px solid var(--border)" }}>
            <div className="form-sections" style={{ gap: 8 }}>
              <label className="form-field">
                <span>防御種族耐性 (resistLabels, 該当種族からの被ダメ半減)</span>
                <input
                  className="text-input mono-input"
                  placeholder="undead, demon, dragon"
                  value={eqResistLabels.join(", ")}
                  onChange={(e) =>
                    onChange((c) => ({
                      ...c,
                      equip: {
                        ...equip,
                        resistLabels: e.target.value
                          .split(",")
                          .map((s) => s.trim())
                          .filter(Boolean)
                      }
                    }))
                  }
                />
              </label>
              <ResistErrorListEditor
                entries={eqResistError}
                onChange={(next) => onChange((c) => ({ ...c, equip: { ...equip, resistError: next } }))}
              />
              <VsEffectListEditor
                entries={eqVsEffects}
                onChange={(next) => onChange((c) => ({ ...c, equip: { ...equip, vsEffectLabels: next } }))}
              />
            </div>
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

      <ItemUseEffectEditor
        title="使用効果 (usingEffect)"
        value={usingEffect}
        refs={refs}
        eventIds={eventIds}
        onChange={(next) =>
          onChange((c) => {
            const copy = { ...c };
            if (next) copy.usingEffect = next;
            else delete copy.usingEffect;
            return copy;
          })
        }
      />

      <ItemUseEffectEditor
        title="SP 開放効果 (spEffect: アイテムの力を解き放つ)"
        value={spEffect}
        refs={refs}
        eventIds={eventIds}
        onChange={(next) =>
          onChange((c) => {
            const copy = { ...c };
            if (next) copy.spEffect = next;
            else delete copy.spEffect;
            return copy;
          })
        }
      />
    </div>
  );
};

/* ==================== Spell Form ==================== */

const SpellForm: React.FC<{
  draft: Record<string, unknown>;
  eventIds: number[];
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
}> = ({ draft, eventIds, onChange }) => {
  const enableIn = Array.isArray(draft.enableIn) ? (draft.enableIn as string[]) : [];
  const attrs = Array.isArray(draft.attrLabels) ? (draft.attrLabels as string[]) : [];
  const effect = (draft.effect && typeof draft.effect === "object"
    ? draft.effect
    : { kind: "Damage", formula: "1d8" }) as Record<string, unknown>;
  const effKind = String(effect.kind ?? "Damage");

  const setEffect = (nextEff: Record<string, unknown>) =>
    onChange((c) => ({ ...c, effect: nextEff }));

  const switchEffectKind = (k: string) => {
    switch (k) {
      case "Damage":
        setEffect({ kind: "Damage", formula: "2d6" });
        break;
      case "Cure":
        setEffect({ kind: "Cure", formula: "1d8", cureStatuses: [] });
        break;
      case "Resurrection":
        setEffect({ kind: "Resurrection", formula: "1", targets: [{ status: "Dead", prob: "50+pie*2" }] });
        break;
      case "ChangeParam":
        setEffect({
          kind: "ChangeParam",
          adParam: { str: "0", iq: "0", pie: "0", vit: "0", agi: "0", luk: "0", ac: "-2", name: "" },
          term: "OnlyInBattle",
          message: { en: "'s armor hardened!", jp: " の防御力が上がった！" }
        });
        break;
      case "AddStatusError":
        setEffect({
          kind: "AddStatusError",
          entries: [{ status: "Sleep", prob: "60", message: { en: " fell asleep!", jp: " は眠ってしまった！" } }]
        });
        break;
      case "AddLight":
        setEffect({ kind: "AddLight", time: 30, super: false });
        break;
      case "CheckLocation":
        setEffect({ kind: "CheckLocation", mode: "ViewMap" });
        break;
      case "MoveLocation":
        setEffect({ kind: "MoveLocation", mode: "ViewMap" });
        break;
      case "IdentifyTrap":
        setEffect({ kind: "IdentifyTrap", formula: "95" });
        break;
      case "Event":
        setEffect({ kind: "Event", eventId: eventIds[0] ?? 1 });
        break;
      default:
        setEffect({ kind: k });
    }
  };

  const cureStatuses = Array.isArray(effect.cureStatuses) ? (effect.cureStatuses as unknown[]) : [];
  const resTargets = Array.isArray(effect.targets)
    ? (effect.targets as Array<{ status: unknown; prob: string }>)
    : [];
  const adParam = (effect.adParam && typeof effect.adParam === "object"
    ? effect.adParam
    : {}) as Record<string, string>;
  const termKind =
    typeof effect.term === "string"
      ? effect.term
      : effect.term && typeof effect.term === "object"
        ? String((effect.term as Record<string, unknown>).kind ?? "OnlyInBattle")
        : "OnlyInBattle";
  const termTurns =
    effect.term && typeof effect.term === "object"
      ? Number((effect.term as Record<string, unknown>).turns ?? 3)
      : 3;
  const seEntries = Array.isArray(effect.entries)
    ? (effect.entries as Array<{ status: unknown; prob: string; message?: unknown }>)
    : [];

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
              value={effKind}
              onChange={(e) => switchEffectKind(e.target.value)}
            >
              {SPELL_EFFECT_KINDS.map((k) => (
                <option key={k} value={k}>
                  {k}
                </option>
              ))}
            </select>
          </label>

          {effKind === "Damage" && (
            <div className="form-field">
              <span>ダメージ式 (formula)</span>
              <FormulaInput
                scope="actor_vs_target"
                value={String(effect.formula ?? "1d8")}
                onChange={(v) => setEffect({ ...effect, formula: v })}
              />
            </div>
          )}

          {effKind === "Cure" && (
            <div className="form-field">
              <span>HP 回復式 (formula, 0で状態異常治療のみ)</span>
              <FormulaInput
                scope="actor_vs_target"
                value={String(effect.formula ?? "0")}
                onChange={(v) => setEffect({ ...effect, formula: v })}
              />
            </div>
          )}

          {effKind === "IdentifyTrap" && (
            <div className="form-field">
              <span>罠看破成功率 % (formula)</span>
              <FormulaInput
                scope="character"
                value={String(effect.formula ?? "95")}
                onChange={(v) => setEffect({ ...effect, formula: v })}
              />
            </div>
          )}

          {(effKind === "CheckLocation" || effKind === "MoveLocation") && (
            <label className="form-field">
              <span>モード (mode)</span>
              <select
                className="select-input"
                value={String(effect.mode ?? "ViewMap")}
                onChange={(e) => setEffect({ ...effect, mode: e.target.value })}
              >
                <option value="ViewMap">マップ表示 (ViewMap)</option>
                <option value="OnlyCoord">座標のみ (OnlyCoord)</option>
              </select>
            </label>
          )}

          {effKind === "Event" && (
            <label className="form-field">
              <span>呼び出すイベント ID (eventId)</span>
              <input
                type="number"
                className="text-input"
                list="spell-event-ids"
                value={Number(effect.eventId ?? 1)}
                onChange={(e) => setEffect({ ...effect, eventId: Number(e.target.value) })}
              />
              <datalist id="spell-event-ids">
                {eventIds.map((id) => (
                  <option key={id} value={id} />
                ))}
              </datalist>
            </label>
          )}
        </div>

        {effKind === "Cure" && (
          <div className="form-field" style={{ marginTop: 10 }}>
            <span>治療する状態異常 (cureStatuses)</span>
            <div className="flag-chips">
              {[...SIMPLE_STATUSES, "Poison", "Fear"].map((st) => {
                const has = cureStatuses.some(
                  (x) => x === st || (x && typeof x === "object" && (x as Record<string, unknown>).kind === st)
                );
                return (
                  <button
                    key={st}
                    type="button"
                    className={`chip-btn ${has ? "chip-on" : ""}`}
                    onClick={() => {
                      const next = has
                        ? cureStatuses.filter(
                            (x) => !(x === st || (x && typeof x === "object" && (x as Record<string, unknown>).kind === st))
                          )
                        : [...cureStatuses, st === "Poison" ? { kind: "Poison", level: 1 } : st === "Fear" ? { kind: "Fear", turns: 1 } : st];
                      setEffect({ ...effect, cureStatuses: next });
                    }}
                  >
                    {st}
                  </button>
                );
              })}
            </div>
          </div>
        )}

        {effKind === "AddLight" && (
          <div className="form-grid-2" style={{ marginTop: 10 }}>
            <label className="form-field">
              <span>持続歩数 (time)</span>
              <input
                type="number"
                min={1}
                className="text-input"
                value={Number(effect.time ?? 30)}
                onChange={(e) => setEffect({ ...effect, time: Number(e.target.value) })}
              />
            </label>
            <div className="form-field" style={{ justifyContent: "center" }}>
              <label className="chk-label">
                <input
                  type="checkbox"
                  checked={Boolean(effect.super)}
                  onChange={(e) => setEffect({ ...effect, super: e.target.checked })}
                />
                <span>上位灯り (super: ロミルワ相当・隠し扉透視＆長距離)</span>
              </label>
            </div>
          </div>
        )}

        {effKind === "Resurrection" && (
          <div className="form-sections" style={{ marginTop: 10, gap: 8 }}>
            <div className="form-field">
              <span>蘇生後の HP 式 (formula, 例: 1 または o.maxhp)</span>
              <FormulaInput
                scope="actor_vs_target"
                value={String(effect.formula ?? "1")}
                onChange={(v) => setEffect({ ...effect, formula: v })}
              />
            </div>
            <div className="form-field">
              <div className="panel-header-row">
                <span>蘇生対象と成功率 ({resTargets.length})</span>
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() =>
                    setEffect({ ...effect, targets: [...resTargets, { status: "Dead", prob: "50+pie*2" }] })
                  }
                >
                  + 対象追加
                </button>
              </div>
              <div className="sublist">
                {resTargets.map((t, i) => (
                  <div key={i} className="subrow" style={{ alignItems: "flex-start" }}>
                    <StatusErrorSelector
                      value={t.status}
                      onChange={(st) =>
                        setEffect({
                          ...effect,
                          targets: resTargets.map((x, j) => (j === i ? { ...x, status: st } : x))
                        })
                      }
                    />
                    <div style={{ flex: 1 }}>
                      <FormulaInput
                        compact
                        scope="actor_vs_target"
                        value={String(t.prob ?? "50")}
                        onChange={(v) =>
                          setEffect({
                            ...effect,
                            targets: resTargets.map((x, j) => (j === i ? { ...x, prob: v } : x))
                          })
                        }
                      />
                    </div>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => setEffect({ ...effect, targets: resTargets.filter((_, j) => j !== i) })}
                    >
                      ✕
                    </button>
                  </div>
                ))}
              </div>
            </div>
          </div>
        )}

        {effKind === "ChangeParam" && (
          <div className="form-sections" style={{ marginTop: 10, gap: 8 }}>
            <div className="form-grid-3">
              <label className="form-field">
                <span>持続期間 (term)</span>
                <select
                  className="select-input"
                  value={termKind}
                  onChange={(e) => {
                    const tk = e.target.value;
                    setEffect({
                      ...effect,
                      term: tk === "TillPastTime" ? { kind: "TillPastTime", turns: termTurns } : tk
                    });
                  }}
                >
                  <option value="OnlyInBattle">戦闘中のみ (OnlyInBattle)</option>
                  <option value="OnlyInMaze">迷宮内継続 (OnlyInMaze)</option>
                  <option value="TillPastTime">指定ターン (TillPastTime)</option>
                </select>
              </label>
              {termKind === "TillPastTime" && (
                <label className="form-field">
                  <span>持続ターン数</span>
                  <input
                    type="number"
                    min={1}
                    className="text-input"
                    value={termTurns}
                    onChange={(e) =>
                      setEffect({
                        ...effect,
                        term: { kind: "TillPastTime", turns: Math.max(1, Number(e.target.value)) }
                      })
                    }
                  />
                </label>
              )}
              <label className="form-field">
                <span>バフ識別名 (adParam.name, 任意)</span>
                <input
                  className="text-input"
                  value={String(adParam.name ?? "")}
                  onChange={(e) => setEffect({ ...effect, adParam: { ...adParam, name: e.target.value } })}
                />
              </label>
            </div>
            <div className="form-grid-2">
              <label className="form-field">
                <span>発動メッセージ (日本語)</span>
                <input
                  className="text-input"
                  value={getLang(effect.message, "jp")}
                  onChange={(e) => setEffect({ ...effect, message: setLang(effect.message, "jp", e.target.value) })}
                />
              </label>
              <label className="form-field">
                <span>Message (English)</span>
                <input
                  className="text-input"
                  value={getLang(effect.message, "en")}
                  onChange={(e) => setEffect({ ...effect, message: setLang(effect.message, "en", e.target.value) })}
                />
              </label>
            </div>
            <div className="form-grid-4">
              {(["ac", "str", "iq", "pie", "vit", "agi", "luk"] as const).map((k) => (
                <div key={k} className="form-field">
                  <span>{k.toUpperCase()} 増減式</span>
                  <FormulaInput
                    compact
                    scope="actor_vs_target"
                    value={String(adParam[k] ?? "0")}
                    onChange={(v) => setEffect({ ...effect, adParam: { ...adParam, [k]: v || "0" } })}
                  />
                </div>
              ))}
            </div>
          </div>
        )}

        {effKind === "AddStatusError" && (
          <div className="form-field" style={{ marginTop: 10 }}>
            <div className="panel-header-row">
              <span>付与する状態異常 ({seEntries.length})</span>
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  setEffect({
                    ...effect,
                    entries: [
                      ...seEntries,
                      { status: "Sleep", prob: "60", message: { en: " fell asleep!", jp: " は眠った！" } }
                    ]
                  })
                }
              >
                + 状態異常追加
              </button>
            </div>
            <div className="sublist">
              {seEntries.map((ent, i) => (
                <div key={i} className="subcard">
                  <div className="subrow" style={{ alignItems: "flex-start" }}>
                    <StatusErrorSelector
                      value={ent.status}
                      onChange={(st) =>
                        setEffect({
                          ...effect,
                          entries: seEntries.map((x, j) => (j === i ? { ...x, status: st } : x))
                        })
                      }
                    />
                    <div style={{ flex: 1 }}>
                      <FormulaInput
                        compact
                        scope="actor_vs_target"
                        value={String(ent.prob ?? "60")}
                        placeholder="成功率% 式"
                        onChange={(v) =>
                          setEffect({
                            ...effect,
                            entries: seEntries.map((x, j) => (j === i ? { ...x, prob: v } : x))
                          })
                        }
                      />
                    </div>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => setEffect({ ...effect, entries: seEntries.filter((_, j) => j !== i) })}
                    >
                      ✕
                    </button>
                  </div>
                  <div className="form-grid-2" style={{ marginTop: 6 }}>
                    <input
                      className="text-input"
                      placeholder="日本語メッセージ"
                      value={getLang(ent.message, "jp")}
                      onChange={(e) =>
                        setEffect({
                          ...effect,
                          entries: seEntries.map((x, j) =>
                            j === i ? { ...x, message: setLang(x.message, "jp", e.target.value) } : x
                          )
                        })
                      }
                    />
                    <input
                      className="text-input"
                      placeholder="English message"
                      value={getLang(ent.message, "en")}
                      onChange={(e) =>
                        setEffect({
                          ...effect,
                          entries: seEntries.map((x, j) =>
                            j === i ? { ...x, message: setLang(x.message, "en", e.target.value) } : x
                          )
                        })
                      }
                    />
                  </div>
                </div>
              ))}
            </div>
          </div>
        )}
      </div>
    </div>
  );
};

/* ==================== Job Form ==================== */

const SIMPLE_BATTLE_CMDS = ["Fight", "Spell", "Hide", "Ambush", "Run", "Parry", "UseItem"] as const;

const JobForm: React.FC<{
  draft: Record<string, unknown>;
  refs: DbReferenceBundle;
  onChange: (fn: (c: Record<string, unknown>) => Record<string, unknown>) => void;
}> = ({ draft, refs, onChange }) => {
  const [showBaseWeapon, setShowBaseWeapon] = useState(false);
  const aligns = Array.isArray(draft.alignments) ? (draft.alignments as string[]) : [];
  const needParam = (draft.needParam && typeof draft.needParam === "object"
    ? draft.needParam
    : {}) as Record<string, number>;
  const lvupExps = Array.isArray(draft.lvupExps) ? (draft.lvupExps as number[]) : [];
  const learning = Array.isArray(draft.learningSpells)
    ? (draft.learningSpells as Array<{ formula: string; spells: number[] }>)
    : [];
  const battleCommands = Array.isArray(draft.battleCommands) ? (draft.battleCommands as unknown[]) : [];
  const mpMage = Array.from({ length: 7 }, (_, i) =>
    Array.isArray(draft.mpMage) ? String((draft.mpMage as unknown[])[i] ?? "0") : "0"
  );
  const mpPriest = Array.from({ length: 7 }, (_, i) =>
    Array.isArray(draft.mpPriest) ? String((draft.mpPriest as unknown[])[i] ?? "0") : "0"
  );
  const baseWeapon = (draft.baseWeapon && typeof draft.baseWeapon === "object"
    ? draft.baseWeapon
    : { damage: "1d2", targetF: ["L1", "L2"], targetB: [] }) as Record<string, unknown>;

  const hasSimpleCmd = (cmd: string) => battleCommands.includes(cmd);
  const toggleSimpleCmd = (cmd: string) => {
    const next = hasSimpleCmd(cmd)
      ? battleCommands.filter((c) => c !== cmd)
      : [...battleCommands, cmd];
    onChange((c) => ({ ...c, battleCommands: next }));
  };
  const specialCmds = battleCommands
    .map((c, idx) => ({ c, idx }))
    .filter(({ c }) => typeof c === "object" && c !== null);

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

        <div className="form-field" style={{ marginTop: 10 }}>
          <div className="panel-header-row">
            <span>戦闘コマンド (battleCommands)</span>
            <div className="inline-field">
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  onChange((c) => ({
                    ...c,
                    battleCommands: [...battleCommands, { kind: "Dispel", formula: "50+5*lv-10*o.lv" }]
                  }))
                }
              >
                + Dispel追加
              </button>
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  onChange((c) => ({
                    ...c,
                    battleCommands: [
                      ...battleCommands,
                      { kind: "EnableWhen", cmd: "Spell", when: "lv>=4" }
                    ]
                  }))
                }
              >
                + 条件付コマンド追加
              </button>
            </div>
          </div>
          <div className="flag-chips">
            {SIMPLE_BATTLE_CMDS.map((cmd) => (
              <label key={cmd} className="chk-label">
                <input type="checkbox" checked={hasSimpleCmd(cmd)} onChange={() => toggleSimpleCmd(cmd)} />
                <span>{cmd}</span>
              </label>
            ))}
          </div>
          {specialCmds.length > 0 && (
            <div className="sublist" style={{ marginTop: 6 }}>
              {specialCmds.map(({ c: obj, idx }) => {
                const o = obj as Record<string, unknown>;
                const k = String(o.kind ?? "Dispel");
                const updateAt = (nextObj: Record<string, unknown>) =>
                  onChange((cur) => ({
                    ...cur,
                    battleCommands: battleCommands.map((x, i) => (i === idx ? nextObj : x))
                  }));
                return (
                  <div key={idx} className="subrow" style={{ alignItems: "flex-start" }}>
                    <span className="db-id-tag">{k}</span>
                    {k === "Dispel" || k === "Dispell" ? (
                      <div style={{ flex: 1 }}>
                        <FormulaInput
                          compact
                          scope="actor_vs_target"
                          value={String(o.formula ?? "50+5*lv-10*o.lv")}
                          placeholder="ディスペル成功率式"
                          onChange={(v) => updateAt({ kind: "Dispel", formula: v })}
                        />
                      </div>
                    ) : (
                      <>
                        <select
                          className="select-input"
                          value={typeof o.cmd === "string" ? o.cmd : "Spell"}
                          onChange={(e) => updateAt({ ...o, cmd: e.target.value })}
                        >
                          {SIMPLE_BATTLE_CMDS.map((sc) => (
                            <option key={sc} value={sc}>
                              {sc}
                            </option>
                          ))}
                        </select>
                        <div style={{ flex: 1 }}>
                          <FormulaInput
                            compact
                            scope="character"
                            value={String(o.when ?? "lv>=4")}
                            placeholder="有効条件式 (例: lv>=4)"
                            onChange={(v) => updateAt({ ...o, when: v })}
                          />
                        </div>
                      </>
                    )}
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() =>
                        onChange((cur) => ({
                          ...cur,
                          battleCommands: battleCommands.filter((_, i) => i !== idx)
                        }))
                      }
                    >
                      ✕
                    </button>
                  </div>
                );
              })}
            </div>
          )}
        </div>
      </div>

      <div className="form-card">
        <div className="panel-title">成長・戦闘・罠・鑑定計算式</div>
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
          <div className="form-field">
            <span>罠調査能力式 (inspectTrapAbility)</span>
            <FormulaInput
              scope="character"
              value={String(draft.inspectTrapAbility ?? "agi")}
              onChange={(v) => onChange((c) => ({ ...c, inspectTrapAbility: v }))}
            />
          </div>
          <div className="form-field">
            <span>罠解除能力式 (disarmTrapAbility)</span>
            <FormulaInput
              scope="character"
              value={String(draft.disarmTrapAbility ?? "agi")}
              onChange={(v) => onChange((c) => ({ ...c, disarmTrapAbility: v }))}
            />
          </div>
          <div className="form-field">
            <span>アイテム鑑定成功率 % (identifyItemChance, 空欄=不可)</span>
            <FormulaInput
              scope="actor_vs_target"
              value={typeof draft.identifyItemChance === "string" ? draft.identifyItemChance : ""}
              placeholder="ビショップ例: min(95, 10 + 5*lv + iq - 5*itemLv)"
              onChange={(v) =>
                onChange((c) => {
                  const next = { ...c };
                  if (v.trim()) next.identifyItemChance = v;
                  else delete next.identifyItemChance;
                  return next;
                })
              }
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
        <div className="panel-title">MP 成長式 (mpMage / mpPriest 各 Lv1〜7)</div>
        <div className="form-grid-2">
          <div className="form-field">
            <span>魔術師呪文 MP 式 (mpMage)</span>
            <div className="sublist">
              {mpMage.map((expr, i) => (
                <div key={i} className="subrow" style={{ alignItems: "flex-start" }}>
                  <span className="db-id-tag">Lv{i + 1}</span>
                  <div style={{ flex: 1 }}>
                    <FormulaInput
                      compact
                      scope="character_mp"
                      value={expr}
                      onChange={(v) =>
                        onChange((c) => ({
                          ...c,
                          mpMage: mpMage.map((x, j) => (j === i ? v || "0" : x))
                        }))
                      }
                    />
                  </div>
                </div>
              ))}
            </div>
          </div>
          <div className="form-field">
            <span>僧侶呪文 MP 式 (mpPriest)</span>
            <div className="sublist">
              {mpPriest.map((expr, i) => (
                <div key={i} className="subrow" style={{ alignItems: "flex-start" }}>
                  <span className="db-id-tag">Lv{i + 1}</span>
                  <div style={{ flex: 1 }}>
                    <FormulaInput
                      compact
                      scope="character_mp"
                      value={expr}
                      onChange={(v) =>
                        onChange((c) => ({
                          ...c,
                          mpPriest: mpPriest.map((x, j) => (j === i ? v || "0" : x))
                        }))
                      }
                    />
                  </div>
                </div>
              ))}
            </div>
          </div>
        </div>
      </div>

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">素手攻撃設定 (baseWeapon)</div>
          <button type="button" className="mini-btn" onClick={() => setShowBaseWeapon((v) => !v)}>
            {showBaseWeapon ? "▾ 閉じる" : "▸ 素手武器を編集（忍者・モンク等）"}
          </button>
        </div>
        {showBaseWeapon && (
          <div style={{ marginTop: 8 }}>
            <WeaponDetailEditor
              value={baseWeapon}
              onChange={(nextW) => onChange((c) => ({ ...c, baseWeapon: nextW }))}
            />
          </div>
        )}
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
