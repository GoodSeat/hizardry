import React, { useEffect, useMemo, useState } from "react";
import type { FormulaScope } from "../formulaCatalog";
import type { ScenarioAssetsCatalog } from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import { FormulaInput } from "./FormulaInput";
import { PictureInspectModal } from "./PictureAaViewer";

interface ScenarioMetaEditorProps {
  scenarioPath: string;
  assets: ScenarioAssetsCatalog | null;
  revision: string;
  content: Record<string, unknown>;
  refs: DbReferenceBundle;
  busy: boolean;
  onDirtyChange: (dirty: boolean) => void;
  onSave: (updated: Record<string, unknown>, summary: string) => Promise<void>;
  onOpenRawJson: () => void;
}

type MetaTab = "general" | "formulas" | "party_shop";

interface FormulaSpec {
  key: string;
  label: string;
  def: string;
  scope: FormulaScope;
  group: "explore" | "temple" | "battle";
}

const FORMULA_SPECS: FormulaSpec[] = [
  // Explore / Trap / Alignment
  {
    key: "invokeTrapInspectProb",
    label: "罠調査失敗時の誤作動率 (%)",
    def: "100*(19-agi)/20",
    scope: "character",
    group: "explore"
  },
  {
    key: "invokeTrapDisarmProb",
    label: "罠解除失敗時の誤作動率 (%)",
    def: "100*(20-agi)/20",
    scope: "character",
    group: "explore"
  },
  {
    key: "fleeSucceedProb",
    label: "逃走成功率 (%)",
    def: "max(10,55-floor*3+max(0,20-partySize*5)+demoralized*20)",
    scope: "party",
    group: "explore"
  },
  {
    key: "changeAlignmentProb",
    label: "友好敵による性格変化率 (%)",
    def: "5",
    scope: "character",
    group: "explore"
  },
  // Temple
  {
    key: "templeResurrectDeadProb",
    label: "寺院: 死亡(Dead)蘇生成功率 (%)",
    def: "60-age+3*vit",
    scope: "character",
    group: "temple"
  },
  {
    key: "templeResurrectAshProb",
    label: "寺院: 灰(Ash)蘇生成功率 (%)",
    def: "50-age+3*vit",
    scope: "character",
    group: "temple"
  },
  {
    key: "templeFeeDead",
    label: "寺院: 死亡(Dead)治療費 (G.P.)",
    def: "250*lv",
    scope: "character",
    group: "temple"
  },
  {
    key: "templeFeeAsh",
    label: "寺院: 灰(Ash)治療費 (G.P.)",
    def: "500*lv",
    scope: "character",
    group: "temple"
  },
  {
    key: "templeFeeStoned",
    label: "寺院: 石化(Stoned)治療費 (G.P.)",
    def: "200*lv",
    scope: "character",
    group: "temple"
  },
  {
    key: "templeFeeParalysis",
    label: "寺院: 麻痺(Paralysis)治療費 (G.P.)",
    def: "100*lv",
    scope: "character",
    group: "temple"
  },
  // Battle
  {
    key: "partySurpriseProb",
    label: "味方先制攻撃率 (%)",
    def: "32-partySize*2",
    scope: "party",
    group: "battle"
  },
  {
    key: "enemySurpriseProb",
    label: "敵先制攻撃率 (%)",
    def: "22-partySize",
    scope: "party",
    group: "battle"
  },
  {
    key: "hideSucceedProb",
    label: "隠れる(Hide)成功率 (%)",
    def: "50+agi",
    scope: "character",
    group: "battle"
  },
  {
    key: "initiativeFormula",
    label: "行動順イニシアチブ (小さいほど早い)",
    def: "max(2,min(10,1d10+(agi<=3)*3+(agi>3)*(agi<=5)*2+(agi>5)*(agi<=7)-(agi>=15)*min(7,agi-14)))",
    scope: "character",
    group: "battle"
  },
  {
    key: "strHitBonus",
    label: "力(STR)による近接命中補正",
    def: "(str>=16)*(str-15)+(str<6)*(str-6)",
    scope: "character",
    group: "battle"
  },
  {
    key: "strDamageBonus",
    label: "力(STR)による近接ダメージ補正",
    def: "max(0,(str>=16)*(str-15)+(str<6)*(str-6))",
    scope: "character",
    group: "battle"
  }
];

const TOWN_FACILITIES: Array<{
  key: string;
  label: string;
  defJp: string;
  defEn: string;
}> = [
  { key: "castle", label: "城 / 拠点", defJp: "城下町", defEn: "Castle" },
  { key: "tavern", label: "酒場", defJp: "冒険者の酒場", defEn: "Guild Tavern" },
  { key: "inn", label: "宿屋", defJp: "冒険者の宿", defEn: "Adventurer's Inn" },
  { key: "tradingPost", label: "商店", defJp: "商店", defEn: "Bazaar & Shop" },
  { key: "temple", label: "寺院", defJp: "寺院", defEn: "Temple" },
  { key: "edgeOfTown", label: "町外れ", defJp: "町外れ", defEn: "Edge of Town" },
  { key: "trainingGrounds", label: "訓練場", defJp: "訓練場", defEn: "Training Grounds" }
];

const SCENARIO_PICTURE_SLOTS: Array<{
  key: string;
  label: string;
  defId: number;
}> = [
  { key: "castle", label: "城 / 拠点", defId: 101 },
  { key: "tavern", label: "酒場", defId: 102 },
  { key: "inn", label: "宿屋", defId: 103 },
  { key: "tradingPost", label: "商店", defId: 104 },
  { key: "temple", label: "寺院", defId: 105 },
  { key: "edgeOfTown", label: "町外れ", defId: 106 },
  { key: "trainingGrounds", label: "訓練場", defId: 107 },
  { key: "annihilation", label: "全滅", defId: 108 },
  { key: "treasureChestClosed", label: "宝箱（閉）", defId: 1 },
  { key: "treasureChestOpened", label: "宝箱（開）", defId: 2 }
];

interface InnPlanDraft {
  key: string;
  name: { en: string; jp: string };
  healPerWeek: number;
  costPerWeek: number;
  daysPerTick: number;
}

const DEFAULT_INN_PLANS: InnPlanDraft[] = [
  { key: "a", name: { en: "The Stables", jp: "馬小屋" }, healPerWeek: 0, costPerWeek: 0, daysPerTick: 1 },
  { key: "b", name: { en: "A Cot", jp: "簡易寝台" }, healPerWeek: 1, costPerWeek: 10, daysPerTick: 7 },
  { key: "c", name: { en: "Economy Rooms", jp: "エコノミールーム" }, healPerWeek: 3, costPerWeek: 50, daysPerTick: 7 },
  { key: "d", name: { en: "Merchant Suites", jp: "スイートルーム" }, healPerWeek: 7, costPerWeek: 200, daysPerTick: 7 },
  { key: "e", name: { en: "The Royal Suite", jp: "ロイヤルスイート" }, healPerWeek: 10, costPerWeek: 500, daysPerTick: 7 }
];

interface InitialCharItem {
  itemId: number;
  identified: boolean;
}

interface InitialCharDraft {
  id: number;
  name: string;
  raceId: string;
  jobId: string;
  alignment: "G" | "N" | "E";
  age: number;
  days: number;
  lv: number;
  exp: number;
  gold: number;
  hp: number;
  maxhp: number;
  param: { str: number; iq: number; pie: number; vit: number; agi: number; luk: number };
  items: InitialCharItem[];
  equipIndices: number[];
  spells: number[];
  mp: { mage: number[]; priest: number[] };
  maxmp: { mage: number[]; priest: number[] };
  [k: string]: unknown;
}

const STAT_KEYS = ["str", "iq", "pie", "vit", "agi", "luk"] as const;

function readLangPair(v: unknown): { en: string; jp: string } {
  if (typeof v === "string") return { en: v, jp: v };
  if (v && typeof v === "object") {
    const o = v as Record<string, unknown>;
    return {
      en: typeof o.en === "string" ? o.en : "",
      jp: typeof o.jp === "string" ? o.jp : ""
    };
  }
  return { en: "", jp: "" };
}

function normalizeMp7(arr: unknown): number[] {
  const src = Array.isArray(arr) ? arr : [];
  return Array.from({ length: 7 }, (_, i) => {
    const n = Number(src[i] ?? 0);
    return Number.isFinite(n) ? Math.max(0, Math.trunc(n)) : 0;
  });
}

function normalizeInitialChar(raw: Record<string, unknown>, refs: DbReferenceBundle): InitialCharDraft {
  const p = (raw.param && typeof raw.param === "object" ? raw.param : {}) as Record<string, unknown>;
  const mpObj = (raw.mp && typeof raw.mp === "object" ? raw.mp : {}) as Record<string, unknown>;
  const maxmpObj = (raw.maxmp && typeof raw.maxmp === "object" ? raw.maxmp : {}) as Record<string, unknown>;
  const rawItems = Array.isArray(raw.items) ? raw.items : [];
  const items: InitialCharItem[] = rawItems.map((it) => {
    if (it && typeof it === "object") {
      const o = it as Record<string, unknown>;
      return {
        itemId: Number(o.itemId ?? refs.items[0]?.id ?? 1),
        identified: o.identified !== false
      };
    }
    return { itemId: Number(it ?? refs.items[0]?.id ?? 1), identified: true };
  });
  const align = raw.alignment === "E" ? "E" : raw.alignment === "N" ? "N" : "G";
  return {
    ...raw,
    id: Number(raw.id ?? 1),
    name: String(raw.name ?? "HERO"),
    raceId: String(raw.raceId ?? refs.races[0]?.id ?? "Human"),
    jobId: String(raw.jobId ?? refs.jobs[0]?.id ?? "Fighter"),
    alignment: align,
    age: Number(raw.age ?? 18),
    days: Number(raw.days ?? 0),
    lv: Number(raw.lv ?? 1),
    exp: Number(raw.exp ?? 0),
    gold: Number(raw.gold ?? 200),
    hp: Number(raw.hp ?? 12),
    maxhp: Number(raw.maxhp ?? 12),
    param: {
      str: Number(p.str ?? 12),
      iq: Number(p.iq ?? 10),
      pie: Number(p.pie ?? 10),
      vit: Number(p.vit ?? 12),
      agi: Number(p.agi ?? 11),
      luk: Number(p.luk ?? 10)
    },
    items,
    equipIndices: Array.isArray(raw.equipIndices)
      ? (raw.equipIndices as unknown[]).map((x) => Number(x)).filter((n) => Number.isInteger(n) && n >= 0)
      : [],
    spells: Array.isArray(raw.spells)
      ? (raw.spells as unknown[]).map((x) => Number(x)).filter((n) => Number.isInteger(n))
      : [],
    mp: { mage: normalizeMp7(mpObj.mage), priest: normalizeMp7(mpObj.priest) },
    maxmp: { mage: normalizeMp7(maxmpObj.mage), priest: normalizeMp7(maxmpObj.priest) }
  };
}

export const ScenarioMetaEditor: React.FC<ScenarioMetaEditorProps> = ({
  scenarioPath,
  assets,
  revision,
  content,
  refs,
  busy,
  onDirtyChange,
  onSave,
  onOpenRawJson
}) => {
  const [tab, setTab] = useState<MetaTab>("general");
  const [draft, setDraft] = useState<Record<string, unknown>>(content);
  const [origStr, setOrigStr] = useState<string>(JSON.stringify(content));
  const [addShopItemId, setAddShopItemId] = useState<string>("");
  const [selectedCharIdx, setSelectedCharIdx] = useState<number>(0);
  const [inspectPic, setInspectPic] = useState<{ id: number; label: string; imageUrl?: string | null } | null>(null);

  const pictureUrlMap = useMemo(() => {
    const m = new Map<number, string>();
    for (const p of assets?.pictures || []) {
      if (p.numericId !== null && p.effectiveUrl) m.set(p.numericId, p.effectiveUrl);
    }
    return m;
  }, [assets]);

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
  const versionArr = Array.isArray(draft.version)
    ? (draft.version as number[])
    : [0, 1, 0, 0];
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
  const dumapicModes = Array.isArray(options.dumapicModes)
    ? (options.dumapicModes as string[])
    : ["OnlyCoord", "ViewMap"];
  const minimapModes = Array.isArray(options.minimapModes)
    ? (options.minimapModes as string[])
    : ["Disable", "Normal", "AlwaysN"];
  const townNames = (draft.townNames && typeof draft.townNames === "object"
    ? draft.townNames
    : {}) as Record<string, unknown>;
  const pictures = (draft.pictures && typeof draft.pictures === "object"
    ? draft.pictures
    : {}) as Record<string, unknown>;
  const shopItems = (draft.shopItems && typeof draft.shopItems === "object"
    ? draft.shopItems
    : {}) as Record<string, number>;
  const formulas = (draft.formulas && typeof draft.formulas === "object"
    ? draft.formulas
    : {}) as Record<string, unknown>;

  const rawInnPlans = Array.isArray(draft.innPlans)
    ? draft.innPlans
    : Array.isArray(formulas.innPlans)
      ? (formulas.innPlans as unknown[])
      : null;
  const innPlans: InnPlanDraft[] | null = rawInnPlans
    ? rawInnPlans.map((p, idx) => {
        const o = (p && typeof p === "object" ? p : {}) as Record<string, unknown>;
        return {
          key: String(o.key ?? String.fromCharCode(97 + idx)),
          name: readLangPair(o.name),
          healPerWeek: Number(o.healPerWeek ?? 0),
          costPerWeek: Number(o.costPerWeek ?? 0),
          daysPerTick: Number(o.daysPerTick ?? 7)
        };
      })
    : null;

  const initialParty = Array.isArray(draft.initialParty)
    ? (draft.initialParty as unknown[]).map(Number).filter(Number.isInteger)
    : [];
  const initialTavern = Array.isArray(draft.initialTavernMembers)
    ? (draft.initialTavernMembers as unknown[]).map(Number).filter(Number.isInteger)
    : [];
  const rawChars = Array.isArray(draft.initialCharacters)
    ? (draft.initialCharacters as Record<string, unknown>[])
    : [];
  const initialChars = rawChars.map((rc) => normalizeInitialChar(rc, refs));
  const safeCharIdx = Math.min(selectedCharIdx, Math.max(0, initialChars.length - 1));
  const activeChar = initialChars[safeCharIdx] ?? null;

  const toggleArr = (arr: string[], val: string) =>
    arr.includes(val) ? arr.filter((x) => x !== val) : [...arr, val];

  const setInnPlans = (nextPlans: InnPlanDraft[] | null) => {
    update((c) => {
      const next = { ...c };
      if (next.formulas && typeof next.formulas === "object") {
        const nextF = { ...(next.formulas as Record<string, unknown>) };
        delete nextF.innPlans;
        next.formulas = nextF;
      }
      if (nextPlans === null) delete next.innPlans;
      else next.innPlans = nextPlans;
      return next;
    });
  };

  const setCharPlacement = (charId: number, mode: "party" | "tavern" | "none") => {
    update((c) => {
      const nextParty = initialParty.filter((id) => id !== charId);
      const nextTavern = initialTavern.filter((id) => id !== charId);
      if (mode === "party" && nextParty.length < 6) nextParty.push(charId);
      else if (mode === "tavern") nextTavern.push(charId);
      return {
        ...c,
        initialParty: nextParty,
        initialTavernMembers: nextTavern
      };
    });
  };

  const updateCharAt = (idx: number, patchFn: (ch: InitialCharDraft) => InitialCharDraft) => {
    update((c) => {
      const curList = (Array.isArray(c.initialCharacters) ? c.initialCharacters : []).map((x) =>
        normalizeInitialChar((x || {}) as Record<string, unknown>, refs)
      );
      const oldId = curList[idx]?.id;
      const updated = patchFn(curList[idx]);
      curList[idx] = updated;
      let nextParty = Array.isArray(c.initialParty) ? [...(c.initialParty as number[])] : [];
      let nextTavern = Array.isArray(c.initialTavernMembers) ? [...(c.initialTavernMembers as number[])] : [];
      if (oldId !== undefined && oldId !== updated.id) {
        nextParty = nextParty.map((id) => (id === oldId ? updated.id : id));
        nextTavern = nextTavern.map((id) => (id === oldId ? updated.id : id));
      }
      return {
        ...c,
        initialCharacters: curList,
        initialParty: nextParty,
        initialTavernMembers: nextTavern
      };
    });
  };

  const handleAddInitialChar = () => {
    const maxId = initialChars.reduce((acc, ch) => Math.max(acc, ch.id), 0);
    const newId = maxId + 1;
    const newChar = normalizeInitialChar(
      {
        id: newId,
        name: `ADVENTURER${newId}`,
        raceId: refs.races[0]?.id ?? "Human",
        jobId: refs.jobs[0]?.id ?? "Fighter",
        alignment: "G",
        age: 18,
        days: 0,
        lv: 1,
        exp: 0,
        gold: 200,
        hp: 12,
        maxhp: 12,
        param: { str: 12, iq: 10, pie: 10, vit: 12, agi: 11, luk: 10 },
        items: [],
        equipIndices: [],
        spells: [],
        mp: { mage: [0, 0, 0, 0, 0, 0, 0], priest: [0, 0, 0, 0, 0, 0, 0] },
        maxmp: { mage: [0, 0, 0, 0, 0, 0, 0], priest: [0, 0, 0, 0, 0, 0, 0] }
      },
      refs
    );
    update((c) => ({
      ...c,
      initialCharacters: [...initialChars, newChar],
      initialTavernMembers: [...initialTavern, newId]
    }));
    setSelectedCharIdx(initialChars.length);
  };

  const handleDeleteInitialChar = (idx: number) => {
    const target = initialChars[idx];
    if (!target) return;
    update((c) => ({
      ...c,
      initialCharacters: initialChars.filter((_, i) => i !== idx),
      initialParty: initialParty.filter((id) => id !== target.id),
      initialTavernMembers: initialTavern.filter((id) => id !== target.id)
    }));
    setSelectedCharIdx(Math.max(0, idx - 1));
  };

  const renderFormulaGroup = (title: string, group: FormulaSpec["group"]) => (
    <div className="form-card">
      <div className="panel-title">{title}（空欄でエンジン既定値）</div>
      <div className="form-grid-2">
        {FORMULA_SPECS.filter((f) => f.group === group).map((fk) => (
          <div key={fk.key} className="form-field">
            <span>
              {fk.label} <code className="muted-code">{fk.key}</code>
            </span>
            <FormulaInput
              scope={fk.scope}
              value={typeof formulas[fk.key] === "string" ? (formulas[fk.key] as string) : ""}
              placeholder={`既定: ${fk.def}`}
              onChange={(v) =>
                update((c) => {
                  const nextF = { ...formulas };
                  if (v.trim()) nextF[fk.key] = v;
                  else delete nextF[fk.key];
                  return { ...c, formulas: nextF };
                })
              }
            />
          </div>
        ))}
      </div>
    </div>
  );

  return (
    <div className="db-workspace">
      <div className="db-topbar">
        <div className="db-title-row">
          <strong>シナリオ基本設定 (scenario.json)</strong>
          <span className="rev-pill">rev:{revision.slice(0, 8)}</span>
          {dirty && <span className="dirty-pill">未保存</span>}
        </div>
        <div className="db-top-actions">
          <div className="seg-group">
            <button
              type="button"
              className={`seg-btn ${tab === "general" ? "active" : ""}`}
              onClick={() => setTab("general")}
            >
              基本・UI・施設名
            </button>
            <button
              type="button"
              className={`seg-btn ${tab === "formulas" ? "active" : ""}`}
              onClick={() => setTab("formulas")}
            >
              計算式(16)・宿屋
            </button>
            <button
              type="button"
              className={`seg-btn ${tab === "party_shop" ? "active" : ""}`}
              onClick={() => setTab("party_shop")}
            >
              初期メンバー({initialChars.length})・商店
            </button>
          </div>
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
        {tab === "general" && (
          <div className="form-sections">
            <div className="form-card">
              <div className="panel-title">メタ情報</div>
              <div className="form-grid-3">
                <label className="form-field">
                  <span>シナリオ ID</span>
                  <input
                    className="text-input mono-input"
                    value={String(draft.id ?? "")}
                    onChange={(e) => update((c) => ({ ...c, id: e.target.value }))}
                  />
                </label>
                <label className="form-field">
                  <span>バージョン (version)</span>
                  <input
                    className="text-input mono-input"
                    placeholder="0.1.0.0"
                    value={versionArr.join(".")}
                    onChange={(e) => {
                      const parts = e.target.value
                        .split(/[.,\s]+/)
                        .map((s) => Number(s.trim()))
                        .filter((n) => Number.isInteger(n) && n >= 0);
                      update((c) => ({ ...c, version: parts.length > 0 ? parts : [0, 1, 0, 0] }));
                    }}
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
              <div className="panel-title">城・各施設の名称 (townNames, 空欄で既定名称)</div>
              <div className="sublist">
                {TOWN_FACILITIES.map((fac) => {
                  const pair = readLangPair(townNames[fac.key]);
                  const setFac = (lang: "jp" | "en", val: string) => {
                    update((c) => {
                      const nextTn = { ...townNames };
                      const nextPair = { ...pair, [lang]: val };
                      if (!nextPair.jp.trim() && !nextPair.en.trim()) {
                        delete nextTn[fac.key];
                      } else {
                        nextTn[fac.key] = {
                          en: nextPair.en || fac.defEn,
                          jp: nextPair.jp || fac.defJp
                        };
                      }
                      const out = { ...c };
                      if (Object.keys(nextTn).length === 0) delete out.townNames;
                      else out.townNames = nextTn;
                      return out;
                    });
                  };
                  return (
                    <div key={fac.key} className="town-name-row">
                      <span className="town-name-label">
                        {fac.label} <code className="muted-code">{fac.key}</code>
                      </span>
                      <input
                        className="text-input"
                        placeholder={`日本語（既定: ${fac.defJp}）`}
                        value={pair.jp}
                        onChange={(e) => setFac("jp", e.target.value)}
                      />
                      <input
                        className="text-input"
                        placeholder={`English (Default: ${fac.defEn})`}
                        value={pair.en}
                        onChange={(e) => setFac("en", e.target.value)}
                      />
                    </div>
                  );
                })}
              </div>
            </div>

            <div className="form-card">
              <div className="panel-title">城・各施設・宝箱の絵 ID 設定 (pictures, 空欄で既定 ID)</div>
              <div className="muted-note" style={{ marginBottom: 8 }}>
                GUI 画像（<code>pictures/&lt;id&gt;.jpg|png</code> → <code>res/pictures/&lt;id&gt;.*</code>）と
                CUI AA（<code>pictures/&lt;id&gt;.txt</code> → エンジン組込 AA）を共通の PictureID で指定できます。
              </div>
              <datalist id="scenario-picture-ids">
                {(assets?.pictures || [])
                  .filter((p) => p.numericId !== null)
                  .map((p) => (
                    <option key={p.slot} value={String(p.numericId)} />
                  ))}
              </datalist>
              <div className="sublist">
                {SCENARIO_PICTURE_SLOTS.map((sl) => {
                  const rawVal = pictures[sl.key];
                  const hasOverride = typeof rawVal === "number" && Number.isInteger(rawVal);
                  const effectiveId = hasOverride ? rawVal : sl.defId;
                  const imgUrl = pictureUrlMap.get(effectiveId) ?? null;
                  const setPicId = (rawText: string) => {
                    const trimmed = rawText.trim();
                    update((c) => {
                      const nextPics = { ...pictures };
                      if (!trimmed) {
                        delete nextPics[sl.key];
                      } else {
                        const n = Number(trimmed);
                        if (Number.isInteger(n) && n >= 0) {
                          nextPics[sl.key] = n;
                        }
                      }
                      const out = { ...c };
                      if (Object.keys(nextPics).length === 0) delete out.pictures;
                      else out.pictures = nextPics;
                      return out;
                    });
                  };
                  return (
                    <div
                      key={sl.key}
                      className="town-name-row"
                      style={{ gridTemplateColumns: "180px 56px 140px auto", alignItems: "center" }}
                    >
                      <span className="town-name-label">
                        {sl.label} <code className="muted-code">{sl.key}</code>
                      </span>
                      <div
                        style={{
                          width: 48,
                          height: 36,
                          borderRadius: 4,
                          border: "1px solid var(--border)",
                          background: "#0d0f14",
                          display: "flex",
                          alignItems: "center",
                          justifyContent: "center",
                          overflow: "hidden",
                          cursor: "pointer"
                        }}
                        title={`クリックで画像 & AA を確認 (#${effectiveId})`}
                        onClick={() =>
                          setInspectPic({ id: effectiveId, label: `${sl.label} (#${effectiveId})`, imageUrl: imgUrl })
                        }
                      >
                        {imgUrl ? (
                          <img
                            src={imgUrl}
                            alt={`#${effectiveId}`}
                            style={{ width: "100%", height: "100%", objectFit: "cover" }}
                          />
                        ) : (
                          <span className="muted-note" style={{ fontSize: 10 }}>
                            #{effectiveId}
                          </span>
                        )}
                      </div>
                      <input
                        type="number"
                        min={0}
                        list="scenario-picture-ids"
                        className="text-input mono-input"
                        placeholder={`既定: ${sl.defId}`}
                        value={hasOverride ? String(rawVal) : ""}
                        onChange={(e) => setPicId(e.target.value)}
                      />
                      <div className="inline-field">
                        <button
                          type="button"
                          className="mini-btn"
                          onClick={() =>
                            setInspectPic({
                              id: effectiveId,
                              label: `${sl.label} (#${effectiveId})`,
                              imageUrl: imgUrl
                            })
                          }
                        >
                          画像 / AA 確認
                        </button>
                        {hasOverride && (
                          <button type="button" className="mini-btn" onClick={() => setPicId("")}>
                            既定 ({sl.defId}) に戻す
                          </button>
                        )}
                      </div>
                    </div>
                  );
                })}
              </div>
            </div>

            <div className="form-card">
              <div className="panel-title">対応 UI / 入力能力 (capabilities) & ゲームオプション (options)</div>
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

                <label className="form-field">
                  <span>既定入力方式 (defaultInput)</span>
                  <select
                    className="select-input"
                    value={String(caps.defaultInput ?? "direct_key")}
                    onChange={(e) =>
                      update((c) => ({ ...c, capabilities: { ...caps, defaultInput: e.target.value } }))
                    }
                  >
                    <option value="direct_key">direct_key（キー直押し）</option>
                    <option value="cursor_menu">cursor_menu（カーソル選択）</option>
                  </select>
                </label>

                <div className="form-field">
                  <span>デュマピック許可モード (dumapicModes)</span>
                  <div className="flag-chips">
                    {(["OnlyCoord", "ViewMap"] as const).map((m) => (
                      <label key={m} className="chk-label">
                        <input
                          type="checkbox"
                          checked={dumapicModes.includes(m)}
                          onChange={() =>
                            update((c) => ({
                              ...c,
                              options: { ...options, dumapicModes: toggleArr(dumapicModes, m) }
                            }))
                          }
                        />
                        <span>{m === "OnlyCoord" ? "座標のみ (OnlyCoord)" : "マップ表示 (ViewMap)"}</span>
                      </label>
                    ))}
                  </div>
                </div>

                <div className="form-field">
                  <span>ミニマップ許可モード (minimapModes)</span>
                  <div className="flag-chips">
                    {(["Disable", "Normal", "AlwaysN"] as const).map((m) => (
                      <label key={m} className="chk-label">
                        <input
                          type="checkbox"
                          checked={minimapModes.includes(m)}
                          onChange={() =>
                            update((c) => ({
                              ...c,
                              options: { ...options, minimapModes: toggleArr(minimapModes, m) }
                            }))
                          }
                        />
                        <span>
                          {m === "Disable" ? "無効 (Disable)" : m === "Normal" ? "通常 (Normal)" : "北固定 (AlwaysN)"}
                        </span>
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
          </div>
        )}

        {tab === "formulas" && (
          <div className="form-sections">
            {renderFormulaGroup("罠・逃走・性格変化の計算式", "explore")}
            {renderFormulaGroup("寺院（蘇生率・治療費）の計算式", "temple")}
            {renderFormulaGroup("戦闘（先制・隠れる・行動順・力補正）の計算式", "battle")}

            <div className="form-card">
              <div className="panel-header-row">
                <div className="panel-title">
                  宿屋 宿泊プラン (innPlans){innPlans ? ` (${innPlans.length}件)` : " — エンジン既定5プランを使用中"}
                </div>
                <div className="inline-field">
                  {!innPlans ? (
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => setInnPlans(DEFAULT_INN_PLANS.map((p) => ({ ...p, name: { ...p.name } })))}
                    >
                      既定5プランを読み込んでカスタマイズ
                    </button>
                  ) : (
                    <>
                      <button
                        type="button"
                        className="mini-btn"
                        onClick={() =>
                          setInnPlans([
                            ...innPlans,
                            {
                              key: String.fromCharCode(97 + innPlans.length),
                              name: { en: "Custom Room", jp: "新規プラン" },
                              healPerWeek: 5,
                              costPerWeek: 100,
                              daysPerTick: 7
                            }
                          ])
                        }
                      >
                        + プラン追加
                      </button>
                      <button type="button" className="mini-btn" onClick={() => setInnPlans(null)}>
                        既定に戻す
                      </button>
                    </>
                  )}
                </div>
              </div>

              {innPlans && (
                <div className="sublist" style={{ marginTop: 8 }}>
                  {innPlans.map((plan, idx) => {
                    const patchPlan = (patch: Partial<InnPlanDraft>) => {
                      setInnPlans(innPlans.map((p, i) => (i === idx ? { ...p, ...patch } : p)));
                    };
                    return (
                      <div key={idx} className="subrow" style={{ flexWrap: "wrap" }}>
                        <label className="inline-field">
                          <span>キー</span>
                          <input
                            className="text-input mono-input"
                            style={{ width: 38 }}
                            value={plan.key}
                            onChange={(e) => patchPlan({ key: e.target.value })}
                          />
                        </label>
                        <input
                          className="text-input"
                          style={{ flex: 1, minWidth: 110 }}
                          placeholder="日本語名"
                          value={plan.name.jp}
                          onChange={(e) => patchPlan({ name: { ...plan.name, jp: e.target.value } })}
                        />
                        <input
                          className="text-input"
                          style={{ flex: 1, minWidth: 110 }}
                          placeholder="English Name"
                          value={plan.name.en}
                          onChange={(e) => patchPlan({ name: { ...plan.name, en: e.target.value } })}
                        />
                        <label className="inline-field">
                          <span>回復/週</span>
                          <input
                            type="number"
                            min={0}
                            className="num-input"
                            value={plan.healPerWeek}
                            onChange={(e) => patchPlan({ healPerWeek: Math.max(0, Number(e.target.value)) })}
                          />
                        </label>
                        <label className="inline-field">
                          <span>料金G</span>
                          <input
                            type="number"
                            min={0}
                            className="num-input"
                            value={plan.costPerWeek}
                            onChange={(e) => patchPlan({ costPerWeek: Math.max(0, Number(e.target.value)) })}
                          />
                        </label>
                        <label className="inline-field">
                          <span>経過日</span>
                          <input
                            type="number"
                            min={0}
                            className="num-input"
                            value={plan.daysPerTick}
                            onChange={(e) => patchPlan({ daysPerTick: Math.max(0, Number(e.target.value)) })}
                          />
                        </label>
                        <button
                          type="button"
                          className="mini-btn"
                          onClick={() => setInnPlans(innPlans.filter((_, i) => i !== idx))}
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
        )}

        {tab === "party_shop" && (
          <div className="form-sections">
            <div className="form-card">
              <div className="panel-header-row">
                <div>
                  <div className="panel-title">
                    ニューゲーム初期メンバー (initialCharacters / initialParty / initialTavernMembers)
                  </div>
                  <div className="muted-note">
                    初期パーティ: [{initialParty.join(", ") || "なし"}] ({initialParty.length}/6) ／ 酒場待機: [
                    {initialTavern.join(", ") || "なし"}]
                  </div>
                </div>
                <button type="button" className="btn" onClick={handleAddInitialChar}>
                  + 初期メンバー追加
                </button>
              </div>

              {initialChars.length === 0 ? (
                <div className="muted-note" style={{ marginTop: 10 }}>
                  初期メンバーが登録されていません。「+ 初期メンバー追加」から作成できます。
                </div>
              ) : (
                <div className="init-char-layout">
                  <div className="init-char-list">
                    {initialChars.map((ch, idx) => {
                      const inParty = initialParty.includes(ch.id);
                      const inTavern = initialTavern.includes(ch.id);
                      return (
                        <button
                          key={`${ch.id}-${idx}`}
                          type="button"
                          className={`db-list-item ${idx === safeCharIdx ? "active" : ""}`}
                          onClick={() => setSelectedCharIdx(idx)}
                        >
                          <div className="db-list-text">
                            <div className="db-list-name">
                              <span className="db-id-tag">#{ch.id}</span> {ch.name}
                            </div>
                            <div className="db-list-sub">
                              {ch.raceId} / {ch.jobId} LV{ch.lv} ({ch.alignment}) ·{" "}
                              {inParty ? "⚔ パーティ" : inTavern ? "🍺 酒場" : "未配置"}
                            </div>
                          </div>
                        </button>
                      );
                    })}
                  </div>

                  {activeChar && (
                    <div className="init-char-editor">
                      <div className="panel-header-row">
                        <strong>
                          #{activeChar.id} {activeChar.name}
                        </strong>
                        <div className="inline-field">
                          <span style={{ fontSize: 11 }}>初期配置:</span>
                          <select
                            className="select-input"
                            value={
                              initialParty.includes(activeChar.id)
                                ? "party"
                                : initialTavern.includes(activeChar.id)
                                  ? "tavern"
                                  : "none"
                            }
                            onChange={(e) =>
                              setCharPlacement(activeChar.id, e.target.value as "party" | "tavern" | "none")
                            }
                          >
                            <option value="party" disabled={!initialParty.includes(activeChar.id) && initialParty.length >= 6}>
                              初期パーティ (最大6人)
                            </option>
                            <option value="tavern">酒場で待機 (initialTavernMembers)</option>
                            <option value="none">未配置（登録のみ）</option>
                          </select>
                          <button
                            type="button"
                            className="mini-btn"
                            onClick={() => handleDeleteInitialChar(safeCharIdx)}
                          >
                            削除
                          </button>
                        </div>
                      </div>

                      <div className="form-grid-4" style={{ marginTop: 8 }}>
                        <label className="form-field">
                          <span>ID</span>
                          <input
                            type="number"
                            min={1}
                            className="text-input"
                            value={activeChar.id}
                            onChange={(e) =>
                              updateCharAt(safeCharIdx, (ch) => ({ ...ch, id: Math.max(1, Number(e.target.value)) }))
                            }
                          />
                        </label>
                        <label className="form-field">
                          <span>名前 (name)</span>
                          <input
                            className="text-input"
                            value={activeChar.name}
                            onChange={(e) => updateCharAt(safeCharIdx, (ch) => ({ ...ch, name: e.target.value }))}
                          />
                        </label>
                        <label className="form-field">
                          <span>種族 (raceId)</span>
                          <select
                            className="select-input"
                            value={activeChar.raceId}
                            onChange={(e) => updateCharAt(safeCharIdx, (ch) => ({ ...ch, raceId: e.target.value }))}
                          >
                            {refs.races.map((r) => (
                              <option key={r.id} value={r.id}>
                                {r.id} ({r.label})
                              </option>
                            ))}
                          </select>
                        </label>
                        <label className="form-field">
                          <span>職業 (jobId)</span>
                          <select
                            className="select-input"
                            value={activeChar.jobId}
                            onChange={(e) => updateCharAt(safeCharIdx, (ch) => ({ ...ch, jobId: e.target.value }))}
                          >
                            {refs.jobs.map((j) => (
                              <option key={j.id} value={j.id}>
                                {j.id} ({j.label})
                              </option>
                            ))}
                          </select>
                        </label>
                      </div>

                      <div className="form-grid-4" style={{ marginTop: 8 }}>
                        <label className="form-field">
                          <span>性格 (alignment)</span>
                          <select
                            className="select-input"
                            value={activeChar.alignment}
                            onChange={(e) =>
                              updateCharAt(safeCharIdx, (ch) => ({
                                ...ch,
                                alignment: e.target.value as "G" | "N" | "E"
                              }))
                            }
                          >
                            <option value="G">善 (G)</option>
                            <option value="N">中立 (N)</option>
                            <option value="E">悪 (E)</option>
                          </select>
                        </label>
                        <label className="form-field">
                          <span>レベル (lv)</span>
                          <input
                            type="number"
                            min={1}
                            className="text-input"
                            value={activeChar.lv}
                            onChange={(e) =>
                              updateCharAt(safeCharIdx, (ch) => ({ ...ch, lv: Math.max(1, Number(e.target.value)) }))
                            }
                          />
                        </label>
                        <label className="form-field">
                          <span>現在HP / 最大HP</span>
                          <div className="size-pair">
                            <input
                              type="number"
                              min={0}
                              className="text-input"
                              value={activeChar.hp}
                              onChange={(e) =>
                                updateCharAt(safeCharIdx, (ch) => ({ ...ch, hp: Math.max(0, Number(e.target.value)) }))
                              }
                            />
                            <span>/</span>
                            <input
                              type="number"
                              min={1}
                              className="text-input"
                              value={activeChar.maxhp}
                              onChange={(e) =>
                                updateCharAt(safeCharIdx, (ch) => ({
                                  ...ch,
                                  maxhp: Math.max(1, Number(e.target.value))
                                }))
                              }
                            />
                          </div>
                        </label>
                        <label className="form-field">
                          <span>年齢 (age)</span>
                          <input
                            type="number"
                            min={1}
                            className="text-input"
                            value={activeChar.age}
                            onChange={(e) =>
                              updateCharAt(safeCharIdx, (ch) => ({ ...ch, age: Math.max(1, Number(e.target.value)) }))
                            }
                          />
                        </label>
                      </div>

                      <div className="form-grid-2" style={{ marginTop: 8 }}>
                        <label className="form-field">
                          <span>経験値 (exp)</span>
                          <input
                            type="number"
                            min={0}
                            className="text-input"
                            value={activeChar.exp}
                            onChange={(e) =>
                              updateCharAt(safeCharIdx, (ch) => ({ ...ch, exp: Math.max(0, Number(e.target.value)) }))
                            }
                          />
                        </label>
                        <label className="form-field">
                          <span>所持金 (gold)</span>
                          <input
                            type="number"
                            min={0}
                            className="text-input"
                            value={activeChar.gold}
                            onChange={(e) =>
                              updateCharAt(safeCharIdx, (ch) => ({ ...ch, gold: Math.max(0, Number(e.target.value)) }))
                            }
                          />
                        </label>
                      </div>

                      <div className="form-field" style={{ marginTop: 8 }}>
                        <span>ステータス (param)</span>
                        <div className="stat-grid-6">
                          {STAT_KEYS.map((sk) => (
                            <label key={sk} className="form-field">
                              <span>{sk.toUpperCase()}</span>
                              <input
                                type="number"
                                min={1}
                                max={30}
                                className="text-input"
                                value={activeChar.param[sk]}
                                onChange={(e) =>
                                  updateCharAt(safeCharIdx, (ch) => ({
                                    ...ch,
                                    param: { ...ch.param, [sk]: Number(e.target.value) }
                                  }))
                                }
                              />
                            </label>
                          ))}
                        </div>
                      </div>

                      <div className="form-field" style={{ marginTop: 10 }}>
                        <div className="panel-header-row">
                          <span>所持品・装備 ({activeChar.items.length}/8)</span>
                          <button
                            type="button"
                            className="mini-btn"
                            disabled={activeChar.items.length >= 8 || refs.items.length === 0}
                            onClick={() =>
                              updateCharAt(safeCharIdx, (ch) => ({
                                ...ch,
                                items: [...ch.items, { itemId: refs.items[0].id, identified: true }]
                              }))
                            }
                          >
                            + アイテム追加
                          </button>
                        </div>
                        <div className="sublist">
                          {activeChar.items.map((it, itemIdx) => {
                            const equipped = activeChar.equipIndices.includes(itemIdx);
                            return (
                              <div key={itemIdx} className="subrow">
                                <select
                                  className="select-input"
                                  style={{ flex: 1 }}
                                  value={it.itemId}
                                  onChange={(e) =>
                                    updateCharAt(safeCharIdx, (ch) => ({
                                      ...ch,
                                      items: ch.items.map((x, j) =>
                                        j === itemIdx ? { ...x, itemId: Number(e.target.value) } : x
                                      )
                                    }))
                                  }
                                >
                                  {refs.items.map((refIt) => (
                                    <option key={refIt.id} value={refIt.id}>
                                      #{refIt.id} {refIt.label}
                                    </option>
                                  ))}
                                </select>
                                <label className="chk-label">
                                  <input
                                    type="checkbox"
                                    checked={equipped}
                                    onChange={(e) =>
                                      updateCharAt(safeCharIdx, (ch) => ({
                                        ...ch,
                                        equipIndices: e.target.checked
                                          ? [...ch.equipIndices, itemIdx].sort((a, b) => a - b)
                                          : ch.equipIndices.filter((x) => x !== itemIdx)
                                      }))
                                    }
                                  />
                                  <span>装備中</span>
                                </label>
                                <label className="chk-label">
                                  <input
                                    type="checkbox"
                                    checked={it.identified}
                                    onChange={(e) =>
                                      updateCharAt(safeCharIdx, (ch) => ({
                                        ...ch,
                                        items: ch.items.map((x, j) =>
                                          j === itemIdx ? { ...x, identified: e.target.checked } : x
                                        )
                                      }))
                                    }
                                  />
                                  <span>鑑定済</span>
                                </label>
                                <button
                                  type="button"
                                  className="mini-btn"
                                  onClick={() =>
                                    updateCharAt(safeCharIdx, (ch) => ({
                                      ...ch,
                                      items: ch.items.filter((_, j) => j !== itemIdx),
                                      equipIndices: ch.equipIndices
                                        .filter((x) => x !== itemIdx)
                                        .map((x) => (x > itemIdx ? x - 1 : x))
                                    }))
                                  }
                                >
                                  ✕
                                </button>
                              </div>
                            );
                          })}
                        </div>
                      </div>

                      <div className="form-field" style={{ marginTop: 10 }}>
                        <span>MP (魔術師 / 僧侶 Lv1〜7、現在=最大を同時設定)</span>
                        <div className="mp-grid-row">
                          <span className="mp-row-lbl">魔術</span>
                          {activeChar.maxmp.mage.map((v, lvIdx) => (
                            <input
                              key={lvIdx}
                              type="number"
                              min={0}
                              max={9}
                              title={`魔術師 Lv${lvIdx + 1} MP`}
                              className="num-input"
                              value={v}
                              onChange={(e) => {
                                const n = Math.max(0, Math.min(9, Number(e.target.value)));
                                updateCharAt(safeCharIdx, (ch) => {
                                  const nextM = ch.maxmp.mage.map((x, j) => (j === lvIdx ? n : x));
                                  return {
                                    ...ch,
                                    mp: { ...ch.mp, mage: nextM },
                                    maxmp: { ...ch.maxmp, mage: nextM }
                                  };
                                });
                              }}
                            />
                          ))}
                        </div>
                        <div className="mp-grid-row">
                          <span className="mp-row-lbl">僧侶</span>
                          {activeChar.maxmp.priest.map((v, lvIdx) => (
                            <input
                              key={lvIdx}
                              type="number"
                              min={0}
                              max={9}
                              title={`僧侶 Lv${lvIdx + 1} MP`}
                              className="num-input"
                              value={v}
                              onChange={(e) => {
                                const n = Math.max(0, Math.min(9, Number(e.target.value)));
                                updateCharAt(safeCharIdx, (ch) => {
                                  const nextP = ch.maxmp.priest.map((x, j) => (j === lvIdx ? n : x));
                                  return {
                                    ...ch,
                                    mp: { ...ch.mp, priest: nextP },
                                    maxmp: { ...ch.maxmp, priest: nextP }
                                  };
                                });
                              }}
                            />
                          ))}
                        </div>
                      </div>

                      <div className="form-field" style={{ marginTop: 10 }}>
                        <span>習得済み呪文 ({activeChar.spells.length})</span>
                        <div className="flag-chips" style={{ maxHeight: 120, overflowY: "auto" }}>
                          {refs.spells.map((sp) => {
                            const has = activeChar.spells.includes(sp.id);
                            return (
                              <button
                                key={sp.id}
                                type="button"
                                className={`chip-btn ${has ? "chip-on" : ""}`}
                                onClick={() =>
                                  updateCharAt(safeCharIdx, (ch) => ({
                                    ...ch,
                                    spells: has
                                      ? ch.spells.filter((x) => x !== sp.id)
                                      : [...ch.spells, sp.id].sort((a, b) => a - b)
                                  }))
                                }
                              >
                                #{sp.id} {sp.label}
                              </button>
                            );
                          })}
                        </div>
                      </div>
                    </div>
                  )}
                </div>
              )}
            </div>

            <div className="form-card">
              <div className="panel-header-row">
                <div className="panel-title">商店 初期在庫 (shopItems)</div>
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
          </div>
        )}
      </div>
      {inspectPic && (
        <PictureInspectModal
          scenarioPath={scenarioPath}
          pictureId={inspectPic.id}
          imageUrl={inspectPic.imageUrl}
          title={inspectPic.label}
          onClose={() => setInspectPic(null)}
        />
      )}
    </div>
  );
};
