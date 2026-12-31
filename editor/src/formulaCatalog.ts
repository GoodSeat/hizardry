export type FormulaScope =
  | "none"
  | "character"
  | "character_base"
  | "character_mp"
  | "actor_vs_target"
  | "party";

export interface FormulaVarDoc {
  name: string;
  label: string;
  defaultVal: number;
  min?: number;
  max?: number;
}

const CHAR_BASE_VARS: FormulaVarDoc[] = [
  { name: "lv", label: "レベル", defaultVal: 5, min: 1, max: 99 },
  { name: "hp", label: "現在HP", defaultVal: 30, min: 0, max: 9999 },
  { name: "maxhp", label: "最大HP", defaultVal: 30, min: 1, max: 9999 },
  { name: "pos", label: "隊列(0〜5)", defaultVal: 0, min: 0, max: 5 },
  { name: "age", label: "年齢", defaultVal: 20, min: 1, max: 999 },
  { name: "exp", label: "経験値", defaultVal: 1000, min: 0 },
  { name: "gold", label: "所持金", defaultVal: 500, min: 0 },
  { name: "marks", label: "撃破数", defaultVal: 10, min: 0 },
  { name: "rips", label: "死亡回数", defaultVal: 0, min: 0 }
];

const CHAR_STAT_VARS: FormulaVarDoc[] = [
  { name: "str", label: "力", defaultVal: 12, min: 1, max: 30 },
  { name: "iq", label: "知恵", defaultVal: 12, min: 1, max: 30 },
  { name: "pie", label: "信仰心", defaultVal: 12, min: 1, max: 30 },
  { name: "vit", label: "生命力", defaultVal: 12, min: 1, max: 30 },
  { name: "agi", label: "素早さ", defaultVal: 12, min: 1, max: 30 },
  { name: "luk", label: "運の強さ", defaultVal: 12, min: 1, max: 30 },
  { name: "ac", label: "AC", defaultVal: 6, min: -20, max: 20 }
];

const OPPONENT_VARS: FormulaVarDoc[] = [
  { name: "o.lv", label: "対象LV", defaultVal: 3, min: 1, max: 99 },
  { name: "o.hp", label: "対象現在HP", defaultVal: 20, min: 0, max: 9999 },
  { name: "o.maxhp", label: "対象最大HP", defaultVal: 20, min: 1, max: 9999 },
  { name: "o.ac", label: "対象AC", defaultVal: 8, min: -20, max: 20 },
  { name: "o.str", label: "対象 力", defaultVal: 10, min: 1, max: 30 },
  { name: "o.iq", label: "対象 知恵", defaultVal: 10, min: 1, max: 30 },
  { name: "o.pie", label: "対象 信仰", defaultVal: 10, min: 1, max: 30 },
  { name: "o.vit", label: "対象 生命", defaultVal: 10, min: 1, max: 30 },
  { name: "o.agi", label: "対象 素早さ", defaultVal: 10, min: 1, max: 30 },
  { name: "o.luk", label: "対象 運", defaultVal: 10, min: 1, max: 30 }
];

const PARTY_VARS: FormulaVarDoc[] = [
  { name: "partySize", label: "パーティ人数", defaultVal: 6, min: 1, max: 6 },
  { name: "enemyCount", label: "生存敵数", defaultVal: 3, min: 0, max: 36 },
  { name: "floor", label: "現在階層(1〜)", defaultVal: 1, min: 1, max: 99 },
  { name: "partyLvSum", label: "味方LV合計", defaultVal: 30, min: 1, max: 999 },
  { name: "enemyLvSum", label: "敵LV合計", defaultVal: 15, min: 0, max: 999 },
  { name: "demoralized", label: "敵意気消沈(0/1)", defaultVal: 0, min: 0, max: 1 },
  { name: "evf.0", label: "イベントフラグ(0〜99)", defaultVal: 0 }
];

const EXTRA_VARS: FormulaVarDoc[] = [
  { name: "mlv", label: "呪文LV(1〜7)", defaultVal: 1, min: 1, max: 7 },
  { name: "num", label: "現在グループ数", defaultVal: 1, min: 1, max: 9 },
  { name: "value", label: "元の値", defaultVal: 10 },
  { name: "itemLv", label: "アイテムLV", defaultVal: 1, min: 1, max: 20 }
];

const ALL_VAR_MAP = new Map<string, FormulaVarDoc>(
  [...CHAR_BASE_VARS, ...CHAR_STAT_VARS, ...OPPONENT_VARS, ...PARTY_VARS, ...EXTRA_VARS].map((v) => [
    v.name,
    v
  ])
);

export function getFormulaVarDoc(varName: string): FormulaVarDoc {
  const found = ALL_VAR_MAP.get(varName);
  if (found) return found;
  if (varName.startsWith("evf.")) {
    const idx = varName.slice(4);
    return { name: varName, label: `フラグ#${idx}`, defaultVal: 0 };
  }
  return { name: varName, label: varName, defaultVal: 1 };
}

export interface FormulaScopeSpec {
  title: string;
  groups: Array<{ heading: string; vars: FormulaVarDoc[] }>;
  note?: string;
}

export function getFormulaScopeSpec(scope?: FormulaScope): FormulaScopeSpec {
  switch (scope) {
    case "none":
      return {
        title: "使用可能な変数: なし（定数・ダイスのみ）",
        groups: [],
        note: "この項目ではキャラクター変数は参照されず、定数とダイス式のみが評価されます。"
      };
    case "character_base":
      return {
        title: "使用可能な変数（基本ステータス / AC計算用）",
        groups: [{ heading: "キャラクター基本値", vars: CHAR_BASE_VARS }],
        note: "AC循環参照を防ぐため、ac・str〜luk は参照できません。"
      };
    case "character_mp":
      return {
        title: "使用可能な変数（キャラクター + 呪文LV）",
        groups: [
          { heading: "能力・LV", vars: [CHAR_BASE_VARS[0], EXTRA_VARS[0], ...CHAR_STAT_VARS] },
          { heading: "その他", vars: CHAR_BASE_VARS.slice(1) }
        ]
      };
    case "actor_vs_target":
      return {
        title: "使用可能な変数（行動者 vs 対象）",
        groups: [
          {
            heading: "行動者（自分）",
            vars: [CHAR_BASE_VARS[0], ...CHAR_STAT_VARS, CHAR_BASE_VARS[1], CHAR_BASE_VARS[2]]
          },
          { heading: "対象（相手: o.*）", vars: OPPONENT_VARS }
        ]
      };
    case "party":
      return {
        title: "使用可能な変数（パーティ・迷宮・イベントフラグ）",
        groups: [{ heading: "パーティ / 環境", vars: PARTY_VARS }],
        note: "イベントフラグは evf.0 〜 evf.99 を指定できます。"
      };
    case "character":
    default:
      return {
        title: "使用可能な変数（キャラクター単体）",
        groups: [
          { heading: "主要ステータス", vars: [CHAR_BASE_VARS[0], ...CHAR_STAT_VARS] },
          { heading: "その他", vars: CHAR_BASE_VARS.slice(1) }
        ]
      };
  }
}
