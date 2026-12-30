import React, { useState } from "react";
import { editorClient } from "../api/editorClient";
import type {
  AiNpcTestResult,
  AudioAssetEntry,
  PictureAssetEntry
} from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import { FormulaInput } from "./FormulaInput";

export interface EventEditorContext {
  refs: DbReferenceBundle;
  eventIds: number[];
  pictures: PictureAssetEntry[];
  audio: AudioAssetEntry[];
  onPickPicture: (currentId: number | null, onSelect: (id: number) => void) => void;
}

const EVENT_KINDS: Array<{ kind: string; label: string; group: string }> = [
  { kind: "Events", label: "連続実行 (Events)", group: "制御" },
  { kind: "Switch", label: "条件分岐 (Switch)", group: "制御" },
  { kind: "Select", label: "選択肢 (Select)", group: "会話" },
  { kind: "Ask", label: "キーワード質問 (Ask)", group: "会話" },
  { kind: "AiTalk", label: "🤖 AI-NPC会話 (AiTalk)", group: "会話" },
  { kind: "Message", label: "メッセージ (Message)", group: "会話" },
  { kind: "MessageTime", label: "時間待ちメッセージ (MessageTime)", group: "会話" },
  { kind: "FlashMessage", label: "フラッシュ表示 (FlashMessage)", group: "会話" },
  { kind: "ChangeEventFlag", label: "フラグ変更 (ChangeEventFlag)", group: "状態" },
  { kind: "GetItem", label: "アイテム入手 (GetItem)", group: "状態" },
  { kind: "LostItem", label: "アイテム消費 (LostItem)", group: "状態" },
  { kind: "GetGold", label: "ゴールド入手 (GetGold)", group: "状態" },
  { kind: "LostGold", label: "ゴールド消費 (LostGold)", group: "状態" },
  { kind: "ChangeHP", label: "HP 増減 (ChangeHP)", group: "状態" },
  { kind: "GiveTitle", label: "称号付与 (GiveTitle)", group: "状態" },
  { kind: "RemoveTitle", label: "称号削除 (RemoveTitle)", group: "状態" },
  { kind: "StartBattle", label: "強制戦闘 (StartBattle)", group: "戦闘・移動" },
  { kind: "MoveTo", label: "座標ワープ (MoveTo)", group: "戦闘・移動" },
  { kind: "StairsToUpper", label: "上り階段移動 (StairsToUpper)", group: "戦闘・移動" },
  { kind: "StairsToLower", label: "下り階段移動 (StairsToLower)", group: "戦闘・移動" },
  { kind: "ReturnCastle", label: "城へ帰還 (ReturnCastle)", group: "戦闘・移動" },
  { kind: "PlayBGM", label: "BGM 再生 (PlayBGM)", group: "演出" },
  { kind: "PlaySoundEffect", label: "効果音 (PlaySoundEffect)", group: "演出" },
  { kind: "AsSpell", label: "呪文発動 (AsSpell)", group: "演出" },
  { kind: "Reference", label: "別イベント呼出 (Reference)", group: "制御" },
  { kind: "Escape", label: "探索へ戻る (Escape ※キャンセル推奨)", group: "制御" },
  { kind: "End", label: "イベント終了 (End)", group: "制御" }
];

export function defaultEventNode(kind: string, ctx?: EventEditorContext): Record<string, unknown> {
  switch (kind) {
    case "Events":
      return { kind: "Events", steps: [defaultEventNode("Message")] };
    case "Message":
    case "MessageTime":
    case "FlashMessage":
      return { kind, text: { en: "Message text.", jp: "メッセージを入力してください。" } };
    case "Select":
      return {
        kind: "Select",
        text: { en: "Choose:\n^Y)Yes  ^N)No", jp: "選択してください。\n^Y)はい  ^N)いいえ" },
        branches: [
          { match: "y", event: defaultEventNode("Message") },
          { match: "n\n\u001b", event: { kind: "Escape" } }
        ]
      };
    case "Ask":
      return {
        kind: "Ask",
        text: { en: "Speak the keyword:", jp: "合言葉を唱えよ：" },
        answers: [{ keywords: ["dawn", "夜明け"], event: defaultEventNode("Message") }],
        otherwise: { kind: "Escape" }
      };
    case "Switch":
      return {
        kind: "Switch",
        cases: [
          {
            when: { kind: "FormulaCheckParty", formula: "(evf.1 >= 1) * 100" },
            event: defaultEventNode("Message")
          },
          { when: "Otherwise", event: { kind: "Escape" } }
        ]
      };
    case "ChangeEventFlag":
      return { kind: "ChangeEventFlag", index: 1, value: "1" };
    case "GetItem":
      return { kind: "GetItem", target: "All", itemId: String(ctx?.refs.items[0]?.id ?? 1), identified: true };
    case "LostItem":
      return { kind: "LostItem", target: "All", itemId: String(ctx?.refs.items[0]?.id ?? 1) };
    case "GetGold":
    case "LostGold":
      return { kind, amount: "100" };
    case "ChangeHP":
      return { kind: "ChangeHP", target: "All", amount: "-1d6" };
    case "GiveTitle":
    case "RemoveTitle":
      return { kind, title: "Champion" };
    case "StartBattle":
      return {
        kind: "StartBattle",
        enemyId: String(ctx?.refs.enemies[0]?.id ?? 1),
        onWin: defaultEventNode("Message"),
        onRun: { kind: "Escape" }
      };
    case "MoveTo":
    case "StairsToUpper":
    case "StairsToLower":
      return { kind, coord: [0, 0, 0] };
    case "PlayBGM":
      return { kind: "PlayBGM", id: "chime", loop: false };
    case "PlaySoundEffect":
      return { kind: "PlaySoundEffect", id: "fanfare1" };
    case "AsSpell":
      return { kind: "AsSpell", spellId: ctx?.refs.spells[0]?.id ?? 112 };
    case "Reference":
      return { kind: "Reference", eventId: ctx?.eventIds[0] ?? 1 };
    case "AiTalk":
      return {
        kind: "AiTalk",
        profile: {
          id: "npc_new",
          name: { en: "Mysterious Guide", jp: "謎の案内人" },
          prompt: {
            en: "Speak to the guide (Enter empty to return):",
            jp: "案内人に話しかける（空入力で戻る）："
          },
          pic: 1184,
          persona: {
            en: "A calm, knowledgeable dungeon scholar who speaks politely.",
            jp: "穏やかで物知りな迷宮学者。丁寧な口調で話す。"
          },
          background: {
            en: "Explores B1F looking for ancient inscriptions.",
            jp: "B1Fで古い碑文を調査している。"
          },
          forbidden: {
            en: "Never reveal meta game mechanics like flags or item IDs.",
            jp: "イベントフラグやアイテムIDなどのメタ情報は絶対に口にしない。"
          },
          contextRules: [],
          actions: [
            {
              id: "give_hint",
              description: {
                en: "Trigger when the adventurer asks for help or a clue.",
                jp: "冒険者が手がかりや助力を求めたときに発動する。"
              },
              event: {
                kind: "ChangeEventFlag",
                index: 1,
                value: "1"
              }
            }
          ]
        },
        fallback: defaultEventNode("Message")
      };
    default:
      return { kind };
  }
}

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

/* ==================== Visual Condition Builder ==================== */

const FLAG_FORMULA_RE = /^\(\s*evf\.(\d+)\s*(>=|<=|==|=|>|<)\s*(-?\d+)\s*\)\s*\*\s*100$/;

export const ConditionEditor: React.FC<{
  value: unknown;
  ctx: EventEditorContext;
  onChange: (next: unknown) => void;
}> = ({ value, ctx, onChange }) => {
  const isOtherwise = value === "Otherwise";
  const obj = !isOtherwise && value && typeof value === "object" ? (value as Record<string, unknown>) : null;
  const kind = isOtherwise ? "Otherwise" : String(obj?.kind ?? "FormulaCheckParty");

  // Detect simple flag pattern "(evf.N >= V) * 100" so we can present a friendly UI!
  const flagMatch =
    kind === "FormulaCheckParty" && typeof obj?.formula === "string"
      ? FLAG_FORMULA_RE.exec(obj.formula.trim())
      : null;

  const uiMode = isOtherwise
    ? "Otherwise"
    : flagMatch
    ? "SimpleFlag"
    : kind === "PartyHasItem"
    ? "PartyHasItem"
    : kind === "PartyHasTitle"
    ? "PartyHasTitle"
    : kind === "FormulaCheckParty"
    ? "FormulaCheckParty"
    : kind === "FormulaCheckLeader"
    ? "FormulaCheckLeader"
    : "RawJson";

  const switchMode = (nextMode: string) => {
    if (nextMode === "Otherwise") onChange("Otherwise");
    else if (nextMode === "SimpleFlag") onChange({ kind: "FormulaCheckParty", formula: "(evf.1 >= 1) * 100" });
    else if (nextMode === "PartyHasItem")
      onChange({ kind: "PartyHasItem", itemId: ctx.refs.items[0]?.id ?? 1, identified: false });
    else if (nextMode === "PartyHasTitle") onChange({ kind: "PartyHasTitle", title: "Champion" });
    else if (nextMode === "FormulaCheckParty")
      onChange({ kind: "FormulaCheckParty", formula: "(evf.1 >= 1) * 100" });
    else if (nextMode === "FormulaCheckLeader")
      onChange({ kind: "FormulaCheckLeader", formula: "(lv >= 5) * 100" });
  };

  return (
    <div className="cond-editor">
      <select className="select-input" value={uiMode} onChange={(e) => switchMode(e.target.value)}>
        <option value="SimpleFlag">フラグ条件 (evf.N 比較)</option>
        <option value="PartyHasItem">アイテム所持 (PartyHasItem)</option>
        <option value="PartyHasTitle">称号所持 (PartyHasTitle)</option>
        <option value="FormulaCheckParty">確率/自由式・パーティ (FormulaCheckParty)</option>
        <option value="FormulaCheckLeader">確率/自由式・先頭 (FormulaCheckLeader)</option>
        <option value="Otherwise">その他 / デフォルト (Otherwise)</option>
        {uiMode === "RawJson" && <option value="RawJson">複合条件 ({kind})</option>}
      </select>

      {uiMode === "SimpleFlag" && flagMatch && (
        <div className="inline-field">
          <span>evf.</span>
          <input
            type="number"
            min={0}
            className="num-input"
            value={Number(flagMatch[1])}
            onChange={(e) =>
              onChange({
                kind: "FormulaCheckParty",
                formula: `(evf.${Number(e.target.value)} ${flagMatch[2]} ${flagMatch[3]}) * 100`
              })
            }
          />
          <select
            className="select-input"
            value={flagMatch[2]}
            onChange={(e) =>
              onChange({
                kind: "FormulaCheckParty",
                formula: `(evf.${flagMatch[1]} ${e.target.value} ${flagMatch[3]}) * 100`
              })
            }
          >
            <option value=">=">&gt;=</option>
            <option value="=">=</option>
            <option value="<=">&lt;=</option>
            <option value=">">&gt;</option>
            <option value="<">&lt;</option>
          </select>
          <input
            type="number"
            className="num-input"
            value={Number(flagMatch[3])}
            onChange={(e) =>
              onChange({
                kind: "FormulaCheckParty",
                formula: `(evf.${flagMatch[1]} ${flagMatch[2]} ${Number(e.target.value)}) * 100`
              })
            }
          />
          <span className="muted-note" title="エンジン内部では (条件)*100 の確率式として自動生成されます">
            (自動 *100)
          </span>
        </div>
      )}

      {uiMode === "PartyHasItem" && obj && (
        <div className="inline-field">
          <select
            className="select-input"
            value={Number(obj.itemId ?? 0)}
            onChange={(e) => onChange({ ...obj, itemId: Number(e.target.value) })}
          >
            {ctx.refs.items.map((it) => (
              <option key={it.id} value={it.id}>
                #{it.id} {it.label}
              </option>
            ))}
          </select>
          <label className="chk-label">
            <input
              type="checkbox"
              checked={Boolean(obj.identified)}
              onChange={(e) => onChange({ ...obj, identified: e.target.checked })}
            />
            <span>鑑定済のみ</span>
          </label>
        </div>
      )}

      {uiMode === "PartyHasTitle" && obj && (
        <input
          className="text-input"
          value={String(obj.title ?? "")}
          placeholder="称号文字列"
          onChange={(e) => onChange({ ...obj, title: e.target.value })}
        />
      )}

      {(uiMode === "FormulaCheckParty" || uiMode === "FormulaCheckLeader") && obj && (
        <div style={{ flex: 1, minWidth: 200 }}>
          <FormulaInput
            compact
            scope={uiMode === "FormulaCheckParty" ? "party" : "character"}
            value={String(obj.formula ?? "")}
            placeholder="(evf.1 >= 1) * 100"
            onChange={(v) => onChange({ ...obj, formula: v })}
          />
        </div>
      )}

      {uiMode === "RawJson" && (
        <code className="muted-note" style={{ fontSize: 11 }}>
          {JSON.stringify(value)}
        </code>
      )}
    </div>
  );
};

/* ==================== Recursive Event Node Editor ==================== */

interface EventNodeEditorProps {
  node: Record<string, unknown>;
  ctx: EventEditorContext;
  depth?: number;
  label?: string;
  onChange: (next: Record<string, unknown>) => void;
  onDeleteSelf?: () => void;
  onMoveUp?: () => void;
  onMoveDown?: () => void;
}

export const EventNodeEditor: React.FC<EventNodeEditorProps> = ({
  node,
  ctx,
  depth = 0,
  label,
  onChange,
  onDeleteSelf,
  onMoveUp,
  onMoveDown
}) => {
  const [collapsed, setCollapsed] = useState(depth >= 3);
  const [jsonMode, setJsonMode] = useState(false);
  const [rawText, setRawText] = useState("");
  const [rawErr, setRawErr] = useState<string | null>(null);

  const kind = String(node.kind || "Message");

  const toggleJson = () => {
    if (!jsonMode) {
      setRawText(JSON.stringify(node, null, 2));
      setRawErr(null);
      setJsonMode(true);
    } else {
      setJsonMode(false);
    }
  };

  const handleKindChange = (nextKind: string) => {
    if (nextKind === kind) return;
    onChange(defaultEventNode(nextKind, ctx));
  };

  return (
    <div className={`ev-node ev-depth-${Math.min(depth, 4)} ev-kind-${kind.toLowerCase()}`}>
      <div className="ev-node-head">
        <button
          type="button"
          className="ev-collapse-btn"
          onClick={() => setCollapsed((c) => !c)}
          title={collapsed ? "展開" : "折りたたむ"}
        >
          {collapsed ? "▸" : "▾"}
        </button>

        {label && <span className="ev-branch-label">{label}</span>}

        <select
          className="select-input ev-kind-select"
          value={EVENT_KINDS.some((k) => k.kind === kind) ? kind : "__custom__"}
          onChange={(e) => {
            if (e.target.value !== "__custom__") handleKindChange(e.target.value);
          }}
        >
          {EVENT_KINDS.map((k) => (
            <option key={k.kind} value={k.kind}>
              {k.label}
            </option>
          ))}
          {!EVENT_KINDS.some((k) => k.kind === kind) && (
            <option value="__custom__">{kind} (カスタム)</option>
          )}
        </select>

        <div className="ev-node-actions">
          {onMoveUp && (
            <button type="button" className="mini-btn" title="上へ" onClick={onMoveUp}>
              ▲
            </button>
          )}
          {onMoveDown && (
            <button type="button" className="mini-btn" title="下へ" onClick={onMoveDown}>
              ▼
            </button>
          )}
          <button type="button" className="mini-btn" onClick={toggleJson}>
            {jsonMode ? "フォーム" : "JSON"}
          </button>
          {onDeleteSelf && (
            <button type="button" className="mini-btn" title="このノードを削除" onClick={onDeleteSelf}>
              ✕
            </button>
          )}
        </div>
      </div>

      {!collapsed && (
        <div className="ev-node-body">
          {jsonMode ? (
            <div>
              {rawErr && <div className="error-strip">{rawErr}</div>}
              <textarea
                className="json-textarea"
                style={{ height: 180, border: "1px solid var(--border)", borderRadius: 6 }}
                spellCheck={false}
                value={rawText}
                onChange={(e) => {
                  setRawText(e.target.value);
                  try {
                    const p = JSON.parse(e.target.value);
                    if (p && typeof p === "object" && !Array.isArray(p)) {
                      setRawErr(null);
                      onChange(p as Record<string, unknown>);
                    } else {
                      setRawErr("JSON オブジェクトが必要です");
                    }
                  } catch (err) {
                    setRawErr(err instanceof Error ? err.message : "Invalid JSON");
                  }
                }}
              />
            </div>
          ) : (
            <EventNodeFields node={node} kind={kind} ctx={ctx} depth={depth} onChange={onChange} />
          )}
        </div>
      )}
    </div>
  );
};

/* ==================== Kind-Specific Fields ==================== */

const EventNodeFields: React.FC<{
  node: Record<string, unknown>;
  kind: string;
  ctx: EventEditorContext;
  depth: number;
  onChange: (next: Record<string, unknown>) => void;
}> = ({ node, kind, ctx, depth, onChange }) => {
  if (kind === "Message" || kind === "MessageTime" || kind === "FlashMessage") {
    const picNum = typeof node.pic === "number" ? node.pic : null;
    return (
      <div className="ev-fields">
        <div className="form-grid-2">
          <label className="form-field">
            <span>テキスト (日本語)</span>
            <textarea
              className="text-input"
              rows={2}
              value={getLang(node.text, "jp")}
              onChange={(e) => onChange({ ...node, text: setLang(node.text, "jp", e.target.value) })}
            />
          </label>
          <label className="form-field">
            <span>Text (English)</span>
            <textarea
              className="text-input"
              rows={2}
              value={getLang(node.text, "en")}
              onChange={(e) => onChange({ ...node, text: setLang(node.text, "en", e.target.value) })}
            />
          </label>
        </div>
        <div className="inline-field" style={{ marginTop: 6 }}>
          <span>立ち絵 PictureID (任意):</span>
          <input
            type="number"
            className="num-input"
            style={{ width: 78 }}
            value={picNum ?? ""}
            placeholder="なし"
            onChange={(e) => {
              const next = { ...node };
              if (e.target.value === "") delete next.pic;
              else next.pic = Number(e.target.value);
              onChange(next);
            }}
          />
          <button
            type="button"
            className="mini-btn"
            onClick={() => ctx.onPickPicture(picNum, (id) => onChange({ ...node, pic: id }))}
          >
            画像を選ぶ
          </button>
          {kind === "MessageTime" && (
            <>
              <span>待機 ms:</span>
              <input
                type="number"
                className="num-input"
                value={Number(node.ms ?? 1500)}
                onChange={(e) => onChange({ ...node, ms: Number(e.target.value) })}
              />
            </>
          )}
        </div>
      </div>
    );
  }

  if (kind === "Events") {
    const steps = Array.isArray(node.steps) ? (node.steps as Record<string, unknown>[]) : [];
    const swap = (i: number, j: number) => {
      const next = [...steps];
      [next[i], next[j]] = [next[j], next[i]];
      onChange({ ...node, steps: next });
    };
    return (
      <div className="ev-children">
        {steps.map((st, idx) => (
          <EventNodeEditor
            key={idx}
            node={st}
            ctx={ctx}
            depth={depth + 1}
            label={`Step ${idx + 1}`}
            onChange={(u) => onChange({ ...node, steps: steps.map((x, i) => (i === idx ? u : x)) })}
            onDeleteSelf={() => onChange({ ...node, steps: steps.filter((_, i) => i !== idx) })}
            onMoveUp={idx > 0 ? () => swap(idx, idx - 1) : undefined}
            onMoveDown={idx < steps.length - 1 ? () => swap(idx, idx + 1) : undefined}
          />
        ))}
        <button
          type="button"
          className="mini-btn"
          onClick={() => onChange({ ...node, steps: [...steps, defaultEventNode("Message")] })}
        >
          + ステップを追加
        </button>
      </div>
    );
  }

  if (kind === "Select") {
    const branches = Array.isArray(node.branches)
      ? (node.branches as Array<{ match: string; event: Record<string, unknown> }>)
      : [];
    return (
      <div className="ev-fields">
        <div className="form-grid-2">
          <label className="form-field">
            <span>質問テキスト (日本語 / ^Y)はい ^N)いいえ 等)</span>
            <textarea
              className="text-input"
              rows={2}
              value={getLang(node.text, "jp")}
              onChange={(e) => onChange({ ...node, text: setLang(node.text, "jp", e.target.value) })}
            />
          </label>
          <label className="form-field">
            <span>Prompt (English)</span>
            <textarea
              className="text-input"
              rows={2}
              value={getLang(node.text, "en")}
              onChange={(e) => onChange({ ...node, text: setLang(node.text, "en", e.target.value) })}
            />
          </label>
        </div>

        <div className="ev-children" style={{ marginTop: 8 }}>
          {branches.map((br, idx) => (
            <div key={idx} className="ev-branch-card">
              <div className="ev-branch-head">
                <label className="inline-field">
                  <span>入力キー (match):</span>
                  <input
                    className="text-input mono-input"
                    style={{ width: 110 }}
                    value={br.match.replace(/\n/g, "\\n").replace(/\u001b/g, "\\e")}
                    onChange={(e) => {
                      const decoded = e.target.value.replace(/\\n/g, "\n").replace(/\\e/g, "\u001b");
                      onChange({
                        ...node,
                        branches: branches.map((b, i) => (i === idx ? { ...b, match: decoded } : b))
                      });
                    }}
                  />
                </label>
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() => onChange({ ...node, branches: branches.filter((_, i) => i !== idx) })}
                >
                  分岐削除
                </button>
              </div>
              <EventNodeEditor
                node={br.event || { kind: "Escape" }}
                ctx={ctx}
                depth={depth + 1}
                onChange={(u) =>
                  onChange({
                    ...node,
                    branches: branches.map((b, i) => (i === idx ? { ...b, event: u } : b))
                  })
                }
              />
            </div>
          ))}
          <button
            type="button"
            className="mini-btn"
            onClick={() =>
              onChange({
                ...node,
                branches: [...branches, { match: "a", event: defaultEventNode("Message") }]
              })
            }
          >
            + 選択肢分岐を追加
          </button>
        </div>
      </div>
    );
  }

  if (kind === "Switch") {
    const cases = Array.isArray(node.cases)
      ? (node.cases as Array<{ when: unknown; event: Record<string, unknown> }>)
      : [];
    return (
      <div className="ev-children">
        {cases.map((cs, idx) => (
          <div key={idx} className="ev-branch-card">
            <div className="ev-branch-head">
              <span className="ev-branch-label">条件 {idx + 1}</span>
              <ConditionEditor
                value={cs.when}
                ctx={ctx}
                onChange={(w) =>
                  onChange({
                    ...node,
                    cases: cases.map((c, i) => (i === idx ? { ...c, when: w } : c))
                  })
                }
              />
              <button
                type="button"
                className="mini-btn"
                onClick={() => onChange({ ...node, cases: cases.filter((_, i) => i !== idx) })}
              >
                削除
              </button>
            </div>
            <EventNodeEditor
              node={cs.event || { kind: "Escape" }}
              ctx={ctx}
              depth={depth + 1}
              onChange={(u) =>
                onChange({
                  ...node,
                  cases: cases.map((c, i) => (i === idx ? { ...c, event: u } : c))
                })
              }
            />
          </div>
        ))}
        <button
          type="button"
          className="mini-btn"
          onClick={() =>
            onChange({
              ...node,
              cases: [
                ...cases,
                { when: { kind: "FormulaCheckParty", formula: "(evf.1 >= 1) * 100" }, event: defaultEventNode("Message") }
              ]
            })
          }
        >
          + 分岐ケースを追加
        </button>
      </div>
    );
  }

  if (kind === "ChangeEventFlag") {
    return (
      <div className="inline-field">
        <span>フラグ番号 (evf.):</span>
        <input
          type="number"
          min={0}
          className="num-input"
          value={Number(node.index ?? 1)}
          onChange={(e) => onChange({ ...node, index: Number(e.target.value) })}
        />
        <span>設定値 (式可):</span>
        <input
          className="text-input mono-input"
          style={{ width: 120 }}
          value={String(node.value ?? "1")}
          onChange={(e) => onChange({ ...node, value: e.target.value })}
        />
      </div>
    );
  }

  if (kind === "GetItem" || kind === "LostItem") {
    return (
      <div className="inline-field" style={{ flexWrap: "wrap" }}>
        <span>アイテム:</span>
        <select
          className="select-input"
          value={String(node.itemId ?? "")}
          onChange={(e) => onChange({ ...node, itemId: e.target.value })}
        >
          {ctx.refs.items.map((it) => (
            <option key={it.id} value={String(it.id)}>
              #{it.id} {it.label}
            </option>
          ))}
        </select>
        <span>対象:</span>
        <select
          className="select-input"
          value={String(node.target ?? "All")}
          onChange={(e) => onChange({ ...node, target: e.target.value })}
        >
          <option value="All">パーティ全体 (All)</option>
          <option value="Leader">先頭 (Leader)</option>
        </select>
        {kind === "GetItem" && (
          <label className="chk-label">
            <input
              type="checkbox"
              checked={node.identified !== false}
              onChange={(e) => onChange({ ...node, identified: e.target.checked })}
            />
            <span>鑑定済で入手</span>
          </label>
        )}
      </div>
    );
  }

  if (kind === "GetGold" || kind === "LostGold" || kind === "ChangeHP") {
    return (
      <div className="form-field">
        <span>量 (式可):</span>
        <FormulaInput
          compact
          scope="character"
          value={String(node.amount ?? "100")}
          onChange={(v) => onChange({ ...node, amount: v })}
        />
      </div>
    );
  }

  if (kind === "GiveTitle" || kind === "RemoveTitle") {
    return (
      <label className="inline-field">
        <span>称号:</span>
        <input
          className="text-input"
          value={String(node.title ?? "")}
          onChange={(e) => onChange({ ...node, title: e.target.value })}
        />
      </label>
    );
  }

  if (kind === "StartBattle") {
    return (
      <div className="ev-fields">
        <div className="inline-field" style={{ marginBottom: 8 }}>
          <span>敵グループ (enemyId):</span>
          <select
            className="select-input"
            value={String(node.enemyId ?? "")}
            onChange={(e) => onChange({ ...node, enemyId: e.target.value })}
          >
            {ctx.refs.enemies.map((en) => (
              <option key={en.id} value={String(en.id)}>
                #{en.id} {en.label}
              </option>
            ))}
          </select>
        </div>
        <div className="ev-children">
          <EventNodeEditor
            node={(node.onWin as Record<string, unknown>) || { kind: "End" }}
            ctx={ctx}
            depth={depth + 1}
            label="勝利時 (onWin)"
            onChange={(u) => onChange({ ...node, onWin: u })}
          />
          <EventNodeEditor
            node={(node.onRun as Record<string, unknown>) || { kind: "Escape" }}
            ctx={ctx}
            depth={depth + 1}
            label="逃走時 (onRun)"
            onChange={(u) => onChange({ ...node, onRun: u })}
          />
        </div>
      </div>
    );
  }

  if (kind === "MoveTo" || kind === "StairsToUpper" || kind === "StairsToLower") {
    const coord = Array.isArray(node.coord) ? (node.coord as number[]) : [0, 0, 0];
    return (
      <div className="inline-field">
        <span>移動先座標: X</span>
        <input
          type="number"
          className="num-input"
          value={coord[0] ?? 0}
          onChange={(e) => onChange({ ...node, coord: [Number(e.target.value), coord[1] ?? 0, coord[2] ?? 0] })}
        />
        <span>Y</span>
        <input
          type="number"
          className="num-input"
          value={coord[1] ?? 0}
          onChange={(e) => onChange({ ...node, coord: [coord[0] ?? 0, Number(e.target.value), coord[2] ?? 0] })}
        />
        <span>Z (0=B1F)</span>
        <input
          type="number"
          className="num-input"
          value={coord[2] ?? 0}
          onChange={(e) => onChange({ ...node, coord: [coord[0] ?? 0, coord[1] ?? 0, Number(e.target.value)] })}
        />
      </div>
    );
  }

  if (kind === "PlayBGM" || kind === "PlaySoundEffect") {
    return (
      <div className="inline-field">
        <span>音声 ID / ファイル名:</span>
        <input
          className="text-input mono-input"
          value={String(node.id ?? "")}
          onChange={(e) => onChange({ ...node, id: e.target.value })}
          list="hiz-audio-list"
        />
        <datalist id="hiz-audio-list">
          {ctx.audio.map((a) => (
            <option key={a.file} value={a.name.replace(/\.[^.]+$/, "")}>
              {a.file}
            </option>
          ))}
        </datalist>
        {kind === "PlayBGM" && (
          <label className="chk-label">
            <input
              type="checkbox"
              checked={Boolean(node.loop)}
              onChange={(e) => onChange({ ...node, loop: e.target.checked })}
            />
            <span>ループ</span>
          </label>
        )}
      </div>
    );
  }

  if (kind === "AsSpell") {
    return (
      <div className="inline-field">
        <span>呪文:</span>
        <select
          className="select-input"
          value={Number(node.spellId ?? 0)}
          onChange={(e) => onChange({ ...node, spellId: Number(e.target.value) })}
        >
          {ctx.refs.spells.map((sp) => (
            <option key={sp.id} value={sp.id}>
              #{sp.id} {sp.label}
            </option>
          ))}
        </select>
      </div>
    );
  }

  if (kind === "Reference") {
    return (
      <div className="inline-field">
        <span>呼出イベント ID:</span>
        <select
          className="select-input"
          value={Number(node.eventId ?? 0)}
          onChange={(e) => onChange({ ...node, eventId: Number(e.target.value) })}
        >
          {ctx.eventIds.map((eid) => (
            <option key={eid} value={eid}>
              Event #{eid}
            </option>
          ))}
        </select>
      </div>
    );
  }

  if (kind === "Escape") {
    return <div className="muted-note">座標移動せず、そのマスの通常探索へ安全に戻ります（キャンセル分岐に推奨）。</div>;
  }

  if (kind === "End") {
    return <div className="muted-note">イベントブロックを終了します（マス滞在時は再トリガーされるためキャンセル時は Escape を推奨）。</div>;
  }

  if (kind === "ReturnCastle") {
    return <div className="muted-note">パーティを城下町へ帰還させます。</div>;
  }

  if (kind === "AiTalk") {
    return <AiTalkEditor node={node} ctx={ctx} depth={depth} onChange={onChange} />;
  }

  return (
    <div className="muted-note">
      種別 <code>{kind}</code>（右上の「JSON」ボタンで全プロパティを直接編集できます）
    </div>
  );
};

/* ==================== Dedicated AiTalk NPC Studio Panel ==================== */

const AiTalkEditor: React.FC<{
  node: Record<string, unknown>;
  ctx: EventEditorContext;
  depth: number;
  onChange: (next: Record<string, unknown>) => void;
}> = ({ node, ctx, depth, onChange }) => {
  const profile = (node.profile && typeof node.profile === "object"
    ? node.profile
    : {}) as Record<string, unknown>;
  const contextRules = Array.isArray(profile.contextRules)
    ? (profile.contextRules as Array<{ when: unknown; fact: unknown }>)
    : [];
  const actions = Array.isArray(profile.actions)
    ? (profile.actions as Array<{ id: string; description: unknown; event?: Record<string, unknown> }>)
    : [];
  const picId = typeof profile.pic === "number" ? profile.pic : null;

  const [testText, setTestText] = useState("こんにちは。この迷宮について教えて。");
  const [testing, setTesting] = useState(false);
  const [testRes, setTestRes] = useState<AiNpcTestResult | null>(null);
  const [testErr, setTestErr] = useState<string | null>(null);

  const updateProfile = (patch: Record<string, unknown>) => {
    onChange({ ...node, profile: { ...profile, ...patch } });
  };

  const runLiveTest = async () => {
    if (!testText.trim()) return;
    setTesting(true);
    setTestErr(null);
    try {
      const r = await editorClient.testAiNpc({
        profile,
        playerText: testText.trim(),
        language: "JPN"
      });
      setTestRes(r);
    } catch (err) {
      setTestErr(err instanceof Error ? err.message : String(err));
    } finally {
      setTesting(false);
    }
  };

  return (
    <div className="aitalk-panel">
      <div className="form-grid-3">
        <label className="form-field">
          <span>NPC ID (記憶スロット識別)</span>
          <input
            className="text-input mono-input"
            value={String(profile.id ?? "")}
            onChange={(e) => updateProfile({ id: e.target.value })}
          />
        </label>
        <label className="form-field">
          <span>名前 (日本語)</span>
          <input
            className="text-input"
            value={getLang(profile.name, "jp")}
            onChange={(e) => updateProfile({ name: setLang(profile.name, "jp", e.target.value) })}
          />
        </label>
        <label className="form-field">
          <span>Name (English)</span>
          <input
            className="text-input"
            value={getLang(profile.name, "en")}
            onChange={(e) => updateProfile({ name: setLang(profile.name, "en", e.target.value) })}
          />
        </label>
      </div>

      <div className="form-grid-2" style={{ marginTop: 8 }}>
        <label className="form-field">
          <span>入力プロンプト (日本語)</span>
          <input
            className="text-input"
            value={getLang(profile.prompt, "jp")}
            onChange={(e) => updateProfile({ prompt: setLang(profile.prompt, "jp", e.target.value) })}
          />
        </label>
        <div className="form-field">
          <span>立ち絵 PictureID</span>
          <div className="inline-field">
            <input
              type="number"
              className="num-input"
              style={{ width: 80 }}
              value={picId ?? ""}
              onChange={(e) =>
                updateProfile({ pic: e.target.value === "" ? null : Number(e.target.value) })
              }
            />
            <button
              type="button"
              className="mini-btn"
              onClick={() => ctx.onPickPicture(picId, (id) => updateProfile({ pic: id }))}
            >
              画像を選ぶ
            </button>
          </div>
        </div>
      </div>

      <div className="form-grid-2" style={{ marginTop: 8 }}>
        <label className="form-field">
          <span>性格・口調 (persona JP)</span>
          <textarea
            className="text-input"
            rows={3}
            value={getLang(profile.persona, "jp")}
            onChange={(e) => updateProfile({ persona: setLang(profile.persona, "jp", e.target.value) })}
          />
        </label>
        <label className="form-field">
          <span>背景知識 (background JP)</span>
          <textarea
            className="text-input"
            rows={3}
            value={getLang(profile.background, "jp")}
            onChange={(e) => updateProfile({ background: setLang(profile.background, "jp", e.target.value) })}
          />
        </label>
      </div>

      <label className="form-field" style={{ marginTop: 8 }}>
        <span>禁止事項・ネタバレ制限 (forbidden JP)</span>
        <textarea
          className="text-input"
          rows={2}
          value={getLang(profile.forbidden, "jp")}
          onChange={(e) => updateProfile({ forbidden: setLang(profile.forbidden, "jp", e.target.value) })}
        />
      </label>

      {/* Context Rules */}
      <div className="aitalk-sub">
        <div className="panel-header-row">
          <span className="sub-label">動的コンテキスト条件 (contextRules: {contextRules.length})</span>
          <button
            type="button"
            className="mini-btn"
            onClick={() =>
              updateProfile({
                contextRules: [
                  ...contextRules,
                  {
                    when: { kind: "FormulaCheckParty", formula: "(evf.1 >= 1) * 100" },
                    fact: { en: "The gate is open.", jp: "北の門はすでに開いている。" }
                  }
                ]
              })
            }
          >
            + 条件追加
          </button>
        </div>
        {contextRules.map((cr, idx) => (
          <div key={idx} className="subcard" style={{ marginBottom: 6 }}>
            <div className="ev-branch-head">
              <ConditionEditor
                value={cr.when}
                ctx={ctx}
                onChange={(w) =>
                  updateProfile({
                    contextRules: contextRules.map((x, i) => (i === idx ? { ...x, when: w } : x))
                  })
                }
              />
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  updateProfile({ contextRules: contextRules.filter((_, i) => i !== idx) })
                }
              >
                ✕
              </button>
            </div>
            <input
              className="text-input"
              style={{ width: "100%", marginTop: 4 }}
              placeholder="条件成立時に AI へ渡す事実 (日本語)"
              value={getLang(cr.fact, "jp")}
              onChange={(e) =>
                updateProfile({
                  contextRules: contextRules.map((x, i) =>
                    i === idx ? { ...x, fact: setLang(x.fact, "jp", e.target.value) } : x
                  )
                })
              }
            />
          </div>
        ))}
      </div>

      {/* Whitelisted AI Actions */}
      <div className="aitalk-sub">
        <div className="panel-header-row">
          <span className="sub-label">許可アクション (actions: {actions.length})</span>
          <button
            type="button"
            className="mini-btn"
            onClick={() =>
              updateProfile({
                actions: [
                  ...actions,
                  {
                    id: `action_${actions.length + 1}`,
                    description: { en: "Trigger condition...", jp: "発動条件の説明..." },
                    event: defaultEventNode("ChangeEventFlag")
                  }
                ]
              })
            }
          >
            + アクション追加
          </button>
        </div>
        {actions.map((act, idx) => (
          <div key={idx} className="ev-branch-card" style={{ marginBottom: 6 }}>
            <div className="subrow" style={{ marginBottom: 6 }}>
              <input
                className="text-input mono-input"
                style={{ width: 140 }}
                placeholder="action_id"
                value={act.id}
                onChange={(e) =>
                  updateProfile({
                    actions: actions.map((a, i) => (i === idx ? { ...a, id: e.target.value } : a))
                  })
                }
              />
              <input
                className="text-input"
                style={{ flex: 1 }}
                placeholder="AI がいつこのアクションを発動すべきか（日本語説明）"
                value={getLang(act.description, "jp")}
                onChange={(e) =>
                  updateProfile({
                    actions: actions.map((a, i) =>
                      i === idx ? { ...a, description: setLang(a.description, "jp", e.target.value) } : a
                    )
                  })
                }
              />
              <button
                type="button"
                className="mini-btn"
                onClick={() => updateProfile({ actions: actions.filter((_, i) => i !== idx) })}
              >
                ✕
              </button>
            </div>
            <EventNodeEditor
              node={act.event || { kind: "End" }}
              ctx={ctx}
              depth={depth + 1}
              label={`発動イベント (${act.id})`}
              onChange={(u) =>
                updateProfile({
                  actions: actions.map((a, i) => (i === idx ? { ...a, event: u } : a))
                })
              }
            />
          </div>
        ))}
      </div>

      {/* Live AI Test Sandbox */}
      <div className="aitalk-sandbox">
        <div className="panel-title">🤖 ライブ試運転（設定中の LLM で応答テスト）</div>
        <div className="subrow">
          <input
            className="text-input"
            style={{ flex: 1 }}
            value={testText}
            placeholder="プレイヤーの発言を入力..."
            onChange={(e) => setTestText(e.target.value)}
            onKeyDown={(e) => {
              if (e.key === "Enter") void runLiveTest();
            }}
          />
          <button type="button" className="btn btn-primary" disabled={testing} onClick={() => void runLiveTest()}>
            {testing ? "応答中..." : "話しかける"}
          </button>
        </div>
        {testErr && <div className="error-strip" style={{ marginTop: 6 }}>{testErr}</div>}
        {testRes && (
          <div className="sandbox-result">
            {!testRes.aiEnabled ? (
              <div className="muted-note">{testRes.message}</div>
            ) : (
              <>
                <div className="sandbox-meta">
                  <span>
                    {testRes.provider} / {testRes.model}
                  </span>
                  {testRes.action && <span className="mini-tag tag-custom">action: {testRes.action}</span>}
                  {testRes.fallback && <span className="mini-tag">fallback</span>}
                </div>
                <div className="sandbox-reply">{testRes.reply}</div>
                {testRes.memoryNote && (
                  <div className="muted-note">記憶メモ: {testRes.memoryNote}</div>
                )}
              </>
            )}
          </div>
        )}
      </div>

      {/* Fallback Event */}
      <div style={{ marginTop: 8 }}>
        <EventNodeEditor
          node={(node.fallback as Record<string, unknown>) || { kind: "Escape" }}
          ctx={ctx}
          depth={depth + 1}
          label="AI未設定/オフライン時フォールバック (fallback)"
          onChange={(u) => onChange({ ...node, fallback: u })}
        />
      </div>
    </div>
  );
};
