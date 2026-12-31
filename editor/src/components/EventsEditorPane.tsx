import React, { useEffect, useMemo, useState } from "react";
import type {
  AudioAssetEntry,
  Direction,
  EventEntry,
  EventMapHook,
  EventPosHook,
  EventsFileData,
  MazeHeaderInfo,
  PictureAssetEntry
} from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";
import {
  defaultEventNode,
  EventNodeEditor,
  type EventEditorContext
} from "./EventNodeEditor";
import { PicturePickerModal } from "./PicturePickerModal";

interface EventsEditorPaneProps {
  scenarioPath: string;
  data: EventsFileData;
  mazes: MazeHeaderInfo[];
  refs: DbReferenceBundle;
  pictures: PictureAssetEntry[];
  audio: AudioAssetEntry[];
  initialEventId: number | null;
  busy: boolean;
  onDirtyChange: (dirty: boolean) => void;
  onUpsertEvent: (id: number, body: Record<string, unknown>, summary?: string) => Promise<void>;
  onDeleteEvent: (id: number) => Promise<void>;
  onSaveHooks: (hooks: {
    eventMap: EventMapHook[];
    eventMapDir: EventPosHook[];
    eventInspect: EventPosHook[];
    castleReturnEventId: number | null;
  }) => Promise<void>;
  onJumpToCoord: (z: number, x: number, y: number) => void;
  onOpenRawJson: () => void;
  onRefreshAssets: () => Promise<void>;
}

function nextEventId(events: EventEntry[]): number {
  let max = 0;
  for (const e of events) if (e.id > max) max = e.id;
  return max + 1;
}

function collectEventKinds(node: unknown, out: Set<string>): void {
  if (!node || typeof node !== "object") return;
  if (Array.isArray(node)) {
    for (const item of node) collectEventKinds(item, out);
    return;
  }
  const rec = node as Record<string, unknown>;
  if (typeof rec.kind === "string") out.add(rec.kind);
  for (const v of Object.values(rec)) {
    if (v && typeof v === "object") collectEventKinds(v, out);
  }
}

export const EventsEditorPane: React.FC<EventsEditorPaneProps> = ({
  scenarioPath,
  data,
  mazes,
  refs,
  pictures,
  audio,
  initialEventId,
  busy,
  onDirtyChange,
  onUpsertEvent,
  onDeleteEvent,
  onSaveHooks,
  onJumpToCoord,
  onOpenRawJson,
  onRefreshAssets
}) => {
  const [subTab, setSubTab] = useState<"tree" | "hooks">("tree");
  const [search, setSearch] = useState("");
  const [hookFilter, setHookFilter] = useState<string>("all");
  const [floorFilter, setFloorFilter] = useState<string>("all");
  const [kindFilter, setKindFilter] = useState<string>("all");
  const [selectedId, setSelectedId] = useState<number | null>(initialEventId);
  const [draftId, setDraftId] = useState<number>(1);
  const [draftBody, setDraftBody] = useState<Record<string, unknown> | null>(null);
  const [origStr, setOrigStr] = useState<string>("");

  // Hooks draft
  const [hooksDraft, setHooksDraft] = useState<{
    eventMap: EventMapHook[];
    eventMapDir: EventPosHook[];
    eventInspect: EventPosHook[];
    castleReturnEventId: number | null;
  }>({
    eventMap: data.eventMap,
    eventMapDir: data.eventMapDir,
    eventInspect: data.eventInspect,
    castleReturnEventId: data.castleReturnEventId
  });
  const [origHooksStr, setOrigHooksStr] = useState("");

  // Picture picker modal state
  const [picModal, setPicModal] = useState<{
    currentId: number | null;
    onSelect: (id: number) => void;
  } | null>(null);

  const eventIds = useMemo(() => data.events.map((e) => e.id), [data.events]);

  const hooksByEventId = useMemo(() => {
    const map = new Map<number, Array<{ kind: string; x: number; y: number; z: number; dir?: string }>>();
    const push = (id: number, item: { kind: string; x: number; y: number; z: number; dir?: string }) => {
      const arr = map.get(id) || [];
      arr.push(item);
      map.set(id, arr);
    };
    for (const h of data.eventMap) push(h.eventId, { kind: "enter", x: h.coord[0], y: h.coord[1], z: h.coord[2] });
    for (const h of data.eventMapDir)
      push(h.eventId, { kind: "dir", x: h.position.x, y: h.position.y, z: h.position.z, dir: h.position.direction });
    for (const h of data.eventInspect)
      push(h.eventId, { kind: "inspect", x: h.position.x, y: h.position.y, z: h.position.z, dir: h.position.direction });
    return map;
  }, [data.eventMap, data.eventMapDir, data.eventInspect]);

  const selectEntry = (e: EventEntry) => {
    const clone = JSON.parse(JSON.stringify(e.body)) as Record<string, unknown>;
    setSelectedId(e.id);
    setDraftId(e.id);
    setDraftBody(clone);
    setOrigStr(JSON.stringify({ id: e.id, body: clone }));
    onDirtyChange(false);
  };

  useEffect(() => {
    const hClone = {
      eventMap: JSON.parse(JSON.stringify(data.eventMap)) as EventMapHook[],
      eventMapDir: JSON.parse(JSON.stringify(data.eventMapDir)) as EventPosHook[],
      eventInspect: JSON.parse(JSON.stringify(data.eventInspect)) as EventPosHook[],
      castleReturnEventId: data.castleReturnEventId
    };
    setHooksDraft(hClone);
    setOrigHooksStr(JSON.stringify(hClone));

    const targetId = initialEventId ?? selectedId;
    const found = data.events.find((e) => e.id === targetId) || data.events[0] || null;
    if (found) {
      selectEntry(found);
    } else {
      setSelectedId(null);
      setDraftBody(null);
      setOrigStr("");
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [data.revision, initialEventId]);

  const treeDirty = draftBody !== null && JSON.stringify({ id: draftId, body: draftBody }) !== origStr;
  const hooksDirty = JSON.stringify(hooksDraft) !== origHooksStr;

  useEffect(() => {
    onDirtyChange(subTab === "tree" ? treeDirty : hooksDirty);
  }, [subTab, treeDirty, hooksDirty, onDirtyChange]);

  const ctx: EventEditorContext = useMemo(
    () => ({
      refs,
      eventIds,
      pictures,
      audio,
      onPickPicture: (currentId, onSelect) => setPicModal({ currentId, onSelect })
    }),
    [refs, eventIds, pictures, audio]
  );

  const kindsByEventId = useMemo(() => {
    const map = new Map<number, Set<string>>();
    for (const e of data.events) {
      const s = new Set<string>();
      collectEventKinds(e.body, s);
      map.set(e.id, s);
    }
    return map;
  }, [data.events]);

  const hasActiveFilter =
    search.trim() !== "" || hookFilter !== "all" || floorFilter !== "all" || kindFilter !== "all";

  const resetFilters = () => {
    setSearch("");
    setHookFilter("all");
    setFloorFilter("all");
    setKindFilter("all");
  };

  const filteredEvents = useMemo(() => {
    const q = search.trim().toLowerCase();
    return data.events.filter((e) => {
      if (q) {
        const kind = String(e.body.kind || "").toLowerCase();
        const s = JSON.stringify(e.body).toLowerCase();
        if (!String(e.id).includes(q) && !kind.includes(q) && !s.includes(q)) return false;
      }

      const pins = hooksByEventId.get(e.id) || [];
      const isCastleRet = data.castleReturnEventId === e.id;

      if (hookFilter !== "all") {
        if (hookFilter === "placed" && pins.length === 0 && !isCastleRet) return false;
        if (hookFilter === "unplaced" && (pins.length > 0 || isCastleRet)) return false;
        if (hookFilter === "enter" && !pins.some((p) => p.kind === "enter")) return false;
        if (hookFilter === "dir" && !pins.some((p) => p.kind === "dir")) return false;
        if (hookFilter === "inspect" && !pins.some((p) => p.kind === "inspect")) return false;
        if (hookFilter === "castleReturn" && !isCastleRet) return false;
      }

      if (floorFilter !== "all") {
        const zNum = Number(floorFilter);
        if (!pins.some((p) => p.z === zNum)) return false;
      }

      if (kindFilter !== "all") {
        const ks = kindsByEventId.get(e.id) || new Set<string>();
        if (kindFilter === "talk" && !ks.has("Select") && !ks.has("Ask") && !ks.has("Message")) return false;
        if (kindFilter === "aitalk" && !ks.has("AiTalk")) return false;
        if (kindFilter === "battle" && !ks.has("StartBattle")) return false;
        if (
          kindFilter === "move" &&
          !ks.has("StairsToLower") &&
          !ks.has("StairsToUpper") &&
          !ks.has("Teleport") &&
          !ks.has("ReturnToCastle")
        ) {
          return false;
        }
        if (kindFilter === "switch" && !ks.has("Switch")) return false;
        if (
          kindFilter === "flagItem" &&
          !ks.has("SetFlag") &&
          !ks.has("GainItem") &&
          !ks.has("LoseItem") &&
          !ks.has("GainTitle")
        ) {
          return false;
        }
        if (kindFilter === "healDmg" && !ks.has("HealParty") && !ks.has("DamageParty")) return false;
      }

      return true;
    });
  }, [data.events, data.castleReturnEventId, hooksByEventId, kindsByEventId, search, hookFilter, floorFilter, kindFilter]);

  const createPreset = (preset: "select" | "switch" | "battle" | "stairs" | "aitalk") => {
    const id = nextEventId(data.events);
    let body: Record<string, unknown>;
    if (preset === "aitalk") body = defaultEventNode("AiTalk", ctx);
    else if (preset === "battle") body = defaultEventNode("StartBattle", ctx);
    else if (preset === "switch") body = defaultEventNode("Switch", ctx);
    else if (preset === "stairs") {
      body = {
        kind: "Select",
        text: { en: "Stairs lead down. Descend?\n(^Y/^N)", jp: "下の階へ続く階段がある。降りますか？\n(^Y/^N)" },
        branches: [
          { match: "y", event: { kind: "StairsToLower", coord: [0, 0, 1] } },
          { match: "n\n\u001b", event: { kind: "Escape" } }
        ]
      };
    } else {
      body = defaultEventNode("Select", ctx);
    }
    setSelectedId(id);
    setDraftId(id);
    setDraftBody(body);
    setOrigStr("");
    setSubTab("tree");
  };

  return (
    <div className="db-workspace">
      <div className="db-topbar">
        <div className="db-title-row">
          <strong>イベント・NPC エディタ (events.json)</strong>
          <span className="rev-pill">
            {data.events.length} 件 · rev:{(data.revision || "new").slice(0, 8)}
          </span>
          {(treeDirty || hooksDirty) && <span className="dirty-pill">未保存</span>}
        </div>
        <div className="db-top-actions">
          <div className="seg-group">
            <button
              type="button"
              className={`seg-btn ${subTab === "tree" ? "active" : ""}`}
              onClick={() => setSubTab("tree")}
            >
              イベント本体 ({data.events.length})
            </button>
            <button
              type="button"
              className={`seg-btn ${subTab === "hooks" ? "active" : ""}`}
              onClick={() => setSubTab("hooks")}
            >
              座標配置フック ({data.eventMap.length + data.eventMapDir.length + data.eventInspect.length})
            </button>
          </div>
          <button type="button" className="mini-btn" onClick={onOpenRawJson}>
            JSON 全体
          </button>
          {subTab === "tree" ? (
            <button
              type="button"
              className="btn btn-primary"
              disabled={busy || !draftBody || !treeDirty}
              onClick={() => draftBody && void onUpsertEvent(draftId, draftBody)}
            >
              {busy ? "保存中..." : "このイベントを保存"}
            </button>
          ) : (
            <button
              type="button"
              className="btn btn-primary"
              disabled={busy || !hooksDirty}
              onClick={() => void onSaveHooks(hooksDraft)}
            >
              {busy ? "保存中..." : "配置フックを保存"}
            </button>
          )}
        </div>
      </div>

      {subTab === "tree" ? (
        <div className="db-split">
          {/* Left Event List */}
          <div className="db-list-col">
            <input
              type="text"
              className="text-input db-search"
              placeholder="ID / 種別 / セリフ検索..."
              value={search}
              onChange={(e) => setSearch(e.target.value)}
            />
            <div className="db-filter-box">
              <div className="db-filter-grid">
                <select
                  className="select-input db-filter-select"
                  title="配置状態で絞り込み"
                  value={hookFilter}
                  onChange={(e) => setHookFilter(e.target.value)}
                >
                  <option value="all">配置: すべて</option>
                  <option value="placed">配置済のみ</option>
                  <option value="unplaced">未配置/参照用</option>
                  <option value="enter">進入 (enter)</option>
                  <option value="dir">向き (dir)</option>
                  <option value="inspect">調べる (inspect)</option>
                  <option value="castleReturn">城帰還イベント</option>
                </select>
                <select
                  className="select-input db-filter-select"
                  title="配置フロアで絞り込み"
                  value={floorFilter}
                  onChange={(e) => setFloorFilter(e.target.value)}
                >
                  <option value="all">階層: すべて</option>
                  {mazes.map((m) => {
                    const mLabel =
                      typeof m.name === "string"
                        ? m.name
                        : m.name && typeof m.name === "object"
                          ? m.name.jp || m.name.en || ""
                          : "";
                    return (
                      <option key={m.z} value={String(m.z)}>
                        B{m.z + 1}F{mLabel ? ` (${mLabel})` : ""}
                      </option>
                    );
                  })}
                </select>
                <select
                  className="select-input db-filter-select"
                  style={{ gridColumn: "1 / -1" }}
                  title="含まれるコマンド種別で絞り込み"
                  value={kindFilter}
                  onChange={(e) => setKindFilter(e.target.value)}
                >
                  <option value="all">内容: すべて</option>
                  <option value="talk">会話・選択・メッセージ</option>
                  <option value="aitalk">🤖 AI会話 (AiTalk)</option>
                  <option value="battle">戦闘 (StartBattle)</option>
                  <option value="move">階段・ワープ・帰還</option>
                  <option value="switch">条件分岐 (Switch)</option>
                  <option value="flagItem">フラグ・アイテム・称号</option>
                  <option value="healDmg">回復・ダメージ</option>
                </select>
              </div>
              <div className="db-filter-status">
                <span>
                  表示: {filteredEvents.length} / {data.events.length} 件
                </span>
                {hasActiveFilter && (
                  <button type="button" className="mini-btn" onClick={resetFilters}>
                    解除
                  </button>
                )}
              </div>
            </div>
            <div className="preset-bar">
              <button type="button" className="mini-btn" onClick={() => createPreset("select")}>+ 会話</button>
              <button type="button" className="mini-btn" onClick={() => createPreset("switch")}>+ 分岐</button>
              <button type="button" className="mini-btn" onClick={() => createPreset("stairs")}>+ 階段</button>
              <button type="button" className="mini-btn" onClick={() => createPreset("battle")}>+ 戦闘</button>
              <button type="button" className="mini-btn" onClick={() => createPreset("aitalk")}>+ 🤖AI-NPC</button>
            </div>
            <div className="db-list">
              {filteredEvents.map((e) => {
                const active = e.id === selectedId;
                const kind = String(e.body.kind || "?");
                const pins = hooksByEventId.get(e.id) || [];
                const aiName =
                  kind === "AiTalk" && e.body.profile && typeof e.body.profile === "object"
                    ? (() => {
                        const nm = (e.body.profile as Record<string, unknown>).name as Record<string, unknown> | undefined;
                        return (nm && (String(nm.jp || "") || String(nm.en || ""))) || "";
                      })()
                    : "";
                return (
                  <button
                    key={e.id}
                    type="button"
                    className={`db-list-item ${active ? "active" : ""}`}
                    onClick={() => selectEntry(e)}
                  >
                    <div className="db-list-text">
                      <div className="db-list-name">
                        <span className="db-id-tag">#{e.id}</span>{" "}
                        <span className={`mini-tag ${kind === "AiTalk" ? "tag-aa" : ""}`}>{kind}</span>{" "}
                        {aiName}
                      </div>
                      <div className="db-list-sub">
                        {pins.length > 0
                          ? pins.map((p) => `B${p.z + 1}F(${p.x},${p.y})`).slice(0, 2).join(", ")
                          : "未配置 / 参照用"}
                      </div>
                    </div>
                  </button>
                );
              })}
            </div>
          </div>

          {/* Right Event Command Tree */}
          <div className="db-form-col">
            {!draftBody ? (
              <div className="muted-note" style={{ padding: 20 }}>
                左の一覧からイベントを選択するか、上のプリセットボタンで新規作成してください。
              </div>
            ) : (
              <div className="form-sections">
                <div className="form-card">
                  <div className="panel-header-row">
                    <label className="inline-field">
                      <span>イベント ID:</span>
                      <input
                        type="number"
                        className="num-input"
                        style={{ width: 96 }}
                        value={draftId}
                        onChange={(e) => setDraftId(Number(e.target.value))}
                      />
                    </label>
                    <div className="inline-field">
                      {(hooksByEventId.get(draftId) || []).map((p, idx) => (
                        <button
                          key={idx}
                          type="button"
                          className="chip-btn chip-on"
                          title="クリックしてこの迷宮座標へジャンプ"
                          onClick={() => onJumpToCoord(p.z, p.x, p.y)}
                        >
                          📍 B{p.z + 1}F ({p.x},{p.y}) [{p.kind}]
                        </button>
                      ))}
                      {origStr && (
                        <button
                          type="button"
                          className="btn btn-danger"
                          disabled={busy}
                          onClick={() => {
                            if (window.confirm(`イベント #${draftId} と関連フックを削除しますか？`)) {
                              void onDeleteEvent(draftId);
                            }
                          }}
                        >
                          削除
                        </button>
                      )}
                    </div>
                  </div>
                </div>

                <EventNodeEditor
                  node={draftBody}
                  ctx={ctx}
                  depth={0}
                  label={`Event #${draftId}`}
                  onChange={setDraftBody}
                />
              </div>
            )}
          </div>
        </div>
      ) : (
        /* Hooks Tab */
        <div className="meta-scroll">
          <div className="form-sections">
            <div className="form-card">
              <div className="panel-title">城帰還時イベント (castleReturnEventId)</div>
              <select
                className="select-input"
                value={hooksDraft.castleReturnEventId ?? ""}
                onChange={(e) =>
                  setHooksDraft((h) => ({
                    ...h,
                    castleReturnEventId: e.target.value === "" ? null : Number(e.target.value)
                  }))
                }
              >
                <option value="">なし</option>
                {eventIds.map((id) => (
                  <option key={id} value={id}>
                    Event #{id}
                  </option>
                ))}
              </select>
            </div>

            {/* eventMap */}
            <div className="form-card">
              <div className="panel-header-row">
                <div className="panel-title">マス踏破トリガー (eventMap: {hooksDraft.eventMap.length})</div>
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() =>
                    setHooksDraft((h) => ({
                      ...h,
                      eventMap: [
                        ...h.eventMap,
                        { coord: [0, 0, mazes[0]?.z ?? 0], eventId: eventIds[0] ?? 1 }
                      ]
                    }))
                  }
                >
                  + 追加
                </button>
              </div>
              <div className="sublist">
                {hooksDraft.eventMap.map((hm, idx) => (
                  <div key={idx} className="subrow">
                    <span>X</span>
                    <input
                      type="number"
                      className="num-input"
                      value={hm.coord[0]}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventMap: h.eventMap.map((x, i) =>
                            i === idx ? { ...x, coord: [Number(e.target.value), x.coord[1], x.coord[2]] } : x
                          )
                        }))
                      }
                    />
                    <span>Y</span>
                    <input
                      type="number"
                      className="num-input"
                      value={hm.coord[1]}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventMap: h.eventMap.map((x, i) =>
                            i === idx ? { ...x, coord: [x.coord[0], Number(e.target.value), x.coord[2]] } : x
                          )
                        }))
                      }
                    />
                    <span>Z</span>
                    <input
                      type="number"
                      className="num-input"
                      value={hm.coord[2]}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventMap: h.eventMap.map((x, i) =>
                            i === idx ? { ...x, coord: [x.coord[0], x.coord[1], Number(e.target.value)] } : x
                          )
                        }))
                      }
                    />
                    <select
                      className="select-input"
                      style={{ flex: 1 }}
                      value={hm.eventId}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventMap: h.eventMap.map((x, i) =>
                            i === idx ? { ...x, eventId: Number(e.target.value) } : x
                          )
                        }))
                      }
                    >
                      {eventIds.map((id) => (
                        <option key={id} value={id}>
                          Event #{id}
                        </option>
                      ))}
                    </select>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => onJumpToCoord(hm.coord[2], hm.coord[0], hm.coord[1])}
                    >
                      📍
                    </button>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventMap: h.eventMap.filter((_, i) => i !== idx)
                        }))
                      }
                    >
                      ✕
                    </button>
                  </div>
                ))}
              </div>
            </div>

            {/* eventInspect */}
            <div className="form-card">
              <div className="panel-header-row">
                <div className="panel-title">調べるコマンドトリガー (eventInspect: {hooksDraft.eventInspect.length})</div>
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() =>
                    setHooksDraft((h) => ({
                      ...h,
                      eventInspect: [
                        ...h.eventInspect,
                        { position: { x: 0, y: 0, z: mazes[0]?.z ?? 0, direction: "N" }, eventId: eventIds[0] ?? 1 }
                      ]
                    }))
                  }
                >
                  + 追加
                </button>
              </div>
              <div className="sublist">
                {hooksDraft.eventInspect.map((hm, idx) => (
                  <div key={idx} className="subrow">
                    <span>X</span>
                    <input
                      type="number"
                      className="num-input"
                      value={hm.position.x}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventInspect: h.eventInspect.map((x, i) =>
                            i === idx ? { ...x, position: { ...x.position, x: Number(e.target.value) } } : x
                          )
                        }))
                      }
                    />
                    <span>Y</span>
                    <input
                      type="number"
                      className="num-input"
                      value={hm.position.y}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventInspect: h.eventInspect.map((x, i) =>
                            i === idx ? { ...x, position: { ...x.position, y: Number(e.target.value) } } : x
                          )
                        }))
                      }
                    />
                    <span>Z</span>
                    <input
                      type="number"
                      className="num-input"
                      value={hm.position.z}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventInspect: h.eventInspect.map((x, i) =>
                            i === idx ? { ...x, position: { ...x.position, z: Number(e.target.value) } } : x
                          )
                        }))
                      }
                    />
                    <select
                      className="select-input"
                      value={hm.position.direction || "N"}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventInspect: h.eventInspect.map((x, i) =>
                            i === idx
                              ? { ...x, position: { ...x.position, direction: e.target.value as Direction } }
                              : x
                          )
                        }))
                      }
                    >
                      {(["N", "E", "S", "W"] as const).map((d) => (
                        <option key={d} value={d}>
                          {d}
                        </option>
                      ))}
                    </select>
                    <select
                      className="select-input"
                      style={{ flex: 1 }}
                      value={hm.eventId}
                      onChange={(e) =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventInspect: h.eventInspect.map((x, i) =>
                            i === idx ? { ...x, eventId: Number(e.target.value) } : x
                          )
                        }))
                      }
                    >
                      {eventIds.map((id) => (
                        <option key={id} value={id}>
                          Event #{id}
                        </option>
                      ))}
                    </select>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => onJumpToCoord(hm.position.z, hm.position.x, hm.position.y)}
                    >
                      📍
                    </button>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() =>
                        setHooksDraft((h) => ({
                          ...h,
                          eventInspect: h.eventInspect.filter((_, i) => i !== idx)
                        }))
                      }
                    >
                      ✕
                    </button>
                  </div>
                ))}
              </div>
            </div>
          </div>
        </div>
      )}

      {picModal && (
        <PicturePickerModal
          scenarioPath={scenarioPath}
          pictures={pictures}
          currentId={picModal.currentId}
          onSelect={picModal.onSelect}
          onAssetUploaded={onRefreshAssets}
          onClose={() => setPicModal(null)}
        />
      )}
    </div>
  );
};
