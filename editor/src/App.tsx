import React, { useCallback, useEffect, useMemo, useRef, useState } from "react";
import { editorClient, EditorRpcError, type PackScenarioResult } from "./api/editorClient";
import type {
  ConflictErrorData,
  DbCategory,
  DbCategoryData,
  Direction,
  EditableMaze,
  EditableScenarioInfo,
  EventMapHook,
  EventPosHook,
  EventsFileData,
  Face,
  MazePatchPayload,
  Notice,
  ScenarioAssetsCatalog,
  ScenarioChangedEvent,
  ScenarioOverview
} from "./types";
import {
  MazeCanvas2DEditor,
  type MazeTool,
  type OverlayFlags
} from "./components/MazeCanvas2DEditor";
import { MazeFloorSettingsPanel } from "./components/MazeFloorSettingsPanel";
import { MazePreviewPane } from "./components/MazePreviewPane";
import { JsonFileEditor } from "./components/JsonFileEditor";
import { HistorySidebar } from "./components/HistorySidebar";
import { DatabaseEditorPane, type DbReferenceBundle } from "./components/DatabaseEditorPane";
import { AssetManagerPane } from "./components/AssetManagerPane";
import { ScenarioMetaEditor } from "./components/ScenarioMetaEditor";
import { EventsEditorPane } from "./components/EventsEditorPane";
import { AiAssistantPane } from "./components/AiAssistantPane";
import { stepCamera, turnDir } from "./utils/mazeViewBuilder";

type CenterView =
  | { kind: "maze"; file: string }
  | { kind: "db"; category: DbCategory; file: string }
  | { kind: "events"; file: "events.json"; focusEventId?: number | null }
  | { kind: "meta"; file: "scenario.json" }
  | { kind: "assets" }
  | { kind: "json"; file: string };

const DB_NAV_ITEMS: Array<{ category: DbCategory; file: string; label: string; icon: string }> = [
  { category: "enemies", file: "enemies.json", label: "敵モンスター", icon: "👾" },
  { category: "items", file: "items.json", label: "アイテム・装備", icon: "⚔" },
  { category: "spells", file: "spells.json", label: "呪文", icon: "✦" },
  { category: "jobs", file: "jobs.json", label: "職業", icon: "🛡" },
  { category: "races", file: "races.json", label: "種族", icon: "👤" }
];

const TOOL_GROUPS: Array<{
  title: string;
  items: Array<{ id: MazeTool; label: string; hint: string }>;
}> = [
  {
    title: "操作",
    items: [{ id: "select", label: "選択 / 視点", hint: "マス選択＆3Dカメラ移動" }]
  },
  {
    title: "壁・扉（辺をクリック）",
    items: [
      { id: "wall", label: "壁", hint: "両面の壁を設置" },
      { id: "door", label: "扉", hint: "両面の扉を設置" },
      { id: "secret_door", label: "隠し扉", hint: "隠し扉 (ss / S)" },
      { id: "passage", label: "通路", hint: "壁・扉を消去" },
      { id: "oneway_passage", label: "一方通行", hint: "クリック側から通過可・逆は壁" },
      { id: "oneway_door", label: "一方扉", hint: "クリック側から扉・逆は壁" }
    ]
  },
  {
    title: "床・ギミック（マスをクリック）",
    items: [
      { id: "notice_up", label: "▲ 上り階段", hint: "Up (~) トグル" },
      { id: "notice_down", label: "▼ 下り階段", hint: "Down (_) トグル" },
      { id: "notice_dark", label: "暗闇", hint: "Dark (##) トグル" },
      { id: "notice_stone", label: "石", hint: "Stone ([]) トグル" },
      { id: "notice_clear", label: "床クリア", hint: "マスの Notice を消去" },
      { id: "room_battle", label: "玄室戦闘", hint: "roomBattles 座標をトグル" }
    ]
  }
];

function extractRefLabel(e: Record<string, unknown>, isSpell = false): string {
  if (isSpell) return typeof e.name === "string" ? e.name : String(e.id ?? "");
  const nm = e.name as Record<string, unknown> | undefined;
  return (nm && (String(nm.jp || "") || String(nm.en || ""))) || String(e.id ?? "");
}

export default function App() {
  const [scenarios, setScenarios] = useState<EditableScenarioInfo[]>([]);
  const [activeScenarioPath, setActiveScenarioPath] = useState<string>("");
  const [overview, setOverview] = useState<ScenarioOverview | null>(null);
  const [centerView, setCenterView] = useState<CenterView | null>(null);
  const [rightTab, setRightTab] = useState<"inspector" | "ai">("inspector");

  // Active maze state
  const [maze, setMaze] = useState<EditableMaze | null>(null);
  const [mazeTool, setMazeTool] = useState<MazeTool>("select");
  const [zoom, setZoom] = useState<number>(1.0);
  const [overlays, setOverlays] = useState<OverlayFlags>({
    rooms: true,
    roomBattles: true,
    events: true,
    flagPatches: true,
    coords: true
  });
  const [selectedCell, setSelectedCell] = useState<{ x: number; y: number } | null>(null);
  const [camX, setCamX] = useState(0);
  const [camY, setCamY] = useState(0);
  const [camDir, setCamDir] = useState<Direction>("N");
  const [activeFlags, setActiveFlags] = useState<Record<number, number>>({});
  const [mazeSubTab, setMazeSubTab] = useState<"map" | "settings">("map");
  const [resizeOx, setResizeOx] = useState(0);
  const [resizeOy, setResizeOy] = useState(0);
  const [resizeW, setResizeW] = useState(4);
  const [resizeH, setResizeH] = useState(4);

  // Phase 2 & 3: Database, Events, Assets & Scenario Meta state
  const [dbCache, setDbCache] = useState<Partial<Record<DbCategory, DbCategoryData>>>({});
  const [selectedDbId, setSelectedDbId] = useState<string>("");
  const [eventsData, setEventsData] = useState<EventsFileData | null>(null);
  const [assets, setAssets] = useState<ScenarioAssetsCatalog | null>(null);
  const [metaDoc, setMetaDoc] = useState<{ revision: string; content: Record<string, unknown> } | null>(null);
  const [formDirty, setFormDirty] = useState(false);

  // Raw JSON file state
  const [jsonDoc, setJsonDoc] = useState<{ file: string; revision: string; rawText: string } | null>(null);
  const [jsonDirty, setJsonDirty] = useState(false);

  // Sync / Live Watch / Conflict / Notifications
  const [wsConnected, setWsConnected] = useState(false);
  const [busy, setBusy] = useState(false);
  const [toast, setToast] = useState<{ kind: "info" | "warn" | "error"; text: string } | null>(null);
  const [conflict, setConflict] = useState<{
    file: string;
    message: string;
    expectedRevision: string;
    actualRevision: string;
    retryAction?: () => Promise<void>;
  } | null>(null);

  // Modals
  const [scenarioModalMode, setScenarioModalMode] = useState<null | "create" | "duplicate">(null);
  const [newSlug, setNewSlug] = useState("");
  const [newScenarioId, setNewScenarioId] = useState("");
  const [newTitle, setNewTitle] = useState("");
  const [newTemplate, setNewTemplate] = useState("scenarios/mini_crypt");

  const [showNewFloor, setShowNewFloor] = useState(false);
  const [floorFile, setFloorFile] = useState("b3f.json");
  const [floorZ, setFloorZ] = useState(2);
  const [floorNameJp, setFloorNameJp] = useState("地下3階");
  const [floorNameEn, setFloorNameEn] = useState("B3F");
  const [floorW, setFloorW] = useState(10);
  const [floorH, setFloorH] = useState(10);
  const [floorOx, setFloorOx] = useState(0);
  const [floorOy, setFloorOy] = useState(0);

  // Refs for WS callbacks
  const lastLocalRevisionRef = useRef<string | null>(null);
  const dirtyRef = useRef(false);
  const centerViewRef = useRef<CenterView | null>(null);
  dirtyRef.current = jsonDirty || formDirty;
  centerViewRef.current = centerView;

  const pushToast = useCallback((kind: "info" | "warn" | "error", text: string) => {
    setToast({ kind, text });
  }, []);

  useEffect(() => {
    if (!toast) return;
    const t = window.setTimeout(() => setToast(null), 5000);
    return () => window.clearTimeout(t);
  }, [toast]);

  const loadScenarioList = useCallback(async () => {
    const list = await editorClient.listScenarios();
    setScenarios(list);
    return list;
  }, []);

  const refreshAssets = useCallback(async (scPath: string) => {
    try {
      const cat = await editorClient.listAssets(scPath);
      setAssets(cat);
    } catch {
      // non-fatal
    }
  }, []);

  const refreshAllDbRefs = useCallback(async (scPath: string) => {
    const cats: DbCategory[] = ["enemies", "items", "spells", "jobs", "races"];
    const results = await Promise.allSettled(cats.map((c) => editorClient.getDb(scPath, c)));
    const next: Partial<Record<DbCategory, DbCategoryData>> = {};
    cats.forEach((c, idx) => {
      const r = results[idx];
      if (r.status === "fulfilled") next[c] = r.value;
    });
    setDbCache(next);
  }, []);

  const refreshDbCategory = useCallback(async (scPath: string, cat: DbCategory) => {
    const d = await editorClient.getDb(scPath, cat);
    setDbCache((prev) => ({ ...prev, [cat]: d }));
    return d;
  }, []);

  const refreshEventsData = useCallback(async (scPath: string) => {
    try {
      const ev = await editorClient.getEvents(scPath);
      setEventsData(ev);
      return ev;
    } catch {
      return null;
    }
  }, []);

  const loadMazeFile = useCallback(async (scPath: string, file: string, resetCamera = false) => {
    const m = await editorClient.getMaze(scPath, file);
    setMaze(m);
    setResizeOx(m.origin[0] ?? 0);
    setResizeOy(m.origin[1] ?? 0);
    setResizeW(m.size[0] || 4);
    setResizeH(m.size[1] || 4);
    if (resetCamera) {
      setCamX(m.origin[0] || 0);
      setCamY(m.origin[1] || 0);
      setCamDir("N");
      setSelectedCell({ x: m.origin[0] || 0, y: m.origin[1] || 0 });
      setActiveFlags({});
    }
    return m;
  }, []);

  const loadJsonFile = useCallback(async (scPath: string, file: string) => {
    const doc = await editorClient.readJson(scPath, file);
    setJsonDoc({ file: doc.file, revision: doc.revision, rawText: doc.rawText });
    setJsonDirty(false);
    return doc;
  }, []);

  const loadMetaFile = useCallback(async (scPath: string) => {
    const doc = await editorClient.readJson(scPath, "scenario.json");
    if (doc.content && typeof doc.content === "object" && !Array.isArray(doc.content)) {
      setMetaDoc({ revision: doc.revision, content: doc.content as Record<string, unknown> });
    }
    setFormDirty(false);
  }, []);

  const loadScenario = useCallback(
    async (scPath: string, preserveSelection = false) => {
      const ov = await editorClient.getOverview(scPath);
      setOverview(ov);
      setActiveScenarioPath(scPath);
      setConflict(null);
      setFormDirty(false);
      setJsonDirty(false);
      void refreshAllDbRefs(scPath);
      void refreshEventsData(scPath);
      void refreshAssets(scPath);

      if (!preserveSelection) {
        if (ov.mazes.length > 0) {
          const firstMaze = ov.mazes[0].file;
          setCenterView({ kind: "maze", file: firstMaze });
          await loadMazeFile(scPath, firstMaze, true);
          setJsonDoc(null);
        } else {
          setCenterView({ kind: "meta", file: "scenario.json" });
          await loadMetaFile(scPath);
          setMaze(null);
        }
      }
      return ov;
    },
    [loadMazeFile, loadMetaFile, refreshAllDbRefs, refreshEventsData, refreshAssets]
  );

  useEffect(() => {
    (async () => {
      try {
        const list = await loadScenarioList();
        const urlParams = new URLSearchParams(window.location.search);
        const reqPath = urlParams.get("scenario");
        const initial =
          list.find((s) => s.path === reqPath)?.path ||
          list.find((s) => s.slug === "mini_crypt")?.path ||
          list[0]?.path;
        if (initial) {
          await loadScenario(initial);
        }
      } catch (err) {
        pushToast("error", err instanceof Error ? err.message : String(err));
      }
    })();
  }, [loadScenarioList, loadScenario, pushToast]);

  // Real-Time WebSocket File Watcher
  useEffect(() => {
    if (!activeScenarioPath) return;
    const stop = editorClient.watchScenario(
      activeScenarioPath,
      async (ev: ScenarioChangedEvent) => {
        if (ev.scenarioRevision && ev.scenarioRevision === lastLocalRevisionRef.current) {
          return;
        }
        try {
          const ov = await editorClient.getOverview(activeScenarioPath);
          setOverview(ov);

          const cur = centerViewRef.current;
          const actorLabel =
            ev.latestHistory?.actor?.toLowerCase() === "ai"
              ? "AI (MCP)"
              : ev.latestHistory?.actor || "外部プロセス";
          const changedList = ev.changedFiles.join(", ");

          // Refresh DB caches for any changed DB files
          for (const item of DB_NAV_ITEMS) {
            if (ev.changedFiles.includes(item.file)) {
              if (cur?.kind === "db" && cur.file === item.file && dirtyRef.current) {
                setConflict({
                  file: item.file,
                  message: `${actorLabel} が編集中データベース (${item.file}) を更新しました。`,
                  expectedRevision: dbCache[item.category]?.revision || "",
                  actualRevision: ov.files.find((f) => f.file === item.file)?.revision || ""
                });
                pushToast("warn", `${actorLabel} が ${item.file} を更新（未保存の編集と競合）`);
                return;
              }
              await refreshDbCategory(activeScenarioPath, item.category);
            }
          }

          if (ev.changedFiles.includes("events.json")) {
            if (cur?.kind === "events" && dirtyRef.current) {
              setConflict({
                file: "events.json",
                message: `${actorLabel} が編集中イベント (events.json) を更新しました。`,
                expectedRevision: eventsData?.revision || "",
                actualRevision: ov.files.find((f) => f.file === "events.json")?.revision || ""
              });
              pushToast("warn", `${actorLabel} が events.json を更新（未保存の編集と競合）`);
              return;
            }
            await refreshEventsData(activeScenarioPath);
            if (cur?.kind === "maze") await loadMazeFile(activeScenarioPath, cur.file, false);
          }

          if (cur && "file" in cur && ev.changedFiles.includes(cur.file)) {
            if ((cur.kind === "json" || cur.kind === "meta") && dirtyRef.current) {
              setConflict({
                file: cur.file,
                message: `${actorLabel} が編集中ファイル (${cur.file}) を更新しました。`,
                expectedRevision: cur.kind === "meta" ? metaDoc?.revision || "" : jsonDoc?.revision || "",
                actualRevision: ov.files.find((f) => f.file === cur.file)?.revision || ""
              });
              pushToast("warn", `${actorLabel} が ${cur.file} を更新（未保存の編集と競合）`);
              return;
            }
            if (cur.kind === "maze") await loadMazeFile(activeScenarioPath, cur.file, false);
            else if (cur.kind === "meta") await loadMetaFile(activeScenarioPath);
            else if (cur.kind === "json") await loadJsonFile(activeScenarioPath, cur.file);
          }

          pushToast(
            "info",
            `${actorLabel} の変更を同期: ${changedList}${ev.latestHistory ? ` (${ev.latestHistory.summary})` : ""}`
          );
        } catch (err) {
          console.error("Watch refresh error:", err);
        }
      },
      setWsConnected
    );
    return stop;
  }, [
    activeScenarioPath,
    loadMazeFile,
    loadJsonFile,
    loadMetaFile,
    refreshDbCategory,
    refreshEventsData,
    pushToast,
    jsonDoc?.revision,
    metaDoc?.revision,
    eventsData?.revision,
    dbCache
  ]);

  // Camera WASD / Arrow shortcuts in Maze mode
  useEffect(() => {
    const onKeyDown = (e: KeyboardEvent) => {
      if (centerView?.kind !== "maze" || !maze || maze.infinite) return;
      const tag = (e.target as HTMLElement | null)?.tagName;
      if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT") return;
      if (e.key === "ArrowUp" || e.key === "w" || e.key === "W") {
        e.preventDefault();
        const next = stepCamera(maze, activeFlags, camX, camY, camDir, true);
        setCamX(next.x);
        setCamY(next.y);
      } else if (e.key === "ArrowDown" || e.key === "s" || e.key === "S") {
        e.preventDefault();
        const next = stepCamera(maze, activeFlags, camX, camY, camDir, false);
        setCamX(next.x);
        setCamY(next.y);
      } else if (e.key === "ArrowLeft" || e.key === "a" || e.key === "A" || e.key === "q" || e.key === "Q") {
        e.preventDefault();
        setCamDir((d) => turnDir(d, false));
      } else if (e.key === "ArrowRight" || e.key === "d" || e.key === "D" || e.key === "e" || e.key === "E") {
        e.preventDefault();
        setCamDir((d) => turnDir(d, true));
      }
    };
    window.addEventListener("keydown", onKeyDown);
    return () => window.removeEventListener("keydown", onKeyDown);
  }, [centerView, maze, activeFlags, camX, camY, camDir]);

  const dbRefs: DbReferenceBundle = useMemo(
    () => ({
      enemies: (dbCache.enemies?.entries || []).map((e) => ({
        id: Number(e.id),
        label: extractRefLabel(e)
      })),
      items: (dbCache.items?.entries || []).map((e) => ({
        id: Number(e.id),
        label: extractRefLabel(e)
      })),
      spells: (dbCache.spells?.entries || []).map((e) => ({
        id: Number(e.id),
        label: extractRefLabel(e, true)
      })),
      jobs: (dbCache.jobs?.entries || []).map((e) => ({
        id: String(e.id),
        label: extractRefLabel(e)
      })),
      races: (dbCache.races?.entries || []).map((e) => ({
        id: String(e.id),
        label: extractRefLabel(e)
      }))
    }),
    [dbCache]
  );

  // Apply maze patch
  const applyMazePatch = useCallback(
    async (patch: MazePatchPayload, summary: string, force = false) => {
      if (!activeScenarioPath || !maze) return;
      setBusy(true);
      try {
        const res = await editorClient.patchMaze({
          scenarioPath: activeScenarioPath,
          file: maze.file,
          patch,
          expectedRevision: force ? undefined : maze.revision,
          actor: "human",
          summary
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setMaze(res.maze);
        setResizeOx(res.maze.origin[0] ?? 0);
        setResizeOy(res.maze.origin[1] ?? 0);
        setResizeW(res.maze.size[0] || 4);
        setResizeH(res.maze.size[1] || 4);
        setConflict(null);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `保存競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => applyMazePatch(patch, summary, true)
          });
          pushToast("warn", "競合を検知しました（AI/外部編集あり）");
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, maze, pushToast]
  );

  const handlePaintEdge = useCallback(
    (x: number, y: number, dir: Direction, face: Face, oneWay: boolean) => {
      const label = oneWay ? `OneWay ${face}` : face;
      void applyMazePatch(
        { setEdges: [{ x, y, dir, face, oneWay }] },
        `Set (${x},${y}) ${dir} -> ${label}`
      );
    },
    [applyMazePatch]
  );

  const handleToggleNotice = useCallback(
    (x: number, y: number, target: Notice | "CLEAR") => {
      if (!maze) return;
      const cell = maze.cells.find((c) => c.x === x && c.y === y);
      const cur = cell ? cell.notices : [];
      const next: Notice[] =
        target === "CLEAR"
          ? []
          : cur.includes(target)
          ? cur.filter((n) => n !== target)
          : [...cur, target];
      void applyMazePatch(
        { setNotices: [{ x, y, notices: next }] },
        `Set notices (${x},${y}) -> [${next.join(",")}]`
      );
    },
    [maze, applyMazePatch]
  );

  const handleToggleRoomBattle = useCallback(
    (x: number, y: number) => {
      if (!maze) return;
      const exists = maze.roomBattles.some((r) => r.x === x && r.y === y);
      const next = exists
        ? maze.roomBattles.filter((r) => !(r.x === x && r.y === y))
        : [...maze.roomBattles, { x, y, prob: 75, enemies: [dbRefs.enemies[0]?.id ?? 1] }];
      void applyMazePatch(
        { roomBattles: next },
        exists ? `Remove roomBattle (${x},${y})` : `Add roomBattle (${x},${y})`
      );
    },
    [maze, applyMazePatch, dbRefs.enemies]
  );

  // Phase 2: Entity-level DB upsert / delete
  const handleDbUpsert = useCallback(
    async (category: DbCategory, entity: Record<string, unknown>, summary?: string, force = false) => {
      if (!activeScenarioPath) return;
      const expectedRevision = force ? undefined : dbCache[category]?.revision;
      setBusy(true);
      try {
        const res = await editorClient.upsertDb({
          scenarioPath: activeScenarioPath,
          category,
          entity,
          expectedRevision,
          actor: "human",
          summary
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await refreshDbCategory(activeScenarioPath, category);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", `${res.file} の ID #${String(res.id)} を${res.created ? "追加" : "更新"}しました`);
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `保存競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleDbUpsert(category, entity, summary, true)
          });
          pushToast("warn", "競合を検知しました（上書き保護）");
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, dbCache, refreshDbCategory, pushToast]
  );

  const handleDbDelete = useCallback(
    async (category: DbCategory, id: number | string, force = false) => {
      if (!activeScenarioPath) return;
      const expectedRevision = force ? undefined : dbCache[category]?.revision;
      setBusy(true);
      try {
        const res = await editorClient.deleteDb({
          scenarioPath: activeScenarioPath,
          category,
          id,
          expectedRevision,
          actor: "human"
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await refreshDbCategory(activeScenarioPath, category);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", `${res.file} から ID #${String(id)} を削除しました`);
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `削除競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleDbDelete(category, id, true)
          });
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, dbCache, refreshDbCategory, pushToast]
  );

  // Phase 3: Events CRUD & Hooks
  const handleUpsertEvent = useCallback(
    async (id: number, body: Record<string, unknown>, summary?: string, force = false) => {
      if (!activeScenarioPath) return;
      const expectedRevision = force ? undefined : eventsData?.revision;
      setBusy(true);
      try {
        const res = await editorClient.upsertEvent({
          scenarioPath: activeScenarioPath,
          id,
          body,
          expectedRevision: expectedRevision || undefined,
          actor: "human",
          summary
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await refreshEventsData(activeScenarioPath);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", `Event #${id} を${res.created ? "作成" : "更新"}しました`);
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `保存競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleUpsertEvent(id, body, summary, true)
          });
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, eventsData?.revision, refreshEventsData, pushToast]
  );

  const handleDeleteEvent = useCallback(
    async (id: number, force = false) => {
      if (!activeScenarioPath) return;
      const expectedRevision = force ? undefined : eventsData?.revision;
      setBusy(true);
      try {
        const res = await editorClient.deleteEvent({
          scenarioPath: activeScenarioPath,
          id,
          cleanHooks: true,
          expectedRevision: expectedRevision || undefined,
          actor: "human"
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await refreshEventsData(activeScenarioPath);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", `Event #${id} を削除しました（関連フック ${res.removedHooks ?? 0} 件整理）`);
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `削除競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleDeleteEvent(id, true)
          });
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, eventsData?.revision, refreshEventsData, pushToast]
  );

  const handleSaveEventHooks = useCallback(
    async (
      hooks: {
        eventMap: EventMapHook[];
        eventMapDir: EventPosHook[];
        eventInspect: EventPosHook[];
        castleReturnEventId: number | null;
      },
      force = false
    ) => {
      if (!activeScenarioPath) return;
      const expectedRevision = force ? undefined : eventsData?.revision;
      setBusy(true);
      try {
        const res = await editorClient.setEventHooks({
          scenarioPath: activeScenarioPath,
          hooks,
          expectedRevision: expectedRevision || undefined,
          actor: "human"
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await refreshEventsData(activeScenarioPath);
        if (centerView?.kind === "maze") {
          await loadMazeFile(activeScenarioPath, centerView.file, false);
        }
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", "イベント配置フックを保存しました");
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `保存競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleSaveEventHooks(hooks, true)
          });
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, eventsData?.revision, centerView, refreshEventsData, loadMazeFile, pushToast]
  );

  const handleJumpToMazeCoord = useCallback(
    async (targetZ: number, targetX: number, targetY: number) => {
      if (!activeScenarioPath || !overview) return;
      const floor = overview.mazes.find((m) => m.z === targetZ);
      if (!floor) {
        pushToast("warn", `階層 z=${targetZ} の迷宮ファイルが見つかりません`);
        return;
      }
      setCenterView({ kind: "maze", file: floor.file });
      await loadMazeFile(activeScenarioPath, floor.file, false);
      setSelectedCell({ x: targetX, y: targetY });
      setCamX(targetX);
      setCamY(targetY);
    },
    [activeScenarioPath, overview, loadMazeFile, pushToast]
  );

  const buildPlaytestUrl = useCallback(() => {
    if (!activeScenarioPath) return "/";
    const params = new URLSearchParams();
    params.set("scenario", activeScenarioPath);
    if (maze && !maze.infinite) {
      params.set("playtest", "1");
      params.set("x", String(camX));
      params.set("y", String(camY));
      params.set("z", String(maze.z));
      params.set("dir", camDir);
      const flagPairs = Object.entries(activeFlags)
        .filter(([, v]) => v !== 0)
        .map(([k, v]) => `${k}:${v}`);
      if (flagPairs.length > 0) params.set("flags", flagPairs.join(","));
    }
    return `/?${params.toString()}`;
  }, [activeScenarioPath, maze, camX, camY, camDir, activeFlags]);

  // Phase 4: Current UI Focus Context for Built-in AI Assistant & External MCP Copy
  const currentFocusContext = useMemo<Record<string, unknown>>(() => {
    if (!centerView) return { kind: "none" };
    if (centerView.kind === "maze") {
      return {
        kind: "maze",
        file: centerView.file,
        z: maze?.z ?? 0,
        selectedCell,
        camera: { x: camX, y: camY, direction: camDir },
        activeFlags
      };
    }
    if (centerView.kind === "db") {
      return {
        kind: "db",
        category: centerView.category,
        file: centerView.file,
        selectedId: selectedDbId || null
      };
    }
    if (centerView.kind === "events") {
      return { kind: "events", file: "events.json", focusEventId: centerView.focusEventId ?? null };
    }
    if (centerView.kind === "meta") {
      return { kind: "meta", file: "scenario.json" };
    }
    if (centerView.kind === "json") {
      return { kind: "json", file: centerView.file };
    }
    return { kind: centerView.kind };
  }, [centerView, maze?.z, selectedCell, camX, camY, camDir, activeFlags, selectedDbId]);

  const handleAiOperationsApplied = useCallback(
    async (newScenarioRev: string) => {
      if (!activeScenarioPath) return;
      lastLocalRevisionRef.current = newScenarioRev;
      const ov = await editorClient.getOverview(activeScenarioPath);
      setOverview(ov);
      await refreshAllDbRefs(activeScenarioPath);
      await refreshEventsData(activeScenarioPath);
      await loadMetaFile(activeScenarioPath);
      if (centerView?.kind === "maze") {
        await loadMazeFile(activeScenarioPath, centerView.file, false);
      } else if (centerView?.kind === "json") {
        await loadJsonFile(activeScenarioPath, centerView.file);
      }
      pushToast("info", "AI の編集を適用し、画面を最新化しました");
    },
    [
      activeScenarioPath,
      centerView,
      refreshAllDbRefs,
      refreshEventsData,
      loadMazeFile,
      loadMetaFile,
      loadJsonFile,
      pushToast
    ]
  );

  const handleCopyExternalAiPrompt = useCallback(
    (userDraft?: string) => {
      if (!activeScenarioPath) return;
      const lines: string[] = [
        `対象シナリオ: \`${activeScenarioPath}\``
      ];
      if (centerView?.kind === "maze" && maze) {
        lines.push(`編集中の迷宮: \`${maze.file}\` (B${maze.z + 1}F / z=${maze.z})`);
        if (selectedCell) lines.push(`選択中の座標: (${selectedCell.x}, ${selectedCell.y})`);
        lines.push(`カメラ視点: (${camX}, ${camY}) 向き=${camDir}`);
      } else if (centerView?.kind === "db") {
        lines.push(`編集中のデータベース: \`${centerView.file}\` (category=${centerView.category})`);
      } else if (centerView?.kind === "events") {
        lines.push(
          `編集中のイベント: \`events.json\`${centerView.focusEventId ? ` (Event #${centerView.focusEventId})` : ""}`
        );
      } else if (centerView && "file" in centerView) {
        lines.push(`編集中のファイル: \`${centerView.file}\``);
      }
      if (overview && overview.validation.warnings.length > 0) {
        lines.push(`現在のバリデーション警告 (${overview.validation.warnings.length}件):`);
        for (const w of overview.validation.warnings.slice(0, 8)) {
          lines.push(`- ${w}`);
        }
      }
      lines.push("");
      lines.push(`依頼内容: ${userDraft || "（ここに修正したい内容を記入してください）"}`);
      lines.push(
        "※ hizardry MCP ツール（patch_maze_floor / upsert_db_entity / upsert_event / set_event_hooks / validate_scenario 等）を使って修正し、最後に警告 0 件を確認してください。"
      );
      const text = lines.join("\n");
      if (navigator.clipboard && navigator.clipboard.writeText) {
        void navigator.clipboard.writeText(text).then(
          () => pushToast("info", "外部 AI 向けの依頼コンテキストをコピーしました"),
          () => pushToast("warn", "クリップボードコピーに失敗しました")
        );
      } else {
        window.prompt("以下をコピーして外部 AI へ貼り付けてください:", text);
      }
    },
    [activeScenarioPath, centerView, maze, selectedCell, camX, camY, camDir, overview, pushToast]
  );

  const handleSaveMeta = useCallback(
    async (updated: Record<string, unknown>, summary: string, force = false) => {
      if (!activeScenarioPath || !metaDoc) return;
      setBusy(true);
      try {
        const res = await editorClient.writeJson({
          scenarioPath: activeScenarioPath,
          file: "scenario.json",
          content: updated,
          expectedRevision: force ? undefined : metaDoc.revision,
          actor: "human",
          summary
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await loadMetaFile(activeScenarioPath);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", "scenario.json を保存しました");
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `保存競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleSaveMeta(updated, summary, true)
          });
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, metaDoc, loadMetaFile, pushToast]
  );

  const handleSaveJson = useCallback(
    async (parsed: unknown, summary: string, force = false) => {
      if (!activeScenarioPath || !jsonDoc) return;
      setBusy(true);
      try {
        const res = await editorClient.writeJson({
          scenarioPath: activeScenarioPath,
          file: jsonDoc.file,
          content: parsed,
          expectedRevision: force ? undefined : jsonDoc.revision,
          actor: "human",
          summary
        });
        lastLocalRevisionRef.current = res.scenarioRevision;
        setConflict(null);
        await loadJsonFile(activeScenarioPath, jsonDoc.file);
        const dbMatch = DB_NAV_ITEMS.find((d) => d.file === jsonDoc.file);
        if (dbMatch) await refreshDbCategory(activeScenarioPath, dbMatch.category);
        if (jsonDoc.file === "events.json") await refreshEventsData(activeScenarioPath);
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        pushToast("info", `${jsonDoc.file} を保存しました`);
      } catch (err) {
        if (err instanceof EditorRpcError && err.isConflict()) {
          const c = err.asConflict() as ConflictErrorData;
          setConflict({
            file: c.file,
            message: `保存競合: AI または他プロセスが ${c.file} を先に更新しました。`,
            expectedRevision: c.expectedRevision,
            actualRevision: c.actualRevision,
            retryAction: () => handleSaveJson(parsed, summary, true)
          });
          pushToast("warn", "競合を検知しました（上書き保護）");
        } else {
          pushToast("error", err instanceof Error ? err.message : String(err));
        }
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, jsonDoc, loadJsonFile, refreshDbCategory, pushToast]
  );

  const handleRollback = useCallback(
    async (historyId: string) => {
      if (!activeScenarioPath) return;
      setBusy(true);
      try {
        const res = await editorClient.rollback(activeScenarioPath, historyId, "human");
        lastLocalRevisionRef.current = res.scenarioRevision;
        const ov = await editorClient.getOverview(activeScenarioPath);
        setOverview(ov);
        const dbMatch = DB_NAV_ITEMS.find((d) => d.file === res.file);
        if (dbMatch) await refreshDbCategory(activeScenarioPath, dbMatch.category);
        if (res.file === "events.json") await refreshEventsData(activeScenarioPath);
        if (centerView?.kind === "maze" && centerView.file === res.file) {
          if (res.deleted) setMaze(null);
          else await loadMazeFile(activeScenarioPath, res.file, false);
        } else if (centerView?.kind === "meta" && res.file === "scenario.json") {
          await loadMetaFile(activeScenarioPath);
        } else if (centerView?.kind === "json" && centerView.file === res.file && !res.deleted) {
          await loadJsonFile(activeScenarioPath, res.file);
        }
        pushToast("info", `${res.file} をロールバックしました`);
      } catch (err) {
        pushToast("error", err instanceof Error ? err.message : String(err));
      } finally {
        setBusy(false);
      }
    },
    [activeScenarioPath, centerView, loadMazeFile, loadJsonFile, loadMetaFile, refreshDbCategory, pushToast]
  );

  const openCreateScenarioModal = () => {
    setNewSlug("");
    setNewScenarioId("");
    setNewTitle("");
    setNewTemplate(scenarios.find((s) => s.path === "scenarios/mini_crypt")?.path || activeScenarioPath || "scenarios/mini_crypt");
    setScenarioModalMode("create");
  };

  const openDuplicateScenarioModal = () => {
    if (!activeScenarioPath) return;
    const cur = scenarios.find((s) => s.path === activeScenarioPath);
    const baseSlug = activeScenarioPath.split("/").pop() || "scenario";
    const existingSlugs = new Set(scenarios.map((s) => s.path.split("/").pop() || ""));
    let candidateSlug = `${baseSlug}_copy`;
    let n = 2;
    while (existingSlugs.has(candidateSlug)) {
      candidateSlug = `${baseSlug}_copy${n}`;
      n += 1;
    }
    const baseId = cur?.id || baseSlug;
    const suffix = candidateSlug.slice(baseSlug.length);
    setNewSlug(candidateSlug);
    setNewScenarioId(`${baseId}${suffix}`);
    setNewTitle("");
    setNewTemplate(activeScenarioPath);
    setScenarioModalMode("duplicate");
  };

  const handleCreateScenario = async (e: React.FormEvent) => {
    e.preventDefault();
    if (!newSlug.trim()) return;
    const isDup = scenarioModalMode === "duplicate";
    setBusy(true);
    try {
      const slugTrim = newSlug.trim();
      const idTrim = newScenarioId.trim() || slugTrim;
      const created = await editorClient.createScenario({
        slug: slugTrim,
        id: idTrim,
        title: newTitle.trim() || undefined,
        templatePath: newTemplate
      });
      await loadScenarioList();
      await loadScenario(created.path);
      setScenarioModalMode(null);
      setNewSlug("");
      setNewScenarioId("");
      setNewTitle("");
      pushToast("info", isDup ? `シナリオを複製しました: ${created.path}` : `新規シナリオ ${created.path} を作成しました`);
    } catch (err) {
      pushToast("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const handleCreateFloor = async (e: React.FormEvent) => {
    e.preventDefault();
    if (!activeScenarioPath || !floorFile.trim()) return;
    setBusy(true);
    try {
      const fname = floorFile.endsWith(".json") ? floorFile.trim() : `${floorFile.trim()}.json`;
      const res = await editorClient.createMaze({
        scenarioPath: activeScenarioPath,
        file: fname,
        z: floorZ,
        nameEn: floorNameEn.trim() || `B${floorZ + 1}F`,
        nameJp: floorNameJp.trim() || `地下${floorZ + 1}階`,
        width: floorW,
        height: floorH
      });
      if (floorOx !== 0 || floorOy !== 0) {
        const resized = await editorClient.patchMaze({
          scenarioPath: activeScenarioPath,
          file: res.file,
          patch: { resize: { origin: [floorOx, floorOy], size: [floorW, floorH] } },
          actor: "human",
          summary: `Set initial floor origin to (${floorOx}, ${floorOy})`
        });
        lastLocalRevisionRef.current = resized.scenarioRevision;
      } else {
        lastLocalRevisionRef.current = res.scenarioRevision;
      }
      const ov = await editorClient.getOverview(activeScenarioPath);
      setOverview(ov);
      setCenterView({ kind: "maze", file: res.file });
      await loadMazeFile(activeScenarioPath, res.file, true);
      setShowNewFloor(false);
      pushToast("info", `新規フロア ${res.file} を作成しました`);
    } catch (err) {
      pushToast("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const [showPackModal, setShowPackModal] = useState(false);
  const [packOutPath, setPackOutPath] = useState("");
  const [packKey, setPackKey] = useState("");
  const [packIncludeUnusedScenario, setPackIncludeUnusedScenario] = useState(false);
  const [packIncludeUnusedRtp, setPackIncludeUnusedRtp] = useState(false);
  const [packReport, setPackReport] = useState<PackScenarioResult | null>(null);

  const openPackModal = () => {
    if (!activeScenarioPath) return;
    const slug = activeScenarioPath.split("/").pop() || "scenario";
    setPackOutPath(`scenarios/${slug}.hizpack`);
    setPackKey("");
    setPackIncludeUnusedScenario(false);
    setPackIncludeUnusedRtp(false);
    setPackReport(null);
    setShowPackModal(true);
  };

  const handlePackSubmit = async (e: React.FormEvent) => {
    e.preventDefault();
    if (!activeScenarioPath || !packOutPath.trim()) return;
    setBusy(true);
    try {
      const res = await editorClient.pack({
        scenarioPath: activeScenarioPath,
        outputPath: packOutPath.trim(),
        key: packKey.trim() || undefined,
        includeUnusedScenario: packIncludeUnusedScenario,
        includeUnusedRtp: packIncludeUnusedRtp
      });
      setPackReport(res);
      pushToast(
        "info",
        `${res.outputPath} を出力しました（${res.packedFiles} ファイル / RTP自動補完 ${res.rtpSupplemented ?? 0} 件）`
      );
    } catch (err) {
      pushToast("error", err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  };

  const selectedCellInfo = useMemo(() => {
    if (!maze || !selectedCell) return null;
    const cell = maze.cells.find((c) => c.x === selectedCell.x && c.y === selectedCell.y) || null;
    const rb = maze.roomBattles.find((r) => r.x === selectedCell.x && r.y === selectedCell.y) || null;
    const evs = maze.eventsOnFloor.filter((ev) => ev.x === selectedCell.x && ev.y === selectedCell.y);
    const fps = maze.flagPatches.filter((fp) => fp.x === selectedCell.x && fp.y === selectedCell.y);
    return { cell, rb, evs, fps };
  }, [maze, selectedCell]);

  const extraJsonFiles = useMemo(
    () =>
      (overview?.files || []).filter(
        (f) =>
          !f.file.startsWith("mazes/") &&
          f.file !== "scenario.json" &&
          f.file !== "events.json" &&
          !DB_NAV_ITEMS.some((d) => d.file === f.file)
      ),
    [overview]
  );

  return (
    <div className="studio-shell">
      {/* Top Bar */}
      <header className="studio-topbar">
        <div className="brand-block">
          <span className="sigil">❖</span>
          <span className="brand-name">HIZARDRY Studio</span>
          <span className="beta-tag">Phase 4</span>
        </div>

        <div className="scenario-picker">
          <select
            className="select-input"
            value={activeScenarioPath}
            onChange={(e) => void loadScenario(e.target.value)}
          >
            {scenarios.map((sc) => (
              <option key={sc.path} value={sc.path}>
                {sc.id} ({sc.path})
              </option>
            ))}
          </select>
          <button type="button" className="btn" onClick={openCreateScenarioModal}>
            + 新規シナリオ
          </button>
          <button
            type="button"
            className="btn"
            disabled={!activeScenarioPath || busy}
            title="現在開いているシナリオを丸ごと複製（迷宮・DB・イベント・素材すべてコピー）"
            onClick={openDuplicateScenarioModal}
          >
            ⎘ 複製
          </button>
        </div>

        <div className="topbar-right">
          {overview && (
            <span
              className={`val-pill ${overview.validation.valid ? "val-ok" : "val-warn"}`}
              title={overview.validation.warnings.join("\n")}
            >
              {overview.validation.error
                ? "構文エラー"
                : overview.validation.valid
                ? "✓ Validation OK"
                : `⚠ 警告 ${overview.validation.warningCount}件`}
            </span>
          )}
          <span
            className={`sync-pill ${wsConnected ? "sync-on" : "sync-off"}`}
            title="MCP / ディスク直接編集のリアルタイム同期ステータス"
          >
            ● {wsConnected ? "Live同期 ON" : "再接続中..."}
          </span>
          <button
            type="button"
            className="btn"
            disabled={!activeScenarioPath}
            title="現在の画面・座標・警告をコピーして Antigravity / Claude Desktop / Gemini CLI 等へ貼り付け"
            onClick={() => handleCopyExternalAiPrompt()}
          >
            📋 AI依頼コピー
          </button>
          <button
            type="button"
            className={`btn ${rightTab === "ai" ? "btn-primary" : ""}`}
            onClick={() => setRightTab((t) => (t === "ai" ? "inspector" : "ai"))}
          >
            🤖 AIチャット
          </button>
          <button type="button" className="btn" disabled={busy || !activeScenarioPath} onClick={openPackModal}>
            .hizpack 出力
          </button>
          <a
            href={activeScenarioPath ? `/?scenario=${encodeURIComponent(activeScenarioPath)}` : "/"}
            target="_blank"
            rel="noreferrer"
            className="btn btn-primary"
          >
            ▶ プレイ画面を開く
          </a>
        </div>
      </header>

      {toast && <div className={`toast toast-${toast.kind}`}>{toast.text}</div>}

      {conflict && (
        <div className="conflict-banner">
          <div>
            <strong>競合検知:</strong> {conflict.message}
            <span className="conflict-revs">
              {" "}(編集中: {conflict.expectedRevision.slice(0, 8)} / 最新: {conflict.actualRevision.slice(0, 8)})
            </span>
          </div>
          <div className="conflict-actions">
            <button
              type="button"
              className="btn"
              onClick={async () => {
                if (!activeScenarioPath || !centerView) return;
                if (centerView.kind === "maze") await loadMazeFile(activeScenarioPath, centerView.file, false);
                else if (centerView.kind === "db") await refreshDbCategory(activeScenarioPath, centerView.category);
                else if (centerView.kind === "events") await refreshEventsData(activeScenarioPath);
                else if (centerView.kind === "meta") await loadMetaFile(activeScenarioPath);
                else if (centerView.kind === "json") await loadJsonFile(activeScenarioPath, centerView.file);
                setConflict(null);
                pushToast("info", "最新（AI/外部）の変更を取り込みました");
              }}
            >
              最新の変更を取り込む
            </button>
            {conflict.retryAction && (
              <button
                type="button"
                className="btn btn-danger"
                onClick={() => void conflict.retryAction?.()}
              >
                自分の変更で上書き
              </button>
            )}
          </div>
        </div>
      )}

      {/* Main 3-Column Studio Workspace */}
      <div className="studio-body">
        {/* Left Navigation Sidebar */}
        <aside className="left-sidebar">
          <div className="sidebar-section">
            <div className="section-head">
              <span>迷宮フロア</span>
              <button
                type="button"
                className="mini-btn"
                onClick={() => {
                  const nextZ = (overview?.mazes.reduce((m, x) => Math.max(m, x.z), -1) ?? -1) + 1;
                  setFloorZ(nextZ);
                  setFloorFile(`b${nextZ + 1}f.json`);
                  setFloorNameEn(`B${nextZ + 1}F`);
                  setFloorNameJp(`地下${nextZ + 1}階`);
                  setShowNewFloor(true);
                }}
              >
                + 追加
              </button>
            </div>
            <div className="nav-list">
              {(overview?.mazes || []).map((mz) => {
                const active = centerView?.kind === "maze" && centerView.file === mz.file;
                return (
                  <button
                    key={mz.file}
                    type="button"
                    className={`nav-item ${active ? "active" : ""}`}
                    onClick={async () => {
                      setCenterView({ kind: "maze", file: mz.file });
                      await loadMazeFile(activeScenarioPath, mz.file, true);
                    }}
                  >
                    <span className="nav-badge">B{mz.z + 1}F</span>
                    <span className="nav-label">{mz.name.jp || mz.name.en || mz.file}</span>
                    {mz.infinite && <span className="inf-tag">∞</span>}
                  </button>
                );
              })}
            </div>
          </div>

          <div className="sidebar-section">
            <div className="section-head">
              <span>データベース (GUI)</span>
            </div>
            <div className="nav-list">
              <button
                type="button"
                className={`nav-item ${centerView?.kind === "meta" ? "active" : ""}`}
                onClick={async () => {
                  setCenterView({ kind: "meta", file: "scenario.json" });
                  await loadMetaFile(activeScenarioPath);
                }}
              >
                <span className="nav-icon">⚙</span>
                <span className="nav-label">基本設定・商店</span>
              </button>
              {DB_NAV_ITEMS.map((it) => {
                const active = centerView?.kind === "db" && centerView.category === it.category;
                const cnt = dbCache[it.category]?.count;
                return (
                  <button
                    key={it.category}
                    type="button"
                    className={`nav-item ${active ? "active" : ""}`}
                    onClick={async () => {
                      setCenterView({ kind: "db", category: it.category, file: it.file });
                      if (!dbCache[it.category]) {
                        await refreshDbCategory(activeScenarioPath, it.category);
                      }
                    }}
                  >
                    <span className="nav-icon">{it.icon}</span>
                    <span className="nav-label">{it.label}</span>
                    {cnt !== undefined && <span className="nav-count">{cnt}</span>}
                  </button>
                );
              })}
              <button
                type="button"
                className={`nav-item ${centerView?.kind === "events" ? "active" : ""}`}
                onClick={async () => {
                  setCenterView({ kind: "events", file: "events.json", focusEventId: null });
                  await refreshEventsData(activeScenarioPath);
                }}
              >
                <span className="nav-icon">📜</span>
                <span className="nav-label">イベント・AI-NPC</span>
                {eventsData && <span className="nav-count">{eventsData.events.length}</span>}
              </button>
              <button
                type="button"
                className={`nav-item ${centerView?.kind === "assets" ? "active" : ""}`}
                onClick={async () => {
                  setCenterView({ kind: "assets" });
                  await refreshAssets(activeScenarioPath);
                }}
              >
                <span className="nav-icon">🖼</span>
                <span className="nav-label">素材管理 (画像/音)</span>
              </button>
            </div>
          </div>

          <div className="sidebar-section">
            <div className="section-head">
              <span>その他 JSON</span>
            </div>
            <div className="nav-list">
              {extraJsonFiles.map((f) => {
                const active = centerView?.kind === "json" && centerView.file === f.file;
                return (
                  <button
                    key={f.file}
                    type="button"
                    className={`nav-item ${active ? "active" : ""}`}
                    onClick={async () => {
                      setCenterView({ kind: "json", file: f.file });
                      await loadJsonFile(activeScenarioPath, f.file);
                    }}
                  >
                    <span className="nav-file-icon">{"{}"}</span>
                    <span className="nav-label">{f.file}</span>
                  </button>
                );
              })}
            </div>
          </div>
        </aside>

        {/* Center Main Editor Pane */}
        <main className="center-pane">
          {centerView?.kind === "maze" && maze ? (
            <div className="maze-workspace">
              <div className="maze-toolbar">
                <div className="maze-title-bar">
                  <strong>{maze.name.jp || maze.name.en}</strong>
                  <span className="rev-pill">{maze.file} · rev:{maze.revision.slice(0, 8)}</span>
                  <div className="seg-group">
                    <button
                      type="button"
                      className={`seg-btn ${mazeSubTab === "map" ? "active" : ""}`}
                      onClick={() => setMazeSubTab("map")}
                    >
                      🗺 マップ編集
                    </button>
                    <button
                      type="button"
                      className={`seg-btn ${mazeSubTab === "settings" ? "active" : ""}`}
                      onClick={() => setMazeSubTab("settings")}
                    >
                      ⚙ 階層設定・敵・玄室・フラグ
                    </button>
                  </div>
                  {!maze.infinite && (
                    <a
                      href={buildPlaytestUrl()}
                      target="_blank"
                      rel="noreferrer"
                      className="btn btn-primary"
                      style={{ padding: "3px 9px", fontSize: 11 }}
                      title={`B${maze.z + 1}F (${camX},${camY}) [${camDir}] から現在のフラグ状態で即テストプレイ`}
                    >
                      🎮 このマスから即テストプレイ
                    </a>
                  )}
                  <button
                    type="button"
                    className="mini-btn"
                    onClick={async () => {
                      setCenterView({ kind: "json", file: maze.file });
                      await loadJsonFile(activeScenarioPath, maze.file);
                    }}
                  >
                    JSON直接編集
                  </button>
                </div>

                {!maze.infinite && mazeSubTab === "map" && (
                  <div className="tool-palette">
                    {TOOL_GROUPS.map((g) => (
                      <div key={g.title} className="tool-group">
                        <span className="tool-group-label">{g.title}</span>
                        <div className="tool-btns">
                          {g.items.map((it) => (
                            <button
                              key={it.id}
                              type="button"
                              className={`tool-btn ${mazeTool === it.id ? "active" : ""}`}
                              title={it.hint}
                              onClick={() => setMazeTool(it.id)}
                            >
                              {it.label}
                            </button>
                          ))}
                        </div>
                      </div>
                    ))}
                  </div>
                )}

                {!maze.infinite && mazeSubTab === "map" && (
                  <div className="maze-subbar">
                    <div className="overlay-checks">
                      <label className="chk-label">
                        <input
                          type="checkbox"
                          checked={overlays.rooms}
                          onChange={(e) => setOverlays((o) => ({ ...o, rooms: e.target.checked }))}
                        />
                        <span>玄室</span>
                      </label>
                      <label className="chk-label">
                        <input
                          type="checkbox"
                          checked={overlays.roomBattles}
                          onChange={(e) => setOverlays((o) => ({ ...o, roomBattles: e.target.checked }))}
                        />
                        <span>玄室戦</span>
                      </label>
                      <label className="chk-label">
                        <input
                          type="checkbox"
                          checked={overlays.events}
                          onChange={(e) => setOverlays((o) => ({ ...o, events: e.target.checked }))}
                        />
                        <span>イベント</span>
                      </label>
                      <label className="chk-label">
                        <input
                          type="checkbox"
                          checked={overlays.flagPatches}
                          onChange={(e) => setOverlays((o) => ({ ...o, flagPatches: e.target.checked }))}
                        />
                        <span>フラグ変化</span>
                      </label>
                    </div>

                    <div className="size-zoom-controls">
                      <label className="inline-field" title="原点X（マイナス座標可）">
                        <span>原点X</span>
                        <input
                          type="number"
                          value={resizeOx}
                          onChange={(e) => setResizeOx(Number(e.target.value))}
                          className="num-input"
                        />
                      </label>
                      <label className="inline-field" title="原点Y（マイナス座標可）">
                        <span>原点Y</span>
                        <input
                          type="number"
                          value={resizeOy}
                          onChange={(e) => setResizeOy(Number(e.target.value))}
                          className="num-input"
                        />
                      </label>
                      <label className="inline-field">
                        <span>幅</span>
                        <input
                          type="number"
                          min={1}
                          max={80}
                          value={resizeW}
                          onChange={(e) => setResizeW(Number(e.target.value))}
                          className="num-input"
                        />
                      </label>
                      <label className="inline-field">
                        <span>高</span>
                        <input
                          type="number"
                          min={1}
                          max={80}
                          value={resizeH}
                          onChange={(e) => setResizeH(Number(e.target.value))}
                          className="num-input"
                        />
                      </label>
                      <button
                        type="button"
                        className="mini-btn"
                        disabled={
                          busy ||
                          (resizeOx === maze.origin[0] &&
                            resizeOy === maze.origin[1] &&
                            resizeW === maze.size[0] &&
                            resizeH === maze.size[1])
                        }
                        onClick={() =>
                          void applyMazePatch(
                            { resize: { origin: [resizeOx, resizeOy], size: [resizeW, resizeH] } },
                            `Resize floor to origin (${resizeOx},${resizeOy}) ${resizeW}x${resizeH}`
                          )
                        }
                      >
                        座標範囲を適用
                      </button>

                      <label className="inline-field">
                        <span>拡大</span>
                        <input
                          type="range"
                          min={0.5}
                          max={1.8}
                          step={0.1}
                          value={zoom}
                          onChange={(e) => setZoom(Number(e.target.value))}
                        />
                      </label>
                    </div>
                  </div>
                )}
              </div>

              {mazeSubTab === "settings" ? (
                <MazeFloorSettingsPanel
                  maze={maze}
                  refs={dbRefs}
                  themeNames={Object.keys(assets?.textures || {})}
                  busy={busy}
                  selectedCell={selectedCell}
                  onApplyPatch={(patch, sum) => applyMazePatch(patch, sum)}
                />
              ) : maze.infinite ? (
                <div className="infinite-box">
                  <h3>∞ 無限プロシージャル階層 ({maze.file})</h3>
                  <p>上部の「⚙ 階層設定・敵・玄室・フラグ」タブからジェネレータやエンカウント設定を編集できます。</p>
                  <pre className="code-preview">{JSON.stringify(maze.generator, null, 2)}</pre>
                </div>
              ) : (
                <MazeCanvas2DEditor
                  maze={maze}
                  activeFlags={activeFlags}
                  tool={mazeTool}
                  overlays={overlays}
                  selectedCell={selectedCell}
                  camX={camX}
                  camY={camY}
                  camDir={camDir}
                  zoom={zoom}
                  onSelectCell={(x, y, moveCam) => {
                    setSelectedCell({ x, y });
                    if (moveCam) {
                      setCamX(x);
                      setCamY(y);
                    }
                  }}
                  onPaintEdge={handlePaintEdge}
                  onToggleNotice={handleToggleNotice}
                  onToggleRoomBattle={handleToggleRoomBattle}
                />
              )}
            </div>
          ) : centerView?.kind === "db" && dbCache[centerView.category] ? (
            <DatabaseEditorPane
              scenarioPath={activeScenarioPath}
              category={centerView.category}
              data={dbCache[centerView.category]!}
              refs={dbRefs}
              pictures={assets?.pictures || []}
              eventIds={(eventsData?.events || []).map((e) => e.id)}
              busy={busy}
              onDirtyChange={setFormDirty}
              onSelectId={setSelectedDbId}
              onUpsert={(ent, sum) => handleDbUpsert(centerView.category, ent, sum, false)}
              onDelete={(id) => handleDbDelete(centerView.category, id, false)}
              onOpenRawJson={async () => {
                setCenterView({ kind: "json", file: centerView.file });
                await loadJsonFile(activeScenarioPath, centerView.file);
              }}
              onRefreshAssets={() => refreshAssets(activeScenarioPath)}
            />
          ) : centerView?.kind === "events" && eventsData ? (
            <EventsEditorPane
              scenarioPath={activeScenarioPath}
              data={eventsData}
              mazes={overview?.mazes || []}
              refs={dbRefs}
              pictures={assets?.pictures || []}
              audio={assets?.audio || []}
              initialEventId={centerView.focusEventId ?? null}
              busy={busy}
              onDirtyChange={setFormDirty}
              onUpsertEvent={(id, body, sum) => handleUpsertEvent(id, body, sum, false)}
              onDeleteEvent={(id) => handleDeleteEvent(id, false)}
              onSaveHooks={(h) => handleSaveEventHooks(h, false)}
              onJumpToCoord={(z, x, y) => void handleJumpToMazeCoord(z, x, y)}
              onOpenRawJson={async () => {
                setCenterView({ kind: "json", file: "events.json" });
                await loadJsonFile(activeScenarioPath, "events.json");
              }}
              onRefreshAssets={() => refreshAssets(activeScenarioPath)}
            />
          ) : centerView?.kind === "meta" && metaDoc ? (
            <ScenarioMetaEditor
              scenarioPath={activeScenarioPath}
              assets={assets}
              revision={metaDoc.revision}
              content={metaDoc.content}
              refs={dbRefs}
              busy={busy}
              onDirtyChange={setFormDirty}
              onSave={(upd, sum) => handleSaveMeta(upd, sum, false)}
              onOpenRawJson={async () => {
                setCenterView({ kind: "json", file: "scenario.json" });
                await loadJsonFile(activeScenarioPath, "scenario.json");
              }}
            />
          ) : centerView?.kind === "assets" ? (
            <AssetManagerPane
              scenarioPath={activeScenarioPath}
              assets={assets}
              mazes={overview?.mazes || []}
              refs={dbRefs}
              onRefresh={() => refreshAssets(activeScenarioPath)}
              onNotify={pushToast}
            />
          ) : centerView?.kind === "json" && jsonDoc ? (
            <JsonFileEditor
              file={jsonDoc.file}
              revision={jsonDoc.revision}
              rawText={jsonDoc.rawText}
              saving={busy}
              onDirtyChange={setJsonDirty}
              onSave={(parsed, summary) => handleSaveJson(parsed, summary, false)}
              onBackToForm={
                jsonDoc.file.startsWith("mazes/") ||
                jsonDoc.file === "scenario.json" ||
                jsonDoc.file === "events.json" ||
                jsonDoc.file === "assets.json" ||
                jsonDoc.file === "audio.json" ||
                DB_NAV_ITEMS.some((d) => d.file === jsonDoc.file)
                  ? async () => {
                      const f = jsonDoc.file;
                      if (f.startsWith("mazes/")) {
                        setCenterView({ kind: "maze", file: f });
                        await loadMazeFile(activeScenarioPath, f, false);
                      } else if (f === "scenario.json") {
                        setCenterView({ kind: "meta", file: "scenario.json" });
                        await loadMetaFile(activeScenarioPath);
                      } else if (f === "events.json") {
                        setCenterView({ kind: "events", file: "events.json", focusEventId: null });
                        await refreshEventsData(activeScenarioPath);
                      } else if (f === "assets.json" || f === "audio.json") {
                        setCenterView({ kind: "assets" });
                        await refreshAssets(activeScenarioPath);
                      } else {
                        const dbItem = DB_NAV_ITEMS.find((d) => d.file === f);
                        if (dbItem) {
                          setCenterView({ kind: "db", category: dbItem.category, file: dbItem.file });
                          await refreshDbCategory(activeScenarioPath, dbItem.category);
                        }
                      }
                    }
                  : undefined
              }
            />
          ) : (
            <div className="empty-center">左のメニューからシナリオまたはファイルを選択してください。</div>
          )}
        </main>

        {/* Right Sidebar */}
        <aside className="right-sidebar">
          <div className="right-tab-bar">
            <button
              type="button"
              className={`seg-btn ${rightTab === "inspector" ? "active" : ""}`}
              style={{ flex: 1 }}
              onClick={() => setRightTab("inspector")}
            >
              プレビュー・詳細
            </button>
            <button
              type="button"
              className={`seg-btn ${rightTab === "ai" ? "active" : ""}`}
              style={{ flex: 1 }}
              onClick={() => setRightTab("ai")}
            >
              🤖 AIアシスタント
            </button>
          </div>

          {rightTab === "ai" ? (
            <AiAssistantPane
              scenarioPath={activeScenarioPath}
              focusContext={currentFocusContext}
              warningCount={overview?.validation.warningCount ?? 0}
              onOperationsApplied={handleAiOperationsApplied}
              onRollbackHistory={handleRollback}
              onCopyExternalPrompt={handleCopyExternalAiPrompt}
            />
          ) : (
            <>
              {centerView?.kind === "maze" && (
            <>
              <MazePreviewPane
                scenarioPath={activeScenarioPath}
                maze={maze}
                camX={camX}
                camY={camY}
                camDir={camDir}
                activeFlags={activeFlags}
                onMoveCamera={(x, y, d) => {
                  setCamX(x);
                  setCamY(y);
                  setCamDir(d);
                  setSelectedCell({ x, y });
                }}
                onToggleFlag={(idx) =>
                  setActiveFlags((prev) => ({ ...prev, [idx]: (prev[idx] ?? 0) >= 1 ? 0 : 1 }))
                }
              />

              {maze && (
                <div className="panel-card">
                  <div className="panel-title">
                    セル情報 {selectedCell ? `(${selectedCell.x}, ${selectedCell.y})` : ""}
                  </div>
                  {selectedCellInfo?.cell ? (
                    <div className="inspector-body">
                      <div className="kv-row">
                        <span>壁面:</span>
                        <code>
                          N:{selectedCellInfo.cell.n} E:{selectedCellInfo.cell.e} S:{selectedCellInfo.cell.s} W:{selectedCellInfo.cell.w}
                        </code>
                      </div>
                      <div className="kv-row">
                        <span>床属性:</span>
                        <span>
                          {selectedCellInfo.cell.notices.length > 0
                            ? selectedCellInfo.cell.notices.join(", ")
                            : "なし"}
                        </span>
                      </div>
                      {selectedCellInfo.rb && (
                        <div className="kv-row">
                          <span>玄室戦闘:</span>
                          <span>
                            確率 {selectedCellInfo.rb.prob}% / 敵ID [{selectedCellInfo.rb.enemies.join(", ")}]
                          </span>
                        </div>
                      )}
                      {selectedCellInfo.evs.length > 0 && (
                        <div className="kv-row">
                          <span>イベント:</span>
                          <div className="flag-chips">
                            {selectedCellInfo.evs.map((e, i) => (
                              <button
                                key={i}
                                type="button"
                                className="chip-btn chip-on"
                                title="クリックしてイベントエディタで開く"
                                onClick={async () => {
                                  await refreshEventsData(activeScenarioPath);
                                  setCenterView({ kind: "events", file: "events.json", focusEventId: e.eventId });
                                }}
                              >
                                #{e.eventId}({e.kind}{e.direction ? `:${e.direction}` : ""})
                              </button>
                            ))}
                          </div>
                        </div>
                      )}
                      {selectedCellInfo.fps.length > 0 && (
                        <div className="kv-row">
                          <span>フラグ変化:</span>
                          <span>
                            {selectedCellInfo.fps.map((f) => `evf.${f.flagIndex}>=${f.minValue ?? 1}`).join(", ")}
                          </span>
                        </div>
                      )}
                    </div>
                  ) : (
                    <div className="muted-note">グリッド上のマスをクリックすると詳細が表示されます。</div>
                  )}

                  {maze.floorSummary && (
                    <div className="floor-summary-grid">
                      <div>扉: {maze.floorSummary.doors}</div>
                      <div>閉玄室: {maze.floorSummary.enclosedRooms}</div>
                      <div>
                        玄室戦: {maze.floorSummary.validRoomBattles}/{maze.floorSummary.roomBattles}
                      </div>
                      <div className={maze.floorSummary.unreachableTiles > 0 ? "text-warn" : ""}>
                        未到達: {maze.floorSummary.unreachableTiles}
                      </div>
                    </div>
                  )}
                </div>
              )}
            </>
          )}

          {/* Validation Warnings Panel */}
          <div className="panel-card">
            <div className="panel-title">
              バリデーション ({overview?.validation.warningCount ?? 0} 件の警告)
            </div>
            {overview?.validation.error ? (
              <div className="error-strip">{overview.validation.error}</div>
            ) : !overview || overview.validation.warnings.length === 0 ? (
              <div className="ok-note">✓ 参照切れ・到達不能・玄室ルール違反はありません。</div>
            ) : (
              <ul className="warning-list">
                {overview.validation.warnings.map((w, i) => (
                  <li key={i}>{w}</li>
                ))}
              </ul>
            )}
          </div>

          <HistorySidebar
            entries={overview?.history || []}
            busy={busy}
            onRollback={handleRollback}
          />
            </>
          )}
        </aside>
      </div>

      {/* Modal: New / Duplicate Scenario */}
      {scenarioModalMode && (
        <div className="modal-backdrop" onClick={() => setScenarioModalMode(null)}>
          <form className="modal-card" onClick={(e) => e.stopPropagation()} onSubmit={handleCreateScenario}>
            <h3>{scenarioModalMode === "duplicate" ? "シナリオを複製" : "新規シナリオ作成"}</h3>
            {scenarioModalMode === "duplicate" && (
              <div className="muted-note" style={{ marginBottom: 8 }}>
                複製元: <code>{newTemplate}</code>（全 JSON・迷宮・画像・音声アセットをコピーし、履歴は新規初期化します）
              </div>
            )}
            <label className="form-field">
              <span>フォルダ名 (ASCII 英数字 / _ / -)</span>
              <input
                required
                className="text-input mono-input"
                placeholder="my_dungeon"
                value={newSlug}
                onChange={(e) => setNewSlug(e.target.value)}
              />
            </label>
            <label className="form-field">
              <span>シナリオ ID（空欄でフォルダ名と同じ・セーブデータ分離に使用）</span>
              <input
                className="text-input mono-input"
                placeholder={newSlug.trim() || "my_dungeon"}
                value={newScenarioId}
                onChange={(e) => setNewScenarioId(e.target.value)}
              />
            </label>
            <label className="form-field">
              <span>
                {scenarioModalMode === "duplicate"
                  ? "迷宮入場タイトルの上書き（空欄で複製元のまま維持）"
                  : "表示タイトル（任意）"}
              </span>
              <input
                className="text-input"
                placeholder={scenarioModalMode === "duplicate" ? "変更しない場合は空欄" : "忘却の試練場"}
                value={newTitle}
                onChange={(e) => setNewTitle(e.target.value)}
              />
            </label>
            {scenarioModalMode === "create" && (
              <label className="form-field">
                <span>コピー元テンプレート</span>
                <select
                  className="select-input"
                  value={newTemplate}
                  onChange={(e) => setNewTemplate(e.target.value)}
                >
                  {scenarios.map((sc) => (
                    <option key={sc.path} value={sc.path}>
                      {sc.id} ({sc.path})
                    </option>
                  ))}
                </select>
              </label>
            )}
            <div className="modal-actions">
              <button type="button" className="btn" onClick={() => setScenarioModalMode(null)}>
                キャンセル
              </button>
              <button type="submit" className="btn btn-primary" disabled={busy}>
                {scenarioModalMode === "duplicate" ? "複製する" : "作成"}
              </button>
            </div>
          </form>
        </div>
      )}

      {/* Modal: New Floor */}
      {showNewFloor && (
        <div className="modal-backdrop" onClick={() => setShowNewFloor(false)}>
          <form className="modal-card" onClick={(e) => e.stopPropagation()} onSubmit={handleCreateFloor}>
            <h3>新規迷宮フロア追加</h3>
            <label className="form-field">
              <span>ファイル名</span>
              <input
                required
                className="text-input"
                value={floorFile}
                onChange={(e) => setFloorFile(e.target.value)}
              />
            </label>
            <div className="form-row-2">
              <label className="form-field">
                <span>原点 (X, Y / マイナス可)</span>
                <div className="size-pair">
                  <input
                    type="number"
                    className="text-input"
                    value={floorOx}
                    onChange={(e) => setFloorOx(Number(e.target.value))}
                  />
                  <span>,</span>
                  <input
                    type="number"
                    className="text-input"
                    value={floorOy}
                    onChange={(e) => setFloorOy(Number(e.target.value))}
                  />
                </div>
              </label>
              <label className="form-field">
                <span>サイズ (幅 × 高)</span>
                <div className="size-pair">
                  <input
                    type="number"
                    min={1}
                    max={80}
                    className="text-input"
                    value={floorW}
                    onChange={(e) => setFloorW(Number(e.target.value))}
                  />
                  <span>×</span>
                  <input
                    type="number"
                    min={1}
                    max={80}
                    className="text-input"
                    value={floorH}
                    onChange={(e) => setFloorH(Number(e.target.value))}
                  />
                </div>
              </label>
            </div>
            <label className="form-field">
              <span>階層 z (0=B1F)</span>
              <input
                type="number"
                className="text-input"
                value={floorZ}
                onChange={(e) => setFloorZ(Number(e.target.value))}
              />
            </label>
            <label className="form-field">
              <span>日本語名</span>
              <input
                className="text-input"
                value={floorNameJp}
                onChange={(e) => setFloorNameJp(e.target.value)}
              />
            </label>
            <label className="form-field">
              <span>英語名</span>
              <input
                className="text-input"
                value={floorNameEn}
                onChange={(e) => setFloorNameEn(e.target.value)}
              />
            </label>
            <div className="modal-actions">
              <button type="button" className="btn" onClick={() => setShowNewFloor(false)}>
                キャンセル
              </button>
              <button type="submit" className="btn btn-primary" disabled={busy}>
                フロア作成
              </button>
            </div>
          </form>
        </div>
      )}

      {showPackModal && (
        <div className="modal-backdrop" onClick={() => !busy && setShowPackModal(false)}>
          <form className="modal-card" style={{ width: "min(620px, 94vw)", maxWidth: 620 }} onClick={(e) => e.stopPropagation()} onSubmit={handlePackSubmit}>
            <div className="panel-header-row" style={{ marginBottom: 8 }}>
              <strong>📦 .hizpack アーカイブ出力</strong>
              <button type="button" className="mini-btn" disabled={busy} onClick={() => setShowPackModal(false)}>
                ✕ 閉じる
              </button>
            </div>
            <div className="muted-note" style={{ marginBottom: 10 }}>
              既定では、シナリオ内で参照されている画像・AA・迷宮テクスチャ・BGM・SE を自動抽出し、シナリオフォルダに無い素材は共通リソース（<code>res/</code>）から自動補完して単体完結型の <code>.hizpack</code> を出力します。
            </div>
            <label className="form-field">
              <span>出力先ファイルパス</span>
              <input
                className="text-input"
                value={packOutPath}
                disabled={busy}
                onChange={(e) => setPackOutPath(e.target.value)}
                required
              />
            </label>
            <label className="form-field" style={{ marginTop: 8 }}>
              <span>カスタム暗号鍵（任意・空欄で標準鍵）</span>
              <input
                className="text-input"
                placeholder="空欄で標準キーを使用"
                value={packKey}
                disabled={busy}
                onChange={(e) => setPackKey(e.target.value)}
              />
            </label>
            <div style={{ display: "flex", flexDirection: "column", gap: 6, marginTop: 10 }}>
              <label className="chk-label">
                <input
                  type="checkbox"
                  disabled={busy}
                  checked={packIncludeUnusedScenario}
                  onChange={(e) => setPackIncludeUnusedScenario(e.target.checked)}
                />
                <span>未使用のシナリオ独自ファイルも含めてすべて同梱する</span>
              </label>
              <label className="chk-label">
                <input
                  type="checkbox"
                  disabled={busy}
                  checked={packIncludeUnusedRtp}
                  onChange={(e) => setPackIncludeUnusedRtp(e.target.checked)}
                />
                <span>未使用の共通リソース (res/) も含めてすべて同梱する</span>
              </label>
            </div>

            {packReport && (
              <div className="bulk-section" style={{ marginTop: 12 }}>
                <div className="sub-title">出力レポート</div>
                <div className="muted-note">
                  出力先: <code>{packReport.outputPath}</code>（
                  {packReport.outputSizeBytes != null
                    ? `${(packReport.outputSizeBytes / (1024 * 1024)).toFixed(2)} MB`
                    : ""}
                  ）
                </div>
                <div className="muted-note">
                  同梱ファイル数: <strong>{packReport.packedFiles}</strong> 件（シナリオ直下:{" "}
                  <strong>{packReport.scenarioFiles ?? 0}</strong> 件 ／ 共通リソース自動補完:{" "}
                  <strong>{packReport.rtpSupplemented ?? 0}</strong> 件）
                </div>
                {(packReport.skippedUnusedScenario?.length ?? 0) > 0 && (
                  <details style={{ marginTop: 4 }}>
                    <summary className="muted-note" style={{ cursor: "pointer" }}>
                      未使用のため除外されたシナリオ直下ファイル ({packReport.skippedUnusedScenario!.length} 件)
                    </summary>
                    <div className="mono-text" style={{ maxHeight: 110, overflowY: "auto", fontSize: 11, marginTop: 4 }}>
                      {packReport.skippedUnusedScenario!.map((f) => (
                        <div key={f}>{f}</div>
                      ))}
                    </div>
                  </details>
                )}
                {((packReport.missingPictureIds?.length ?? 0) > 0 ||
                  (packReport.missingAssetPaths?.length ?? 0) > 0) && (
                  <div className="error-strip" style={{ marginTop: 6 }}>
                    {(packReport.missingPictureIds?.length ?? 0) > 0 && (
                      <div>
                        ⚠ 画像も AA も見つからなかった参照 PictureID:{" "}
                        {packReport.missingPictureIds!.join(", ")}
                      </div>
                    )}
                    {(packReport.missingAssetPaths?.length ?? 0) > 0 && (
                      <div>
                        ⚠ 見つからなかった参照アセットパス: {packReport.missingAssetPaths!.join(", ")}
                      </div>
                    )}
                  </div>
                )}
              </div>
            )}

            <div className="modal-actions" style={{ marginTop: 12 }}>
              <button type="button" className="btn" disabled={busy} onClick={() => setShowPackModal(false)}>
                閉じる
              </button>
              <button type="submit" className="btn btn-primary" disabled={busy}>
                {busy ? "出力中..." : "📦 .hizpack を出力する"}
              </button>
            </div>
          </form>
        </div>
      )}
    </div>
  );
}
