import React, { useCallback, useEffect, useMemo, useRef, useState } from "react";
import { editorClient, EditorRpcError } from "./api/editorClient";
import type {
  ConflictErrorData,
  Direction,
  EditableMaze,
  EditableScenarioInfo,
  Face,
  MazePatchPayload,
  Notice,
  ScenarioChangedEvent,
  ScenarioOverview
} from "./types";
import {
  MazeCanvas2DEditor,
  type MazeTool,
  type OverlayFlags
} from "./components/MazeCanvas2DEditor";
import { MazePreviewPane } from "./components/MazePreviewPane";
import { JsonFileEditor } from "./components/JsonFileEditor";
import { HistorySidebar } from "./components/HistorySidebar";
import { stepCamera, turnDir } from "./utils/mazeViewBuilder";

type CenterView =
  | { kind: "maze"; file: string }
  | { kind: "json"; file: string };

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

export default function App() {
  const [scenarios, setScenarios] = useState<EditableScenarioInfo[]>([]);
  const [activeScenarioPath, setActiveScenarioPath] = useState<string>("");
  const [overview, setOverview] = useState<ScenarioOverview | null>(null);
  const [centerView, setCenterView] = useState<CenterView | null>(null);

  // Active maze state
  const [maze, setMaze] = useState<EditableMaze | null>(null);
  const [mazeTool, setMazeTool] = useState<MazeTool>("wall");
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

  // Resize inputs
  const [resizeW, setResizeW] = useState(4);
  const [resizeH, setResizeH] = useState(4);

  // Active JSON file state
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
  const [showNewScenario, setShowNewScenario] = useState(false);
  const [newSlug, setNewSlug] = useState("");
  const [newTitle, setNewTitle] = useState("");
  const [newTemplate, setNewTemplate] = useState("scenarios/mini_crypt");

  const [showNewFloor, setShowNewFloor] = useState(false);
  const [floorFile, setFloorFile] = useState("b3f.json");
  const [floorZ, setFloorZ] = useState(2);
  const [floorNameJp, setFloorNameJp] = useState("地下3階");
  const [floorNameEn, setFloorNameEn] = useState("B3F");
  const [floorW, setFloorW] = useState(10);
  const [floorH, setFloorH] = useState(10);

  // Refs to read latest state inside WS callbacks cleanly
  const lastLocalRevisionRef = useRef<string | null>(null);
  const jsonDirtyRef = useRef(false);
  const centerViewRef = useRef<CenterView | null>(null);
  jsonDirtyRef.current = jsonDirty;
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

  const loadMazeFile = useCallback(async (scPath: string, file: string, resetCamera = false) => {
    const m = await editorClient.getMaze(scPath, file);
    setMaze(m);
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

  const loadScenario = useCallback(
    async (scPath: string, preserveSelection = false) => {
      const ov = await editorClient.getOverview(scPath);
      setOverview(ov);
      setActiveScenarioPath(scPath);
      setConflict(null);

      if (!preserveSelection) {
        if (ov.mazes.length > 0) {
          const firstMaze = ov.mazes[0].file;
          setCenterView({ kind: "maze", file: firstMaze });
          await loadMazeFile(scPath, firstMaze, true);
          setJsonDoc(null);
        } else {
          setCenterView({ kind: "json", file: "scenario.json" });
          await loadJsonFile(scPath, "scenario.json");
          setMaze(null);
        }
      }
      return ov;
    },
    [loadMazeFile, loadJsonFile]
  );

  // Initial load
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

  // Real-Time WebSocket File Watcher (MCP / Direct Disk / Multi-Tab Sync)
  useEffect(() => {
    if (!activeScenarioPath) return;
    const stop = editorClient.watchScenario(
      activeScenarioPath,
      async (ev: ScenarioChangedEvent) => {
        // Ignore our own just-written revision echo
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

          if (cur && ev.changedFiles.includes(cur.file)) {
            if (cur.kind === "json" && jsonDirtyRef.current) {
              setConflict({
                file: cur.file,
                message: `${actorLabel} が編集中ファイル (${cur.file}) を更新しました。`,
                expectedRevision: jsonDoc?.revision || "",
                actualRevision: ov.files.find((f) => f.file === cur.file)?.revision || ""
              });
              pushToast("warn", `${actorLabel} が ${cur.file} を更新（未保存の編集と競合）`);
              return;
            }
            if (cur.kind === "maze") {
              await loadMazeFile(activeScenarioPath, cur.file, false);
            } else {
              await loadJsonFile(activeScenarioPath, cur.file);
            }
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
  }, [activeScenarioPath, loadMazeFile, loadJsonFile, pushToast, jsonDoc?.revision]);

  // Keyboard shortcuts for camera walk when in Maze mode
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

  // Apply maze patch with ETag optimistic concurrency control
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
        : [...maze.roomBattles, { x, y, prob: 75, enemies: [1] }];
      void applyMazePatch(
        { roomBattles: next },
        exists ? `Remove roomBattle (${x},${y})` : `Add roomBattle (${x},${y})`
      );
    },
    [maze, applyMazePatch]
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
    [activeScenarioPath, jsonDoc, loadJsonFile, pushToast]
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
        if (centerView?.kind === "maze" && centerView.file === res.file) {
          if (res.deleted) {
            setMaze(null);
          } else {
            await loadMazeFile(activeScenarioPath, res.file, false);
          }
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
    [activeScenarioPath, centerView, loadMazeFile, loadJsonFile, pushToast]
  );

  const handleCreateScenario = async (e: React.FormEvent) => {
    e.preventDefault();
    if (!newSlug.trim()) return;
    setBusy(true);
    try {
      const created = await editorClient.createScenario({
        slug: newSlug.trim(),
        id: newSlug.trim(),
        title: newTitle.trim() || undefined,
        templatePath: newTemplate
      });
      await loadScenarioList();
      await loadScenario(created.path);
      setShowNewScenario(false);
      setNewSlug("");
      setNewTitle("");
      pushToast("info", `新規シナリオ ${created.path} を作成しました`);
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
      lastLocalRevisionRef.current = res.scenarioRevision;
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

  const handlePack = async () => {
    if (!activeScenarioPath) return;
    const slug = activeScenarioPath.split("/").pop() || "scenario";
    const outPath = `scenarios/${slug}.hizpack`;
    setBusy(true);
    try {
      const res = await editorClient.pack(activeScenarioPath, outPath);
      pushToast("info", `${res.outputPath} を出力しました（${res.packedFiles} ファイル梱包）`);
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

  const nonMazeFiles = useMemo(
    () => (overview?.files || []).filter((f) => !f.file.startsWith("mazes/")),
    [overview]
  );

  return (
    <div className="studio-shell">
      {/* Top Bar */}
      <header className="studio-topbar">
        <div className="brand-block">
          <span className="sigil">❖</span>
          <span className="brand-name">HIZARDRY Studio</span>
          <span className="beta-tag">MVP</span>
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
          <button type="button" className="btn" onClick={() => setShowNewScenario(true)}>
            + 新規シナリオ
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
          <button type="button" className="btn" disabled={busy || !activeScenarioPath} onClick={handlePack}>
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

      {/* Toast & Conflict Banner */}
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
                if (centerView.kind === "maze") {
                  await loadMazeFile(activeScenarioPath, centerView.file, false);
                } else {
                  await loadJsonFile(activeScenarioPath, centerView.file);
                }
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
              <span>シナリオデータ (JSON)</span>
            </div>
            <div className="nav-list">
              {nonMazeFiles.map((f) => {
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
                    <span className="nav-file-icon">{}</span>
                    <span className="nav-label">{f.file}</span>
                  </button>
                );
              })}
              {(overview?.mazes || []).map((mz) => {
                const active = centerView?.kind === "json" && centerView.file === mz.file;
                return (
                  <button
                    key={`raw-${mz.file}`}
                    type="button"
                    className={`nav-item nav-sub ${active ? "active" : ""}`}
                    onClick={async () => {
                      setCenterView({ kind: "json", file: mz.file });
                      await loadJsonFile(activeScenarioPath, mz.file);
                    }}
                  >
                    <span className="nav-file-icon">{"{}"}</span>
                    <span className="nav-label">{mz.file}</span>
                  </button>
                );
              })}
            </div>
          </div>

          {overview?.validation.counts && (
            <div className="sidebar-section counts-box">
              <div className="section-head"><span>統計</span></div>
              <div className="counts-grid">
                <div>種族: {overview.validation.counts.races}</div>
                <div>職業: {overview.validation.counts.jobs}</div>
                <div>呪文: {overview.validation.counts.spells}</div>
                <div>装備/品: {overview.validation.counts.items}</div>
                <div>敵: {overview.validation.counts.enemies}</div>
                <div>イベント: {overview.validation.counts.events}</div>
              </div>
            </div>
          )}
        </aside>

        {/* Center Main Editor Pane */}
        <main className="center-pane">
          {centerView?.kind === "maze" && maze ? (
            <div className="maze-workspace">
              {/* Maze Toolbar */}
              <div className="maze-toolbar">
                <div className="maze-title-bar">
                  <strong>{maze.name.jp || maze.name.en}</strong>
                  <span className="rev-pill">{maze.file} · rev:{maze.revision.slice(0, 8)}</span>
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

                {!maze.infinite && (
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

                {!maze.infinite && (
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
                        disabled={busy || (resizeW === maze.size[0] && resizeH === maze.size[1])}
                        onClick={() =>
                          void applyMazePatch(
                            { resize: { origin: maze.origin, size: [resizeW, resizeH] } },
                            `Resize floor to ${resizeW}x${resizeH}`
                          )
                        }
                      >
                        リサイズ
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

              {/* Grid Canvas or Infinite Info */}
              {maze.infinite ? (
                <div className="infinite-box">
                  <h3>∞ 無限プロシージャル階層 ({maze.file})</h3>
                  <p>この階層はジェネレータ定義で自動生成されます。上部の「JSON直接編集」または MCP ツールから設定を編集できます。</p>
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
          ) : centerView?.kind === "json" && jsonDoc ? (
            <JsonFileEditor
              file={jsonDoc.file}
              revision={jsonDoc.revision}
              rawText={jsonDoc.rawText}
              saving={busy}
              onDirtyChange={setJsonDirty}
              onSave={(parsed, summary) => handleSaveJson(parsed, summary, false)}
            />
          ) : (
            <div className="empty-center">左のメニューからシナリオまたはファイルを選択してください。</div>
          )}
        </main>

        {/* Right Inspector, 3D Preview, Validation & History Sidebar */}
        <aside className="right-sidebar">
          <MazePreviewPane
            maze={centerView?.kind === "maze" ? maze : null}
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

          {/* Selected Cell & Floor Summary Inspector */}
          {centerView?.kind === "maze" && maze && (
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
                      <span>
                        {selectedCellInfo.evs
                          .map((e) => `#${e.eventId}(${e.kind}${e.direction ? `:${e.direction}` : ""})`)
                          .join(", ")}
                      </span>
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

          {/* Unified AI + Human History Sidebar */}
          <HistorySidebar
            entries={overview?.history || []}
            busy={busy}
            onRollback={handleRollback}
          />
        </aside>
      </div>

      {/* Modal: New Scenario */}
      {showNewScenario && (
        <div className="modal-backdrop" onClick={() => setShowNewScenario(false)}>
          <form className="modal-card" onClick={(e) => e.stopPropagation()} onSubmit={handleCreateScenario}>
            <h3>新規シナリオ作成</h3>
            <label className="form-field">
              <span>フォルダ名 (ASCII 英数字 / _ / -)</span>
              <input
                required
                className="text-input"
                placeholder="my_dungeon"
                value={newSlug}
                onChange={(e) => setNewSlug(e.target.value)}
              />
            </label>
            <label className="form-field">
              <span>表示タイトル（任意）</span>
              <input
                className="text-input"
                placeholder="忘却の試練場"
                value={newTitle}
                onChange={(e) => setNewTitle(e.target.value)}
              />
            </label>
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
            <div className="modal-actions">
              <button type="button" className="btn" onClick={() => setShowNewScenario(false)}>
                キャンセル
              </button>
              <button type="submit" className="btn btn-primary" disabled={busy}>
                作成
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
                <span>階層 z (0=B1F)</span>
                <input
                  type="number"
                  className="text-input"
                  value={floorZ}
                  onChange={(e) => setFloorZ(Number(e.target.value))}
                />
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
    </div>
  );
}
