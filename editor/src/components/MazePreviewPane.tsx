import React, { useEffect, useMemo, useRef, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { Direction, EditableMaze } from "../types";
import { buildPreviewMazeView, stepCamera, turnDir } from "../utils/mazeViewBuilder";

type PreviewMode = "3d" | "2d" | "cui";
type LightMode = "off" | "milwa" | "lomilwa";

interface MazePreviewPaneProps {
  scenarioPath: string;
  maze: EditableMaze | null;
  camX: number;
  camY: number;
  camDir: Direction;
  activeFlags: Record<number, number>;
  onMoveCamera: (x: number, y: number, dir: Direction) => void;
  onToggleFlag: (flagIndex: number) => void;
}

export const MazePreviewPane: React.FC<MazePreviewPaneProps> = ({
  scenarioPath,
  maze,
  camX,
  camY,
  camDir,
  activeFlags,
  onMoveCamera,
  onToggleFlag
}) => {
  const [mode, setMode] = useState<PreviewMode>(() =>
    window.HizardryMaze3D?.isSupported() ? "3d" : "2d"
  );
  // 3 mutually exclusive Wizardry light levels so every click has a clear, faithful effect:
  //   off     -> onLight=false, superLight=false (1-tile dark vision)
  //   milwa   -> onLight=true,  superLight=false (3-tile torchlight; dark zones dark; secret doors hidden)
  //   lomilwa -> onLight=true,  superLight=true  (3-tile true light; dark zones cleared; secret doors revealed)
  const [lightMode, setLightMode] = useState<LightMode>("milwa");
  const [cuiAscii, setCuiAscii] = useState<string>("");

  const onLight = lightMode === "milwa" || lightMode === "lomilwa";
  const superLight = lightMode === "lomilwa";

  const canvas2dRef = useRef<HTMLCanvasElement | null>(null);
  const canvas3dRef = useRef<HTMLCanvasElement | null>(null);

  const flagIndices = useMemo(() => {
    if (!maze) return [];
    const set = new Set<number>();
    for (const fp of maze.flagPatches || []) set.add(fp.flagIndex);
    return Array.from(set).sort((a, b) => a - b);
  }, [maze]);

  const mazeView = useMemo(() => {
    if (!maze || maze.infinite) return null;
    return buildPreviewMazeView(maze, activeFlags, camX, camY, camDir, onLight, superLight);
  }, [maze, activeFlags, camX, camY, camDir, onLight, superLight]);

  useEffect(() => {
    if (!mazeView) return;
    if (mode === "3d" && canvas3dRef.current && window.HizardryMaze3D?.isSupported()) {
      window.HizardryMaze3D.updateFrame(canvas3dRef.current, mazeView, null);
    } else if (mode === "2d" && canvas2dRef.current && window.HizardryMaze2D) {
      window.HizardryMaze3D?.stop();
      window.HizardryMaze2D.renderMaze2D(canvas2dRef.current, mazeView);
    } else {
      window.HizardryMaze3D?.stop();
    }
  }, [mazeView, mode]);

  // Fetch authentic 75x40 CUI ASCII rendering from Haskell UI.CuiRender.DungeonView
  const activeFlagsKey = JSON.stringify(activeFlags);
  useEffect(() => {
    if (mode !== "cui" || !maze || maze.infinite || !scenarioPath) return;
    let cancelled = false;
    (async () => {
      try {
        const res = await editorClient.renderCuiPreview({
          scenarioPath,
          file: maze.file,
          x: camX,
          y: camY,
          direction: camDir,
          onLight,
          superLight,
          activeFlags: JSON.parse(activeFlagsKey) as Record<number, number>,
          language: "JPN"
        });
        if (!cancelled) setCuiAscii(res.ascii || "");
      } catch {
        if (!cancelled) setCuiAscii("(CUI プレビュー読込エラー)");
      }
    })();
    return () => {
      cancelled = true;
    };
  }, [mode, scenarioPath, maze, maze?.revision, camX, camY, camDir, onLight, superLight, activeFlagsKey]);

  useEffect(() => {
    return () => {
      window.HizardryMaze3D?.stop();
    };
  }, []);

  if (!maze) {
    return (
      <div className="panel-card">
        <div className="panel-title">一人称プレビュー</div>
        <div className="muted-note">迷宮フロアを選択すると、ここに 3D / 2D / CUI 視界が表示されます。</div>
      </div>
    );
  }

  if (maze.infinite) {
    return (
      <div className="panel-card">
        <div className="panel-title">無限プロシージャル階層</div>
        <div className="muted-note">
          この階層は <code>infinite: true</code>（プロシージャル生成）です。JSON タブで <code>generator</code> 設定を編集できます。
        </div>
      </div>
    );
  }

  const move = (forward: boolean) => {
    const next = stepCamera(maze, activeFlags, camX, camY, camDir, forward);
    onMoveCamera(next.x, next.y, camDir);
  };

  return (
    <div className="panel-card preview-card">
      <div className="panel-header-row">
        <div className="panel-title">一人称プレビュー</div>
        <div className="seg-group">
          <button
            type="button"
            className={`seg-btn ${mode === "3d" ? "active" : ""}`}
            onClick={() => setMode("3d")}
          >
            3D
          </button>
          <button
            type="button"
            className={`seg-btn ${mode === "2d" ? "active" : ""}`}
            onClick={() => setMode("2d")}
          >
            2D
          </button>
          <button
            type="button"
            className={`seg-btn ${mode === "cui" ? "active" : ""}`}
            onClick={() => setMode("cui")}
          >
            CUI
          </button>
        </div>
      </div>

      <div className="preview-stage">
        <canvas
          ref={canvas3dRef}
          width={480}
          height={300}
          className={`preview-canvas ${mode === "3d" ? "" : "hidden"}`}
        />
        <canvas
          ref={canvas2dRef}
          width={480}
          height={300}
          className={`preview-canvas ${mode === "2d" ? "" : "hidden"}`}
        />
        <pre className={`preview-cui ${mode === "cui" ? "" : "hidden"}`}>{cuiAscii}</pre>
        <div className="preview-hud">
          ({camX}, {camY}) B{maze.z + 1}F [{camDir}] ·{" "}
          {lightMode === "off" ? "消灯" : lightMode === "milwa" ? "ミルワ" : "ロミルワ"}
        </div>
      </div>

      <div className="preview-controls">
        <div className="dpad">
          <button type="button" className="mini-btn" title="左を向く" onClick={() => onMoveCamera(camX, camY, turnDir(camDir, false))}>↺ 左</button>
          <button type="button" className="mini-btn" title="前進" onClick={() => move(true)}>▲ 前進</button>
          <button type="button" className="mini-btn" title="右を向く" onClick={() => onMoveCamera(camX, camY, turnDir(camDir, true))}>↻ 右</button>
          <button type="button" className="mini-btn" title="後退" onClick={() => move(false)}>▼ 後退</button>
        </div>

        <div className="seg-group" title="灯りレベル（消灯:視界1マス / ミルワ:視界3マス / ロミルワ:暗闇解除＋隠し扉可視化）">
          <button
            type="button"
            className={`seg-btn ${lightMode === "off" ? "active" : ""}`}
            onClick={() => setLightMode("off")}
          >
            消灯
          </button>
          <button
            type="button"
            className={`seg-btn ${lightMode === "milwa" ? "active" : ""}`}
            onClick={() => setLightMode("milwa")}
          >
            ミルワ
          </button>
          <button
            type="button"
            className={`seg-btn ${lightMode === "lomilwa" ? "active" : ""}`}
            onClick={() => setLightMode("lomilwa")}
          >
            ロミルワ
          </button>
        </div>
      </div>

      {flagIndices.length > 0 && (
        <div className="flag-sim-bar">
          <span className="sub-label">フラグ連動プレビュー:</span>
          <div className="flag-chips">
            {flagIndices.map((idx) => {
              const on = (activeFlags[idx] ?? 0) >= 1;
              return (
                <button
                  key={idx}
                  type="button"
                  className={`chip-btn ${on ? "chip-on" : ""}`}
                  onClick={() => onToggleFlag(idx)}
                  title={`evf.${idx} の ON/OFF を切り替えて flagPatches をプレビュー`}
                >
                  evf.{idx}: {on ? "ON" : "OFF"}
                </button>
              );
            })}
          </div>
        </div>
      )}
    </div>
  );
};
