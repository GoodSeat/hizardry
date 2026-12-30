import React, { useEffect, useMemo, useRef, useState } from "react";
import type { Direction, EditableMaze, Face, Notice } from "../types";
import { buildEffectiveCellMap } from "../utils/mazeViewBuilder";

export type MazeTool =
  | "select"
  | "wall"
  | "door"
  | "secret_door"
  | "passage"
  | "oneway_passage"
  | "oneway_door"
  | "notice_up"
  | "notice_down"
  | "notice_dark"
  | "notice_stone"
  | "notice_clear"
  | "room_battle";

export interface OverlayFlags {
  rooms: boolean;
  roomBattles: boolean;
  events: boolean;
  flagPatches: boolean;
  coords: boolean;
}

interface MazeCanvas2DEditorProps {
  maze: EditableMaze;
  activeFlags: Record<number, number>;
  tool: MazeTool;
  overlays: OverlayFlags;
  selectedCell: { x: number; y: number } | null;
  camX: number;
  camY: number;
  camDir: Direction;
  zoom: number;
  onSelectCell: (x: number, y: number, moveCam?: boolean) => void;
  onPaintEdge: (x: number, y: number, dir: Direction, face: Face, oneWay: boolean) => void;
  onToggleNotice: (x: number, y: number, notice: Notice | "CLEAR") => void;
  onToggleRoomBattle: (x: number, y: number) => void;
}

interface HoverTarget {
  x: number;
  y: number;
  edge?: Direction;
}

const PAD = 34;

export const MazeCanvas2DEditor: React.FC<MazeCanvas2DEditorProps> = ({
  maze,
  activeFlags,
  tool,
  overlays,
  selectedCell,
  camX,
  camY,
  camDir,
  zoom,
  onSelectCell,
  onPaintEdge,
  onToggleNotice,
  onToggleRoomBattle
}) => {
  const canvasRef = useRef<HTMLCanvasElement | null>(null);
  const [hover, setHover] = useState<HoverTarget | null>(null);

  const [ox, oy] = maze.origin;
  const [w, h] = maze.size;
  const cellPx = Math.max(18, Math.round(36 * zoom));

  const effCells = useMemo(() => buildEffectiveCellMap(maze, activeFlags), [maze, activeFlags]);

  const roomBattleSet = useMemo(() => {
    const m = new Map<string, { prob: number; enemies: number[] }>();
    for (const rb of maze.roomBattles || []) {
      m.set(`${rb.x},${rb.y}`, { prob: rb.prob, enemies: rb.enemies });
    }
    return m;
  }, [maze.roomBattles]);

  const eventPinMap = useMemo(() => {
    const m = new Map<string, typeof maze.eventsOnFloor>();
    for (const ev of maze.eventsOnFloor || []) {
      const k = `${ev.x},${ev.y}`;
      const list = m.get(k) || [];
      list.push(ev);
      m.set(k, list);
    }
    return m;
  }, [maze.eventsOnFloor]);

  const flagPatchCellSet = useMemo(() => {
    const s = new Set<string>();
    for (const fp of maze.flagPatches || []) s.add(`${fp.x},${fp.y}`);
    return s;
  }, [maze.flagPatches]);

  const isEdgeTool =
    tool === "wall" ||
    tool === "door" ||
    tool === "secret_door" ||
    tool === "passage" ||
    tool === "oneway_passage" ||
    tool === "oneway_door";

  const canvasW = PAD * 2 + w * cellPx;
  const canvasH = PAD * 2 + h * cellPx;

  const cellToPixel = (gx: number, gy: number) => {
    const col = gx - ox;
    const rowFromTop = oy + h - 1 - gy;
    return {
      px: PAD + col * cellPx,
      py: PAD + rowFromTop * cellPx
    };
  };

  const hitTest = (clientX: number, clientY: number): HoverTarget | null => {
    const canvas = canvasRef.current;
    if (!canvas) return null;
    const rect = canvas.getBoundingClientRect();
    const scaleX = canvas.width / rect.width;
    const scaleY = canvas.height / rect.height;
    const mx = (clientX - rect.left) * scaleX;
    const my = (clientY - rect.top) * scaleY;

    const col = Math.floor((mx - PAD) / cellPx);
    const rowFromTop = Math.floor((my - PAD) / cellPx);
    if (col < 0 || col >= w || rowFromTop < 0 || rowFromTop >= h) return null;

    const gx = ox + col;
    const gy = oy + h - 1 - rowFromTop;
    const lx = (mx - (PAD + col * cellPx)) / cellPx; // 0..1 left to right
    const ly = (my - (PAD + rowFromTop * cellPx)) / cellPx; // 0..1 top to bottom

    const dN = ly;
    const dS = 1 - ly;
    const dW = lx;
    const dE = 1 - lx;
    const minD = Math.min(dN, dS, dW, dE);
    let edge: Direction = "N";
    if (minD === dN) edge = "N";
    else if (minD === dS) edge = "S";
    else if (minD === dE) edge = "E";
    else edge = "W";

    return { x: gx, y: gy, edge };
  };

  useEffect(() => {
    const canvas = canvasRef.current;
    if (!canvas) return;
    const ctx = canvas.getContext("2d");
    if (!ctx) return;

    ctx.clearRect(0, 0, canvasW, canvasH);

    // Background
    ctx.fillStyle = "#0b0f17";
    ctx.fillRect(0, 0, canvasW, canvasH);

    // Coordinate labels
    if (overlays.coords) {
      ctx.fillStyle = "#64748b";
      ctx.font = "11px ui-monospace, SFMono-Regular, Consolas, monospace";
      ctx.textAlign = "center";
      ctx.textBaseline = "middle";
      for (let col = 0; col < w; col++) {
        const gx = ox + col;
        const cx = PAD + col * cellPx + cellPx / 2;
        ctx.fillText(String(gx), cx, PAD - 14);
        ctx.fillText(String(gx), cx, canvasH - PAD + 14);
      }
      for (let row = 0; row < h; row++) {
        const gy = oy + h - 1 - row;
        const cy = PAD + row * cellPx + cellPx / 2;
        ctx.fillText(String(gy), PAD - 16, cy);
        ctx.fillText(String(gy), canvasW - PAD + 16, cy);
      }
    }

    // 1. Cell interiors & notices
    for (let gy = oy; gy < oy + h; gy++) {
      for (let gx = ox; gx < ox + w; gx++) {
        const cell = effCells.get(`${gx},${gy}`);
        const { px, py } = cellToPixel(gx, gy);

        ctx.fillStyle = "#121826";
        ctx.fillRect(px, py, cellPx, cellPx);

        if (cell) {
          if (cell.notices.includes("Stone")) {
            ctx.fillStyle = "#2b3446";
            ctx.fillRect(px + 2, py + 2, cellPx - 4, cellPx - 4);
            ctx.strokeStyle = "#475569";
            ctx.lineWidth = 1;
            ctx.strokeRect(px + 4, py + 4, cellPx - 8, cellPx - 8);
          } else if (cell.notices.includes("Dark")) {
            ctx.fillStyle = "#06080d";
            ctx.fillRect(px + 1, py + 1, cellPx - 2, cellPx - 2);
            ctx.strokeStyle = "rgba(148, 163, 184, 0.22)";
            ctx.lineWidth = 1;
            ctx.beginPath();
            ctx.moveTo(px + 4, py + cellPx - 4);
            ctx.lineTo(px + cellPx - 4, py + 4);
            ctx.moveTo(px + 4, py + 4);
            ctx.lineTo(px + cellPx - 4, py + cellPx - 4);
            ctx.stroke();
          }
        }

        // Subtle inner grid
        ctx.strokeStyle = "rgba(148, 163, 184, 0.12)";
        ctx.lineWidth = 1;
        ctx.strokeRect(px, py, cellPx, cellPx);
      }
    }

    // 2. Rooms overlay (玄室グループ)
    if (overlays.rooms) {
      ctx.fillStyle = "rgba(139, 92, 246, 0.18)";
      ctx.strokeStyle = "rgba(167, 139, 250, 0.55)";
      ctx.lineWidth = 1.5;
      for (const rm of maze.rooms || []) {
        if (Array.isArray(rm)) {
          for (const [rx, ry] of rm) {
            const { px, py } = cellToPixel(rx, ry);
            ctx.fillRect(px + 2, py + 2, cellPx - 4, cellPx - 4);
          }
        } else {
          for (let ry = rm.y; ry < rm.y + rm.h; ry++) {
            for (let rx = rm.x; rx < rm.x + rm.w; rx++) {
              const { px, py } = cellToPixel(rx, ry);
              ctx.fillRect(px + 2, py + 2, cellPx - 4, cellPx - 4);
            }
          }
          const topLeft = cellToPixel(rm.x, rm.y + rm.h - 1);
          ctx.strokeRect(topLeft.px + 2, topLeft.py + 2, rm.w * cellPx - 4, rm.h * cellPx - 4);
        }
      }
    }

    // 3. Flag patch highlights
    if (overlays.flagPatches) {
      for (const key of flagPatchCellSet) {
        const [fx, fy] = key.split(",").map(Number);
        const { px, py } = cellToPixel(fx, fy);
        ctx.strokeStyle = "#f59e0b";
        ctx.lineWidth = 1.5;
        ctx.setLineDash([3, 3]);
        ctx.strokeRect(px + 3, py + 3, cellPx - 6, cellPx - 6);
        ctx.setLineDash([]);
      }
    }

    // 4. Stairs, Room Battles, and Event Pins
    for (let gy = oy; gy < oy + h; gy++) {
      for (let gx = ox; gx < ox + w; gx++) {
        const cell = effCells.get(`${gx},${gy}`);
        const { px, py } = cellToPixel(gx, gy);
        const cx = px + cellPx / 2;
        const cy = py + cellPx / 2;

        if (cell) {
          if (cell.notices.includes("Up")) {
            ctx.fillStyle = "#38bdf8";
            ctx.font = `bold ${Math.max(10, Math.round(cellPx * 0.36))}px monospace`;
            ctx.textAlign = "center";
            ctx.textBaseline = "middle";
            ctx.fillText("▲", cx, cy - (cell.notices.includes("Down") ? cellPx * 0.16 : 0));
          }
          if (cell.notices.includes("Down")) {
            ctx.fillStyle = "#fb923c";
            ctx.font = `bold ${Math.max(10, Math.round(cellPx * 0.36))}px monospace`;
            ctx.textAlign = "center";
            ctx.textBaseline = "middle";
            ctx.fillText("▼", cx, cy + (cell.notices.includes("Up") ? cellPx * 0.16 : 0));
          }
        }

        if (overlays.roomBattles && roomBattleSet.has(`${gx},${gy}`)) {
          ctx.fillStyle = "rgba(239, 68, 68, 0.88)";
          ctx.beginPath();
          ctx.arc(px + cellPx - 8, py + 8, 5, 0, Math.PI * 2);
          ctx.fill();
        }

        if (overlays.events && eventPinMap.has(`${gx},${gy}`)) {
          const pins = eventPinMap.get(`${gx},${gy}`) || [];
          ctx.fillStyle = "#10b981";
          ctx.fillRect(px + 3, py + cellPx - 14, 13, 11);
          ctx.fillStyle = "#04130d";
          ctx.font = "bold 9px monospace";
          ctx.textAlign = "center";
          ctx.textBaseline = "middle";
          const label = pins[0].kind === "inspect" ? "?" : pins[0].kind === "dir" ? "D" : "E";
          ctx.fillText(label, px + 9.5, py + cellPx - 8);
        }
      }
    }

    // 5. Walls / Doors / Secret Doors / One-Way Indicators
    const drawEdge = (
      x1: number,
      y1: number,
      x2: number,
      y2: number,
      faceA: Face,
      faceB: Face | null,
      horiz: boolean
    ) => {
      const isOneWay = faceB !== null && faceA !== faceB;

      if (!isOneWay) {
        if (faceA === "Passage") return;
        ctx.save();
        if (faceA === "Wall") {
          ctx.strokeStyle = "#cbd5e1";
          ctx.lineWidth = Math.max(2.5, cellPx * 0.09);
        } else if (faceA === "Door") {
          ctx.strokeStyle = "#f59e0b";
          ctx.lineWidth = Math.max(3.2, cellPx * 0.12);
        } else if (faceA === "SecretDoor") {
          ctx.strokeStyle = "#22d3ee";
          ctx.lineWidth = Math.max(2.8, cellPx * 0.1);
          ctx.setLineDash([4, 3]);
        }
        ctx.beginPath();
        ctx.moveTo(x1, y1);
        ctx.lineTo(x2, y2);
        ctx.stroke();

        // Small center notch for doors so they read clearly even when zoomed out
        if (faceA === "Door") {
          const mx = (x1 + x2) / 2;
          const my = (y1 + y2) / 2;
          ctx.fillStyle = "#fbbf24";
          ctx.fillRect(mx - 3, my - 3, 6, 6);
        }
        ctx.restore();
        return;
      }

      // One-way wall/door! Draw base line + directional triangle indicating passable side -> blocked side
      ctx.save();
      const passableFace = faceA === "Wall" ? faceB! : faceA;
      ctx.strokeStyle = passableFace === "Door" ? "#fb923c" : "#a855f7";
      ctx.lineWidth = Math.max(2.5, cellPx * 0.09);
      ctx.setLineDash([3, 2]);
      ctx.beginPath();
      ctx.moveTo(x1, y1);
      ctx.lineTo(x2, y2);
      ctx.stroke();
      ctx.setLineDash([]);

      const mx = (x1 + x2) / 2;
      const my = (y1 + y2) / 2;
      ctx.fillStyle = passableFace === "Door" ? "#fdba74" : "#c084fc";
      ctx.beginPath();
      const sz = 5;
      if (horiz) {
        // faceA is N face of lower cell (passable N -> up), faceB is S face of upper cell (passable S -> down)
        const up = faceA !== "Wall";
        const dirY = up ? -1 : 1;
        ctx.moveTo(mx, my + dirY * sz);
        ctx.lineTo(mx - sz, my - dirY * (sz * 0.7));
        ctx.lineTo(mx + sz, my - dirY * (sz * 0.7));
      } else {
        // faceA is E face of left cell (passable E -> right), faceB is W face of right cell (passable W -> left)
        const right = faceA !== "Wall";
        const dirX = right ? 1 : -1;
        ctx.moveTo(mx + dirX * sz, my);
        ctx.lineTo(mx - dirX * (sz * 0.7), my - sz);
        ctx.lineTo(mx - dirX * (sz * 0.7), my + sz);
      }
      ctx.closePath();
      ctx.fill();
      ctx.restore();
    };

    for (let gy = oy; gy < oy + h; gy++) {
      for (let gx = ox; gx < ox + w; gx++) {
        const cell = effCells.get(`${gx},${gy}`);
        if (!cell) continue;
        const { px, py } = cellToPixel(gx, gy);

        // North edge
        const northNb = effCells.get(`${gx},${gy + 1}`) || null;
        drawEdge(px, py, px + cellPx, py, cell.n, northNb ? northNb.s : null, true);

        // East edge
        const eastNb = effCells.get(`${gx + 1},${gy}`) || null;
        drawEdge(px + cellPx, py, px + cellPx, py + cellPx, cell.e, eastNb ? eastNb.w : null, false);

        // Outer South edge (gy == oy)
        if (gy === oy) {
          drawEdge(px, py + cellPx, px + cellPx, py + cellPx, cell.s, null, true);
        }
        // Outer West edge (gx == ox)
        if (gx === ox) {
          drawEdge(px, py, px, py + cellPx, cell.w, null, false);
        }
      }
    }

    // 6. Selected cell outline
    if (selectedCell) {
      const { px, py } = cellToPixel(selectedCell.x, selectedCell.y);
      ctx.strokeStyle = "#38bdf8";
      ctx.lineWidth = 2;
      ctx.strokeRect(px + 2, py + 2, cellPx - 4, cellPx - 4);
    }

    // 7. Camera position & facing arrow
    if (camX >= ox && camX < ox + w && camY >= oy && camY < oy + h) {
      const { px, py } = cellToPixel(camX, camY);
      const cx = px + cellPx / 2;
      const cy = py + cellPx / 2;
      const ang: Record<Direction, number> = {
        N: 0,
        E: Math.PI / 2,
        S: Math.PI,
        W: -Math.PI / 2
      };
      ctx.save();
      ctx.translate(cx, cy);
      ctx.rotate(ang[camDir]);
      ctx.fillStyle = "#60a5fa";
      ctx.strokeStyle = "#eff6ff";
      ctx.lineWidth = 1.5;
      const r = Math.max(6, cellPx * 0.28);
      ctx.beginPath();
      ctx.moveTo(0, -r);
      ctx.lineTo(r * 0.72, r * 0.75);
      ctx.lineTo(0, r * 0.32);
      ctx.lineTo(-r * 0.72, r * 0.75);
      ctx.closePath();
      ctx.fill();
      ctx.stroke();
      ctx.restore();
    }

    // 8. Hover preview
    if (hover) {
      const { px, py } = cellToPixel(hover.x, hover.y);
      if (isEdgeTool && hover.edge) {
        ctx.save();
        ctx.strokeStyle = "#fde047";
        ctx.lineWidth = 4;
        ctx.beginPath();
        if (hover.edge === "N") { ctx.moveTo(px, py); ctx.lineTo(px + cellPx, py); }
        else if (hover.edge === "S") { ctx.moveTo(px, py + cellPx); ctx.lineTo(px + cellPx, py + cellPx); }
        else if (hover.edge === "E") { ctx.moveTo(px + cellPx, py); ctx.lineTo(px + cellPx, py + cellPx); }
        else { ctx.moveTo(px, py); ctx.lineTo(px, py + cellPx); }
        ctx.stroke();
        ctx.restore();
      } else {
        ctx.fillStyle = "rgba(56, 189, 248, 0.16)";
        ctx.fillRect(px + 1, py + 1, cellPx - 2, cellPx - 2);
      }
    }
  }, [
    maze,
    effCells,
    overlays,
    selectedCell,
    camX,
    camY,
    camDir,
    cellPx,
    canvasW,
    canvasH,
    hover,
    isEdgeTool,
    roomBattleSet,
    eventPinMap,
    flagPatchCellSet,
    ox,
    oy,
    w,
    h
  ]);

  const handleClick = (e: React.MouseEvent<HTMLCanvasElement>) => {
    const hit = hitTest(e.clientX, e.clientY);
    if (!hit) return;

    if (tool === "select") {
      onSelectCell(hit.x, hit.y, true);
      return;
    }

    if (isEdgeTool && hit.edge) {
      switch (tool) {
        case "wall": onPaintEdge(hit.x, hit.y, hit.edge, "Wall", false); break;
        case "door": onPaintEdge(hit.x, hit.y, hit.edge, "Door", false); break;
        case "secret_door": onPaintEdge(hit.x, hit.y, hit.edge, "SecretDoor", false); break;
        case "passage": onPaintEdge(hit.x, hit.y, hit.edge, "Passage", false); break;
        case "oneway_passage": onPaintEdge(hit.x, hit.y, hit.edge, "Passage", true); break;
        case "oneway_door": onPaintEdge(hit.x, hit.y, hit.edge, "Door", true); break;
      }
      onSelectCell(hit.x, hit.y, false);
      return;
    }

    if (tool === "notice_up") onToggleNotice(hit.x, hit.y, "Up");
    else if (tool === "notice_down") onToggleNotice(hit.x, hit.y, "Down");
    else if (tool === "notice_dark") onToggleNotice(hit.x, hit.y, "Dark");
    else if (tool === "notice_stone") onToggleNotice(hit.x, hit.y, "Stone");
    else if (tool === "notice_clear") onToggleNotice(hit.x, hit.y, "CLEAR");
    else if (tool === "room_battle") onToggleRoomBattle(hit.x, hit.y);

    onSelectCell(hit.x, hit.y, false);
  };

  const handleContextMenu = (e: React.MouseEvent<HTMLCanvasElement>) => {
    e.preventDefault();
    const hit = hitTest(e.clientX, e.clientY);
    if (hit) onSelectCell(hit.x, hit.y, true);
  };

  return (
    <div className="maze-canvas-scroll">
      <canvas
        ref={canvasRef}
        width={canvasW}
        height={canvasH}
        className="maze-grid-canvas"
        onMouseMove={(e) => setHover(hitTest(e.clientX, e.clientY))}
        onMouseLeave={() => setHover(null)}
        onClick={handleClick}
        onContextMenu={handleContextMenu}
      />
      {hover && (
        <div className="hover-status">
          座標: ({hover.x}, {hover.y}) {isEdgeTool && hover.edge ? `/ 辺: ${hover.edge}` : ""}
          {"  "}| 右クリックでカメラ移動
        </div>
      )}
    </div>
  );
};
