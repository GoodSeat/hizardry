import type {
  Direction,
  EditableMaze,
  Face,
  MazeCell,
  MazeViewPayload,
  Notice
} from "../types";

const LEFT_OF: Record<Direction, Direction> = { N: "W", E: "N", S: "E", W: "S" };
const RIGHT_OF: Record<Direction, Direction> = { N: "E", E: "S", S: "W", W: "N" };

function faceOfCell(cell: MazeCell, dir: Direction): Face {
  switch (dir) {
    case "N": return cell.n;
    case "E": return cell.e;
    case "S": return cell.s;
    case "W": return cell.w;
  }
}

function visibleFace(face: Face, superLight: boolean): Face {
  return face === "SecretDoor" && !superLight ? "Wall" : face;
}

/**
 * Applies active simulated event flags to produce an effective cell map.
 */
export function buildEffectiveCellMap(
  maze: EditableMaze,
  activeFlags: Record<number, number>
): Map<string, MazeCell> {
  const map = new Map<string, MazeCell>();
  for (const c of maze.cells) {
    map.set(`${c.x},${c.y}`, { ...c, notices: [...c.notices] });
  }
  for (const fp of maze.flagPatches || []) {
    const val = activeFlags[fp.flagIndex] ?? 0;
    const minVal = fp.minValue ?? 1;
    if (val < minVal) continue;
    const key = `${fp.x},${fp.y}`;
    const cell = map.get(key);
    if (!cell) continue;
    const next: MazeCell = { ...cell, notices: [...cell.notices] };
    if (fp.setFaces) {
      if (fp.setFaces.N) next.n = fp.setFaces.N;
      if (fp.setFaces.E) next.e = fp.setFaces.E;
      if (fp.setFaces.S) next.s = fp.setFaces.S;
      if (fp.setFaces.W) next.w = fp.setFaces.W;
    }
    if (fp.setNotices) {
      next.notices = [...fp.setNotices];
    }
    map.set(key, next);
  }
  return map;
}

/**
 * Builds an exact UI.Bridge-compatible `mazeView` object so `maze2d.js` and
 * `maze3d.js` render the editor's current maze identically to the live game!
 */
export function buildPreviewMazeView(
  maze: EditableMaze,
  activeFlags: Record<number, number>,
  camX: number,
  camY: number,
  camDir: Direction,
  onLight: boolean,
  superLight: boolean
): MazeViewPayload {
  const [ox, oy] = maze.origin;
  const [w, h] = maze.size;
  const effMap = buildEffectiveCellMap(maze, activeFlags);

  const getCell = (gx: number, gy: number): MazeCell => {
    if (w > 0 && h > 0) {
      const wx = ((((gx - ox) % w) + w) % w) + ox;
      const wy = ((((gy - oy) % h) + h) % h) + oy;
      const found = effMap.get(`${wx},${wy}`);
      if (found) {
        const outOfBounds = gx < ox || gx >= ox + w || gy < oy || gy >= oy + h;
        return outOfBounds
          ? { ...found, x: gx, y: gy, notices: ["Stone"] }
          : { ...found, x: gx, y: gy };
      }
    }
    return { x: gx, y: gy, n: "Wall", e: "Wall", s: "Wall", w: "Wall", notices: ["Stone"] };
  };

  const maxDepth = onLight || superLight ? 3 : 1;
  const maxSide = onLight || superLight ? 2 : 1;

  const coordOffset = (d: number, lr: number): [number, number] => {
    switch (camDir) {
      case "N": return [camX + lr, camY + d];
      case "S": return [camX - lr, camY - d];
      case "E": return [camX + d, camY - lr];
      case "W": return [camX - d, camY + lr];
    }
  };

  const relativeView: MazeViewPayload["relativeView"] = [];
  for (let d = 0; d <= maxDepth; d++) {
    for (let sOff = -maxSide; sOff <= maxSide; sOff++) {
      const [gx, gy] = coordOffset(d, sOff);
      const cell = getCell(gx, gy);
      const isDark = cell.notices.includes("Dark") && !superLight;
      relativeView.push({
        depth: d,
        offset: sOff,
        front: visibleFace(faceOfCell(cell, camDir), superLight),
        left: visibleFace(faceOfCell(cell, LEFT_OF[camDir]), superLight),
        right: visibleFace(faceOfCell(cell, RIGHT_OF[camDir]), superLight),
        notices: cell.notices as Notice[],
        isDark
      });
    }
  }

  const radius = 6;
  const localCells: MazeViewPayload["localCells"] = [];
  for (let gy = camY - radius; gy <= camY + radius; gy++) {
    for (let gx = camX - radius; gx <= camX + radius; gx++) {
      const cell = getCell(gx, gy);
      localCells.push({
        x: gx,
        y: gy,
        n: visibleFace(cell.n, superLight),
        e: visibleFace(cell.e, superLight),
        s: visibleFace(cell.s, superLight),
        w: visibleFace(cell.w, superLight),
        notices: cell.notices,
        visited: true
      });
    }
  }

  const cur = getCell(camX, camY);
  const floorLabel = maze.name.jp || maze.name.en || maze.file;

  return {
    floorName: floorLabel,
    z: maze.z,
    isInfinite: maze.infinite,
    bounds: maze.infinite
      ? null
      : { originX: ox, originY: oy, width: w, height: h },
    position: { x: camX, y: camY, z: maze.z, direction: camDir },
    viewCenter: { x: camX, y: camY, z: maze.z },
    viewOffset: { dx: 0, dy: 0 },
    showMark: false,
    onLight,
    superLight,
    inDark: cur.notices.includes("Dark") && !superLight,
    inStone: cur.notices.includes("Stone"),
    maxDepth,
    theme: maze.themeAssets,
    relativeView,
    localCells
  };
}

export function stepCamera(
  maze: EditableMaze,
  activeFlags: Record<number, number>,
  camX: number,
  camY: number,
  camDir: Direction,
  forward: boolean
): { x: number; y: number } {
  const [ox, oy] = maze.origin;
  const [w, h] = maze.size;
  if (w <= 0 || h <= 0) return { x: camX, y: camY };

  const delta: Record<Direction, [number, number]> = {
    N: [0, 1],
    E: [1, 0],
    S: [0, -1],
    W: [-1, 0]
  };
  const [dx, dy] = delta[camDir];
  const nx = camX + (forward ? dx : -dx);
  const ny = camY + (forward ? dy : -dy);

  // Respect walls only when walking forward (optional nice feel: allow stepping through Passage/Door/SecretDoor)
  const eff = buildEffectiveCellMap(maze, activeFlags);
  const cur = eff.get(`${camX},${camY}`);
  if (cur && forward) {
    const f = faceOfCell(cur, camDir);
    if (f === "Wall") return { x: camX, y: camY };
  }
  if (nx < ox || nx >= ox + w || ny < oy || ny >= oy + h) {
    return { x: camX, y: camY };
  }
  return { x: nx, y: ny };
}

export function turnDir(dir: Direction, right: boolean): Direction {
  return right ? RIGHT_OF[dir] : LEFT_OF[dir];
}
