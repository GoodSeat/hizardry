export type Direction = "N" | "E" | "S" | "W";
export type Face = "Wall" | "Door" | "SecretDoor" | "Passage";
export type Notice = "Up" | "Down" | "Dark" | "Stone";

export interface LangText {
  en?: string;
  jp?: string;
}

export interface EditableScenarioInfo {
  slug: string;
  id: string;
  path: string;
  scenarioRevision: string;
  mazeCount: number;
  fileCount: number;
}

export interface ScenarioFileInfo {
  file: string;
  revision: string;
  sizeBytes: number;
}

export interface MazeHeaderInfo {
  file: string;
  revision: string;
  z: number;
  name: LangText;
  infinite: boolean;
  origin?: [number, number] | null;
  size?: [number, number] | null;
  theme?: string | null;
}

export interface MazeFloorSummary {
  z: number;
  name: string;
  infinite: boolean;
  doors: number;
  enclosedRooms: number;
  roomBattles: number;
  validRoomBattles: number;
  roomGroups: number;
  unreachableTiles: number;
}

export interface ValidationResult {
  valid: boolean;
  error?: string;
  scenarioName?: string;
  warningCount: number;
  warnings: string[];
  mazes: MazeFloorSummary[];
  counts?: {
    races: number;
    jobs: number;
    spells: number;
    items: number;
    enemies: number;
    events: number;
  };
}

export interface HistoryEntry {
  id: string;
  timestamp: string;
  actor: string;
  summary: string;
  file: string;
  prevRevision: string | null;
  newRevision: string;
  snapshotFile: string | null;
}

export interface ScenarioOverview {
  path: string;
  scenarioRevision: string;
  meta: Record<string, unknown> | null;
  files: ScenarioFileInfo[];
  mazes: MazeHeaderInfo[];
  validation: ValidationResult;
  history: HistoryEntry[];
}

export interface MazeCell {
  x: number;
  y: number;
  n: Face;
  e: Face;
  s: Face;
  w: Face;
  notices: Notice[];
}

export interface FlagPatch {
  flagIndex: number;
  minValue?: number;
  x: number;
  y: number;
  setFaces?: Partial<Record<Direction, Face>>;
  setNotices?: Notice[];
}

export interface RoomBattle {
  x: number;
  y: number;
  prob: number;
  enemies: number[];
}

export type RoomGroup =
  | { x: number; y: number; w: number; h: number }
  | [number, number][];

export interface EncounterRule {
  maxDist?: number;
  minX?: number;
  maxX?: number;
  minY?: number;
  maxY?: number;
  prob: number;
  enemies: number[];
}

export interface EventPin {
  kind: "enter" | "dir" | "inspect";
  x: number;
  y: number;
  z: number;
  direction?: Direction | null;
  eventId: number;
}

export interface ThemeAssets {
  name: string;
  wall: string;
  floor: string;
  ceiling: string;
  door: string;
  secretDoor: string;
  stairsUp: string;
  stairsDown: string;
  fogColor: string;
  fogNear: number;
  fogFar: number;
}

export interface EditableMaze {
  file: string;
  revision: string;
  z: number;
  name: LangText;
  infinite: boolean;
  origin: [number, number];
  size: [number, number];
  theme: string | null;
  themeAssets: ThemeAssets;
  lines: string[];
  cells: MazeCell[];
  flagPatches: FlagPatch[];
  encounters: EncounterRule[];
  roomBattles: RoomBattle[];
  rooms: RoomGroup[];
  generator: Record<string, unknown> | null;
  eventsOnFloor: EventPin[];
  floorSummary: MazeFloorSummary | null;
  warnings: string[];
}

export interface MazeEdgePatch {
  x: number;
  y: number;
  dir: Direction;
  face: Face;
  oneWay?: boolean;
}

export interface MazeNoticePatch {
  x: number;
  y: number;
  notices: Notice[];
}

export interface MazePatchPayload {
  name?: LangText;
  theme?: string;
  z?: number;
  resize?: { origin: [number, number]; size: [number, number] };
  setEdges?: MazeEdgePatch[];
  setNotices?: MazeNoticePatch[];
  flagPatches?: FlagPatch[];
  roomBattles?: RoomBattle[];
  rooms?: RoomGroup[];
  encounters?: EncounterRule[];
  generator?: Record<string, unknown>;
  lines?: string[];
}

export interface ScenarioChangedEvent {
  type: "scenario_changed";
  scenarioPath: string;
  changedFiles: string[];
  scenarioRevision: string | null;
  latestHistory: HistoryEntry | null;
  timestamp: string;
}

export interface ConflictErrorData {
  code: "CONFLICT";
  message: string;
  file: string;
  expectedRevision: string;
  actualRevision: string;
}

export interface MazeViewPayload {
  floorName: string;
  z: number;
  isInfinite: boolean;
  bounds: { originX: number; originY: number; width: number; height: number } | null;
  position: { x: number; y: number; z: number; direction: Direction };
  viewCenter: { x: number; y: number; z: number };
  viewOffset: { dx: number; dy: number };
  showMark: boolean;
  onLight: boolean;
  superLight: boolean;
  inDark: boolean;
  inStone: boolean;
  maxDepth: number;
  theme: ThemeAssets;
  relativeView: Array<{
    depth: number;
    offset: number;
    front: Face;
    left: Face;
    right: Face;
    notices: Notice[];
    isDark: boolean;
  }>;
  localCells: Array<{
    x: number;
    y: number;
    n: Face;
    e: Face;
    s: Face;
    w: Face;
    notices: Notice[];
    visited: boolean;
  }>;
}

export type DbCategory = "enemies" | "items" | "spells" | "jobs" | "races";

export interface DbCategoryData {
  category: DbCategory;
  file: string;
  revision: string;
  count: number;
  entries: Record<string, unknown>[];
}

export interface FormulaEvalResult {
  valid: boolean;
  expr: string;
  error?: string;
  vars: string[];
  usedVars?: Record<string, number>;
  hasDice?: boolean;
  min?: number;
  max?: number;
  avg?: number;
  samples?: number[];
}

export interface PictureAssetEntry {
  slot: string;
  numericId: number | null;
  category: "general" | "enemy" | "undetermined" | "named";
  scenarioImage: string | null;
  rtpImage: string | null;
  hasScenarioAA: boolean;
  hasRtpAA?: boolean;
  effectiveUrl: string | null;
}

export interface AudioAssetEntry {
  file: string;
  name: string;
  scope: "scenario" | "rtp";
  kind: "bgm" | "se" | "custom";
  url: string;
}

export interface ScenarioAssetsCatalog {
  scenarioPath: string;
  pictures: PictureAssetEntry[];
  textures: Record<string, { scenario: Record<string, string>; rtp: Record<string, string> }>;
  audio: AudioAssetEntry[];
  backgrounds: Array<{ file: string; name: string; url: string }>;
}

export interface EventEntry {
  id: number;
  body: Record<string, unknown>;
}

export interface EventMapHook {
  coord: [number, number, number];
  eventId: number;
}

export interface EventPosHook {
  position: {
    x: number;
    y: number;
    z: number;
    direction?: Direction;
  };
  eventId: number;
}

export interface EventsFileData {
  file: string;
  revision: string;
  events: EventEntry[];
  eventMap: EventMapHook[];
  eventMapDir: EventPosHook[];
  eventInspect: EventPosHook[];
  castleReturnEventId: number | null;
}

export interface AiNpcTestResult {
  aiEnabled: boolean;
  provider: string;
  model: string;
  message?: string;
  reply?: string;
  action?: string | null;
  memoryNote?: string;
  endConversation?: boolean;
  fallback?: boolean;
}

export interface AiAssistantStatus {
  enabled: boolean;
  provider: string;
  model: string;
  endpoint: string;
  message: string;
}

export interface AiOperationResult {
  ok: boolean;
  op: string;
  target?: string;
  historyId?: string | null;
  error?: string;
}

export interface AiApplyResult {
  ok: boolean;
  appliedCount: number;
  failedCount: number;
  results: AiOperationResult[];
  validation: ValidationResult;
  scenarioRevision: string;
}

export interface AiChatResponse {
  aiEnabled: boolean;
  provider?: string;
  model?: string;
  error?: string;
  reply: string;
  operations: Record<string, unknown>[];
  applied: boolean;
  applyResult?: AiApplyResult;
}

declare global {
  interface Window {
    HizardryMaze2D?: {
      renderMaze2D: (canvas: HTMLCanvasElement, mazeView: MazeViewPayload) => void;
    };
    HizardryMaze3D?: {
      isSupported: () => boolean;
      updateFrame: (canvas: HTMLCanvasElement, mazeView: MazeViewPayload, effects?: unknown) => void;
      stop: () => void;
    };
  }
}
