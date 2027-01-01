import type {
  AiApplyResult,
  AiAssistantStatus,
  AiChatResponse,
  AiNpcTestResult,
  ConflictErrorData,
  DbCategory,
  DbCategoryData,
  EditableMaze,
  EditableScenarioInfo,
  EventMapHook,
  EventPosHook,
  EventsFileData,
  FormulaEvalResult,
  HistoryEntry,
  MazePatchPayload,
  ScenarioAssetsCatalog,
  ScenarioChangedEvent,
  ScenarioOverview,
  ValidationResult
} from "../types";

export class EditorRpcError extends Error {
  code: number;
  data?: unknown;

  constructor(code: number, message: string, data?: unknown) {
    super(message);
    this.name = "EditorRpcError";
    this.code = code;
    this.data = data;
  }

  isConflict(): boolean {
    return this.code === -32009;
  }

  asConflict(): ConflictErrorData | null {
    if (!this.isConflict() || !this.data || typeof this.data !== "object") return null;
    return this.data as ConflictErrorData;
  }
}

export interface JsonFileReadResult {
  file: string;
  revision: string;
  content: unknown;
  rawText: string;
}

export interface JsonFileWriteResult {
  ok: boolean;
  file: string;
  prevRevision: string | null;
  revision: string;
  scenarioRevision: string;
  historyId: string;
  validation: ValidationResult;
}

export interface MazePatchResult {
  ok: boolean;
  file: string;
  prevRevision: string;
  revision: string;
  scenarioRevision: string;
  historyId: string;
  maze: EditableMaze;
  validation: ValidationResult;
}

export interface RollbackResult {
  ok: boolean;
  rolledBackId: string;
  file: string;
  deleted?: boolean;
  revision?: string;
  scenarioRevision: string;
  historyId: string;
  validation: ValidationResult;
}

export interface DbUpsertResult {
  ok: boolean;
  category: DbCategory;
  file: string;
  id: number | string;
  created: boolean;
  prevRevision: string;
  revision: string;
  scenarioRevision: string;
  historyId: string;
  validation: ValidationResult;
}

export interface DbDeleteResult {
  ok: boolean;
  category: DbCategory;
  file: string;
  deletedId: number | string;
  prevRevision: string;
  revision: string;
  scenarioRevision: string;
  historyId: string;
  validation: ValidationResult;
}

export interface EventMutationResult {
  ok: boolean;
  file: string;
  id?: number;
  deletedId?: number;
  removedHooks?: number;
  created?: boolean;
  prevRevision: string;
  revision: string;
  scenarioRevision: string;
  historyId: string;
  validation: ValidationResult;
}

export interface AssetUploadResult {
  ok: boolean;
  kind: string;
  relPath: string;
  url: string;
  sizeBytes: number;
}

/**
 * Transport-agnostic backend interface so the same React Studio UI works over
 * web/server.js (HTTP + WS) today and Tauri IPC + native file watcher later.
 */
export interface PackScenarioResult {
  ok: boolean;
  sourceDir?: string;
  outputPath: string;
  packedFiles: number;
  scenarioFiles?: number;
  rtpSupplemented?: number;
  skippedUnusedScenario?: string[];
  missingPictureIds?: number[];
  missingAssetPaths?: string[];
  outputSizeBytes?: number;
}

export interface EditorBackend {
  listScenarios(): Promise<EditableScenarioInfo[]>;
  createScenario(params: {
    slug: string;
    id?: string;
    title?: string;
    templatePath?: string;
  }): Promise<ScenarioOverview>;
  getOverview(scenarioPath: string): Promise<ScenarioOverview>;
  readJson(scenarioPath: string, file: string): Promise<JsonFileReadResult>;
  writeJson(params: {
    scenarioPath: string;
    file: string;
    content: unknown;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<JsonFileWriteResult>;
  getMaze(scenarioPath: string, file: string): Promise<EditableMaze>;
  patchMaze(params: {
    scenarioPath: string;
    file: string;
    patch: MazePatchPayload;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<MazePatchResult>;
  createMaze(params: {
    scenarioPath: string;
    file: string;
    z: number;
    nameEn?: string;
    nameJp?: string;
    width?: number;
    height?: number;
    theme?: string;
  }): Promise<JsonFileWriteResult>;
  getHistory(scenarioPath: string, limit?: number): Promise<{ total: number; entries: HistoryEntry[] }>;
  rollback(scenarioPath: string, historyId: string, actor?: string): Promise<RollbackResult>;
  validate(scenarioPath: string): Promise<ValidationResult>;
  pack(params: {
    scenarioPath: string;
    outputPath: string;
    key?: string;
    includeUnusedScenario?: boolean;
    includeUnusedRtp?: boolean;
  }): Promise<PackScenarioResult>;
  getDb(scenarioPath: string, category: DbCategory): Promise<DbCategoryData>;
  upsertDb(params: {
    scenarioPath: string;
    category: DbCategory;
    entity: Record<string, unknown>;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<DbUpsertResult>;
  deleteDb(params: {
    scenarioPath: string;
    category: DbCategory;
    id: number | string;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<DbDeleteResult>;
  evalFormula(expr: string, vars?: Record<string, number>, seed?: number): Promise<FormulaEvalResult>;
  listAssets(scenarioPath: string): Promise<ScenarioAssetsCatalog>;
  uploadAsset(params: {
    scenarioPath: string;
    kind: "picture" | "rtp_picture" | "texture" | "audio";
    fileName: string;
    dataBase64: string;
    theme?: string;
  }): Promise<AssetUploadResult>;
  deleteAsset(params: {
    scenarioPath: string;
    kind: "picture" | "rtp_picture" | "texture" | "rtp_texture" | "audio" | "rtp_bgm" | "rtp_se";
    fileName: string;
    theme?: string;
    target?: "image" | "aa" | "both";
  }): Promise<{ ok: boolean; kind: string; deleted: string[]; deletedCount: number }>;
  getEvents(scenarioPath: string): Promise<EventsFileData>;
  upsertEvent(params: {
    scenarioPath: string;
    id: number;
    body: Record<string, unknown>;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<EventMutationResult>;
  deleteEvent(params: {
    scenarioPath: string;
    id: number;
    cleanHooks?: boolean;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<EventMutationResult>;
  setEventHooks(params: {
    scenarioPath: string;
    hooks: {
      eventMap?: EventMapHook[];
      eventMapDir?: EventPosHook[];
      eventInspect?: EventPosHook[];
      castleReturnEventId?: number | null;
    };
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<EventMutationResult>;
  testAiNpc(params: {
    profile: Record<string, unknown>;
    playerText: string;
    language?: "JPN" | "ENG";
  }): Promise<AiNpcTestResult>;
  renderCuiPreview(params: {
    scenarioPath: string;
    file: string;
    x: number;
    y: number;
    direction: string;
    onLight: boolean;
    superLight: boolean;
    activeFlags: Record<number, number>;
    language?: "JPN" | "ENG";
  }): Promise<{ ascii: string }>;
  getPictureAa(
    scenarioPath: string,
    pictureId: number
  ): Promise<{ id: number; source: "scenario" | "builtin" | "none"; ascii: string }>;
  getAiStatus(): Promise<AiAssistantStatus>;
  aiChat(params: {
    scenarioPath: string;
    focus: Record<string, unknown>;
    messages: Array<{ role: "user" | "assistant"; content: string }>;
    autoApply?: boolean;
  }): Promise<AiChatResponse>;
  applyAiOps(params: {
    scenarioPath: string;
    operations: Record<string, unknown>[];
  }): Promise<AiApplyResult>;
  watchScenario(
    scenarioPath: string,
    onChange: (ev: ScenarioChangedEvent) => void,
    onStatus?: (connected: boolean) => void
  ): () => void;
}

class WebEditorClient implements EditorBackend {
  private reqId = 1;

  private async rpc<T>(method: string, params: Record<string, unknown> = {}): Promise<T> {
    const id = this.reqId++;
    const res = await fetch("/api/editor/rpc", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ jsonrpc: "2.0", id, method, params })
    });
    const body = await res.json();
    if (body.error) {
      throw new EditorRpcError(
        body.error.code ?? -32000,
        body.error.message || "Editor RPC error",
        body.error.data
      );
    }
    return body.result as T;
  }

  async listScenarios(): Promise<EditableScenarioInfo[]> {
    const r = await this.rpc<{ scenarios: EditableScenarioInfo[] }>("editor/list_scenarios");
    return r.scenarios || [];
  }

  createScenario(params: {
    slug: string;
    id?: string;
    title?: string;
    templatePath?: string;
  }): Promise<ScenarioOverview> {
    return this.rpc<ScenarioOverview>("editor/create_scenario", params);
  }

  getOverview(scenarioPath: string): Promise<ScenarioOverview> {
    return this.rpc<ScenarioOverview>("editor/overview", { scenarioPath });
  }

  readJson(scenarioPath: string, file: string): Promise<JsonFileReadResult> {
    return this.rpc<JsonFileReadResult>("editor/read_json", { scenarioPath, file });
  }

  writeJson(params: {
    scenarioPath: string;
    file: string;
    content: unknown;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<JsonFileWriteResult> {
    return this.rpc<JsonFileWriteResult>("editor/write_json", {
      actor: "human",
      ...params
    });
  }

  getMaze(scenarioPath: string, file: string): Promise<EditableMaze> {
    return this.rpc<EditableMaze>("editor/get_maze", { scenarioPath, file });
  }

  patchMaze(params: {
    scenarioPath: string;
    file: string;
    patch: MazePatchPayload;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<MazePatchResult> {
    return this.rpc<MazePatchResult>("editor/patch_maze", {
      actor: "human",
      ...params
    });
  }

  createMaze(params: {
    scenarioPath: string;
    file: string;
    z: number;
    nameEn?: string;
    nameJp?: string;
    width?: number;
    height?: number;
    theme?: string;
  }): Promise<JsonFileWriteResult> {
    return this.rpc<JsonFileWriteResult>("editor/create_maze", {
      actor: "human",
      ...params
    });
  }

  getHistory(scenarioPath: string, limit = 30): Promise<{ total: number; entries: HistoryEntry[] }> {
    return this.rpc<{ total: number; entries: HistoryEntry[] }>("editor/history", { scenarioPath, limit });
  }

  rollback(scenarioPath: string, historyId: string, actor = "human"): Promise<RollbackResult> {
    return this.rpc<RollbackResult>("editor/rollback", { scenarioPath, historyId, actor });
  }

  validate(scenarioPath: string): Promise<ValidationResult> {
    return this.rpc<ValidationResult>("editor/validate", { scenarioPath });
  }

  pack(params: {
    scenarioPath: string;
    outputPath: string;
    key?: string;
    includeUnusedScenario?: boolean;
    includeUnusedRtp?: boolean;
  }): Promise<PackScenarioResult> {
    const rpcParams: Record<string, unknown> = {
      scenarioPath: params.scenarioPath,
      outputPath: params.outputPath,
      includeUnusedScenario: Boolean(params.includeUnusedScenario),
      includeUnusedRtp: Boolean(params.includeUnusedRtp)
    };
    if (params.key) rpcParams.key = params.key;
    return this.rpc<PackScenarioResult>("editor/pack", rpcParams);
  }

  getDb(scenarioPath: string, category: DbCategory): Promise<DbCategoryData> {
    return this.rpc<DbCategoryData>("editor/get_db", { scenarioPath, category });
  }

  upsertDb(params: {
    scenarioPath: string;
    category: DbCategory;
    entity: Record<string, unknown>;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<DbUpsertResult> {
    return this.rpc<DbUpsertResult>("editor/upsert_db", {
      actor: "human",
      ...params
    });
  }

  deleteDb(params: {
    scenarioPath: string;
    category: DbCategory;
    id: number | string;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<DbDeleteResult> {
    return this.rpc<DbDeleteResult>("editor/delete_db", {
      actor: "human",
      ...params
    });
  }

  evalFormula(
    expr: string,
    vars: Record<string, number> = {},
    seed?: number
  ): Promise<FormulaEvalResult> {
    const payload: Record<string, unknown> = { expr, vars };
    if (typeof seed === "number") payload.seed = seed;
    return this.rpc<FormulaEvalResult>("editor/eval_formula", payload);
  }

  listAssets(scenarioPath: string): Promise<ScenarioAssetsCatalog> {
    return this.rpc<ScenarioAssetsCatalog>("editor/list_assets", { scenarioPath });
  }

  uploadAsset(params: {
    scenarioPath: string;
    kind: "picture" | "rtp_picture" | "texture" | "audio";
    fileName: string;
    dataBase64: string;
    theme?: string;
  }): Promise<AssetUploadResult> {
    return this.rpc<AssetUploadResult>("editor/upload_asset", params);
  }

  deleteAsset(params: {
    scenarioPath: string;
    kind: "picture" | "rtp_picture" | "texture" | "rtp_texture" | "audio" | "rtp_bgm" | "rtp_se";
    fileName: string;
    theme?: string;
    target?: "image" | "aa" | "both";
  }): Promise<{ ok: boolean; kind: string; deleted: string[]; deletedCount: number }> {
    return this.rpc<{ ok: boolean; kind: string; deleted: string[]; deletedCount: number }>(
      "editor/delete_asset",
      params
    );
  }

  getEvents(scenarioPath: string): Promise<EventsFileData> {
    return this.rpc<EventsFileData>("editor/get_events", { scenarioPath });
  }

  upsertEvent(params: {
    scenarioPath: string;
    id: number;
    body: Record<string, unknown>;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<EventMutationResult> {
    return this.rpc<EventMutationResult>("editor/upsert_event", {
      actor: "human",
      ...params
    });
  }

  deleteEvent(params: {
    scenarioPath: string;
    id: number;
    cleanHooks?: boolean;
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<EventMutationResult> {
    return this.rpc<EventMutationResult>("editor/delete_event", {
      actor: "human",
      cleanHooks: true,
      ...params
    });
  }

  setEventHooks(params: {
    scenarioPath: string;
    hooks: {
      eventMap?: EventMapHook[];
      eventMapDir?: EventPosHook[];
      eventInspect?: EventPosHook[];
      castleReturnEventId?: number | null;
    };
    expectedRevision?: string;
    actor?: string;
    summary?: string;
  }): Promise<EventMutationResult> {
    return this.rpc<EventMutationResult>("editor/set_event_hooks", {
      actor: "human",
      ...params
    });
  }

  testAiNpc(params: {
    profile: Record<string, unknown>;
    playerText: string;
    language?: "JPN" | "ENG";
  }): Promise<AiNpcTestResult> {
    return this.rpc<AiNpcTestResult>("editor/test_ai_npc", {
      language: "JPN",
      ...params
    });
  }

  renderCuiPreview(params: {
    scenarioPath: string;
    file: string;
    x: number;
    y: number;
    direction: string;
    onLight: boolean;
    superLight: boolean;
    activeFlags: Record<number, number>;
    language?: "JPN" | "ENG";
  }): Promise<{ ascii: string }> {
    return this.rpc<{ ascii: string }>("editor/render_cui_preview", {
      language: "JPN",
      ...params
    });
  }

  getPictureAa(
    scenarioPath: string,
    pictureId: number
  ): Promise<{ id: number; source: "scenario" | "builtin" | "none"; ascii: string }> {
    return this.rpc<{ id: number; source: "scenario" | "builtin" | "none"; ascii: string }>(
      "editor/get_picture_aa",
      { scenarioPath, pictureId }
    );
  }

  getAiStatus(): Promise<AiAssistantStatus> {
    return this.rpc<AiAssistantStatus>("editor/ai_status");
  }

  aiChat(params: {
    scenarioPath: string;
    focus: Record<string, unknown>;
    messages: Array<{ role: "user" | "assistant"; content: string }>;
    autoApply?: boolean;
  }): Promise<AiChatResponse> {
    return this.rpc<AiChatResponse>("editor/ai_chat", {
      autoApply: false,
      ...params
    });
  }

  applyAiOps(params: {
    scenarioPath: string;
    operations: Record<string, unknown>[];
  }): Promise<AiApplyResult> {
    return this.rpc<AiApplyResult>("editor/apply_ai_ops", params);
  }

  watchScenario(
    scenarioPath: string,
    onChange: (ev: ScenarioChangedEvent) => void,
    onStatus?: (connected: boolean) => void
  ): () => void {
    let closed = false;
    let ws: WebSocket | null = null;
    let retryTimer: number | null = null;

    const connect = () => {
      if (closed) return;
      const proto = window.location.protocol === "https:" ? "wss:" : "ws:";
      ws = new WebSocket(`${proto}//${window.location.host}/ws/editor`);

      ws.onopen = () => {
        onStatus?.(true);
        ws?.send(JSON.stringify({ type: "watch", scenarioPath }));
      };

      ws.onmessage = (ev) => {
        try {
          const msg = JSON.parse(String(ev.data));
          if (msg && msg.type === "scenario_changed") {
            onChange(msg as ScenarioChangedEvent);
          }
        } catch {
          // ignore non-JSON frames
        }
      };

      ws.onclose = () => {
        onStatus?.(false);
        if (!closed) {
          retryTimer = window.setTimeout(connect, 1500);
        }
      };

      ws.onerror = () => {
        try {
          ws?.close();
        } catch {
          // ignore
        }
      };
    };

    connect();

    return () => {
      closed = true;
      if (retryTimer !== null) window.clearTimeout(retryTimer);
      try {
        ws?.close();
      } catch {
        // ignore
      }
      onStatus?.(false);
    };
  }
}

export const editorClient: EditorBackend = new WebEditorClient();
