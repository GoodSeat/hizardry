import React, { useEffect, useState } from "react";
import type {
  Direction,
  EditableMaze,
  EncounterRule,
  Face,
  FlagPatch,
  MazePatchPayload,
  Notice,
  RoomBattle,
  RoomGroup
} from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";

interface MazeFloorSettingsPanelProps {
  maze: EditableMaze;
  refs: DbReferenceBundle;
  themeNames: string[];
  busy: boolean;
  selectedCell: { x: number; y: number } | null;
  onApplyPatch: (patch: MazePatchPayload, summary: string) => Promise<void>;
}

const DIRS: Direction[] = ["N", "E", "S", "W"];
const FACES: Face[] = ["Wall", "Door", "SecretDoor", "Passage"];
const NOTICES: Notice[] = ["Up", "Down", "Dark", "Stone"];

export const MazeFloorSettingsPanel: React.FC<MazeFloorSettingsPanelProps> = ({
  maze,
  refs,
  themeNames,
  busy,
  selectedCell,
  onApplyPatch
}) => {
  const [nameJp, setNameJp] = useState(maze.name.jp || "");
  const [nameEn, setNameEn] = useState(maze.name.en || "");
  const [floorZ, setFloorZ] = useState(maze.z);
  const [theme, setTheme] = useState(maze.theme || "");
  const [ox, setOx] = useState(maze.origin[0] ?? 0);
  const [oy, setOy] = useState(maze.origin[1] ?? 0);
  const [w, setW] = useState(maze.size[0] ?? 4);
  const [h, setH] = useState(maze.size[1] ?? 4);

  const [encounters, setEncounters] = useState<EncounterRule[]>(maze.encounters || []);
  const [roomBattles, setRoomBattles] = useState<RoomBattle[]>(maze.roomBattles || []);
  const [rooms, setRooms] = useState<RoomGroup[]>(maze.rooms || []);
  const [flagPatches, setFlagPatches] = useState<FlagPatch[]>(maze.flagPatches || []);

  // Infinite floor generator draft
  const [genType, setGenType] = useState<string>(
    String((maze.generator && maze.generator.type) || "periodic_pillars")
  );
  const [genPeriodX, setGenPeriodX] = useState<number>(
    Number((maze.generator && maze.generator.periodX) ?? 5)
  );
  const [genPeriodY, setGenPeriodY] = useState<number>(
    Number((maze.generator && maze.generator.periodY) ?? 5)
  );

  useEffect(() => {
    setNameJp(maze.name.jp || "");
    setNameEn(maze.name.en || "");
    setFloorZ(maze.z);
    setTheme(maze.theme || "");
    setOx(maze.origin[0] ?? 0);
    setOy(maze.origin[1] ?? 0);
    setW(maze.size[0] ?? 4);
    setH(maze.size[1] ?? 4);
    setEncounters(JSON.parse(JSON.stringify(maze.encounters || [])) as EncounterRule[]);
    setRoomBattles(JSON.parse(JSON.stringify(maze.roomBattles || [])) as RoomBattle[]);
    setRooms(JSON.parse(JSON.stringify(maze.rooms || [])) as RoomGroup[]);
    setFlagPatches(JSON.parse(JSON.stringify(maze.flagPatches || [])) as FlagPatch[]);
    if (maze.generator) {
      setGenType(String(maze.generator.type || "periodic_pillars"));
      setGenPeriodX(Number(maze.generator.periodX ?? 5));
      setGenPeriodY(Number(maze.generator.periodY ?? 5));
    }
  }, [maze.file, maze.revision]);

  const toggleEnemyInList = (list: number[], eid: number) =>
    list.includes(eid) ? list.filter((x) => x !== eid) : [...list, eid];

  const handleSaveMetaAndBounds = async () => {
    const patch: MazePatchPayload = {
      name: { jp: nameJp.trim() || nameEn.trim(), en: nameEn.trim() || nameJp.trim() },
      z: floorZ,
      theme: theme.trim() || undefined
    };
    if (
      !maze.infinite &&
      (ox !== maze.origin[0] || oy !== maze.origin[1] || w !== maze.size[0] || h !== maze.size[1])
    ) {
      patch.resize = { origin: [ox, oy], size: [w, h] };
    }
    if (maze.infinite) {
      const baseGen = maze.generator ? { ...maze.generator } : {};
      patch.generator = {
        ...baseGen,
        type: genType,
        periodX: Math.max(1, genPeriodX),
        periodY: Math.max(1, genPeriodY)
      };
    }
    await onApplyPatch(patch, `Update floor settings (${maze.file})`);
  };

  return (
    <div className="maze-settings-scroll">
      <div className="form-sections">
        {/* 1. Floor Metadata & Origin/Size */}
        <div className="form-card">
          <div className="panel-header-row">
            <div className="panel-title">階層基本情報・原点 / サイズ</div>
            <button
              type="button"
              className="btn btn-primary"
              disabled={busy}
              onClick={() => void handleSaveMetaAndBounds()}
            >
              基本情報・座標範囲を反映
            </button>
          </div>
          <div className="form-grid-4" style={{ marginTop: 8 }}>
            <label className="form-field">
              <span>階層名 (日本語)</span>
              <input className="text-input" value={nameJp} onChange={(e) => setNameJp(e.target.value)} />
            </label>
            <label className="form-field">
              <span>Floor Name (English)</span>
              <input className="text-input" value={nameEn} onChange={(e) => setNameEn(e.target.value)} />
            </label>
            <label className="form-field">
              <span>階層番号 z (0=B1F)</span>
              <input
                type="number"
                className="text-input"
                value={floorZ}
                onChange={(e) => setFloorZ(Number(e.target.value))}
              />
            </label>
            <label className="form-field">
              <span>迷宮テーマ (theme)</span>
              <input
                className="text-input mono-input"
                list="maze-theme-datalist"
                placeholder="既定テーマ"
                value={theme}
                onChange={(e) => setTheme(e.target.value)}
              />
              <datalist id="maze-theme-datalist">
                {themeNames.map((t) => (
                  <option key={t} value={t} />
                ))}
              </datalist>
            </label>
          </div>

          {!maze.infinite ? (
            <div className="form-grid-4" style={{ marginTop: 10 }}>
              <label className="form-field">
                <span>原点 X (マイナス可)</span>
                <input
                  type="number"
                  className="text-input mono-input"
                  value={ox}
                  onChange={(e) => setOx(Number(e.target.value))}
                />
              </label>
              <label className="form-field">
                <span>原点 Y (マイナス可)</span>
                <input
                  type="number"
                  className="text-input mono-input"
                  value={oy}
                  onChange={(e) => setOy(Number(e.target.value))}
                />
              </label>
              <label className="form-field">
                <span>幅 W (1..80)</span>
                <input
                  type="number"
                  min={1}
                  max={80}
                  className="text-input mono-input"
                  value={w}
                  onChange={(e) => setW(Number(e.target.value))}
                />
              </label>
              <label className="form-field">
                <span>高 H (1..80)</span>
                <input
                  type="number"
                  min={1}
                  max={80}
                  className="text-input mono-input"
                  value={h}
                  onChange={(e) => setH(Number(e.target.value))}
                />
              </label>
            </div>
          ) : (
            <div className="form-grid-3" style={{ marginTop: 10 }}>
              <label className="form-field">
                <span>ジェネレータ種別</span>
                <select
                  className="select-input"
                  value={genType}
                  onChange={(e) => setGenType(e.target.value)}
                >
                  <option value="periodic_pillars">periodic_pillars（周期階段/目印）</option>
                  <option value="periodic_solid_pillars">periodic_solid_pillars（周期石柱）</option>
                </select>
              </label>
              <label className="form-field">
                <span>周期 X (periodX)</span>
                <input
                  type="number"
                  min={1}
                  className="text-input"
                  value={genPeriodX}
                  onChange={(e) => setGenPeriodX(Math.max(1, Number(e.target.value)))}
                />
              </label>
              <label className="form-field">
                <span>周期 Y (periodY)</span>
                <input
                  type="number"
                  min={1}
                  className="text-input"
                  value={genPeriodY}
                  onChange={(e) => setGenPeriodY(Math.max(1, Number(e.target.value)))}
                />
              </label>
            </div>
          )}

          {!maze.infinite && (
            <div className="muted-note" style={{ marginTop: 6 }}>
              現在の座標範囲: X = {ox} 〜 {ox + w - 1} / Y = {oy} 〜 {oy + h - 1}（既存マスの座標データは保持されます）
            </div>
          )}
        </div>

        {/* 2. Encounter Rules */}
        <div className="form-card">
          <div className="panel-header-row">
            <div className="panel-title">エンカウント帯 ({encounters.length}件, 上から最初に一致したルールを採用)</div>
            <div className="inline-field">
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  setEncounters([
                    ...encounters,
                    { prob: 5, enemies: refs.enemies[0] ? [refs.enemies[0].id] : [] }
                  ])
                }
              >
                + エンカウント帯追加
              </button>
              <button
                type="button"
                className="btn btn-primary"
                disabled={busy}
                onClick={() => void onApplyPatch({ encounters }, `Update encounters (${encounters.length} rules)`)}
              >
                エンカウント保存
              </button>
            </div>
          </div>

          <div className="sublist" style={{ marginTop: 8 }}>
            {encounters.map((enc, idx) => {
              const patchEnc = (patch: Partial<EncounterRule>) =>
                setEncounters(encounters.map((x, i) => (i === idx ? { ...x, ...patch } : x)));
              const numOrUndef = (raw: string) => (raw.trim() === "" ? undefined : Number(raw));
              return (
                <div key={idx} className="subcard">
                  <div className="subrow" style={{ flexWrap: "wrap" }}>
                    <span className="db-id-tag">#{idx + 1}</span>
                    <label className="inline-field">
                      <span>発生率%</span>
                      <input
                        type="number"
                        min={0}
                        max={100}
                        className="num-input"
                        value={enc.prob}
                        onChange={(e) => patchEnc({ prob: Number(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field" title="|x|+|y| < maxDist（空欄=制限なし）">
                      <span>maxDist</span>
                      <input
                        type="number"
                        className="num-input"
                        placeholder="-"
                        value={enc.maxDist ?? ""}
                        onChange={(e) => patchEnc({ maxDist: numOrUndef(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>minX</span>
                      <input
                        type="number"
                        className="num-input"
                        placeholder="-"
                        value={enc.minX ?? ""}
                        onChange={(e) => patchEnc({ minX: numOrUndef(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>maxX</span>
                      <input
                        type="number"
                        className="num-input"
                        placeholder="-"
                        value={enc.maxX ?? ""}
                        onChange={(e) => patchEnc({ maxX: numOrUndef(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>minY</span>
                      <input
                        type="number"
                        className="num-input"
                        placeholder="-"
                        value={enc.minY ?? ""}
                        onChange={(e) => patchEnc({ minY: numOrUndef(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>maxY</span>
                      <input
                        type="number"
                        className="num-input"
                        placeholder="-"
                        value={enc.maxY ?? ""}
                        onChange={(e) => patchEnc({ maxY: numOrUndef(e.target.value) })}
                      />
                    </label>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => setEncounters(encounters.filter((_, i) => i !== idx))}
                    >
                      ✕
                    </button>
                  </div>
                  <div className="flag-chips" style={{ marginTop: 6, maxHeight: 96, overflowY: "auto" }}>
                    {refs.enemies.map((en) => {
                      const has = enc.enemies.includes(en.id);
                      return (
                        <button
                          key={en.id}
                          type="button"
                          className={`chip-btn ${has ? "chip-on" : ""}`}
                          onClick={() => patchEnc({ enemies: toggleEnemyInList(enc.enemies, en.id) })}
                        >
                          #{en.id} {en.label}
                        </button>
                      );
                    })}
                  </div>
                </div>
              );
            })}
          </div>
        </div>

        {/* 3. Room Battles */}
        <div className="form-card">
          <div className="panel-header-row">
            <div className="panel-title">玄室戦闘 (roomBattles: {roomBattles.length}件)</div>
            <div className="inline-field">
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  setRoomBattles([
                    ...roomBattles,
                    {
                      x: selectedCell?.x ?? ox,
                      y: selectedCell?.y ?? oy,
                      prob: 75,
                      enemies: refs.enemies[0] ? [refs.enemies[0].id] : []
                    }
                  ])
                }
              >
                + 玄室戦闘追加
              </button>
              <button
                type="button"
                className="btn btn-primary"
                disabled={busy}
                onClick={() => void onApplyPatch({ roomBattles }, `Update roomBattles (${roomBattles.length})`)}
              >
                玄室戦闘保存
              </button>
            </div>
          </div>
          <div className="sublist" style={{ marginTop: 8 }}>
            {roomBattles.map((rb, idx) => {
              const patchRb = (patch: Partial<RoomBattle>) =>
                setRoomBattles(roomBattles.map((x, i) => (i === idx ? { ...x, ...patch } : x)));
              return (
                <div key={idx} className="subcard">
                  <div className="subrow">
                    <label className="inline-field">
                      <span>X</span>
                      <input
                        type="number"
                        className="num-input"
                        value={rb.x}
                        onChange={(e) => patchRb({ x: Number(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>Y</span>
                      <input
                        type="number"
                        className="num-input"
                        value={rb.y}
                        onChange={(e) => patchRb({ y: Number(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>発生率%</span>
                      <input
                        type="number"
                        min={0}
                        max={100}
                        className="num-input"
                        value={rb.prob}
                        onChange={(e) => patchRb({ prob: Number(e.target.value) })}
                      />
                    </label>
                    <span className="muted-note" style={{ flex: 1 }}>
                      敵ID: [{rb.enemies.join(", ")}]
                    </span>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => setRoomBattles(roomBattles.filter((_, i) => i !== idx))}
                    >
                      ✕
                    </button>
                  </div>
                  <div className="flag-chips" style={{ marginTop: 6, maxHeight: 88, overflowY: "auto" }}>
                    {refs.enemies.map((en) => {
                      const has = rb.enemies.includes(en.id);
                      return (
                        <button
                          key={en.id}
                          type="button"
                          className={`chip-btn ${has ? "chip-on" : ""}`}
                          onClick={() => patchRb({ enemies: toggleEnemyInList(rb.enemies, en.id) })}
                        >
                          #{en.id} {en.label}
                        </button>
                      );
                    })}
                  </div>
                </div>
              );
            })}
          </div>
        </div>

        {/* 4. Rooms (玄室グループ - 任意) */}
        <div className="form-card">
          <div className="panel-header-row">
            <div>
              <div className="panel-title">玄室グループ (rooms: {rooms.length}件・通常は設定不要)</div>
              <div className="muted-note">
                扉が1つだけの玄室では設定不要です（roomBattles だけで動作します）。複数の入口がある玄室で、片方から入って戦闘した際に部屋全体を戦闘済み扱いにしたい場合のみ指定してください。
              </div>
            </div>
            <div className="inline-field">
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  setRooms([
                    ...rooms,
                    { x: selectedCell?.x ?? ox, y: selectedCell?.y ?? oy, w: 2, h: 2 }
                  ])
                }
              >
                + 矩形玄室追加
              </button>
              <button
                type="button"
                className="btn btn-primary"
                disabled={busy}
                onClick={() => void onApplyPatch({ rooms }, `Update room groups (${rooms.length})`)}
              >
                玄室グループ保存
              </button>
            </div>
          </div>
          <div className="sublist" style={{ marginTop: 8 }}>
            {rooms.map((rm, idx) => (
              <div key={idx} className="subrow" style={{ flexWrap: "wrap" }}>
                <span className="db-id-tag">#{idx + 1}</span>
                {Array.isArray(rm) ? (
                  <>
                    <span className="muted-note">座標リスト:</span>
                    <input
                      className="text-input mono-input"
                      style={{ flex: 1 }}
                      value={rm.map(([rx, ry]) => `${rx},${ry}`).join("; ")}
                      onChange={(e) => {
                        const pairs: [number, number][] = e.target.value
                          .split(";")
                          .map((seg) => seg.trim())
                          .filter(Boolean)
                          .map((seg) => {
                            const [a, b] = seg.split(",").map((n) => Number(n.trim()));
                            return [Number.isFinite(a) ? a : 0, Number.isFinite(b) ? b : 0] as [number, number];
                          });
                        setRooms(rooms.map((x, i) => (i === idx ? pairs : x)));
                      }}
                    />
                  </>
                ) : (
                  <>
                    <label className="inline-field">
                      <span>X</span>
                      <input
                        type="number"
                        className="num-input"
                        value={rm.x}
                        onChange={(e) =>
                          setRooms(rooms.map((x, i) => (i === idx ? { ...rm, x: Number(e.target.value) } : x)))
                        }
                      />
                    </label>
                    <label className="inline-field">
                      <span>Y</span>
                      <input
                        type="number"
                        className="num-input"
                        value={rm.y}
                        onChange={(e) =>
                          setRooms(rooms.map((x, i) => (i === idx ? { ...rm, y: Number(e.target.value) } : x)))
                        }
                      />
                    </label>
                    <label className="inline-field">
                      <span>幅W</span>
                      <input
                        type="number"
                        min={1}
                        className="num-input"
                        value={rm.w}
                        onChange={(e) =>
                          setRooms(rooms.map((x, i) => (i === idx ? { ...rm, w: Math.max(1, Number(e.target.value)) } : x)))
                        }
                      />
                    </label>
                    <label className="inline-field">
                      <span>高H</span>
                      <input
                        type="number"
                        min={1}
                        className="num-input"
                        value={rm.h}
                        onChange={(e) =>
                          setRooms(rooms.map((x, i) => (i === idx ? { ...rm, h: Math.max(1, Number(e.target.value)) } : x)))
                        }
                      />
                    </label>
                  </>
                )}
                <button
                  type="button"
                  className="mini-btn"
                  onClick={() => setRooms(rooms.filter((_, i) => i !== idx))}
                >
                  ✕
                </button>
              </div>
            ))}
          </div>
        </div>

        {/* 5. Flag Patches */}
        <div className="form-card">
          <div className="panel-header-row">
            <div className="panel-title">フラグ変化 (flagPatches: {flagPatches.length}件, 隠し通路の開通など)</div>
            <div className="inline-field">
              <button
                type="button"
                className="mini-btn"
                onClick={() =>
                  setFlagPatches([
                    ...flagPatches,
                    {
                      flagIndex: 1,
                      minValue: 1,
                      x: selectedCell?.x ?? ox,
                      y: selectedCell?.y ?? oy,
                      setFaces: { N: "Passage" }
                    }
                  ])
                }
              >
                + フラグ変化追加
              </button>
              <button
                type="button"
                className="btn btn-primary"
                disabled={busy}
                onClick={() => void onApplyPatch({ flagPatches }, `Update flagPatches (${flagPatches.length})`)}
              >
                フラグ変化保存
              </button>
            </div>
          </div>
          <div className="sublist" style={{ marginTop: 8 }}>
            {flagPatches.map((fp, idx) => {
              const patchFp = (patch: Partial<FlagPatch>) =>
                setFlagPatches(flagPatches.map((x, i) => (i === idx ? { ...x, ...patch } : x)));
              const faces = fp.setFaces || {};
              return (
                <div key={idx} className="subcard">
                  <div className="subrow" style={{ flexWrap: "wrap" }}>
                    <label className="inline-field">
                      <span>フラグ#</span>
                      <input
                        type="number"
                        min={0}
                        max={99}
                        className="num-input"
                        value={fp.flagIndex}
                        onChange={(e) => patchFp({ flagIndex: Math.max(0, Number(e.target.value)) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>以上(&gt;=)</span>
                      <input
                        type="number"
                        className="num-input"
                        value={fp.minValue ?? 1}
                        onChange={(e) => patchFp({ minValue: Number(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>X</span>
                      <input
                        type="number"
                        className="num-input"
                        value={fp.x}
                        onChange={(e) => patchFp({ x: Number(e.target.value) })}
                      />
                    </label>
                    <label className="inline-field">
                      <span>Y</span>
                      <input
                        type="number"
                        className="num-input"
                        value={fp.y}
                        onChange={(e) => patchFp({ y: Number(e.target.value) })}
                      />
                    </label>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => setFlagPatches(flagPatches.filter((_, i) => i !== idx))}
                    >
                      ✕
                    </button>
                  </div>
                  <div className="subrow" style={{ marginTop: 6, flexWrap: "wrap" }}>
                    <span className="muted-note">壁面変更:</span>
                    {DIRS.map((d) => (
                      <label key={d} className="inline-field">
                        <span>{d}</span>
                        <select
                          className="select-input"
                          value={faces[d] || ""}
                          onChange={(e) => {
                            const nextFaces = { ...faces };
                            if (e.target.value) nextFaces[d] = e.target.value as Face;
                            else delete nextFaces[d];
                            patchFp({ setFaces: nextFaces });
                          }}
                        >
                          <option value="">変更なし</option>
                          {FACES.map((f) => (
                            <option key={f} value={f}>
                              {f}
                            </option>
                          ))}
                        </select>
                      </label>
                    ))}
                  </div>
                  <div className="subrow" style={{ marginTop: 6, flexWrap: "wrap" }}>
                    <label className="chk-label">
                      <input
                        type="checkbox"
                        checked={Array.isArray(fp.setNotices)}
                        onChange={(e) =>
                          patchFp({ setNotices: e.target.checked ? [] : undefined })
                        }
                      />
                      <span>床属性も上書き:</span>
                    </label>
                    {Array.isArray(fp.setNotices) &&
                      NOTICES.map((nt) => {
                        const has = fp.setNotices!.includes(nt);
                        return (
                          <button
                            key={nt}
                            type="button"
                            className={`chip-btn ${has ? "chip-on" : ""}`}
                            onClick={() =>
                              patchFp({
                                setNotices: has
                                  ? fp.setNotices!.filter((x) => x !== nt)
                                  : [...fp.setNotices!, nt]
                              })
                            }
                          >
                            {nt}
                          </button>
                        );
                      })}
                  </div>
                </div>
              );
            })}
          </div>
        </div>
      </div>
    </div>
  );
};
