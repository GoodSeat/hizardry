import React, { useEffect, useState } from "react";
import { editorClient } from "../api/editorClient";
import type { MazeHeaderInfo, ScenarioAssetsCatalog } from "../types";
import type { DbReferenceBundle } from "./DatabaseEditorPane";

const BG_SLOTS = [
  { key: "castle", label: "城下町 (castle)" },
  { key: "tavern", label: "酒場 (tavern)" },
  { key: "inn", label: "宿屋 (inn)" },
  { key: "trading_post", label: "商店 (trading_post)" },
  { key: "temple", label: "寺院 (temple)" },
  { key: "edge_of_town", label: "町外れ (edge_of_town)" },
  { key: "training_grounds", label: "訓練場 (training_grounds)" },
  { key: "annihilation", label: "全滅画面 (annihilation)" }
];

const THEME_TEX_KEYS = [
  { key: "wall", label: "壁 (wall)" },
  { key: "floor", label: "床 (floor)" },
  { key: "ceiling", label: "天井 (ceiling)" },
  { key: "door", label: "扉 (door)" },
  { key: "secretDoor", label: "隠し扉 (secretDoor)" },
  { key: "stairsUp", label: "上り階段 (stairsUp)" },
  { key: "stairsDown", label: "下り階段 (stairsDown)" }
] as const;

export const AssetsManifestEditor: React.FC<{
  scenarioPath: string;
  assets: ScenarioAssetsCatalog | null;
  onNotify: (kind: "info" | "warn" | "error", text: string) => void;
}> = ({ scenarioPath, assets, onNotify }) => {
  const [doc, setDoc] = useState<Record<string, unknown>>({ backgrounds: {}, dungeonThemes: {} });
  const [rev, setRev] = useState<string | undefined>(undefined);
  const [origStr, setOrigStr] = useState("");
  const [loading, setLoading] = useState(false);
  const [saving, setSaving] = useState(false);
  const [newThemeKey, setNewThemeKey] = useState("");

  useEffect(() => {
    let cancelled = false;
    setLoading(true);
    editorClient
      .readJson(scenarioPath, "assets.json")
      .then((res) => {
        if (cancelled) return;
        const obj =
          res.content && typeof res.content === "object"
            ? (res.content as Record<string, unknown>)
            : { backgrounds: {}, dungeonThemes: {} };
        setDoc(obj);
        setRev(res.revision);
        setOrigStr(JSON.stringify(obj));
      })
      .catch(() => {
        if (cancelled) return;
        const empty = { backgrounds: {}, dungeonThemes: {} };
        setDoc(empty);
        setRev(undefined);
        setOrigStr(JSON.stringify(empty));
      })
      .finally(() => {
        if (!cancelled) setLoading(false);
      });
    return () => {
      cancelled = true;
    };
  }, [scenarioPath]);

  const backgrounds = (doc.backgrounds && typeof doc.backgrounds === "object"
    ? doc.backgrounds
    : {}) as Record<string, Record<string, unknown>>;
  const dungeonThemes = (doc.dungeonThemes && typeof doc.dungeonThemes === "object"
    ? doc.dungeonThemes
    : {}) as Record<string, Record<string, unknown>>;
  const dirty = JSON.stringify(doc) !== origStr;

  const save = async () => {
    setSaving(true);
    try {
      const res = await editorClient.writeJson({
        scenarioPath,
        file: "assets.json",
        content: doc,
        expectedRevision: rev,
        actor: "human",
        summary: "Update assets.json backgrounds and dungeonThemes"
      });
      setRev(res.revision);
      setOrigStr(JSON.stringify(doc));
      onNotify("info", "assets.json を保存しました");
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setSaving(false);
    }
  };

  if (loading) return <div className="muted-note">assets.json を読み込み中...</div>;

  const bgCandidates = (assets?.backgrounds || []).map((b) => b.file);

  return (
    <div className="form-sections">
      <div className="panel-header-row">
        <div>
          <strong>背景・迷宮テーマ定義 (assets.json)</strong>
          {dirty && <span className="dirty-pill" style={{ marginLeft: 8 }}>未保存</span>}
        </div>
        <button type="button" className="btn btn-primary" disabled={saving || !dirty} onClick={() => void save()}>
          {saving ? "保存中..." : "assets.json を保存"}
        </button>
      </div>

      <div className="form-card">
        <div className="panel-title">街・拠点背景画像の上書き (backgrounds, 空欄でエンジン既定)</div>
        <datalist id="assets-bg-files">
          {bgCandidates.map((f) => (
            <option key={f} value={f} />
          ))}
        </datalist>
        <div className="sublist" style={{ marginTop: 8 }}>
          {BG_SLOTS.map((sl) => {
            const ent = backgrounds[sl.key] || {};
            const img = typeof ent.image === "string" ? ent.image : "";
            const cui = typeof ent.cui === "string" ? ent.cui : "";
            const updateBg = (nextImg: string, nextCui: string) => {
              const nextBgs = { ...backgrounds };
              if (!nextImg.trim() && !nextCui.trim()) {
                delete nextBgs[sl.key];
              } else {
                const entry: Record<string, unknown> = {};
                if (nextImg.trim()) entry.image = nextImg.trim();
                if (nextCui.trim()) entry.cui = nextCui.trim();
                nextBgs[sl.key] = entry;
              }
              setDoc((d) => ({ ...d, backgrounds: nextBgs }));
            };
            return (
              <div key={sl.key} className="town-name-row">
                <span className="town-name-label">{sl.label}</span>
                <input
                  className="text-input mono-input"
                  list="assets-bg-files"
                  placeholder="画像パス (例: res/backgrounds/inCastle.jpg)"
                  value={img}
                  onChange={(e) => updateBg(e.target.value, cui)}
                />
                <input
                  className="text-input mono-input"
                  placeholder="CUI用 AA ファイル (任意)"
                  value={cui}
                  onChange={(e) => updateBg(img, e.target.value)}
                />
              </div>
            );
          })}
        </div>
      </div>

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">迷宮テーマ・3Dフォグ設定 (dungeonThemes)</div>
          <div className="inline-field">
            <input
              className="text-input mono-input"
              style={{ width: 150 }}
              placeholder="テーマ名 (例: abyss)"
              value={newThemeKey}
              onChange={(e) => setNewThemeKey(e.target.value)}
            />
            <button
              type="button"
              className="mini-btn"
              onClick={() => {
                const k = newThemeKey.trim();
                if (!k) return;
                setDoc((d) => ({
                  ...d,
                  dungeonThemes: {
                    ...dungeonThemes,
                    [k]: dungeonThemes[k] || { fogColor: "#0b0d13", fogNear: 1.2, fogFar: 5.5 }
                  }
                }));
                setNewThemeKey("");
              }}
            >
              + テーマ追加
            </button>
          </div>
        </div>

        <div className="sublist" style={{ marginTop: 8 }}>
          {Object.entries(dungeonThemes).length === 0 ? (
            <div className="muted-note">
              カスタムテーマはまだ定義されていません（テクスチャのフォルダ配置だけでも自動認識されますが、3Dフォグ色や距離を階層別に変えたい場合はここから追加できます）。
            </div>
          ) : (
            Object.entries(dungeonThemes).map(([tKey, tVal]) => {
              const patchTheme = (patch: Record<string, unknown>) =>
                setDoc((d) => ({
                  ...d,
                  dungeonThemes: { ...dungeonThemes, [tKey]: { ...tVal, ...patch } }
                }));
              const fogHex =
                typeof tVal.fogColor === "string" && /^#[0-9a-fA-F]{6}$/.test(tVal.fogColor)
                  ? tVal.fogColor
                  : "#0b0d13";
              return (
                <div key={tKey} className="subcard">
                  <div className="panel-header-row">
                    <strong>テーマ: {tKey}</strong>
                    <button
                      type="button"
                      className="mini-btn"
                      onClick={() => {
                        const next = { ...dungeonThemes };
                        delete next[tKey];
                        setDoc((d) => ({ ...d, dungeonThemes: next }));
                      }}
                    >
                      削除
                    </button>
                  </div>
                  <div className="form-grid-3" style={{ marginTop: 6 }}>
                    <label className="form-field">
                      <span>フォグ色 (fogColor)</span>
                      <div className="inline-field">
                        <input
                          type="color"
                          value={fogHex}
                          onChange={(e) => patchTheme({ fogColor: e.target.value })}
                          style={{ width: 32, height: 26, border: "none", background: "transparent" }}
                        />
                        <input
                          className="text-input mono-input"
                          value={String(tVal.fogColor ?? "#0b0d13")}
                          onChange={(e) => patchTheme({ fogColor: e.target.value })}
                        />
                      </div>
                    </label>
                    <label className="form-field">
                      <span>フォグ開始距離 (fogNear)</span>
                      <input
                        type="number"
                        step={0.1}
                        className="text-input"
                        value={Number(tVal.fogNear ?? 1.2)}
                        onChange={(e) => patchTheme({ fogNear: Number(e.target.value) })}
                      />
                    </label>
                    <label className="form-field">
                      <span>フォグ最大距離 (fogFar)</span>
                      <input
                        type="number"
                        step={0.1}
                        className="text-input"
                        value={Number(tVal.fogFar ?? 5.5)}
                        onChange={(e) => patchTheme({ fogFar: Number(e.target.value) })}
                      />
                    </label>
                  </div>
                  <div className="form-grid-4" style={{ marginTop: 6 }}>
                    {THEME_TEX_KEYS.map((tk) => (
                      <label key={tk.key} className="form-field">
                        <span>{tk.label}</span>
                        <input
                          className="text-input mono-input"
                          placeholder="(自動検出)"
                          value={typeof tVal[tk.key] === "string" ? (tVal[tk.key] as string) : ""}
                          onChange={(e) => patchTheme({ [tk.key]: e.target.value })}
                        />
                      </label>
                    ))}
                  </div>
                </div>
              );
            })
          )}
        </div>
      </div>
    </div>
  );
};

/* ==================== Audio Manifest Editor (audio.json) ==================== */

const BGM_DEFAULT_KEYS = [
  { key: "title", label: "タイトル (title)" },
  { key: "castle", label: "城下町 (castle)" },
  { key: "tavern", label: "酒場 (tavern)" },
  { key: "inn", label: "宿屋 (inn)" },
  { key: "trading_post", label: "商店 (trading_post)" },
  { key: "temple", label: "寺院 (temple)" },
  { key: "edge_of_town", label: "町外れ (edge_of_town)" },
  { key: "training_grounds", label: "訓練場 (training_grounds)" },
  { key: "maze", label: "迷宮標準 (maze)" },
  { key: "battle", label: "通常戦闘 (battle)" },
  { key: "camp", label: "キャンプ (camp)" }
];

const SE_DEFAULT_KEYS = [
  { key: "walk", label: "歩行 (walk)" },
  { key: "turn", label: "回転 (turn)" },
  { key: "hit_wall", label: "壁衝突 (hit_wall)" },
  { key: "kick_door", label: "扉を開ける (kick_door)" },
  { key: "spelled", label: "詠唱 (spelled)" },
  { key: "fight_hit_p", label: "味方被弾 (fight_hit_p)" },
  { key: "fight_hit_e", label: "敵へ命中 (fight_hit_e)" },
  { key: "spell_hit_p", label: "味方魔法被弾 (spell_hit_p)" },
  { key: "spell_hit_e", label: "敵へ魔法命中 (spell_hit_e)" }
];

interface BgmSpecDraft {
  file: string;
  loop: boolean;
  fadeMs: number;
}

function readBgmSpec(v: unknown): BgmSpecDraft {
  if (typeof v === "string") return { file: v, loop: true, fadeMs: 300 };
  if (v && typeof v === "object") {
    const o = v as Record<string, unknown>;
    return {
      file: typeof o.file === "string" ? o.file : "",
      loop: o.loop !== false,
      fadeMs: Number(o.fadeMs ?? 300)
    };
  }
  return { file: "", loop: true, fadeMs: 300 };
}

export const AudioManifestEditor: React.FC<{
  scenarioPath: string;
  assets: ScenarioAssetsCatalog | null;
  mazes: MazeHeaderInfo[];
  refs: DbReferenceBundle;
  onNotify: (kind: "info" | "warn" | "error", text: string) => void;
}> = ({ scenarioPath, assets, mazes, refs, onNotify }) => {
  const [doc, setDoc] = useState<Record<string, unknown>>({
    bgmDefaults: {},
    bgmMazeFloors: {},
    bgmBattleBoss: {},
    bgmEvents: {},
    se: {}
  });
  const [rev, setRev] = useState<string | undefined>(undefined);
  const [origStr, setOrigStr] = useState("");
  const [loading, setLoading] = useState(false);
  const [saving, setSaving] = useState(false);
  const [newBossId, setNewBossId] = useState<string>("");
  const [newEventBgmKey, setNewEventBgmKey] = useState("");
  const [newSeKey, setNewSeKey] = useState("");

  useEffect(() => {
    let cancelled = false;
    setLoading(true);
    editorClient
      .readJson(scenarioPath, "audio.json")
      .then((res) => {
        if (cancelled) return;
        const obj =
          res.content && typeof res.content === "object"
            ? (res.content as Record<string, unknown>)
            : { bgmDefaults: {}, bgmMazeFloors: {}, bgmBattleBoss: {}, bgmEvents: {}, se: {} };
        setDoc(obj);
        setRev(res.revision);
        setOrigStr(JSON.stringify(obj));
      })
      .catch(() => {
        if (cancelled) return;
        const empty = { bgmDefaults: {}, bgmMazeFloors: {}, bgmBattleBoss: {}, bgmEvents: {}, se: {} };
        setDoc(empty);
        setRev(undefined);
        setOrigStr(JSON.stringify(empty));
      })
      .finally(() => {
        if (!cancelled) setLoading(false);
      });
    return () => {
      cancelled = true;
    };
  }, [scenarioPath]);

  const bgmDefaults = (doc.bgmDefaults && typeof doc.bgmDefaults === "object"
    ? doc.bgmDefaults
    : {}) as Record<string, unknown>;
  const bgmMazeFloors = (doc.bgmMazeFloors && typeof doc.bgmMazeFloors === "object"
    ? doc.bgmMazeFloors
    : {}) as Record<string, unknown>;
  const bgmBattleBoss = (doc.bgmBattleBoss && typeof doc.bgmBattleBoss === "object"
    ? doc.bgmBattleBoss
    : {}) as Record<string, unknown>;
  const bgmEvents = (doc.bgmEvents && typeof doc.bgmEvents === "object"
    ? doc.bgmEvents
    : {}) as Record<string, unknown>;
  const seMap = (doc.se && typeof doc.se === "object" ? doc.se : {}) as Record<string, string>;

  const dirty = JSON.stringify(doc) !== origStr;
  const audioFiles = (assets?.audio || []).map((a) => a.file);

  const save = async () => {
    setSaving(true);
    try {
      const res = await editorClient.writeJson({
        scenarioPath,
        file: "audio.json",
        content: doc,
        expectedRevision: rev,
        actor: "human",
        summary: "Update audio.json BGM/SE mappings"
      });
      setRev(res.revision);
      setOrigStr(JSON.stringify(doc));
      onNotify("info", "audio.json を保存しました");
    } catch (err) {
      onNotify("error", err instanceof Error ? err.message : String(err));
    } finally {
      setSaving(false);
    }
  };

  const setBgmEntry = (section: string, map: Record<string, unknown>, key: string, spec: BgmSpecDraft | null) => {
    const next = { ...map };
    if (!spec || !spec.file.trim()) delete next[key];
    else next[key] = { file: spec.file.trim(), loop: spec.loop, fadeMs: spec.fadeMs };
    setDoc((d) => ({ ...d, [section]: next }));
  };

  if (loading) return <div className="muted-note">audio.json を読み込み中...</div>;

  const renderBgmRow = (
    label: string,
    section: string,
    map: Record<string, unknown>,
    key: string,
    removable = false
  ) => {
    const sp = readBgmSpec(map[key]);
    return (
      <div key={key} className="subrow" style={{ flexWrap: "wrap" }}>
        <span style={{ width: 170, fontSize: 12 }}>{label}</span>
        <input
          className="text-input mono-input"
          style={{ flex: 1, minWidth: 160 }}
          list="audio-manifest-files"
          placeholder="既定曲を使用（例: audio/boss.ogg）"
          value={sp.file}
          onChange={(e) => setBgmEntry(section, map, key, { ...sp, file: e.target.value })}
        />
        <label className="chk-label">
          <input
            type="checkbox"
            checked={sp.loop}
            onChange={(e) =>
              sp.file.trim() && setBgmEntry(section, map, key, { ...sp, loop: e.target.checked })
            }
          />
          <span>ループ</span>
        </label>
        <label className="inline-field">
          <span>fade(ms)</span>
          <input
            type="number"
            min={0}
            step={50}
            className="num-input"
            value={sp.fadeMs}
            onChange={(e) =>
              sp.file.trim() && setBgmEntry(section, map, key, { ...sp, fadeMs: Number(e.target.value) })
            }
          />
        </label>
        {removable && (
          <button type="button" className="mini-btn" onClick={() => setBgmEntry(section, map, key, null)}>
            ✕
          </button>
        )}
      </div>
    );
  };

  return (
    <div className="form-sections">
      <datalist id="audio-manifest-files">
        {audioFiles.map((f) => (
          <option key={f} value={f} />
        ))}
      </datalist>

      <div className="panel-header-row">
        <div>
          <strong>BGM・SE 割り当て (audio.json)</strong>
          {dirty && <span className="dirty-pill" style={{ marginLeft: 8 }}>未保存</span>}
        </div>
        <button type="button" className="btn btn-primary" disabled={saving || !dirty} onClick={() => void save()}>
          {saving ? "保存中..." : "audio.json を保存"}
        </button>
      </div>

      <div className="form-card">
        <div className="panel-title">シーン別デフォルト BGM (bgmDefaults)</div>
        <div className="sublist" style={{ marginTop: 8 }}>
          {BGM_DEFAULT_KEYS.map((k) => renderBgmRow(k.label, "bgmDefaults", bgmDefaults, k.key))}
        </div>
      </div>

      <div className="form-card">
        <div className="panel-title">迷宮階層別 BGM (bgmMazeFloors)</div>
        <div className="sublist" style={{ marginTop: 8 }}>
          {mazes.map((m) =>
            renderBgmRow(`B${m.z + 1}F (z=${m.z}) ${m.name.jp || m.name.en}`, "bgmMazeFloors", bgmMazeFloors, String(m.z))
          )}
        </div>
      </div>

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">ボス・特定敵専用 BGM (bgmBattleBoss)</div>
          <div className="inline-field">
            <select
              className="select-input"
              value={newBossId || String(refs.enemies[0]?.id ?? "")}
              onChange={(e) => setNewBossId(e.target.value)}
            >
              {refs.enemies.map((en) => (
                <option key={en.id} value={String(en.id)}>
                  #{en.id} {en.label}
                </option>
              ))}
            </select>
            <button
              type="button"
              className="mini-btn"
              onClick={() => {
                const k = newBossId || String(refs.enemies[0]?.id ?? "");
                if (!k) return;
                setBgmEntry("bgmBattleBoss", bgmBattleBoss, k, {
                  file: audioFiles[0] || "res/bgm/inBattle1.mp3",
                  loop: true,
                  fadeMs: 150
                });
              }}
            >
              + 敵BGM追加
            </button>
          </div>
        </div>
        <div className="sublist" style={{ marginTop: 8 }}>
          {Object.keys(bgmBattleBoss).map((eid) => {
            const nm = refs.enemies.find((x) => String(x.id) === eid)?.label || "(不明)";
            return renderBgmRow(`#${eid} ${nm}`, "bgmBattleBoss", bgmBattleBoss, eid, true);
          })}
        </div>
      </div>

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">イベント用 BGM (bgmEvents)</div>
          <div className="inline-field">
            <input
              className="text-input mono-input"
              style={{ width: 150 }}
              placeholder="論理ID (例: event_calm)"
              value={newEventBgmKey}
              onChange={(e) => setNewEventBgmKey(e.target.value)}
            />
            <button
              type="button"
              className="mini-btn"
              onClick={() => {
                const k = newEventBgmKey.trim();
                if (!k) return;
                setBgmEntry("bgmEvents", bgmEvents, k, {
                  file: audioFiles[0] || "res/bgm/eventCalm.mp3",
                  loop: true,
                  fadeMs: 300
                });
                setNewEventBgmKey("");
              }}
            >
              + イベントBGM追加
            </button>
          </div>
        </div>
        <div className="sublist" style={{ marginTop: 8 }}>
          {Object.keys(bgmEvents).map((ek) => renderBgmRow(ek, "bgmEvents", bgmEvents, ek, true))}
        </div>
      </div>

      <div className="form-card">
        <div className="panel-header-row">
          <div className="panel-title">効果音 SE 割り当て (se)</div>
          <div className="inline-field">
            <input
              className="text-input mono-input"
              style={{ width: 140 }}
              placeholder="カスタムSE ID"
              value={newSeKey}
              onChange={(e) => setNewSeKey(e.target.value)}
            />
            <button
              type="button"
              className="mini-btn"
              onClick={() => {
                const k = newSeKey.trim();
                if (!k) return;
                setDoc((d) => ({ ...d, se: { ...seMap, [k]: audioFiles[0] || "" } }));
                setNewSeKey("");
              }}
            >
              + カスタムSE追加
            </button>
          </div>
        </div>
        <div className="sublist" style={{ marginTop: 8 }}>
          {[
            ...SE_DEFAULT_KEYS,
            ...Object.keys(seMap)
              .filter((k) => !SE_DEFAULT_KEYS.some((d) => d.key === k))
              .map((k) => ({ key: k, label: `${k} (カスタム)` }))
          ].map((sk) => (
            <div key={sk.key} className="subrow">
              <span style={{ width: 170, fontSize: 12 }}>{sk.label}</span>
              <input
                className="text-input mono-input"
                style={{ flex: 1 }}
                list="audio-manifest-files"
                placeholder="既定SEを使用（例: res/se/walk.wav）"
                value={seMap[sk.key] ?? ""}
                onChange={(e) => {
                  const next = { ...seMap };
                  if (e.target.value.trim()) next[sk.key] = e.target.value.trim();
                  else delete next[sk.key];
                  setDoc((d) => ({ ...d, se: next }));
                }}
              />
            </div>
          ))}
        </div>
      </div>
    </div>
  );
};
