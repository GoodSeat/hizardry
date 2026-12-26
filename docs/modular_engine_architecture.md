# hizardry 次世代アーキテクチャ設計書
**― 外部シナリオ化（Wizツクール構想）・マルチUI（CUI / 2D / 3D）・マルチ入力・JSONセーブ互換 ―**

- **対象ブランチ**: `feat/modular-engine`
- **基準コミット**: `e4e02c5`（`scenario1` ブランチから分岐）
- **目的**: 現在の `hizardry` コアエンジン（`GameAuto Input Event`）の強みを活かしつつ、コンパイル不要の外部シナリオ読み込み、プレイヤーが選択可能な UI（CUI / 2D GUI / 3D GUI）およびコマンド操作方式（キー直押し / カーソル・マウス選択）、後方互換性のある JSON セーブデータへと段階的に発展させるための全体設計を定義する。

---

## 1. 基本方針（Design Principles）

1. **コアロジックの一元化**: 戦闘計算・迷宮移動・呪文・イベント・図鑑などのゲームロジックは Haskell コア（`GameAuto Input Event`）1つだけに集約し、UIや入力方式によるロジックの分岐・重複を作らない。
2. **意味（Semantic）と表現（Presentation）の分離**: コアは「どの敵の未確定絵か」「何のBGMか」「どんな選択肢があるか」という **論理IDと構造化データ** だけを出力し、具体的な描画（AA / 2D画像 / 3Dメッシュ）や再生（端末音 / Web Audio）はフロントエンド側が素材マニフェストに従って解決する。
3. **シナリオ権限 × プレイヤー自由度（Capability Negotiation）**: プレイヤーは好みの UI・入力方式を選べるが、シナリオ側が「対応する UI / 入力方式」を宣言でき、CUI専用ギミックを持つシナリオは安全に CUI 限定で動作できる。
4. **標準素材パック（RTP）＋段階フォールバック**: シナリオ作者が画像や音楽を1つも用意しなくても、エンジン標準素材で CUI / 2D / 3D すべてが遊べる仕組みにする。
5. **壊れないセーブデータ**: `show`/`read` 依存を脱却し、JSON + スキーマバージョン + 静的マスターのID参照化により、エンジンやシナリオのアップデート後も過去セーブを読み込める構造にする。

---

## 2. 全体アーキテクチャ

```mermaid
flowchart TD
    subgraph Data["外部データ & 素材"]
        SC["scenarios/&lt;name&gt;/\n(YAML/JSON + assets/ + audio/)"]
        RTP["rtp/ 標準素材パック\n(既定AA / 2D画像 / 3Dテクスチャ / BGM・SE)"]
        SAV["saves/&lt;scenario&gt;/slotN.json\n(バージョン管理JSONセーブ)"]
    end

    subgraph Core["hizardry Core (Haskell)"]
        LDR["Scenario Loader & Validator"]
        ENG["GameAuto Input Event\n(純粋ゲーム状態機械)"]
        SER["State / Event / Menu Serializer\n(JSONプロトコル / 旧MCP拡張)"]
    end

    subgraph Frontends["選択可能なフロントエンド"]
        CUI["CUI Frontend\n(端末AA / キー直押し or カーソル)"]
        G2D["2D GUI Frontend\n(クラシック2Dパース / マウス・カーソル・キー)"]
        G3D["3D GUI Frontend\n(滑らか3D移動・回転 / マウス・カーソル・キー)"]
        MCP["MCP Server\n(AIテストプレイ・シナリオ制作支援)"]
    end

    SC --> LDR
    RTP --> LDR
    LDR --> ENG
    SAV <--> ENG
    ENG <--> SER
    SER <--> CUI
    SER <--> G2D
    SER <--> G3D
    SER <--> MCP
```

---

## 3. シナリオ対応範囲とプレイヤー選択（Capability Negotiation）

シナリオ設定ファイル（`scenario.yaml`）およびコアの `ScenarioOption` に、シナリオ側がサポートする機能を宣言するフィールドを追加する。

### 3.1 `scenario.yaml` の宣言例

```yaml
id: "EchoesOfTheEndless"
title:
  en: "Echoes of the Endless"
  jp: "忘却の星鐘"
version: [0, 1, 0, 0]

capabilities:
  # シナリオが対応するUI（例: AA合成ギミック専用なら [cui] のみ）
  ui_modes: [cui]
  default_ui: cui

  # シナリオが対応する操作方式
  input_modes: [direct_key, cursor_menu]
  default_input: direct_key

  # 機能トグル（既存 ScenarioOption を統合）
  dumapic_modes: [only_coord, view_map]
  minimap_modes: [disable, normal, always_n]
  item_compendium: true
  enemy_compendium: true
```

### 3.2 決定ルール

- 有効モード候補 = `シナリオの capabilities ∩ 起動中フロントエンドの対応能力`
- プレイヤーの設定（`WorldOption.preferredUI`, `WorldOption.preferredInput`）が候補に含まれればそれを採用し、含まれなければシナリオの `default_ui` / `default_input` へ自動フォールバックする。
- 例：`ui_modes: [cui]` のシナリオを 2D/3D ランチャーから開いた場合は「このシナリオは CUI 専用です」と案内して CUI ビュー（または内蔵ターミナルビュー）で起動する。

---

## 4. セーブデータ設計（JSON ＋ 後方互換性）

### 4.1 現行実装（`src/Data/World.hs`）の課題

| 現状の課題 | 具体的なリスク |
|---|---|
| `show`/`read` による Haskell 値シリアライズ | `WorldOption` や `Character` にフィールドを1つ足しただけで過去セーブが即パース不能になる |
| `Character` 内に `Job` / `Race` の全定義を保存 | 職業の呪文表・計算式・能力を修正しても既存キャラに反映されず、型変更でロード不能になる |
| `eventFlags` を先頭10万要素丸ごと出力 | ほぼ `0` の配列が毎回 ~200KB 書き出され、可読性・保守性が低い |
| 直接上書き保存（`writeFile`） | 保存中の強制終了でセーブファイルが破損する危険がある |

### 4.2 新JSONセーブフォーマット（Schema v1）

依存パッケージとして Stackage (`lts-19.28`) 標準収録の **`aeson`**（および外部シナリオ用に **`yaml`**）を `package.yaml` に追加する。

```json
{
  "schemaVersion": 1,
  "scenarioName": "EchoesOfTheEndless",
  "scenarioVersion": [0, 1, 0, 0],
  "savedAt": "2026-12-26T19:50:00Z",
  "world": {
    "randomSeed": 18492031,
    "guideOn": true,
    "statusOn": true,
    "debugMode": false,
    "globalTime": 420,
    "worldOption": {
      "effectDumapic": "ViewMap",
      "minimapType": "Normal",
      "hpHealType": "CureWhenInn",
      "ignoreAlignment": false,
      "switchSE": true,
      "switchBGM": true,
      "waitTimeInBattle": 500,
      "language": "JPN",
      "preferredUI": "cui",
      "preferredInput": "direct_key"
    },
    "place": { "kind": "InCastle" },
    "party": [1, 2, 3, 4, 5, 6],
    "inTavernMember": [],
    "inMazeMember": [],
    "partyLight": 0,
    "partyLightSuper": 0,
    "partyParamDelta": [],
    "roomBattled": [[-5, 9, 0]],
    "visitHistory": [[0, 0, 0], [0, 1, 0]],
    "shopItems": { "1": 10, "54": 1 },
    "eventFlags": { "1": 2, "4": 1, "15": 1 },
    "itemCompendium": {
      "13": { "identified": true, "obtained": 2 }
    },
    "enemyCompendium": {
      "201": { "determined": true, "encountered": 1, "defeated": 1 }
    },
    "characters": [
      {
        "id": 1,
        "name": "FIG1",
        "raceId": "Human",
        "jobId": "Fighter",
        "alignment": "G",
        "age": 18,
        "days": 0,
        "lv": 3,
        "exp": 2480,
        "gold": 1200,
        "hp": 26,
        "maxhp": 26,
        "marks": 12,
        "rips": 0,
        "param": { "str": 18, "iq": 9, "pie": 8, "vit": 15, "agi": 11, "luk": 10 },
        "paramDelta": [],
        "statusErrors": [],
        "items": [
          { "itemId": 13, "identified": true },
          { "itemId": 54, "identified": true }
        ],
        "equipIndices": [0, 1],
        "spells": [],
        "mp": { "mage": [0,0,0,0,0,0,0], "priest": [0,0,0,0,0,0,0] },
        "maxmp": { "mage": [0,0,0,0,0,0,0], "priest": [0,0,0,0,0,0,0] }
      }
    ]
  }
}
```

### 4.3 後方互換性・安全性を担保する 5 つの仕組み

1. **静的マスターのID参照化**:
   - `Character` は `raceId`・`jobId`・`itemId`・`spellId` だけを保存し、ロード時に現在の `Scenario` の `racies` / `jobs` から定義を解決する（未存在の職業・種族はエラー報告または安全フォールバック、削除されたアイテムIDは警告ログを出して安全にスキップ）。
   - 副次効果として、将来の **「別シナリオへのキャラクター転送（Wiz 1→2→3 形式）」** がキャラクターJSON単体の入出力で簡単に実現できる。
2. **デフォルト値付きデコード（`aeson` の `(.:?)` / `(.!=)`）**:
   - 新フィールド追加時はすべてデフォルト値付きで読み込むため、過去バージョンのJSONを無変換でロード可能。未知フィールドも無視される。
3. **明示的マイグレーションパイプライン**:
   - `migrateSave :: Int -> Aeson.Value -> Either String Aeson.Value` を用意し、`schemaVersion` が古い場合は `v1 -> v2 -> v3` と JSON の木のまま段階変換してからデコードする（例：将来の名前付きイベントフラグ移行など）。
4. **旧形式（`### randomGen ###`）の自動フォールバック読み込み**:
   - ロード時に先頭の非空白文字が `{` なら JSON ローダー、`#` なら現行の `buildWorld` に振り分ける。次回セーブ時に自動で JSON 形式へ移行されるため、既存プレイヤーのセーブを無駄にしない。
5. **アトミック保存と整合性チェック**:
   - `slotN.json.tmp` に書き出してフラッシュした後、`renameFile` で差し替える（保存途中のクラッシュによる破損を防止）。
   - 必要に応じて軽量なチェックサムや任意の難読化ラッパー（既存の `encKey` を活用）をオプションで被せられる構造にする。

---

## 5. 構造化メニューとマルチ入力設計（キー直押し vs カーソル／マウス）

### 5.1 構造化メニューの追加

現在の `Display`（`Data.PlayEvent`）は表示用テキスト `messageBox` / `commandBox` のみを持つ。ここに **構造化メニュー配列** を追加する：

```haskell
data MenuOption = MenuOption
  { optKey     :: !String               -- コアへ送る入力キー ("f", "p", "1", "l" 等)
  , optLabel   :: !(LanguageSet String) -- 表示ラベル (EnJp "Fight" "戦う")
  , optEnabled :: !Bool                 -- 選択可否（無効項目をグレーアウト表示可能）
  , optDefault :: !Bool                 -- 初期カーソル位置・強調表示（現行の `*` 相当）
  } deriving (Show, Eq)
```

`Display` に `menuOptions :: ![MenuOption]` と `promptMode :: !PromptMode`（`MenuSelect | TextInput | ConfirmKey | WaitOnly`）を追加し、既存の `select1` / `selectWhen1` / `selectEsc` のラッパーでメニュー項目とキー遷移を **1か所で同時定義** する。

### 5.2 入力方式の統合フロー

```mermaid
sequenceDiagram
    participant Core as Core (GameAuto)
    participant UI as Frontend (CUI / 2D / 3D)
    participant User as Player

    Core-->>UI: Event (Display + menuOptions: [f:戦う, p:防御, s:呪文])
    alt キー直押しモード
        UI->>User: "F)戦う*  P)防御  S)呪文"
        User->>UI: キー 's' を押下
        UI->>Core: Input = Key "s"
    else カーソル / マウス選択モード
        UI->>User: リスト表示 (▶ 戦う / 防御 / 呪文)
        User->>UI: ↓×2 + Enter (または「呪文」をクリック)
        UI->>Core: Input = Key "s"
    end
    Core-->>UI: 次のEvent (呪文入力画面)
```

- コア側に届く `Input` はどちらのモードでも同一の `Key "s"` となるため、**ゲームロジックの分岐は一切不要**。
- CUI 版でも、プレイヤーが「カーソル選択モード」を選べば矢印キー＋Enter（＋従来のショートカットキー併用）で快適に操作できる。

---

## 6. グラフィック設計（CUI / 2D GUI / 3D GUI 統一モデル）

### 6.1 論理アセットIDと表現別マニフェスト（`assets.yaml`）

コアは `PictureInf`（CUI向けAA合成）に加え、意味ベースの **論理ビジュアルID** を参照できるようにする（既存の `PictureID` は数値エイリアスとして互換維持）。

```yaml
# scenarios/<name>/assets.yaml
backgrounds:
  castle:           { cui: "ascii/bg/castle.txt",           image: "images/bg/inCastle.jpg" }
  tavern:           { cui: "ascii/bg/tavern.txt",           image: "images/bg/tavern.jpg" }
  inn:              { cui: "ascii/bg/inn.txt",              image: "images/bg/inn.jpg" }
  trading_post:     { cui: "ascii/bg/shop.txt",             image: "images/bg/shop.jpg" }
  temple:           { cui: "ascii/bg/temple.txt",           image: "images/bg/temple.jpg" }
  edge_of_town:     { cui: "ascii/bg/edge.txt",             image: "images/bg/edgeOfTown.jpg" }
  training_grounds: { cui: "ascii/bg/training.txt",         image: "images/bg/trainingGrounds.jpg" }
  annihilation:     { cui: "ascii/bg/annihilation.txt",     image: "images/bg/totalAnnihilation.jpg" }

enemies:
  "201":            { cui: "ascii/enemies/1306.txt",        image: "images/enemies/gareth.png" }
  "unid_undead":    { cui: "ascii/unid/2129.txt",           image: "images/unid/undead.png" }

# 階層ごとの迷宮テーマ（2Dの壁セット / 3Dのテクスチャ＆フォグ共通）
dungeon_themes:
  mausoleum:
    wall:    "textures/stone_wall.png"
    floor:   "textures/stone_floor.png"
    ceiling: "textures/stone_ceil.png"
    door:    "textures/iron_door.png"
    fog:     { color: "#0d0f14", near: 1.5, far: 6.0 }
  endless_memory:
    wall:    "textures/white_pillar.png"
    floor:   "textures/white_mist_floor.png"
    ceiling: "textures/white_sky.png"
    door:    "textures/light_gate.png"
    fog:     { color: "#e8eef5", near: 1.0, far: 5.5 }
```

### 6.2 フォールバック階層（素材ゼロでも動く設計）

各フロントエンドはアセット解決時に以下の優先順で探索する：

1. **シナリオ独自素材**（`scenarios/<name>/assets/...`）
2. **エンジン標準RTP**（`rtp/assets/...` — 既定のCUI AA集、2D画像集、3D基本テクスチャ集）
3. **最終フォールバック**（CUIなら枠表示／画像→AA変換、2D/3Dなら単色ワイヤーフレームまたはプレースホルダ）

> [!TIP]
> シナリオ1で `res/backgrounds/` に保存した8枚のモノクロ元画像は、そのまま標準RTPの 2D/3D 街背景アセットとして再利用できます。

### 6.3 2D GUI（クラシック2Dパース）と 3D GUI（滑らか移動）の迷宮描画

- コアの `Data.Maze.Grid (FaceN, FaceE, FaceS, FaceW) [Notice]`（壁・扉・隠し扉・通路・暗闇・階段・石）はすでに幾何学的に完全な情報を持つ。
- **2D GUI**: プレイヤー視点の相対グリッド（前方4マス×左右2マス）を従来の擬似3Dパース絵またはテクスチャ貼りの2Dレイヤーで描画する。
- **3D GUI**: プレイヤー周囲（例：半径8マス、無限階層でも現在座標 `(x, y)` 周囲を切り出して動的生成）の `Grid` をそのまま 3D ポリゴン（壁・床・天井・扉・階段・石柱）として構築する。
  - **滑らかな移動・回転**: コアが `Position` を `(x0, y0, dir0) -> (x1, y1, dir1)` へ更新した際、3Dフロントエンドが 150〜200ms かけてカメラ位置・角度をイージング補間するだけで、コア側のターン制ロジックを一切崩さずにヌルっと動く3Dダンジョンを実現できる。
- **合成演出（`PictureInf` の `Clip` / `List`）**:
  - CUIでは現行の文字単位 `Clip`/`List`/`Xor` をそのまま実行。
  - GUI対応シナリオで合成ギミックを使いたい場合は、透過PNGのレイヤー配列（`layers: ["a.png", "b.png", "c.png"]`）やマスク合成で同等の演出をサポートする。

---

## 7. 音楽・効果音設計（論理サウンドID ＋ マニフェスト）

### 7.1 現行実装からの変更点

現在の `Data.PlayEvent`（`SEType`, `BGMType`）は既に意味ベースになっており優秀だが、`Home.hs` の `seOf`/`bgmOf` が `"res/walk.mp3"` のようにファイルパスを直書きしている点を分離する。

- `EventSE` / `EventBGM` / `EventBGMOnce` は **ファイルパスではなく論理ID**（例：`EventBGM "boss_final"`, `EventSE "bell_chime"`）のみを扱う。
- `Ambient` BGM の解決に必要な文脈（現在の `Place`、迷宮階層 `z`、戦闘中の先頭 `EnemyID`）はすべて `World` に揃っているため、フロントエンド側のオーディオマネージャが `audio.yaml` を参照して自動選曲する。

### 7.2 `audio.yaml` スキーマ例

```yaml
# scenarios/<name>/audio.yaml
bgm:
  defaults:
    castle:       { file: "bgm/inCastle.ogg",      loop: true,  fade_ms: 400 }
    tavern:       { file: "bgm/inTavern.ogg",      loop: true,  fade_ms: 300 }
    inn:          { file: "bgm/inInn.ogg",         loop: true,  fade_ms: 300 }
    shop:         { file: "bgm/inPost.ogg",        loop: true,  fade_ms: 300 }
    temple:       { file: "bgm/inTemple.ogg",      loop: true,  fade_ms: 300 }
    edge_of_town: { file: "bgm/inEdgeOfTown.ogg",  loop: true,  fade_ms: 300 }
    camp:         { file: "bgm/inCamp.ogg",        loop: true,  fade_ms: 200 }
    maze:         { file: "bgm/inMaze1.ogg",       loop: true,  fade_ms: 400 }
    battle:       { file: "bgm/inBattle1.ogg",     loop: true,  fade_ms: 150 }
    encounter:    { file: "bgm/encounter.ogg",     loop: false }
    win_battle:   { file: "bgm/fanfare1.ogg",      loop: false }
    level_up:     { file: "bgm/lvup.ogg",          loop: false }
    annihilation: { file: "bgm/annihilation.ogg",  loop: true  }

  # 階層別・ボス別・イベント別の上書き
  maze_floors:
    5: { file: "bgm/endless_memory.ogg", loop: true, fade_ms: 600 }
    6: { file: "bgm/sanctum.ogg",        loop: true, fade_ms: 600 }
  battle_boss:
    204: { file: "bgm/duel_val.ogg",     loop: true, fade_ms: 200 }
    205: { file: "bgm/final_boss.ogg",   loop: true, fade_ms: 200 }
  events:
    chime: { file: "bgm/bell_chime.ogg", loop: false }

se:
  walk:          "se/walk.wav"
  turn:          "se/walk.wav"
  hit_wall:      "se/hit1.wav"
  kick_door:     "se/kickDoor.wav"
  spelled:       "se/spell1.wav"
  fight_hit_e:   "se/hit2.wav"
  fight_hit_p:   "se/hit1.wav"
  spell_hit_e:   "se/hit2.wav"
  spell_hit_p:   "se/hit1.wav"
```

### 7.3 再生バックエンドとフォーマット方針

- **フォールバック順**: `シナリオ独自音源 → エンジン標準RTP音源 → 無音（ファイル欠損でも絶対に落とさない）`
- **フォーマット**: **OGG Vorbis**（軽量・ギャップレスループ良好）・**WAV**（SE向け低遅延）・**MP3**（既存資産互換）の3種をサポート。
- **フロントエンド独立再生**:
  - CUI 版：既存のローカルオーディオ再生（`Control.Sound`）
  - 2D/3D GUI 版：ブラウザ／WebView の **Web Audio API**（クロスフェード・音量スライダー・ループポイント制御が容易）
  - MCP / ヘッドレス版：再生せずログ出力のみ（テスト高速化）

---

## 8. 外部シナリオパック仕様（Wizツクール化）

### 8.1 ディレクトリ構成

```text
scenarios/
  echoes_of_the_endless/
    scenario.yaml      # メタ情報・capabilities・初期商店・計算式・初期パーティ
    races.yaml         # 種族定義
    jobs.yaml          # 職業・成長式・習得呪文定義
    spells.yaml        # 呪文定義（イベント呪文含む）
    items.yaml         # アイテム・装備・説明・AA/画像ID
    enemies.yaml       # 敵定義・複数グループ設定・ドロップ
    events.yaml        # Data.GameEvent.Define の宣言的ツリー定義
    mazes/
      b1f.yaml         # 有限マップ（既存ASCIIマップ文字列 + テーマ + エンカウント帯 + フラグ差分）
      ...
      b6f.yaml         # 無限階層（宣言的ジェネレータ定義）
      b7f.yaml
    assets.yaml        # CUI / 2D / 3D ビジュアルマッピング
    audio.yaml         # BGM / SE マッピング
    assets/            # シナリオ独自AA・画像・テクスチャ
    audio/             # シナリオ独自BGM・SE
```

### 8.2 無限階層・動的変化する迷宮のデータ駆動表現

現行の `Scenario1` では `modScenario` で「イベントフラグに応じた扉の開放」や「B6F 無辺の記憶野（数式生成の無限迷宮）」を Haskell コードで書いているが、以下2つの宣言的仕組みで完全に外部ファイル化できる：

1. **条件付きマップパッチ（`flag_patches`）** — `modScenario` の代替：
   ```yaml
   # mazes/b1f.yaml の一部
   flag_patches:
     - when: "evf.1 >= 1"      # ガレス関所解放後
       set_face: { x: 12, y: 11, dir: N, face: Passage }
   ```
2. **プロシージャル無限迷宮ジェネレータ（`generator`）** — B6F などの `Nothing` サイズ階層：
   ```yaml
   # mazes/b6f.yaml
   z: 5
   name: { en: "B6F: Boundless Field", jp: "B6F: 無辺の記憶野" }
   size: infinite
   theme: endless_memory
   generator:
     type: periodic_pillars     # 一定周期で石柱を配置する無限空間
     period_x: 5
     period_y: 5
     pillar_notices: [Up]
     overrides:                 # 特定座標だけ地形・壁を上書き（記念碑・聖域門など）
       - { x: 12, y: -7, notices: [Down] }
       - { x: -8, y: 15, faces: { N: Wall } }
   encounters:
     - when: "abs(x) + abs(y) < 12"
       prob: 4
       enemies: [69, 70, 71, 72, 75, 76, 90]
     - when: "otherwise"
       prob: 5
       enemies: [73, 74, 81, 83, 85, 91, 93, 94]
   ```

> [!NOTE]
> `Data.GameEvent` はすでにハマン・マハマン・ロクトフェイト・カンディまで完全データ駆動で表現できているため、`events.yaml` への素直なマッピングだけでシナリオ1の全イベント・全NPC会話・全特殊呪文が再現可能です。

### 8.3 ネタバレ防止のためのシナリオ暗号化パック対応

外部シナリオは制作・デバッグ時は平文ディレクトリ（`scenarios/<name>/`）で編集しつつ、公開時には **暗号化パック（例：`<name>.hizpack` または暗号化マニフェスト＋アセットアーカイブ）** として配布・直接ロードできる仕組みをサポートする：

- **平文モード（制作・開発用）**: `scenarios/<name>/scenario.yaml` 等を直接ロード（AI/MCP での編集・テストが容易）。
- **暗号化パックモード（公開・ネタバレ防止用）**: パック化ツール（CLI）で YAML/マップ/イベント/テキスト類を圧縮＋暗号化（改ざん検知付き）して1ファイルにまとめ、ランタイムがメモリ上で復号して `Scenario` を構築する。プレイヤーがテキストエディタで謎解きの答えや隠し扉の座標を覗き見るのを防げる。

---

## 9. 段階的実装ロードマップ

破壊的変更を最小限に抑え、毎フェーズで `stack test` と MCP テストが完全に通る状態を保ちながら進める。

| フェーズ | 主な実装内容 | 完了時の達成状態 |
|---|---|---|
| **Phase 1**<br>JSONセーブ基盤 | `aeson` 導入、JSON セーブ/ロード実装、`Character` の ID 参照化、`eventFlags` 疎保存、旧セーブ自動読込、アトミック保存、Hspec テスト追加 | 以降の型拡張で既存セーブが一切壊れなくなる |
| **Phase 2**<br>コア抽象化・マルチ入力 | `ScenarioOption` に `capabilities` 追加、`Display` に構造化 `MenuOption` 追加、CUI でのカーソル選択モード対応、サウンド／ビジュアルの論理ID化 | プレイヤーが CUI 上で「キー直押し／カーソル選択」を切替可能になり、UI分離の準備が完了 |
| **Phase 3**<br>外部シナリオローダー＆暗号化パック | `yaml` 導入、外部シナリオパック（`scenarios/<name>/`）ローダー＋バリデータ＋公開用暗号化パック対応、シナリオ選択画面追加 | Haskellコンパイラ不要で外部シナリオを追加・暗号化配布・MCPテストできる（Wizツクール基盤完成） |
| **Phase 4**<br>通信ブリッジ＆2D GUI | 既存 `MCP.Serialize` を発展させた汎用 JSON-RPC / WebSocket サーバー実装、**2D GUI フロントエンド（ローカルWeb / Tauri：クラシック2Dパース・マウス／カーソル／キー対応・Web Audio）** 構築 | CUI と 2D GUI をプレイヤーが選択して遊べる |
| **Phase 5**<br>3D GUI＆シナリオ1全対応 | **3D GUI フロントエンド（Three.js/WebGL で `Maze` を3D化、滑らかな移動・回転補間、フォグ演出）**、および **シナリオ1（『忘却の星鐘』）の外部化＋CUI/2D/3D・キー/カーソル/マウス全対応ショーケース化** | 全UI・全操作方式対応のモダンなWizツクール＆公式サンプルシナリオが完成 |

---

## 10. 決定済み事項（Confirmed Decisions）

1. **GUI 技術スタック**: **ローカルWeb / Tauri 構成**（HTML5 Canvas + Three.js + Web Audio）＋ Haskell バックエンド通信を採用する。
2. **外部シナリオのネタバレ防止**: 制作時は平文 YAML/JSON、公開配布時は **暗号化パック** としてロードできる二段構成をサポートする。
3. **シナリオ1（『忘却の星鐘』）の位置づけ**: 公式サンプル兼ショーケースとして、最終フェーズ（Phase 5）で **CUI / 2D GUI / 3D GUI および キー入力 / コマンド選択 / マウス入力の全対応** を実現する。

