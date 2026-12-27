![logo](./res/logo.png)

# hizardry

Haskell 製のクラシック・ダンジョン RPG エンジン（Wizardry ライク）です。  
CUI（端末アスキーアート）・2D GUI（クラシック2Dパース）・**3D GUI（WebGL 滑らか移動・回転）** の3モードに対応し、コンパイル不要で外部シナリオ（平文ディレクトリ / 暗号化 `.hizpack` アーカイブ）を読み込んで遊べます。

---

## 主な特徴

- **マルチ UI・マルチ入力**: CUI 端末版・2D GUI 版・WebGL 3D GUI 版を共通の Haskell ゲームコア（`GameAuto Input Event`）で駆動。キー直押し・カーソル選択（矢印＋Enter）・マウスクリックに対応。
- **外部シナリオ対応（コンパイル不要）**: JSON ファイル群で種族・職業・呪文・アイテム・敵・迷宮（有限マップ＋動的フラグ変化＋無限プロシージャル階層）・イベントを宣言的に定義可能。
- **ネタバレ防止の暗号化配布 (`.hizpack`)**: シナリオ定義と画像・音声・AA 素材を 1 ファイルの暗号化アーカイブ（改ざん検知 MAC 付き）にまとめてそのまま起動可能。
- **1-ID 共通の素材配置規約**: `pic: 1332` と 1 か所指定するだけで、CUI では AA（`.txt` / 組み込みAA）、GUI では画像ファイル（`.png` / `.jpg` / `.webp`）へ自動切替。
- **後方互換性のある JSON セーブ**: 種族・職業・アイテム・呪文を ID 参照で保存し、スキーマバージョン管理・疎なフラグ保存・アトミック書き込みに対応。
- **MCP サーバー内蔵 (`hizardry-mcp`)**: AI エージェントによる自動テストプレイ・バランス検証・シナリオ制作支援に対応。

---

## ビルドと起動方法

### ビルド / テスト（Windows 環境）

```powershell
chcp 65001 | stack build
chcp 65001 | stack test
```

### CUI 版の起動

```powershell
# 内蔵シナリオ1（『忘却の星鐘』）を起動
stack exec -- hizardry-exe

# 外部シナリオ（平文ディレクトリ または .hizpack）を起動
stack exec -- hizardry-exe -- --scenario scenarios/mini_crypt
stack exec -- hizardry-exe -- --scenario my_scenario.hizpack
```

### 2D / 3D GUI 版の起動（ローカル Web サーバー）

Node.js 標準ライブラリのみで動作します（`npm install` 不要）。WebGL 3D 描画（滑らかな移動・回転補間＋階層別フォグ）・クラシック 2D パース・CUI 端末ビューを画面右上の `UI` セレクタからリアルタイムに切り替えられます。

```powershell
node web/server.js
# ブラウザで http://127.0.0.1:8780/ を開く
```

オプション：
- `--port 8780`: 待ち受けポート指定
- `--scenario scenarios/mini_crypt`: 起動時の既定シナリオ指定
- `--key <secret>`: 独自鍵で暗号化された `.hizpack` を開く場合

### シナリオ制作・配布用 CLI コマンド

```powershell
# シナリオ定義の整合性チェック（ID参照漏れ等の警告表示）
stack exec -- hizardry-exe -- --validate scenarios/mini_crypt

# ネタバレ防止の暗号化 .hizpack アーカイブを生成（JSON・AA・画像・音声を一括梱包）
stack exec -- hizardry-exe -- --pack scenarios/mini_crypt mini_crypt.hizpack

# 任意の暗号鍵を指定してパック化する場合
stack exec -- hizardry-exe -- --pack scenarios/mini_crypt mini_crypt.hizpack my-custom-key

# 内蔵シナリオ1（『忘却の星鐘』）を外部シナリオパックとして書き出す
stack exec -- hizardry-exe -- --export-scenario1 scenarios/echoes_of_the_endless
```

---

## 外部シナリオファイル仕様

サンプルシナリオとして軽量な [`scenarios/mini_crypt/`](./scenarios/mini_crypt/) と、フルスケール公式ショーケース [`scenarios/echoes_of_the_endless/`](./scenarios/echoes_of_the_endless/)（全7階層・50×30不定形マップ・B6F無限階層・115種の敵・10名のNPC・CUI/2D/3D全対応）を同梱しています。

### 1. ディレクトリ構成

```text
scenarios/<シナリオ名>/
├── scenario.json          # [必須] メタ情報・対応UI/入力・初期パーティ・商店・計算式
├── races.json             # [必須] 種族定義
├── jobs.json              # [必須] 職業・成長式・習得呪文定義
├── spells.json            # [必須] 呪文定義
├── items.json             # [必須] アイテム・装備・使用効果定義
├── enemies.json           # [必須] 敵・行動パターン・複数グループ・ドロップ定義
├── events.json            # [任意] 迷宮イベント・NPC会話・戦闘・フラグ操作
├── mazes/                 # [必須] 階層ごとの迷宮定義（ファイル名は任意、拡張子 .json）
│   ├── b1f.json           #   有限 ASCII マップ + flagPatches + エンカウント帯
│   └── b2f.json           #   無限プロシージャル階層 (infinite: true)
├── assets.json            # [任意] 街背景・迷宮テーマ（壁/フォグ色）の上書き
├── audio.json             # [任意] 階層別・ボス別・イベント別 BGM / SE の上書き
├── pictures/              # [任意] PictureID 規約による独自画像・独自 AA
│   ├── 1332.png           #   GUI用画像 (.png / .webp / .jpg / .jpeg)
│   └── 1332.txt           #   CUI用AA   (.txt / UTF-8)
├── textures/              # [任意] 2D/3D迷宮用テクスチャ（テーマ名フォルダに置くだけ）
│   └── <テーマ名>/         #   wall / floor / ceiling / door / secret_door / stairs_up / stairs_down
└── audio/                 # [任意] イベント用などの独自音源 (.ogg / .mp3 / .wav)
```

---

### 2. 画像・AA の共通 ID 規約（二重管理不要）

`enemies.json`・`items.json`・`events.json` では、**これまで通り数値の `PictureID`（例：`1332`, `2129`）を 1 か所だけ指定**します。  
`assets.json` に敵やアイテムの対応表を二重に書く必要はありません。

| ID 範囲（エンジン組み込み AA 基準） | 用途 |
|---|---|
| `0 ～ 999` | 汎用グラフィック・アイテム・NPC 立ち絵 |
| `1001 ～ 1999` | 敵の確定グラフィック |
| `2001 ～ 2999` | 敵の不確定シルエット（例: `2129` = アンデッド, `2131` = 異形/スライム） |

#### 自動解決の優先順位

- **GUI モード（2D / 将来3D）**:
  1. `scenarios/<name>/pictures/<id>.(png|webp|jpg|jpeg)`（`.hizpack` 内同梱も可）
  2. `res/pictures/<id>.(png|webp|jpg|jpeg)`（エンジン標準素材 RTP）
  3. 上記が無ければ **CUI 用 AA に自動フォールバック**
- **CUI モード**:
  1. `scenarios/<name>/pictures/<id>.txt`（シナリオ独自の AA 上書き）
  2. エンジン組み込み AA（`0 ～ 2999`）

> 例：`res/pictures/2129.jpg`（または `scenarios/<name>/pictures/2129.png`）を 1 枚置くだけで、`picUndetermined: 2129` を指定しているすべてのアンデッド敵の GUI 不確定表示が一括で画像になります。

---

### 3. BGM・SE の管理規約

`audio.json` は **既定から変えたい曲だけ** 記述すれば動作します（未指定の項目はすべてエンジン標準 RTP `res/*.mp3` にフォールバックします）。

```json
{
  "bgmDefaults": {
    "castle": { "file": "res/inCastle.mp3", "loop": true, "fadeMs": 300 }
  },
  "bgmMazeFloors": {
    "1": { "file": "audio/b2f_theme.ogg", "loop": true, "fadeMs": 500 }
  },
  "bgmBattleBoss": {
    "201": { "file": "audio/boss_warden.ogg", "loop": true, "fadeMs": 150 }
  },
  "bgmEvents": {
    "chime": { "file": "res/fanfare1.mp3", "loop": false, "fadeMs": 0 }
  },
  "se": {
    "walk": "res/walk.mp3"
  }
}
```

イベント内の `PlayBGM` / `PlaySoundEffect` で指定した論理ID（例: `"bell"`）が `audio.json` に無い場合も、以下の順で自動探索されます：
1. `scenarios/<name>/audio/<id>.(ogg|mp3|wav)`
2. `res/<id>.(ogg|mp3|wav)`

---

### 4. 各 JSON ファイルの主要仕様

#### 4.1 `scenario.json`
シナリオのメタ情報・対応UI/入力能力 (`capabilities`)・各種オプション・計算式・初期商店・初期キャラクターを定義します。

```json
{
  "id": "MiniCrypt",
  "version": [0, 1, 0, 0],
  "enteringMazeMessage": "\n\n  *** Mini Crypt ***\n\n",
  "capabilities": {
    "uiModes": ["cui", "gui2d", "gui3d"],
    "defaultUI": "gui2d",
    "inputModes": ["direct_key", "cursor_menu"],
    "defaultInput": "cursor_menu"
  },
  "options": {
    "dumapicModes": ["OnlyCoord", "ViewMap"],
    "minimapModes": ["Disable", "Normal", "AlwaysN"],
    "itemCompendium": true,
    "enemyCompendium": true
  },
  "formulas": {
    "invokeTrapInspectProb": "max(5, 80 - agi * 3)",
    "invokeTrapDisarmProb": "max(5, 70 - agi * 2 - luk)",
    "fleeSucceedProb": "min(85, max(15, 40 + (partyLvSum - enemyLvSum) * 2))",
    "changeAlignmentProb": "15"
  },
  "shopItems": { "1": 10, "2": 5 },
  "initialParty": [],
  "initialTavernMembers": [1, 2, 3],
  "initialCharacters": [ /* JSON キャラクター定義配列 */ ]
}
```

- **Capability Negotiation**: `capabilities.uiModes` に `["cui"]` のみ指定すると、CUI 専用ギミック（AA 合成など）を持つシナリオとして GUI 側でも自動的に CUI ビューへロックされます。

#### 4.2 `races.json` / `jobs.json`
- **`races.json`**: `id`, `name` (`{ "en": "...", "jp": "..." }`), `baseParam` (`str/iq/pie/vit/agi/luk`), `maxParam`, `resistError`（状態異常耐性マップ）, `vsEffectLabels`
- **`jobs.json`**: `id`, `name`, `shortName`, `alignments` (`["G","N","E"]`), `needParam`, `hpFormula`, `mpFormula`（`mage`/`priest` 各 7 段階の式）, `learningSpells`（レベル別習得呪文ID）, `expTable`, `attackCountFormula`, `hitBonusFormula`, `acBonusFormula`, `inspectTrapFormula`, `disarmTrapFormula`, `identifyItemFormula`, `canDispell`

#### 4.3 `spells.json` / `items.json`
- **`spells.json`**: `id`, `name`, `kind` (`"M"` or `"P"`), `lv` (`1..7`), `target` (`"EnemySingle"`, `"EnemyGroup"`, `"EnemyAll"`, `"FriendSingle"`, `"FriendAll"`, `"Party"`, `"Self"` 等), `effect`（`Damage`, `Heal`, `AddStatusError`, `CureStatusError`, `ChangeAC`, `Light`, `Dumapic`, `Teleport`, `AsEvent` 等）, `enableIn` (`["InCamp","InBattle"]`), `attrLabels`, `information`
- **`items.json`**: `id`, `name`, `nameUndetermined`, `itemType` (`"Equip"` / `"Tool"`), `equipPart` (`"Weapon"`, `"Armor"`, `"Shield"`, `"Helm"`, `"Glove"`, `"Accessory"`), `equipJobs`, `equipAlignments`, `cursed`, `valueInShop`, `damageFormula`, `attackCount`, `ac`, `hitBonus`, `useEffect` (`EqSpell` / `Happens`), `specialEffect`, `description`, `picture` (`PictureID` または `PictureInf`)

#### 4.4 `enemies.json`
```json
[
  {
    "id": 201,
    "name": { "en": "Crypt Warden", "jp": "小霊廟の番人" },
    "nameUndetermined": { "en": "UNDEAD?", "jp": "不死の怪物?" },
    "pic": 1306,
    "picUndetermined": 2129,
    "lv": 3,
    "hpFormula": "3d8+8",
    "ac": 6,
    "exp": 800,
    "numOfOccurrences": "1",
    "actions": [
      { "kind": "Fight", "count": 2, "damage": "1d6+1", "target": "1d3" }
    ],
    "withBackProb": 100,
    "backEnemyID": "202",
    "dropGold": "20d10",
    "dropItem": [{ "prob": 25, "itemId": "5" }],
    "attrLabels": ["undead", "humanoid"]
  }
]
```

#### 4.5 `mazes/*.json`（有限マップ・動的フラグパッチ・無限階層）

**有限マップ (`infinite: false` / 省略時)**:
```json
{
  "z": 0,
  "name": { "en": "B1F: Mini Crypt", "jp": "B1F: 試練の小霊廟" },
  "origin": [0, 0],
  "size": [4, 4],
  "theme": "crypt_stone",
  "lines": [
    "+--+--+--+--+",
    "|     |     |",
    "+  +  +  +  +",
    "|  | _      |",
    "+  +--+  +  +",
    "|           |",
    "+  +  +  +  +",
    "|~          |",
    "+--+--+--+--+"
  ],
  "flagPatches": [
    { "flagIndex": 1, "minValue": 1, "x": 1, "y": 1, "setFaces": { "N": "Door" } },
    { "flagIndex": 1, "minValue": 1, "x": 1, "y": 2, "setFaces": { "S": "Door" } }
  ],
  "encounters": [
    { "maxDist": 3, "prob": 4, "enemies": [1] },
    { "prob": 5, "enemies": [1, 2] }
  ],
  "roomBattles": [
    { "x": 2, "y": 2, "prob": 75, "enemies": [1, 2] }
  ]
}
```
- **ASCII マップ記号**: `--` / `|` = 壁、`++` / `=` = 扉、`ss` / `S` = 隠し扉、`^^`/`vv`/`<`/`>` = 一方通行、`~` = 上り階段、` _` = 下り階段、`##` = ダークゾーン、`[]` = 石（ワープ死）
- **`flagPatches`**: イベントフラグ `evf.<flagIndex> >= minValue` を満たす間、指定座標の壁や扉・地形 (`setFaces` / `setNotices`) を動的に書き換えます。

**無限プロシージャル迷宮 (`infinite: true`)**:
```json
{
  "z": 1,
  "name": { "en": "B2F: Endless Pillars", "jp": "B2F: 無限の柱廊" },
  "infinite": true,
  "theme": "mist_sanctum",
  "generator": {
    "type": "periodic_pillars",
    "periodX": 5,
    "periodY": 5,
    "pillarNotices": ["Up"],
    "overrides": [
      { "x": 5, "y": 5, "N": "Wall", "notices": ["Down"] }
    ]
  },
  "encounters": [
    { "prob": 5, "enemies": [1, 2] }
  ]
}
```
- `periodic_pillars`（柱に `Up` 等の Notice を置く方式）のほか、シナリオ1 B6F で使用する `periodic_solid_pillars`（一定周期で石柱 `Stone` を配置し、`exclude` で除外座標・`landmarkNotices` でランドマーク階段を指定する方式）にも対応しています。

#### 4.6 `events.json`
`events`（イベント定義配列）、`eventMap`（座標トリガー）、`eventMapDir`（座標＋向きトリガー）、`eventInspect`（調べるコマンドトリガー）で構成します。

- 主なイベント `kind`: `Message`, `MessageTime`, `FlashMessage`, `Select`, `Ask`, `Switch`, `Events`, `ChangeEventFlag`, `GetItem`, `LostItem`, `GetGold`, `LostGold`, `ChangeHP`, `StartBattle`, `DismissEnemies`, `ReturnCastle`, `MoveTo`, `StairsToUpper`, `StairsToLower`, `PlaySoundEffect`, `PlayBGM`, `AsSpell`, `Reference`, `End`, `Escape`
  - **注意**: 座標移動せずそのマスで探索へ戻るキャンセル分岐は `End`（同じマスイベントを再実行）ではなく **`Escape`** を使います。
- 主な条件 `when`: `"Otherwise"`, `PartyHasItem`, `FormulaCheckParty`, `FormulaCheckLeader`, `And`, `Or`
  - **`FormulaCheckParty` / `FormulaCheckLeader` の式は 0〜100 の確率（%）として評価**されます。確定条件は `"(evf.1 >= 1) * 100"` のように記述してください。

#### 4.7 迷宮テクスチャ規約 & `assets.json`

2D GUI と 3D GUI（WebGL）の迷宮テクスチャは、敵画像・音楽と同じ **配置規約** により、`mazes/*.json` に `"theme": "<テーマ名>"` を指定して画像ファイルを置くだけで自動的に差し替わります（**同じ 1 セットの画像が 2D / 3D の両方に反映されます**）。

- **スロットファイル名**（拡張子は `.png` / `.webp` / `.jpg` / `.jpeg`、正方形テクスチャ推奨）:
  - `wall`（壁）、`floor`（床）、`ceiling`（天井）、`door`（扉）、`secret_door`（ロミルワ時の隠し扉）、`stairs_up`（上り階段）、`stairs_down`（下り階段）
- **自動解決の優先順位**:
  1. `assets.json` の `dungeonThemes.<テーマ名>` での明示パス指定
  2. `scenarios/<name>/textures/<テーマ名>/<スロット>.(png|webp|jpg|jpeg)`（`.hizpack` 同梱可）
  3. `scenarios/<name>/textures/default/<スロット>.(png|webp|jpg|jpeg)`（シナリオ内全階層共通の既定）
  4. `res/textures/<テーマ名>/...` → `res/textures/default/...`（エンジン標準 RTP）
  5. いずれも無ければ内蔵のプロシージャル石壁・木扉描画へ自動フォールバック

フォグ色や明示パス・街背景を上書きしたい場合のみ `assets.json` を配置します：

```json
{
  "backgrounds": {
    "castle": { "image": "res/backgrounds/inCastle.jpg" },
    "tavern": { "image": "res/backgrounds/inTavern.jpg" }
  },
  "dungeonThemes": {
    "crypt_stone": {
      "fogColor": "#10131a",
      "fogNear": 1.5,
      "fogFar": 6.0
    }
  }
}
```

---

### 5. セーブデータと互換性

- セーブデータは `savedata/` 配下に **JSON 形式（`schemaVersion: 1`）** でアトミック保存（`.tmp` 書き出し → リネーム）されます。
- キャラクターの種族・職業・アイテム・呪文は ID のみ保存し、ロード時にシナリオの最新定義から解決するため、シナリオ修正後も既存セーブを読み込めます。
- 旧形式のテキストセーブ（`### randomGen ###`）も自動でフォールバック読み込み可能です。
