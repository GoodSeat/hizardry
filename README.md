![logo](./res/logo.png)

# hizardry

Haskell 製のクラシック・ダンジョン RPG エンジン（Wizardry ライク）です。  
CUI（端末アスキーアート）・2D GUI（クラシック2Dパース）・**3D GUI（WebGL 滑らか移動・回転）** の3モードに対応し、コンパイル不要で外部シナリオ（平文ディレクトリ / 難読化 `.hizpack` アーカイブ）を読み込んで遊べます。

---

## 主な特徴

- **マルチ UI・マルチ入力**: CUI 端末版・2D GUI 版・WebGL 3D GUI 版を共通の Haskell ゲームコア（`GameAuto Input Event`）で駆動。キー直押し・カーソル選択（矢印＋Enter）・マウスクリックに対応。
- **外部シナリオ対応（コンパイル不要）**: JSON ファイル群で種族・職業・呪文・アイテム・敵・迷宮（有限マップ＋動的フラグ変化＋無限プロシージャル階層）・イベントを宣言的に定義可能。
- **ネタバレ防止のパック配布 (`.hizpack`)**: シナリオ定義と画像・音声・AA 素材を 1 ファイルの軽量難読化アーカイブ（破損・鍵違い検知チェックサム付き）にまとめてそのまま起動可能。※暗号学的な強秘匿ではなく、通常のテキスト閲覧等によるネタバレ防止を目的とした軽量難読化フォーマットです。
- **1-ID 共通の素材配置規約**: `pic: 1332` と 1 か所指定するだけで、CUI では AA（`.txt` / 組み込みAA）、GUI では画像ファイル（`.png` / `.jpg` / `.webp`）へ自動切替。
- **後方互換性のある JSON セーブ**: 種族・職業・アイテム・呪文を ID 参照で保存し、スキーマバージョン管理・疎なフラグ保存・アトミック書き込みに対応。
- **MCP サーバー内蔵 (`hizardry-mcp`)**: AI エージェントによる自動テストプレイ・バランス検証・シナリオ制作支援に対応。

---

## ビルドと起動方法

### 3段パッケージ構成と使い分け

本リポジトリは、修正範囲に応じて不要な層のコンパイルをスキップできるよう、以下のマルチパッケージ構成に分割しています。

| パッケージ | 役割・成果物 | 依存先 |
|---|---|---|
| `.` (`hizardry`) | ゲーム本体コア + `hizardry-exe`（CUI / Web UI Bridge / `--pack` / `--validate`） | なし |
| `packages/hizardry-tests` | ゲーム本体用 Hspec テスト・Doctest（本体パッケージから分離することで `build`⇔`test` 切替時の全再コンパイルを防止） | `hizardry` |
| `packages/hizardry-editor-core` | シナリオ編集・同期・検証コア（`Data.ScenarioEditor`） | `hizardry` |
| `packages/hizardry-mcp` | MCP サーバー `hizardry-mcp`（プレイ系＋シナリオ編集系 全44ツール） | `hizardry`, `hizardry-editor-core` |
| `packages/hizardry-editor` | シナリオエディタ用ブリッジ `hizardry-editor`（GUI連携＋内蔵AIアシスタント） | `hizardry`, `hizardry-editor-core` |

#### 推奨：ラッパースクリプトでの高速ビルド（Windows PowerShell）

[`scripts/build.ps1`](./scripts/build.ps1) は既定で **`--fast`（`-O0`）＋ 並列コンパイル（`-j`）** かつ UTF-8 設定を自動適用するため、開発中の再ビルド時間を大幅に短縮できます。

```powershell
# 1段目: ゲーム本体のみ（MCP・エディタを完全スキップ）
.\scripts\build.ps1 game

# 2段目: ゲーム本体 + MCP（エディタGUI/AI部分をスキップ）
.\scripts\build.ps1 mcp

# エディタのみ（ゲーム本体を再リンクせず高速ビルド）
.\scripts\build.ps1 editor

# Native Haskell Web/WS サーバー（Node.js 不要でゲームGUI＋エディタを一本化起動）
.\scripts\build.ps1 web
stack exec hizardry-web -- --port 8780

# ポータブル Windows デスクトップ配布版 (dist\Hizardry\ + dist\Hizardry-win64.zip) を生成
powershell -ExecutionPolicy Bypass -File .\scripts\package-zip.ps1

# 3段目: すべて（ゲーム + MCP + エディタ + Webサーバー）
.\scripts\build.ps1 all

# リリース向けの最適化ビルド (-O1)
.\scripts\build.ps1 all -Release

# 対象レイヤーのみのテスト実行（-Match で絞り込み、-Doctest で doctest 追加）
.\scripts\build.ps1 game -Test
.\scripts\build.ps1 game -Test -Match "Formula"
.\scripts\build.ps1 mcp -Test
.\scripts\build.ps1 editor -Test
.\scripts\build.ps1 all -Test -Doctest

# エディタのフロントエンド (editor/ -> web/public/editor/) も併せてビルドする場合
.\scripts\build.ps1 editor -Frontend
```

#### `stack` コマンドを直接使う場合

```powershell
# 高速開発ビルド（必要なコンポーネントのみ指定）
chcp 65001 | stack build --fast --ghc-options="-j" hizardry:exe:hizardry-exe
chcp 65001 | stack build --fast --ghc-options="-j" hizardry:exe:hizardry-exe hizardry-mcp:exe:hizardry-mcp
chcp 65001 | stack build --fast --ghc-options="-j"

# 全パッケージのフルビルド / フルテスト（リリース確認用）
chcp 65001 | stack build
chcp 65001 | stack test
```

> **補足**: `PicturesOfEnemies.hs` などの大規模な静的AA定義ファイルには `{-# OPTIONS_GHC -O0 #-}` を付与しており、`-Release`（`-O1`）ビルド時でも不要な最適化時間が発生しないようになっています。

### CUI 版の起動

```powershell
# 既定シナリオ（scenarios/echoes_of_the_endless『忘却の星鐘』）を起動
stack exec -- hizardry-exe

# 任意のシナリオ（平文ディレクトリ または .hizpack）を起動
stack exec -- hizardry-exe -- --scenario scenarios/mini_crypt
stack exec -- hizardry-exe -- --scenario my_scenario.hizpack
```

### 2D / 3D GUI 版・シナリオエディタの起動（ネイティブ Haskell Web サーバー / Windows デスクトップ版）

Node.js 不要で単一の Haskell バイナリ（`hizardry-web`）がゲーム GUI とシナリオエディタの両方を配信します。WebGL 3D 描画（滑らかな移動・回転補間＋階層別フォグ）・クラシック 2D パース・CUI 端末ビューを画面右上の `UI` セレクタからリアルタイムに切り替えられます。

```powershell
stack exec -- hizardry-web --port 8780
# ゲーム画面       : http://127.0.0.1:8780/
# シナリオエディタ : http://127.0.0.1:8780/editor/
```

Windows デスクトップ版（ポータブル ZIP）を生成すると、`dist\Hizardry\Hizardry.exe` をダブルクリックするだけで専用ウィンドウが開きます（Linux / macOS では `hizardry-web` をビルドして任意の Web ブラウザから同じ URL を開いて利用できます）。

オプション：
- `--port 8780`: 待ち受けポート指定（`0` で空きポート自動割当）
- `--scenario scenarios/mini_crypt`: 起動時の既定シナリオ指定
- `--key <secret>`: 独自キーでパック化された `.hizpack` を開く場合
- `--cui` / `--mcp`: 同一バイナリから CUI 版または MCP サーバーを起動

### シナリオ制作・配布用 CLI コマンド

```powershell
# シナリオ定義の整合性チェック（ID参照漏れ等の警告表示）
stack exec -- hizardry-exe -- --validate scenarios/mini_crypt

# ネタバレ防止の難読化 .hizpack アーカイブを生成（JSON・AA・画像・音声を一括梱包）
stack exec -- hizardry-exe -- --pack scenarios/mini_crypt mini_crypt.hizpack

# 任意の独自キーを指定してパック化する場合
stack exec -- hizardry-exe -- --pack scenarios/mini_crypt mini_crypt.hizpack my-custom-key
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
| `1`, `2` | 宝箱（`1` = 閉じた宝箱、`2` = 開いた宝箱／中身）※シナリオの `pictures/1.png`・`1.txt` 等で差し替え可 |
| `0 ～ 999` | 汎用グラフィック・アイテム・NPC 立ち絵 |
| `1001 ～ 1999` | 敵の確定グラフィック |
| `2001 ～ 2999` | 敵の不確定シルエット（例: `2129` = アンデッド, `2131` = 異形/スライム） |

#### 自動解決の優先順位

- **GUI モード（2D / 3D）**:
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
    "castle": { "file": "res/bgm/inCastle.mp3", "loop": true, "fadeMs": 300 }
  },
  "bgmMazeFloors": {
    "1": { "file": "audio/b2f_theme.ogg", "loop": true, "fadeMs": 500 }
  },
  "bgmBattleBoss": {
    "201": { "file": "audio/boss_warden.ogg", "loop": true, "fadeMs": 150 }
  },
  "bgmEvents": {
    "chime": { "file": "res/se/fanfare1.wav", "loop": false, "fadeMs": 0 }
  },
  "se": {
    "walk": "res/se/walk.wav"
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
  "innPlans": [
    { "key": "a", "name": { "en": "The Stables", "jp": "馬小屋" }, "healPerWeek": 0, "costPerWeek": 0, "daysPerTick": 1 }
  ],
  "shopItems": { "1": 10, "2": 5 },
  "initialParty": [],
  "initialTavernMembers": [1, 2, 3],
  "initialCharacters": [ /* JSON キャラクター定義配列 */ ]
}
```

- **Capability Negotiation**: `capabilities.uiModes` に `["cui"]` のみ指定すると、CUI 専用ギミック（AA 合成など）を持つシナリオとして GUI 側でも自動的に CUI ビューへロックされます。
- **`formulas` / `innPlans` / `townNames`**: 上記4式に加え、寺院蘇生確率・祈祷料（`templeResurrectDeadProb`, `templeResurrectAshProb`, `templeFeeDead`, `templeFeeAsh`, `templeFeeStoned`, `templeFeeParalysis`）、先制・隠れる・イニシアチブ・STR 補正（`partySurpriseProb`, `enemySurpriseProb`, `hideSucceedProb`, `initiativeFormula`, `strHitBonus`, `strDamageBonus`）、宿屋プラン（`innPlans`）、街・各施設の表示名（`townNames`: `castle` / `tavern` / `inn` / `tradingPost` / `temple` / `edgeOfTown` / `trainingGrounds`）をすべて任意で上書きできます（省略時は既定値が使われます）。

#### 4.2 `races.json` / `jobs.json`
- **`races.json`**: `id`, `name` (`{ "en": "...", "jp": "..." }`), `baseParam` (`str/iq/pie/vit/agi/luk`), `maxParam`, `resistError`（状態異常耐性マップ）, `vsEffectLabels`
- **`jobs.json`**: `id`, `name`, `shortName`, `alignments` (`["G","N","E"]`), `needParam`, `hpFormula`, `mpFormula`（`mage`/`priest` 各 7 段階の式）, `learningSpells`（レベル別習得呪文ID）, `expTable`, `attackCountFormula`, `hitBonusFormula`, `acBonusFormula`, `inspectTrapFormula`, `disarmTrapFormula`, `identifyItemFormula`, `battleCommands`

#### 4.3 `spells.json` / `items.json`
- **`spells.json`**: `id`, `name`, `kind` (`"M"` or `"P"`), `lv` (`1..7`), `target` (`"OpponentSingle"`, `"OpponentGroup"`, `"OpponentAll"`, `"AllyOwn"`, `"AllySingle"`, `"AllyGroup"`, `"AllyAll"`, `"Party"`), `effect`（`kind`: `"Damage"`, `"Cure"`, `"Resurrection"`, `"ChangeParam"`, `"AddStatusError"`, `"AddLight"`, `"CheckLocation"`, `"MoveLocation"`, `"IdentifyTrap"`, `"Event"`）, `enableIn` (`["InCamp","InCastle","InBattle"]`), `attrLabels`, `information`
- **`items.json`**: `id`, `name`, `nameUndetermined`, `itemType` (`"Equip"` / `"Misc"`), `equip`（`part`: `"Weapon"`, `"Armor"`, `"Shield"`, `"Helm"`, `"Gauntlet"`, `"Accessory"` 等）, `enableToEquip`, `enableToUse`, `attributes`（`"Cursed"`, `"CantDrop"` 等）, `valueInShop`, `itemLv`, `usingEffect` / `spEffect`（`kind`: `"EqSpell"` / `"Happens"`）, `description`, `picture` (`PictureID` または `PictureInf`)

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
    { "x": 1, "y": 2, "prob": 75, "enemies": [1, 2] }
  ],
  "rooms": [
    { "x": 1, "y": 2, "w": 2, "h": 2 }
  ]
}
```
- **ASCII マップ記号**: `--` / `|` = 壁、`++` / `=` = 扉、`ss` / `S` = 隠し扉、`^^`/`vv`/`<`/`>` = 一方通行、`~` = 上り階段、` _` = 下り階段、`##` = ダークゾーン、`[]` = 石（ワープ死）
- **`flagPatches`**: イベントフラグ `evf.<flagIndex> >= minValue` を満たす間、指定座標の壁や扉・地形 (`setFaces` / `setNotices`) を動的に書き換えます。
- **玄室（`roomBattles` / `rooms`）設計ルール**:
  - 宝箱は **玄室戦闘（`roomBattles`）からのみドロップ**します（通路エンカウントでは出ません）。
  - `roomBattles` の `(x, y)` は **必ず扉・隠し扉・一方通行（`flagPatches` 含む）をくぐった直後の内側マス**に配置してください（扉に隣接しない座標は発動せず、`--validate` / `validate_scenario` で警告されます）。
  - 複数扉を持つ玄室では、すべての入口内側マスを `roomBattles` に登録し、部屋全体を `"rooms"`（矩形 `{"x","y","w","h"}` または座標配列 `[[x,y], ...]`）にまとめることで別扉からの二重戦闘を防げます。
  - 扉は「壁で囲まれた玄室の入口」「施錠／ショートカット扉」「一方通行トラップ」など明確な役割を持たせ、通路途中の意味のない仕切り扉は避けてください。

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
`events`（イベント定義配列）、`eventMap`（座標トリガー）、`eventMapDir`（座標＋向きトリガー）、`eventInspect`（調べるコマンドトリガー）、および任意の `castleReturnEventId`（パーティ編成中に城へ帰還した際に自動判定されるイベントID。クリアアイテム所持時のエンディング演出などに利用可能）で構成します。

- 主なイベント `kind`: `Message`, `MessageTime`, `FlashMessage`, `Select`, `Ask`, `Switch`, `Events`, `ChangeEventFlag`, `GetItem`, `LostItem`, `GetGold`, `LostGold`, `ChangeHP`, `GiveTitle`, `RemoveTitle`, `StartBattle`, `DismissEnemies`, `ReturnCastle`, `MoveTo`, `StairsToUpper`, `StairsToLower`, `PlaySoundEffect`, `PlayBGM`, `AsSpell`, `Reference`, `End`, `Escape`
  - **注意**: 座標移動せずそのマスで探索へ戻るキャンセル分岐は `End`（同じマスイベントを再実行）ではなく **`Escape`** を使います。
- 主な条件 `when`: `"Otherwise"`, `PartyHasItem`, `PartyHasTitle`, `FormulaCheckParty`, `FormulaCheckLeader`, `And`, `Or`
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
    "castle": { "image": "res/pictures/101.jpg" },
    "tavern": { "image": "res/pictures/102.jpg" }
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

#### 4.8 モンスター画像のローカル一括インポート（フリー素材対応）

本リポジトリには、再配布防止のため第三者フリー素材（モンスター画像本体）は同梱していません。
とり夫氏（pixiv ID: `5887541`）が配布されているフリー素材パックを各自ダウンロードして `res_org/` へ展開した場合、付属の変換スクリプトで全 608 種の `PictureID` へ自動対応付け・黒背景の透過 PNG 化を行い、ローカルの `res/pictures/` へ配置できます：

```powershell
powershell -ExecutionPolicy Bypass -File tools/import-torio-pictures.ps1
```

- 変換処理は純粋なプログラム処理（外周黒背景からのフラッドフィル＋境界アンチエイリアス透過・自動トリミング・最大 512px リサイズ）のみで行い、生成 AI は使用しません。
- 既定では既存の PNG をスキップします（全上書きする場合は `-Overwrite` を指定）。
- インポートされた画像は `.gitignore` により Git 管理対象外となります。ゲーム作品へ組み込んで公開する場合は、必ず配布元の最新利用規約をご確認のうえ適切なクレジット表記を行ってください。

---

### 5. セーブデータと互換性

- セーブデータは `savedata/` 配下に **JSON 形式（`schemaVersion: 1`）** でアトミック保存（`.tmp` 書き出し → リネーム）されます。
- キャラクターの種族・職業・アイテム・呪文は ID のみ保存し、ロード時にシナリオの最新定義から解決するため、シナリオ修正後も既存セーブを読み込めます。

---

### 6. 呪文入力の読み替え機能（`spell_aliases/`）

ゲーム内の正式な呪文名称（表示名・呪文書・戦闘ログ）はシナリオ側の定義を維持したまま、**プレイヤーがキー入力するときだけ好みの別名（短縮名・かな入力・慣れ親しんだ名称など）で唱えられる**ようにする任意の読み替え機能です。

#### ディレクトリ構成と優先順位

プロジェクト直下の専用フォルダ `spell_aliases/` に UTF-8 テキストファイル（拡張子 `.txt`）を置くと、シナリオ読み込み時に自動で読み込まれます（フォルダ・ファイルが存在しない場合は無効）。

```text
spell_aliases/
├── default.txt                    # 全シナリオ共通（グローバル）
├── echoes_of_the_endless/         # シナリオフォルダ名（または .hizpack の拡張子抜き名）別
│   └── aliases.txt
└── MiniCrypt/                     # scenario.json の "id" 名でも指定可能
    └── aliases.txt
```

- **優先順位**: `spell_aliases/` 直下の `*.txt`（ファイル名昇順） → `spell_aliases/<シナリオID>/*.txt` → `spell_aliases/<シナリオフォルダ名>/*.txt`（後から読み込んだ定義が優先されます）。
- `spell_aliases/` 配下は `.gitignore` 対象のため、個人用の読み替え表がリポジトリに誤コミットされることはありません。
- シナリオ読み込み（起動・シナリオ切替・MCP `start_game`）のたびにディスクから再読込されます。

#### ファイル書式（`正式呪文名 = 別名1, 別名2, ...`）

1 行につき 1 呪文を記述します（UTF-8・BOM/CRLF 対応、空行および `#` / `//` で始まる行はコメントとして無視）。

```text
# 書式: <ゲーム内の正式呪文名> = <入力別名1>, <入力別名2>, ...
# 右辺が空の行はそのまま無視されるため、シナリオ別の雛形ファイルも用意できます
heal = h, ヒール, かいふく
fire = f, ファイア
identify_trap = trap, わな
sleep =
```

- **カンマ区切り**: 半角 `,`・全角 `、` / `，` いずれでも複数別名を列挙できます。
- **表記ゆれ吸収**: 入力時は大文字・小文字を区別せず、前後空白の除去・カタカナ→ひらがな・ローマ字→ひらがな変換も適用されます。
- **適用範囲**: 戦闘・キャンプ・宝箱のすべての呪文入力（`DirectKey` および `CursorMenu` の英字直打ち遷移を含む）に適用され、画面表示やセーブデータは常にシナリオ側の正式名称のまま保持されます。
- **未定義の正式名**: グローバル表に他シナリオ用の呪文が混ざっていてもエラーにならず安全に無視されます。

---

### 7. AI-NPC 会話機能の設定（お好みの AI プロバイダ対応・任意）

`events.json` で `"kind": "AiTalk"` が設定された NPC に対して、お好みの LLM（Google Gemini・OpenAI・Anthropic Claude・OpenRouter・ローカル Ollama / LM Studio 等）に自由なロールプレイ応答を任せられます。

- **AI 未設定・オフラインでも完走可能**: API キー未設定や通信失敗時は自動的に従来のキーワード会話（`fallback`）へ切り替わります。
- **状態変化はエンジン側で安全管理**: アイテム授受・フラグ変更・戦闘開始などはシナリオ定義のホワイトリスト Action のみ実行され、アイテム捏造や詰みは起きません。
- **決定論的リプレイ維持**: AI 応答は `AiReply` として入力ログに記録されるため、Resume / リプレイ再生時は再通信なしで完全再現されます。

#### 基本セットアップ（共通手順）

1. `ai_configs/` フォルダから利用したい AI プロバイダの雛形をプロジェクト直下の **`ai_config.json`** へコピーします（`ai_config.json` は `.gitignore` 対象のため、キーが誤コミットされることはありません）。
2. API キーを **環境変数**（推奨）または `ai_config.json` の `"apiKey"` 欄に設定します。
   - **注意**: `"apiKeyEnv"` は **環境変数名**（例：`"GEMINI_API_KEY"`）を書く項目です。キー文字列そのものをファイルへ直接書く場合は **`"apiKey"`** に記入してください。
3. 疎通テストを実行して応答が返ることを確認します（`hizardry-exe` 単体で HTTPS 通信まで完結します）：
   ```powershell
   stack exec hizardry-exe -- --test-ai "星鐘について教えて"
   ```
4. モデル名の世代交代などで **HTTP 404（モデル利用不可）** が出た場合は、以下のコマンドで現在のキーで使えるモデル一覧を確認し、`ai_config.json` の `"model"` を書き換えてください：
   ```powershell
   stack exec hizardry-exe -- --list-models
   ```

#### 主要 AI プロバイダ別の設定ファイルと手順

| プロバイダ | 雛形ファイル | 認証方式 / 備考 |
|---|---|---|
| **Google Gemini（AI Studio）** | [`ai_configs/gemini.example.json`](./ai_configs/gemini.example.json) | [Google AI Studio](https://aistudio.google.com/apikey) で API キー発行（無料枠あり・Google AI Pro は月 \$10 クレジット特典あり）。従来 `AIza...`・新形式 `AQ....` の両方に自動対応（`x-goog-api-key` + ネイティブ API 自動選択）。環境変数 `GEMINI_API_KEY` または `"apiKey"` に設定。 |
| **OpenAI** | [`ai_configs/openai.example.json`](./ai_configs/openai.example.json) | [OpenAI Platform](https://platform.openai.com/api-keys) でキー発行。環境変数 `OPENAI_API_KEY` または `"apiKey"` に設定。 |
| **Anthropic Claude** | [`ai_configs/claude.example.json`](./ai_configs/claude.example.json) | [Anthropic Console](https://console.anthropic.com/) でキー発行。エンジン内蔵クライアントがネイティブ `/v1/messages`（`x-api-key`）へ自動ルーティングします。環境変数 `ANTHROPIC_API_KEY` または `"apiKey"` に設定。 |
| **OpenRouter** | [`ai_configs/openrouter.example.json`](./ai_configs/openrouter.example.json) | [OpenRouter](https://openrouter.ai/keys) でキー発行。1つのキーで Gemini / GPT / Claude / Llama など多数モデルを `"model"` 変更だけで切替可能。環境変数 `OPENROUTER_API_KEY` または `"apiKey"` に設定。 |
| **Ollama（ローカル・無料）** | [`ai_configs/ollama.example.json`](./ai_configs/ollama.example.json) | [Ollama](https://ollama.com/) を起動し `ollama pull gemma3:12b` 等でモデル取得後、そのまま利用可能（API キー不要・オフライン動作・`apiKeyEnv: ""`）。 |
| **LM Studio（ローカル・無料）** | [`ai_configs/lmstudio.example.json`](./ai_configs/lmstudio.example.json) | [LM Studio](https://lmstudio.ai/) でモデルをロードし Local Server（既定ポート `1234`）を起動。`--list-models` でロード中モデル名を確認して `"model"` に設定（API キー不要）。 |

#### AI-NPC を一時的に無効化したい場合
`ai_config.json` で `"enabled": false` にするか、`ai_config.json` をリネーム／削除（かつ環境変数を未設定）にすれば、すべての NPC が従来のキーワード会話で動作します。

---

## MCP サーバー仕様（`hizardry-mcp`）

`hizardry-mcp` は、Model Context Protocol（stdio / JSON-RPC 2.0）に対応したヘッドレス実行サーバーです。  
Claude Desktop・Cursor・Windsurf・VS Code Copilot・Antigravity など、**お好みの MCP 対応 AI クライアント**からゲームを直接起動・操作・状態検査・バランス検証できます。

### 1. MCP クライアントへの登録例

リポジトリ同梱のランチャー [`tools/run-mcp.js`](./tools/run-mcp.js) を指定します（配布用 `bin/hizardry-mcp.exe`・`.stack-work/` の自動探索、および Windows のロック回避用シャドウコピー起動に対応）。

```json
{
  "mcpServers": {
    "hizardry": {
      "command": "node",
      "args": ["<hizardryの絶対パス>/tools/run-mcp.js"]
    }
  }
}
```

- **ホットリロード & 動的切替対応**: `--scenario` を起動引数に固定する必要はありません。`start_game` の `scenarioPath` 引数でいつでもシナリオを切り替えられ、呼び出しのたびにディスクから最新 JSON を再読込するため、**JSON 編集後に MCP サーバーを再起動せず即テストプレイ**できます。
- 起動引数オプション（任意）: `--scenario <path>`（既定シナリオ指定）、`--key <secret>`（独自鍵）、`--no-live`（Live Viewer ログ無効化）。

### 2. AI のテストプレイを観戦する（Live Viewer）

```powershell
node tools/live-viewer.js
# ブラウザで http://127.0.0.1:8765/ を開く
```

MCP 経由で AI が操作している画面・入力ログ・戦闘メッセージ（`logWaitMode` で調整可）をリアルタイムにブラウザ上で眺められます。
- **過去セッション履歴 & 保護**: セッション開始ごとに直前の履歴が `.hizardry-live/sessions/` へ自動アーカイブ（未保護の直近50件を保持）され、プルダウンから過去セッションをいつでも見返せます。重要なセッションは **「☆ 保護」**（および任意ラベル付け）で自動削除・一括削除の対象外にできます。
- **検索・フィルタ**: 画面テキスト・メッセージ・入力・場所でのキーワード検索と、`戦闘` / `迷宮` / `会話/イベント` / `街` / `入力のみ` のクイックフィルタで目的の場面へ即ジャンプできます。

### 3. 提供ツール・リソース・プロンプト一覧（全 27 ツール ＋ MCP リソース 4 種 ＋ MCP プロンプト 3 種）

MCP `initialize` 時の `instructions`、**MCP リソース（`resources/list` / `resources/read`）**、および **MCP プロンプト（`prompts/list` / `prompts/get`）** を内蔵配信しているため、リポジトリ外から接続した AI クライアントでも仕様・実例・作業手順を直接参照できます（ツール `get_authoring_guide` でも同一内容を取得可能）。また、全ツールに MCP `annotations`（`readOnlyHint` / `destructiveHint` 等）を付与しています。

- **MCP リソース（4種）**:
  - `hizardry://docs/dungeon-design` — 玄室・扉・トレハン設計ガイド & ASCII 座標対応式
  - `hizardry://docs/scenario-spec` — 外部シナリオ JSON 仕様・数式変数（`luk` 等）・Enum 一覧
  - `hizardry://docs/events-and-traps` — `events.json` 全イベント/条件 DSL 仕様 & エンジン標準の宝箱の罠一覧
  - `hizardry://examples/mini-crypt` — テスト検証済み `scenarios/mini_crypt/` の実 JSON 一式（動的読込）
- **MCP プロンプト（3種）**:
  - `create_scenario` — 新規外部シナリオの設計〜検証〜試遊ワークフロー
  - `design_maze_floor` — 有限フロアの玄室・扉・到達性設計ワークフロー
  - `playtest_scenario` — バリデーション・実機試遊・バランス確認ワークフロー

| カテゴリ | ツール名 | 役割 |
|---|---|---|
| **シナリオ制作・管理** | `get_authoring_guide` | 内蔵のシナリオ JSON 仕様・迷宮/玄室・イベント/罠ガイド・`mini_crypt` 実例を取得（MCP リソースと同内容） |
| | `list_scenarios` | 利用可能なシナリオ一覧（`scenarios/` 配下のディレクトリ・`.hizpack`）を取得 |
| | `validate_scenario` | 指定シナリオをディスクから読み込み、構文エラー・ID/式参照漏れ・ASCII寸法不正・BFS到達不能（階段/イベント/玄室）・未到達玄室および各階層の扉・玄室サマリを即時検証 |
| | `pack_scenario` | 平文シナリオディレクトリ（JSON・AA・画像・テクスチャ・音声）を難読化 `.hizpack` へ一括梱包 |
| **セッション・入力** | `start_game` | ゲームをメモリ上で開始／再開（`scenarioPath`, `key` 指定で**ホットリロード・動的切替**、`seed`, `language`, `debugMode`, `autoSkipWait`, `logWaitMode`, `loadFile` 指定可） |
| | `send_input` | 1キーまたはテキスト入力を送信（`ESC`, `ENTER`, `SPACE`, `CLOCK` 特殊名対応） |
| | `send_inputs` | 入力列を一括送信して最終画面と中間イベント要約を取得 |
| | `advance_clock` | 時間経過 (`Clock`) を明示的に進める |
| **状態・迷宮・DB 検査** | `get_screen` | 現在のゲーム画面（プレーン UTF-8 テキスト）と構造化 `Event`・`menuOptions` を取得 |
| | `get_state` | パーティ能力・所持品・呪文・戦闘中の敵・フラグ・商店在庫・図鑑など全 `World` 状態を JSON 取得 |
| | `get_maze_info` | 指定階層 `z` の ASCII マップ・サイズ（有限 / `"infinite"`）・イベント座標・エンカウント帯・玄室戦闘・玄室グループ（`rooms`）・踏破済み玄室（`roomBattled`）を取得 |
| | `inspect_database` | シナリオ定義（`summary`, `formulas`, `enemies`, `items`, `spells`, `events`, `traps`, `jobs`, `races`）を照会 |
| **スナップショット・再現** | `save_snapshot` / `load_snapshot` / `list_snapshots` | 乱数状態とオートマトン継続を含めてメモリ上に瞬間保存・ロールバック（A/B テストに最適） |
| | `save_to_file` / `load_from_file` | 標準 JSON セーブファイルの書き出し／読み込み |
| | `get_input_log` / `replay_inputs` | 入力履歴の取得と、同一シードでの決定論的リプレイ（バグ再現・回帰テスト） |
| **デバッグ・バランス調整** | `teleport` | 城下町・街はずれ・迷宮の任意座標 `(x, y, z, direction)` へ即ワープ |
| | `start_battle` | 任意の `enemyId` との戦闘を強制発生（ボス戦・レアドロップ率検証に最適） |
| | `update_character` | キャラの LV / HP / MP / 能力値 / 経験値 / 所持金 / 状態異常を直接変更（想定レベルでの模擬戦用） |
| | `give_item` / `remove_item` | アイテムの付与／削除（想定装備でのテスト・イベントアイテム検証用） |
| | `set_event_flag` | イベントフラグを直接書き換え（扉開放・会話分岐の検証用） |
| | `set_option` / `set_random_seed` | 言語・ミニマップ・戦闘ウェイト等のオプション変更や乱数シード差し替え |

---

## お好みの AI を使ったシナリオ作成手順（Wizツクール・ワークフロー）

コンパイル不要で、AI と会話しながらオリジナルシナリオの設計・実装・テストプレイ・`.hizpack` 配布まで完結できます。

### Step 1: テンプレートをコピーして自分のシナリオフォルダを作る

最小構成のサンプル [`scenarios/mini_crypt/`](./scenarios/mini_crypt/) を複製するのが最も手軽です（フル機能の見本は [`scenarios/echoes_of_the_endless/`](./scenarios/echoes_of_the_endless/) を参照）。

```powershell
Copy-Item -Recurse scenarios\mini_crypt scenarios\my_dungeon
```

### Step 2: AI に相談しながら JSON を作成・編集する

お好みの AI エディタ／チャットでプロジェクトを開き、本 `README.md` の仕様を参照させながら以下のように依頼します：

> 「`README.md` の外部シナリオ仕様に従って、`scenarios/my_dungeon/` をベースに全3階層のオリジナル迷宮を作って。B1Fは謎解きで扉が開く仕掛け、B3Fは無限に広がる霧の迷宮にして、各階層にレアドロップ敵と複数グループのボスを配置して。」

### Step 3: バリデータで参照漏れをチェックする

MCP ツール `validate_scenario(path: "scenarios/my_dungeon")`（または CLI コマンド）で整合性を確認します。

```powershell
stack exec hizardry-exe -- --validate scenarios/my_dungeon
```

存在しない敵 ID・イベント ID・アイテム ID・呪文 ID の参照があると即座に警告が出ます。`Validation OK (0 warnings).` になるまで AI に修正させます。

### Step 4: MCP サーバー ＋ Live Viewer で AI に自動テストプレイさせる

1. MCP サーバーを接続しておきます（必要に応じ `node tools/live-viewer.js` も起動）。
2. AI にテストプレイとバランス調整を依頼します（JSON を直したら `start_game(scenarioPath: "scenarios/my_dungeon")` で即ホットリロードされます）：
   - 「`get_maze_info` で B1F〜B3F の繋がりと隠し扉・イベント配置に詰みがないか確認して」
   - 「`update_character` と `give_item` で想定レベル 8・想定装備のパーティを作り、`start_battle` で B2F ボスと 5 回戦って難易度を検証して」
   - 「`set_event_flag` と `teleport` でフラグ解放前後で壁が扉に変わるか確認して」

### Step 5: 画像・迷宮テクスチャ・BGM を規約フォルダに置く（任意）

設定ファイルにパスを二重管理しなくても、ファイルを所定のフォルダに置くだけで 2D / 3D GUI に自動反映されます：

- **敵・NPC・アイテム画像**: `scenarios/my_dungeon/pictures/<PictureID>.png`（CUI 独自 AA は `<PictureID>.txt`）
- **迷宮テクスチャ**: `scenarios/my_dungeon/textures/<テーマ名>/(wall|floor|ceiling|door|secret_door|stairs_up|stairs_down).png`
- **BGM / SE**: `scenarios/my_dungeon/audio/<曲ID>.ogg`（階層別・ボス別変更は `audio.json` に追記）

`stack exec -- hizardry-web --port 8780` を起動して `http://127.0.0.1:8780/` の「シナリオ切替」から `my_dungeon` を選び、3D GUI / 2D GUI / CUI のすべてで動作を確認できます。

### Step 6: ネタバレ防止の `.hizpack` にパック化して配布する

MCP ツール `pack_scenario(sourceDir: "scenarios/my_dungeon", outputPath: "scenarios/my_dungeon.hizpack")`、または以下の CLI コマンドで書き出します：

```powershell
stack exec hizardry-exe -- --pack scenarios/my_dungeon my_dungeon.hizpack
```

JSON・AA・画像・迷宮テクスチャ・音声がすべて 1 ファイルの軽量難読化アーカイブ（破損・鍵違い検知チェックサム付き）にまとまります。配布先のプレイヤーは `scenarios/` に `my_dungeon.hizpack` を置くだけで、通常のテキスト閲覧によるネタバレを避けつつそのまま遊べます（暗号学的な強秘匿ではなく、カジュアルなネタバレ防止を目的としています）。

