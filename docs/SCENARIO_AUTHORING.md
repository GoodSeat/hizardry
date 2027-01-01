# Hizardry シナリオ作成者向けガイド

コンパイル不要でオリジナル迷宮・データベース・イベント・画像・BGM を作成し、`.hizpack` として配布するためのガイドです。  
（AI エージェントと MCP 連携で制作・自動テストプレイしたい方は [MCP ＆ AI 連携ガイド](./MCP_GUIDE.md) もあわせてご覧ください。）

---

## 1. GUI エディタ（Hizardry Studio）の使い方

### 起動方法
- **Windows ポータブル版**: **`Hizardry-Editor.exe`** をダブルクリックして起動します。
- **開発環境 / Linux / macOS**: `stack exec -- hizardry-web --port 8780` を起動し、ブラウザで `http://127.0.0.1:8780/editor/` を開く。

### 主な機能
- **シナリオの作成・複製**: 上部バーの **`+ 新規シナリオ`** または **`⎘ 複製`** から、既存シナリオ（迷宮・DB・イベント・素材すべて）を丸ごと複製して新しいシナリオを始められます。
- **迷宮エディタ**: 2D グリッドでの壁・扉・隠し扉・一方通行・階段・ダークゾーン・玄室の直接描画、原点（マイナス座標可）・サイズ変更、右上の **2D / 3D / CUI 一人称リアルタイムプレビュー**（灯り 3 段階切替対応）、任意マスからの **「🎮 このマスから即テストプレイ」**。
- **データベースエディタ**: 敵モンスター・アイテム/装備・呪文・職業・種族をフォーム編集（左一覧の検索＋カテゴリ別フィルター付き、数式エディタでは最小/最大/平均と 🎲 試し振り・変数リファレンス付き、敵や素材の画像＋CUI AA プレビュー対応）。
- **イベント・NPC エディタ**: 全 `GameEvent` ノードと再帰条件（`And` / `Or` 等）および `AiTalk` プロファイルの GUI 編集・座標配置フック管理。
- **シナリオ基本設定 (`scenario.json`)**: 施設名称（`townNames`）、**城・各施設・宝箱の絵 ID（`pictures`）**、全 16 種の計算式、宿屋プラン（`innPlans`）、初期パーティ・初期キャラクター・初期商店在庫を GUI で完結編集。
- **素材管理 & Manifest 編集**: 画像/AA 一覧（ID 範囲フィルタ・ページネーション付き）、**画像一括インポート（黒背景透過 PNG ＋ 75×40 CUI 用 AA 自動生成）**、画像/テクスチャ/音声の削除、`assets.json` / `audio.json` の GUI 編集。
- **内蔵 AI アシスタント & Live 同期**: `ai_config.json` を使ってエディタ上から AI に修正依頼でき、外部 MCP からの編集も自動リロードされます（全編集に履歴・ロールバック付き）。
- **`.hizpack` 出力**: 上部バーの **`.hizpack 出力`** ボタンでそのまま配布用パックを書き出せます。

---

## 2. 外部シナリオのディレクトリ構成

サンプルとして軽量な [`scenarios/mini_crypt/`](../scenarios/mini_crypt/) と、フルスケール公式シナリオ [`scenarios/echoes_of_the_endless/`](../scenarios/echoes_of_the_endless/)（全 7 階層・50×30 マップ・B6F 無限階層・115 種の敵・10 名の NPC）を同梱しています。

```text
scenarios/<シナリオ名>/
├── scenario.json          # [必須] メタ情報・対応UI/入力・絵ID・施設名・初期パーティ・商店・計算式
├── races.json             # [必須] 種族定義
├── jobs.json              # [必須] 職業・成長式・習得呪文定義
├── spells.json            # [必須] 呪文定義
├── items.json             # [必須] アイテム・装備・使用効果定義
├── enemies.json           # [必須] 敵・行動パターン・複数グループ・ドロップ定義
├── events.json            # [任意] 迷宮イベント・NPC会話・戦闘・フラグ操作
├── mazes/                 # [必須] 階層ごとの迷宮定義（ファイル名任意、拡張子 .json）
│   ├── b1f.json           #   有限 ASCII マップ + flagPatches + エンカウント帯 + 玄室
│   └── b2f.json           #   無限プロシージャル階層 (infinite: true)
├── assets.json            # [任意] 迷宮テーマ（フォグ色・明示テクスチャ）・背景の上書き
├── audio.json             # [任意] 階層別・ボス別・イベント別 BGM / SE の上書き
├── pictures/              # [任意] PictureID 規約による独自画像・独自 AA
│   ├── 1332.png           #   GUI用画像 (.png / .webp / .jpg / .jpeg)
│   └── 3001.txt           #   CUI用AA   (.txt / UTF-8)
├── textures/              # [任意] 2D/3D迷宮用テクスチャ（テーマ名フォルダに置くだけ）
│   └── <テーマ名>/         #   wall / floor / ceiling / door / secret_door / stairs_up / stairs_down
└── audio/                 # [任意] イベント用などの独自音源 (.ogg / .mp3 / .wav)
```

---

## 3. 画像・AA の共通 ID 規約（二重管理不要）

敵・アイテム・イベント・街背景・宝箱のすべてを **共通の数値 `PictureID`** で統一管理します。

| ID 範囲 | 用途 |
|---|---|
| `1`, `2` | 宝箱の既定 ID（`1` = 閉じた宝箱、`2` = 開いた宝箱） |
| `51` | イベント用フレームの既定 ID |
| `101 ～ 108` | 街・拠点背景の既定 ID（`101` 城 / `102` 酒場 / `103` 宿屋 / `104` 商店 / `105` 寺院 / `106` 町外れ / `107` 訓練場 / `108` 全滅） |
| その他の任意の数値 ID | **敵・不確定シルエット・アイテム・イベント等を自由に割り当て可能**（エンジン側の番帯固定なし） |

### 自動解決の優先順位
- **GUI（2D / 3D）**: `scenarios/<name>/pictures/<id>.(png|webp|jpg|jpeg)` → `res/pictures/<id>.(png|webp|jpg|jpeg)` → CUI AA へフォールバック
- **CUI**: `scenarios/<name>/pictures/<id>.txt` → `res/pictures/<id>.txt`（外部リソースファイル、ソースコードへのハードコードなし）

> - 街背景や宝箱の ID 自体を変更したい場合は、`scenario.json` の `"pictures"` セクション（またはエディタのシナリオ基本設定）で任意の ID を指定できます。
> - `.hizpack` 出力時は、シナリオ内で参照されている画像・AA・迷宮テクスチャ・BGM・SE を静的解析して自動収集し、シナリオフォルダに無い素材は共通リソース（`res/`）から自動補完して**単体完結型の `.hizpack`** を生成します（未使用ファイルも含めるオプションも利用可能）。
> - 画像ファイルだけを用意して **素材管理 →「📦 一括インポート (PNG+AA自動生成)」** を使えば、透過 PNG と CUI 用 `.txt` AA をリアルタイムプレビュー付きで同時生成できます。

---

## 4. BGM・SE・迷宮テクスチャの配置規約

### BGM / SE（`audio.json` ＆ `audio/`）
既定から変えたい曲だけ `audio.json` に記述します（未指定はエンジン標準 RTP `res/bgm/`・`res/se/` にフォールバック）。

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

イベント内の `PlayBGM` / `PlaySoundEffect` の論理 ID が `audio.json` に無い場合も、`scenarios/<name>/audio/<id>.(ogg|mp3|wav)` → `res/<id>.(ogg|mp3|wav)` を自動探索します。

### 迷宮テクスチャ（`textures/` ＆ `assets.json`）
`mazes/*.json` に `"theme": "<テーマ名>"` を指定し、正方形テクスチャ画像を置くだけで **2D / 3D の両方に反映**されます。

- **スロット名**: `wall` / `floor` / `ceiling` / `door` / `secret_door` / `stairs_up` / `stairs_down`（`.png` / `.webp` / `.jpg` / `.jpeg`）
- **優先順位**: `assets.json` の明示指定 → `scenarios/<name>/textures/<テーマ名>/` → `scenarios/<name>/textures/default/` → `res/textures/<テーマ名>/` → `res/textures/default/` → 内蔵手描き風プロシージャル描画

フォグ色や明示パスを指定する場合のみ `assets.json` に記述します：

```json
{
  "backgrounds": {},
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

## 5. 各 JSON ファイルの主要仕様

### 5.1 `scenario.json`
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
  "townNames": {
    "castle": { "en": "Castle", "jp": "城下町" }
  },
  "pictures": {
    "castle": 101,
    "tavern": 102,
    "inn": 103,
    "tradingPost": 104,
    "temple": 105,
    "edgeOfTown": 106,
    "trainingGrounds": 107,
    "annihilation": 108,
    "treasureChestClosed": 1,
    "treasureChestOpened": 2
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
  "initialCharacters": []
}
```

- **Capability Negotiation**: `capabilities.uiModes` に `["cui"]` のみ指定すると、CUI 専用ギミックを持つシナリオとして GUI 側でも CUI ビューへ自動ロックされます。
- **上書き可能な計算式（全 16 種）**: 罠調査・罠解除・逃走・性格変化のほか、寺院蘇生率（`templeResurrectDeadProb`, `templeResurrectAshProb`）、寺院治療費（`templeFeeDead`, `templeFeeAsh`, `templeFeeStoned`, `templeFeeParalysis`）、先制率（`partySurpriseProb`, `enemySurpriseProb`）、隠れる（`hideSucceedProb`）、行動順（`initiativeFormula`）、STR 命中/ダメージ補正（`strHitBonus`, `strDamageBonus`）を任意で上書きできます。

### 5.2 `races.json` / `jobs.json` / `spells.json` / `items.json` / `enemies.json`
- **`races.json`**: `id`, `name` (`{ "en", "jp" }`), `baseParam` (`str/iq/pie/vit/agi/luk`), `maxParam`, `resistError`, `vsEffectLabels`
- **`jobs.json`**: `id`, `name`, `shortName`, `alignments` (`["G","N","E"]`), `needParam`, `hpFormula`, `mpFormula`, `learningSpells`, `expTable`, `attackCountFormula`, `hitBonusFormula`, `acBonusFormula`, `inspectTrapFormula`, `disarmTrapFormula`, `identifyItemFormula`, `battleCommands`
- **`spells.json`**: `id`, `name`, `kind` (`"M"` / `"P"`), `lv` (`1..7`), `target`, `effect` (`Damage`, `Cure`, `Resurrection`, `ChangeParam`, `AddStatusError`, `AddLight`, `CheckLocation`, `MoveLocation`, `IdentifyTrap`, `Event`), `enableIn` (`["InCamp","InCastle","InBattle"]`), `attrLabels`, `information`
- **`items.json`**: `id`, `name`, `nameUndetermined`, `itemType`, `equip`, `enableToEquip`, `enableToUse`, `attributes` (`"Cursed"`, `"CantDrop"` 等), `valueInShop`, `itemLv`, `usingEffect` / `spEffect`, `description`, `picture`
- **`enemies.json`**: `id`, `name`, `nameUndetermined`, `pic`, `picUndetermined`, `lv`, `hpFormula`, `ac`, `exp`, `numOfOccurrences`, `actions` (`Fight`, `Spelling`, `Breath`, `CallBackup`), `withBackProb`, `backEnemyID`, `dropGold`, `dropItem`, `attrLabels`, `friendlyProb`, `enableRun`, `healPerTurn`

### 5.3 `mazes/*.json`（有限マップ・動的フラグパッチ・無限階層）

**有限マップ**:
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

- **ASCII 記号**: `--`/`|` = 壁、`++`/`=` = 扉、`ss`/`S` = 隠し扉、`^^`/`vv`/`<`/`>` = 一方通行、`~` = 上り階段、`_` = 下り階段、`##` = ダークゾーン、`[]` = 石（ワープ死）。
- **玄室（`roomBattles` / `rooms`）設計ルール**:
  - 宝箱は **玄室戦闘（`roomBattles`）からのみドロップ**します。
  - `roomBattles` の座標は **必ず扉・隠し扉・一方通行をくぐった直後の内側マス**に配置してください（扉に隣接しない座標は発動せずバリデータで警告されます）。
  - 複数扉のある玄室では、すべての入口内側マスを `roomBattles` に登録し、部屋全体を `rooms` でグルーピングすると他扉からの二重戦闘を防げます。
- **無限プロシージャル階層 (`infinite: true`)**: `periodic_pillars`（柱に Notice を配置）および `periodic_solid_pillars`（石柱 `Stone`＋除外座標＋ランドマーク階段）に対応。

### 5.4 `events.json`
`events`（本体配列）、`eventMap`（進入トリガー）、`eventMapDir`（座標＋向きトリガー）、`eventInspect`（調べるトリガー）、および任意の `castleReturnEventId`（帰還時自動判定イベント）で構成します。

- 主な `kind`: `Message`, `MessageTime`, `FlashMessage`, `Select`, `Ask`, `AiTalk`, `Switch`, `Events`, `ChangeEventFlag`, `GetItem`, `LostItem`, `GetGold`, `LostGold`, `ChangeHP`, `GiveTitle`, `RemoveTitle`, `StartBattle`, `DismissEnemies`, `ReturnCastle`, `MoveTo`, `StairsToUpper`, `StairsToLower`, `PlaySoundEffect`, `PlayBGM`, `AsSpell`, `Reference`, `End`, `Escape`
  - **注意**: 座標移動せずそのマスで探索へ戻るキャンセル分岐は `End`（再実行）ではなく **`Escape`** を使います。
- 主な条件 `when`: `"Otherwise"`, `PartyHasItem`, `PartyHasTitle`, `FormulaCheckParty`, `FormulaCheckLeader`, `And`, `Or`
  - **`FormulaCheckParty` / `FormulaCheckLeader` の式は 0〜100 の確率（%）として評価**されます（確定条件は `"(evf.1 >= 1) * 100"` のように記述）。

---

## 6. バリデーションと `.hizpack` 配布

```powershell
# 整合性チェック（ID 参照漏れ・数式構文・ASCII 寸法・BFS 到達不能・玄室チェック）
.\bin\hizardry-core.exe --validate scenarios/my_dungeon

# ネタバレ防止の単体完結アーカイブ (.hizpack) へ一括梱包
# （既定: 使用中の全アセットを自動収集し、シナリオ直下に無いものは res/ から自動補完）
.\bin\hizardry-core.exe --pack scenarios/my_dungeon scenarios/my_dungeon.hizpack

# 独自キーや未使用ファイルの同梱オプションを指定する場合
.\bin\hizardry-core.exe --pack scenarios/my_dungeon scenarios/my_dungeon.hizpack my-custom-key
.\bin\hizardry-core.exe --pack scenarios/my_dungeon scenarios/my_dungeon.hizpack --include-unused-scenario --include-unused-rtp
```

※ GUI エディタ右上の **`.hizpack 出力`** ボタンでも同じ処理を実行できます。`.hizpack` は通常のテキスト閲覧等によるネタバレ防止を目的とした軽量難読化フォーマット（破損・鍵違い検知チェックサム付き）です。
