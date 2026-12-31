# Hizardry MCP ＆ AI 連携ガイド

Hizardry は **Model Context Protocol（MCP / stdio JSON-RPC 2.0）** に対応しており、Antigravity・Claude Desktop・Cursor・Windsurf・VS Code Copilot など、お好みの MCP 対応 AI クライアントから**シナリオ編集・バリデーション・ヘッドレス自動テストプレイ・バランス検証**を行えます。

---

## 1. MCP サーバーの登録方法

### ポータブル配布版を使う場合（Node.js 不要）
統合コアバイナリ `bin\hizardry-core.exe` に `--mcp` を渡して登録します。

```json
{
  "mcpServers": {
    "hizardry": {
      "command": "<Hizardryフォルダの絶対パス>/bin/hizardry-core.exe",
      "args": ["--mcp"]
    }
  }
}
```

> 同じ `hizardry-core.exe` を、ゲーム＆エディタ（`Hizardry.exe` 裏の `--web` プロセス）と MCP（`--mcp` プロセス）で**同時に並列起動**できます。MCP がシナリオ JSON を編集すると、開いている Hizardry Studio エディタ画面へリアルタイムに同期反映されます。

### 開発リポジトリから使う場合（Windows ロック回避ランチャー）
開発中は [`tools/run-mcp.js`](../tools/run-mcp.js) を経由すると、実行前にシャドウコピーを作成するため `stack build` 時の Windows ファイルロックを回避できます。

```json
{
  "mcpServers": {
    "hizardry": {
      "command": "node",
      "args": ["<hizardryリポジトリの絶対パス>/tools/run-mcp.js"]
    }
  }
}
```

- **ホットリロード ＆ 動的切替対応**: `start_game` の `scenarioPath` 引数でいつでもシナリオを切り替えられ、呼び出しのたびにディスクから最新 JSON を再読込します（MCP サーバーの再起動不要）。
- 任意オプション: `--scenario <path>`（既定シナリオ）、`--key <secret>`（独自鍵）、`--no-live`（Live Viewer ログ無効化）。

---

## 2. AI のテストプレイを観戦する（Live Viewer）

Live Viewer も統合コア（`hizardry-core.exe` / `hizardry-web`）に内蔵されており、**Node.js 不要**で利用できます。

- **Windows ポータブル版**: フォルダ直下の **`Hizardry-LiveViewer.exe`** をダブルクリックして専用ウィンドウで起動します。
- **CLI / ブラウザ版（Linux / macOS / 開発環境）**:
  ```powershell
  # 単体起動（既定ポート 8765）
  stack exec -- hizardry-web -- --live --port 8765
  # またはポータブル版のコアから直接起動:
  .\bin\hizardry-core.exe --live --port 8765
  # ブラウザで http://127.0.0.1:8765/ を開く
  ```
  ※ 通常の `hizardry-web --port 8780` 起動中でも `http://127.0.0.1:8780/live/` からそのまま観戦できます。

MCP 経由で AI が操作している画面（CUI / 2D / 3D）・入力ログ・戦闘メッセージ（`logWaitMode` で調整可）をリアルタイムに観戦できます。

- **過去セッション履歴 ＆ 保護**: セッション開始ごとに直前の履歴が `.hizardry-live/sessions/` へ自動アーカイブ（未保護の直近 50 件を保持）。重要な回は **「☆ 保護」**（任意ラベル付き）で自動削除から保護できます。
- **検索・フィルタ**: 画面テキスト・メッセージ・入力・場所のキーワード検索と、`戦闘` / `迷宮` / `会話/イベント` / `街` / `入力のみ` のクイックフィルタに対応。

---

## 3. 提供ツール・リソース・プロンプト

MCP `initialize` の `instructions`・**MCP リソース（4 種）**・**MCP プロンプト（3 種）** を内蔵配信しているため、リポジトリ外から接続した AI でも仕様・実例・設計手順を直接参照できます（ツール `get_authoring_guide` でも同一内容を取得可能）。

### MCP リソース（4 種）
- `hizardry://docs/dungeon-design` — 玄室・扉・トレハン設計ガイド ＆ ASCII 座標対応式
- `hizardry://docs/scenario-spec` — 外部シナリオ JSON 仕様・数式変数（`luk` 等）・Enum 一覧
- `hizardry://docs/events-and-traps` — `events.json` 全イベント/条件 DSL 仕様 ＆ エンジン標準の宝箱の罠一覧
- `hizardry://examples/mini-crypt` — テスト検証済み `scenarios/mini_crypt/` の実 JSON 一式

### MCP プロンプト（3 種）
- `create_scenario` — 新規外部シナリオの設計〜検証〜試遊ワークフロー
- `design_maze_floor` — 有限フロアの玄室・扉・到達性設計ワークフロー
- `playtest_scenario` — バリデーション・実機試遊・バランス確認ワークフロー

### 主な MCP ツール一覧

| カテゴリ | ツール名 | 役割 |
|---|---|---|
| **シナリオ制作・編集** | `get_authoring_guide` | 内蔵の仕様書・迷宮/玄室ガイド・`mini_crypt` 実例を取得 |
| | `list_scenarios` / `create_scenario` | シナリオ一覧取得・テンプレートからの新規作成/複製 |
| | `validate_scenario` | 構文・ID/式参照・ASCII 寸法・BFS 到達不能・玄室を一括検証 |
| | `pack_scenario` | 平文シナリオを難読化 `.hizpack` へ梱包 |
| | `get_scenario_overview` / `read_scenario_json` / `write_scenario_json` | シナリオ概要取得・楽観的ロック付き JSON 読み書き（履歴保存） |
| | `get_maze_floor` / `patch_maze_floor` / `create_maze_floor` | 迷宮フロアのセル・壁・扉・玄室・エンカウントの編集 |
| | `get_db_category` / `upsert_db_entity` / `delete_db_entity` / `get_events_data` / `upsert_event` / `delete_event` | DB（敵・アイテム・呪文・職業・種族）・イベントの安全な部分更新 |
| | `list_edit_history` / `rollback_edit` | 編集履歴の参照・任意時点へのロールバック |
| **セッション・入力** | `start_game` | メモリ上でゲーム開始／再開（`scenarioPath`, `seed`, `language`, `debugMode`, `autoSkipWait`, `logWaitMode`, `loadFile` 指定可） |
| | `send_input` / `send_inputs` / `advance_clock` | キー入力・テキスト入力・一括入力・時間経過送信 |
| **状態・迷宮・DB 検査** | `get_screen` / `get_state` | 現在画面（プレーンテキスト＋構造化 `Event`・`menuOptions`）および全 `World` 状態の取得 |
| | `get_maze_info` | 指定階層 `z` の ASCII マップ・サイズ・イベント・エンカウント・玄室・踏破状態を取得 |
| | `inspect_database` | `summary`, `formulas`, `enemies`, `items`, `spells`, `events`, `traps`, `jobs`, `races` を照会 |
| **スナップショット・再現** | `save_snapshot` / `load_snapshot` / `list_snapshots` | 乱数状態を含めたメモリ上の瞬間保存・ロールバック（A/B テスト向け） |
| | `save_to_file` / `load_from_file` / `get_input_log` / `replay_inputs` | JSON セーブ読み書き・同一シードでの決定論的リプレイ |
| **デバッグ・バランス検証** | `teleport` / `start_battle` | 任意座標 `(x, y, z, direction)` への即ワープ・任意 `enemyId` との強制戦闘 |
| | `update_character` / `give_item` / `remove_item` / `set_event_flag` | LV/能力値/装備/イベントフラグを直接操作して想定環境での模擬戦を実施 |
| | `set_option` / `set_random_seed` | ゲームオプション変更・乱数シード差し替え |

---

## 4. AI と協力してシナリオを作るワークフロー（Wiz ツクール手順）

1. **ベースを複製する**: Hizardry Studio 上部の **`⎘ 複製`** ボタン（または MCP `create_scenario`）で `scenarios/mini_crypt` 等を複製し、`scenarios/my_dungeon` を作成します。
2. **AI に相談しながら設計・編集する**:
   > 「`scenarios/my_dungeon` をベースに全 3 階層のオリジナル迷宮を作って。B1F は謎解きで扉が開く仕掛け、B3F は無限に広がる霧の迷宮にして、各階層にレアドロップ敵と複数グループのボスを配置して。」
3. **バリデータで整合性チェックする**: MCP `validate_scenario`（または GUI 上部バッジ）で `Validation OK (0 warnings).` を確認します。
4. **MCP ＋ Live Viewer で自動テストプレイ＆調整する**:
   - 「`get_maze_info` で B1F〜B3F の繋がりと隠し扉・玄室に詰みがないか確認して」
   - 「`update_character` と `give_item` で Lv8 パーティを作り、`start_battle` で B2F ボスと 5 回戦って難易度を検証して」
   - 「`set_event_flag` と `teleport` でフラグ解放前後で壁が扉に変わるか確認して」
5. **素材配置 ＆ 実機確認**: `pictures/`・`textures/`・`audio/` へ素材を置き、`Hizardry.exe`（または `http://127.0.0.1:8780/`）で 3D / 2D / CUI の見た目を確認します。
6. **`.hizpack` にパック化して配布**: GUI エディタの **`.hizpack 出力`** ボタン、または MCP `pack_scenario` で 1 ファイルにまとめて配布します。
