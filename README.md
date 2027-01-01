![logo](./res/logo.png)

# hizardry

Haskell 製のクラシック・ダンジョン RPG エンジン（Wizardry ライク）＆ GUI シナリオ制作ツール（**Hizardry Studio**）です。  
CUI（端末アスキーアート）・2D GUI（クラシック 2D パース）・**3D GUI（WebGL 滑らか移動・回転）** の 3 モードに対応し、コンパイル不要で外部シナリオ（平文ディレクトリ / 難読化 `.hizpack` アーカイブ）の作成・テストプレイ・配布まで完結できます。

---

## 目的別ドキュメント（まずはここから）

| 対象者 | ドキュメント | 内容 |
|---|---|---|
| **ゲームを遊びたい方** | **[プレイヤー向けガイド (`docs/PLAYER_GUIDE.md`)](./docs/PLAYER_GUIDE.md)** | 起動方法・UI/操作切替・追加シナリオ導入・セーブデータ・呪文読み替え（`spell_aliases/`）・**AI-NPC 会話設定（`ai_config.json`）** |
| **シナリオを作りたい方** | **[シナリオ作成者向けガイド (`docs/SCENARIO_AUTHORING.md`)](./docs/SCENARIO_AUTHORING.md)** | GUI エディタ（Hizardry Studio）の使い方・画像/AA/BGM/テクスチャ規約・全 JSON 仕様・玄室設計・`.hizpack` パック配布 |
| **AI と一緒に作りたい方** | **[MCP ＆ AI 連携ガイド (`docs/MCP_GUIDE.md`)](./docs/MCP_GUIDE.md)** | `hizardry-mcp` の登録方法・Live Viewer 観戦・提供ツール/リソース一覧・AI とのシナリオ制作ワークフロー |
| **エンジンを開発・ビルドしたい方** | **本 README（以下）** | マルチパッケージ構成・高速ビルド・テスト・ポータブル ZIP 配布ビルド・Linux/macOS 対応 |

---

## 主な特徴

- **マルチ UI・マルチ入力**: CUI 端末版・2D GUI 版・WebGL 3D GUI 版を単一の Haskell コア（`GameAuto Input Event`）で駆動。キー直押し・カーソル選択・マウスクリックに対応。
- **Node.js 不要のネイティブ統合サーバー＋極小デスクトップアプリ**: 単一の Haskell バイナリ（`hizardry-web` / `hizardry-core.exe`）にゲーム GUI サーバー・エディタサーバー・MCP Live Viewer・CUI 版・MCP サーバーを集約。Windows では約 800 KB の極小 WebView2 殻（`Hizardry.exe` / `Hizardry-Editor.exe` / `Hizardry-LiveViewer.exe`）でネイティブウィンドウ動作し、Linux / macOS では任意のブラウザから利用可能。
- **GUI シナリオエディタ内蔵（Hizardry Studio）**: 迷宮 2D/3D/CUI プレビュー＆即テストプレイ、敵/アイテム/呪文/職業/種族/イベント/計算式の GUI 編集、内蔵 AI アシスタント、MCP とのリアルタイム Live 同期に対応。
- **1-ID 共通の素材配置規約 ＆ 一括 PNG/AA 自動生成**: 任意の数値 `PictureID`（宝箱既定 `1`〜`2`・街背景既定 `101`〜`108` ほか自由割当）を 1 か所指定するだけで、CUI の AA（`.txt`）と GUI の画像（`.png`）を統一管理。エディタ上で画像フォルダから透過 PNG と CUI AA を一括自動生成可能。
- **ネタバレ防止の `.hizpack` 配布 ＆ 後方互換 JSON セーブ**: アセット一式を 1 ファイルに難読化梱包可能。セーブデータは ID 参照＋スキーマバージョン管理＋アトミック保存に対応。

---

## 開発者向けガイド：リポジトリ構成とビルド

### 1. マルチパッケージ構成

修正範囲に応じて不要な層のコンパイルをスキップできるよう、以下の構成に分割しています。

| パッケージ / ディレクトリ | 役割・成果物 | 依存先 |
|---|---|---|
| `.` (`hizardry`) | ゲーム本体コアライブラリ ＋ `hizardry-exe`（CUI / `--ui-bridge` / `--pack` / `--validate`） | なし |
| `packages/hizardry-tests` | ゲーム本体用 Hspec テスト・Doctest（`build`⇔`test` 切替時の本体再コンパイルを防止） | `hizardry` |
| `packages/hizardry-editor-core` | シナリオ編集・検証・履歴・同期コア（`Data.ScenarioEditor`） | `hizardry` |
| `packages/hizardry-editor` | エディタ RPC ＆ 内蔵 AI アシスタントライブラリ ＋ テスト（`hizardry-editor-test`） | `hizardry`, `hizardry-editor-core` |
| `packages/hizardry-mcp` | MCP サーバーライブラリ ＋ 単体 `hizardry-mcp`（プレイ系＋編集系ツール） | `hizardry`, `hizardry-editor-core` |
| `packages/hizardry-web` | **統合コア `hizardry-web`**（Warp HTTP/WS サーバー＋ゲーム GUI＋エディタ＋`--live`＋`--cui`＋`--mcp`） | 上記すべて |
| `editor/` | シナリオエディタの React / TypeScript ソース（ビルド出力先: `web/public/editor/`） | Node.js（ビルド時のみ） |
| `web/public/` | ゲーム GUI（`index.html`, `app.js`, `maze2d.js`, `maze3d.js`）・Live Viewer（`live/`）・ビルド済みエディタ静的ファイル | なし |
| `desktop/` | Windows 向け極小 WebView2 デスクトップ殻（`.NET Framework 4.8` → `Hizardry.exe` / `Hizardry-Editor.exe` / `Hizardry-LiveViewer.exe`） | `.NET 8 SDK`（ビルド時のみ） |

### 2. 高速ビルド・テスト（Windows PowerShell）

[`scripts/build.ps1`](./scripts/build.ps1) は既定で **`--fast`（`-O0`）＋ 並列コンパイル（`-j`）** と UTF-8 設定（`chcp 65001`）を自動適用します。

```powershell
# ゲーム本体のみ（MCP・エディタ・Web を完全スキップ）
.\scripts\build.ps1 game

# ゲーム本体 + MCP
.\scripts\build.ps1 mcp

# エディタライブラリのみ（+ -Frontend で React フロントエンドもビルド）
.\scripts\build.ps1 editor
.\scripts\build.ps1 editor -Frontend

# ネイティブ Haskell 統合 Web/WS サーバー（ゲーム GUI + エディタ + --cui + --mcp）
.\scripts\build.ps1 web

# すべてビルド / リリース最適化ビルド (-O1)
.\scripts\build.ps1 all
.\scripts\build.ps1 all -Release

# レイヤー別テスト実行（-Match で絞り込み、-Doctest で doctest 追加）
.\scripts\build.ps1 game -Test
.\scripts\build.ps1 game -Test -Match "UI.Bridge"
.\scripts\build.ps1 mcp -Test
.\scripts\build.ps1 editor -Test
.\scripts\build.ps1 all -Test -Doctest
```

`stack` を直接使う場合：

```powershell
chcp 65001 | stack build --fast --ghc-options="-j" hizardry-web
chcp 65001 | stack test
```

> **補足**: 従来の `src/BuiltinPictures/` にハードコードされていた AA 群は外部リソース（`res/pictures/<id>.txt`）へ完全分離したため、リリース最適化ビルドでも軽量・高速にコンパイルできます。`UI.CuiRender.DungeonView` などの大きな静的テーブルには `{-# OPTIONS_GHC -O0 #-}` を付与しています。

### 3. 開発時の起動

```powershell
# GUI ゲーム ＆ シナリオエディタ ＆ Live Viewer（Node.js 不要）
stack exec -- hizardry-web --port 8780
#   ゲーム画面       : http://127.0.0.1:8780/
#   シナリオエディタ : http://127.0.0.1:8780/editor/
#   MCP Live Viewer  : http://127.0.0.1:8780/live/

# MCP Live Viewer 単体起動（既定ポート 8765）
stack exec -- hizardry-web --live --port 8765

# CUI 版の直接起動
stack exec -- hizardry-exe
# または統合コア経由:
stack exec -- hizardry-web --cui --scenario scenarios/mini_crypt
```

### 4. ポータブル Windows 配布 ZIP の作成

[`scripts/package-zip.ps1`](./scripts/package-zip.ps1) を実行すると、フロントエンドビルド → Haskell 統合コアのビルド＆`strip` → 極小 WebView2 殻（`Hizardry.exe` / `Hizardry-Editor.exe` / `Hizardry-LiveViewer.exe`）ビルド → `dist\Hizardry\` および `dist\Hizardry-win64.zip` の生成まで一括完了します。

```powershell
powershell -ExecutionPolicy Bypass -File .\scripts\package-zip.ps1
```
（ポータブル配布 ZIP は常に Release 最適化 `-O1` でビルドされます。）

### 5. Linux / macOS でのビルドと利用

Windows 専用なのは `desktop/`（`Hizardry.exe`）のみです。Windows 固有の RTS オプション（`--io-manager=native`）は `package.yaml` 上で `os(windows)` 条件分岐済みのため、Linux / macOS ではそのまま以下でビルド・起動できます：

```bash
stack build hizardry-web
stack exec -- hizardry-web --port 8780
# 任意のブラウザで http://127.0.0.1:8780/ （ゲーム）および /editor/ （エディタ）を開く
```

---

## アーキテクチャ設計資料

- [モジュール化エンジン設計書 (`docs/modular_engine_architecture.md`)](./docs/modular_engine_architecture.md)
- [AI-NPC 会話エンジン設計書 (`docs/ai_npc_architecture.md`)](./docs/ai_npc_architecture.md)
