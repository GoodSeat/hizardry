# Hizardry プレイヤー向けガイド

Hizardry を遊ぶ方向けの起動方法・操作・追加シナリオ導入・AI-NPC 設定ガイドです。  
（シナリオを自作したい方は [シナリオ作成者向けガイド](./SCENARIO_AUTHORING.md) をご覧ください。）

---

## 1. ゲームの起動方法

### Windows ポータブル版（ZIP 配布版）

ZIP を任意のフォルダに展開したら、フォルダ内の以下を実行するだけで遊べます（Node.js や追加ランタイムのインストールは不要です）。

| ファイル | 用途 |
|---|---|
| **`Hizardry.exe`** | **メインアプリ起動**（2D / 3D / CUI 切替対応の専用ウィンドウが開きます） |
| `Hizardry-Editor.exe` | シナリオエディタ（Hizardry Studio）を専用ウィンドウで直接開く |
| `Hizardry-LiveViewer.exe` | MCP 経由の AI テストプレイを観戦する Live Viewer を専用ウィンドウで開く |
| `Hizardry-CUI.bat` | 昔ながらの端末コンソール（CUI 版）で直接遊ぶ |

- 起動時は**前回遊んでいたシナリオ**が自動で選択されます（別のシナリオへ切り替える場合はタイトル画面の `S) Select Scenario（シナリオ切替）` から選択できます）。
- ウィンドウを閉じると裏側のサーバーも自動で終了します。

### Linux / macOS（ブラウザ版）

`hizardry-web` を起動し、お好みの Web ブラウザで開いて遊びます。

```bash
./hizardry-web --port 8780
# ブラウザで http://127.0.0.1:8780/ を開く
```

CUI 版を直接遊ぶ場合は `./hizardry-web --cui` で起動できます。

---

## 2. UI モードと操作方式の切り替え

GUI 画面の右上にあるセレクタから、いつでも好みのスタイルに切り替えられます。

- **UI モード**:
  - **3D GUI**: WebGL による滑らかな移動・回転・階層別フォグ付き 3D 迷宮
  - **2D GUI**: クラシックな 2D 一人称パース迷宮
  - **CUI**: 懐かしのアスキーアート端末風ビュー
- **操作方式**:
  - **カーソル選択 (`cursor_menu`)**: 矢印キー＋Enter またはマウスクリックで選択
  - **キー直押し (`direct_key`)**: クラシック Wizardry 風のショートカットキー直打ち

> ※ シナリオ側が「CUI 専用」に設定されている場合は、自動的に CUI モードで表示されます。

---

## 3. 追加シナリオの導入とセーブデータ

### シナリオの追加方法
1. 配布されているシナリオフォルダ、または `.hizpack` ファイルを **`scenarios/`** フォルダに入れます。
2. タイトル画面の「シナリオ切替」プルダウンから選んで開始します。

> **同梱サンプルシナリオ**:
> - `scenarios/echoes_of_the_endless`: 公式シナリオ 1『忘却の星鐘』（全 7 階層・115 種の敵・10 名の NPC・CUI/2D/3D 全対応）
> - `scenarios/mini_crypt`: 軽量なサンプル迷宮（全 2 階層）

### セーブデータとバージョンアップ時の引き継ぎ
- セーブデータは **`savedata/`** フォルダにシナリオ別の JSON 形式（`schemaVersion: 1`）で保存されます。
- 配布 ZIP には `savedata/` や `ai_config.json` を含めない構成のため、新しいバージョンの ZIP を上書き展開しても既存のセーブデータや設定は維持されます。
- キャラクターの種族・職業・アイテム・呪文は ID 参照で保存されるため、シナリオのアップデート後も既存セーブを引き継いで遊べます。

---

## 4. 呪文入力の読み替え機能（`spell_aliases/`・任意）

ゲーム内の正式な呪文名を変えずに、**キー入力するときだけ自分の慣れ親しんだ別名や短縮名で唱えられる**機能です。

### 置き場所と優先順位
ルート直下に `spell_aliases/` フォルダを作成し、UTF-8 テキストファイル（`.txt`）を置くと自動反映されます。

```text
spell_aliases/
├── default.txt                    # 全シナリオ共通
├── echoes_of_the_endless/         # シナリオフォルダ名（または .hizpack 名）別
│   └── aliases.txt
└── MiniCrypt/                     # scenario.json の "id" 名でも指定可
    └── aliases.txt
```

- 読み込み順: `spell_aliases/*.txt` → `spell_aliases/<シナリオID>/*.txt` → `spell_aliases/<フォルダ名>/*.txt`（後優先）。

### ファイル書式（`正式呪文名 = 別名1, 別名2, ...`）

```text
# '#' または '//' で始まる行はコメント
# 右辺が空の行は無視されます
heal = h, ヒール, かいふく
fire = f, ファイア
identify_trap = trap, わな
```

- 半角 `,`・全角 `、` / `，` いずれでも区切れます。
- 大文字・小文字の区別はなく、カタカナ→ひらがな・ローマ字→ひらがな変換も自動適用されます。
- 戦闘・キャンプ・宝箱のすべての呪文入力（`DirectKey` および `CursorMenu` の英字直打ち遷移）で有効です。

---

## 5. AI-NPC 会話機能の設定（`ai_config.json`・任意）

AI 会話（`AiTalk`）に対応した NPC に対して、お好みの LLM（Google Gemini / OpenAI / Anthropic Claude / OpenRouter / ローカル Ollama・LM Studio 等）を接続して自由な会話を楽しめます。

- **AI 未設定・オフラインでも最後まで遊べます**: キー未設定や通信エラー時は、自動的に従来のキーワード会話へ切り替わります。
- **安全なゲーム進行**: アイテム授受・フラグ変化・戦闘発生はシナリオ定義のホワイトリストのみ実行されるため、進行不能やアイテム捏造は起きません。

### セットアップ手順

1. `ai_configs/` フォルダ（または `ai_config.example.json`）から利用したいプロバイダの雛形をコピーし、ルート直下に **`ai_config.json`** として保存します。
2. API キーを **環境変数**（推奨）または `ai_config.json` の **`"apiKey"`** 欄に記入します。
   - **注意**: `"apiKeyEnv"` には **環境変数名**（例: `"GEMINI_API_KEY"`）を書きます。キー文字列そのものを直接書く場合は **`"apiKey"`** に記入してください。
3. 疎通テストを実行して応答が返ることを確認します：
   ```powershell
   # ポータブル版の場合:
   .\bin\hizardry-core.exe --test-ai "星鐘について教えて"
   # 開発環境の場合:
   stack exec hizardry-exe -- --test-ai "星鐘について教えて"
   ```
4. モデル名の変更等で **HTTP 404** が出た場合は、利用可能なモデル一覧を確認して `"model"` を書き換えてください：
   ```powershell
   .\bin\hizardry-core.exe --list-models
   ```

### 対応プロバイダ一覧

| プロバイダ | 雛形ファイル | 認証 / 備考 |
|---|---|---|
| **Google Gemini（AI Studio）** | `ai_configs/gemini.example.json` | [Google AI Studio](https://aistudio.google.com/apikey) で API キー発行（無料枠あり・Google AI Pro は月 \$10 クレジット特典あり）。`AIza...` / `AQ....` の両形式に対応。環境変数 `GEMINI_API_KEY` または `"apiKey"`。 |
| **OpenAI** | `ai_configs/openai.example.json` | [OpenAI Platform](https://platform.openai.com/api-keys) で発行。環境変数 `OPENAI_API_KEY` または `"apiKey"`。 |
| **Anthropic Claude** | `ai_configs/claude.example.json` | [Anthropic Console](https://console.anthropic.com/) で発行。ネイティブ `/v1/messages` に自動対応。環境変数 `ANTHROPIC_API_KEY` または `"apiKey"`。 |
| **OpenRouter** | `ai_configs/openrouter.example.json` | [OpenRouter](https://openrouter.ai/keys) で発行。1 キーで多数モデルを `"model"` 変更だけで切替可。環境変数 `OPENROUTER_API_KEY` または `"apiKey"`。 |
| **Ollama（ローカル・無料）** | `ai_configs/ollama.example.json` | [Ollama](https://ollama.com/) を起動し `ollama pull gemma3:12b` 等で取得。API キー不要・オフライン動作。 |
| **LM Studio（ローカル・無料）** | `ai_configs/lmstudio.example.json` | [LM Studio](https://lmstudio.ai/) の Local Server（既定ポート `1234`）を起動。API キー不要。 |

#### 一時的に AI 会話をオフにしたい場合
`ai_config.json` で `"enabled": false` にするか、ファイルをリネーム／削除してください。

---

## 6. ローカル向けフリー素材の一括インポート（任意）

配布パッケージには再配布防止のため第三者フリー素材（モンスター画像本体およびモンスター AA）は同梱していません。  
とり夫氏（pixiv ID: `5887541`）配布のフリー素材パックなどをご自身でダウンロードした場合、以下のどちらでも **透過 PNG ＋ CUI 用 AA（`.txt`）を一括自動生成** して `res/pictures/` へ配置できます：

- **GUI エディタから取り込む（推奨・OS 非依存）**: `Hizardry-Editor.exe`（または `/editor/`）の **素材管理 → 「📦 一括インポート (PNG+AA自動生成)」** を開き、ダウンロードしたフォルダを選択するだけ（とり夫氏 608 種自動対応表を内蔵・透過 PNG と 75×40 CUI AA をリアルタイム確認しながら一括生成）。
- **PowerShell スクリプトから取り込む（PNG のみ）**: ダウンロード先を `res_org/` へ展開したうえで次を実行します：

```powershell
powershell -ExecutionPolicy Bypass -File tools/import-torio-pictures.ps1
```

- 変換は純粋な画像処理のみ（生成 AI 不使用）で、既定では既存ファイルをスキップします（全上書きは `-Overwrite`）。
- 作品に組み込んで公開する場合は、配布元の最新利用規約およびクレジット表記を必ずご確認ください。
