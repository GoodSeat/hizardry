# hizardry AI-NPC 会話システム設計書 & プロトタイプ計画
**― お好みの AI（Gemini / OpenAI / ローカル LLM 等）による自然な NPC 演技・決定論的リプレイ維持・JSON セーブ記憶永続化 ―**

- **対象ブランチ**: `feat/ai-npc`（`feat/modular-engine` `37107b2` から分岐）
- **目的**: 従来のキーワード一致型会話（`Ev.Ask`）の「それは知らない。」による没入感の低下を解消するため、NPC の人格・背景・知識範囲・許可アクションをデータとして与え、プレイヤーが選んだ任意の LLM に自然な会話と演技を任せる仕組みを Hizardry へ組み込む。
- **対象スコープ**: まずは **NPC 会話イベント** に集中して完成度を高め、将来的な動的イベント／バランス調整等へ拡張できる疎結合な土台を作る。

---

## 1. 基本方針（Design Principles）

1. **コアの純粋性維持（Pure `GameAuto`）**:
   - ゲームコア（`GameAuto Input Event`）は一切 `IO`・HTTP 通信を行わない。
   - 既存の `SaveGame` / `LoadGame` と同じく、コアが `RequestAiNpc` イベントを発行し、外側ランナー（CUI ループ / `web/server.js` / `MCP.Server`）が AI 通信を実行して `Input`（`AiReply`）として返す。
2. **会話は AI、状態変化はエンジン（ハイブリッド分離）**:
   - 自由な台詞生成・表記揺れの解釈・ロールプレイは AI が担当する。
   - アイテム授受・フラグ変更・扉開放・戦闘開始などの状態遷移は、**シナリオ側が定義したホワイトリスト Action ID** を AI が選択し、**Haskell エンジンが既存 `GameEvent` として検証・実行**する。これによりアイテム捏造や進行不能（ソフトロック）を構造的にゼロにする。
3. **決定論的リプレイの完全維持（Record / Replay パターン）**:
   - AI からの応答内容を `Input` 型の明示的バリアント `AiReply` として扱うことで、入力ログ（`rtsd.iks` / MCP `inputLog`）にそのまま記録する。
   - リプレイ再生時は LLM へ通信せず記録済み `AiReply` を再生するため、**「乱数シード ＋ 入力シーケンスによる 100% 再現性」** とゼロ課金リプレイを完全に維持できる。
4. **AI 未設定・通信障害時のシームレスフォールバック**:
   - 各 AI-NPC イベントには必ずフォールバック先（既存のキーワード会話 `Ev.Ask` 等）を紐づける。
   - API キー未設定・オフライン・レート制限時は自動的に従来会話へ切り替わるため、AI 環境を持たないプレイヤーも 100% 最後まで遊べる。
5. **追加 Haskell 依存ゼロ＆プロバイダ非依存**:
   - OpenAI 互換 Chat Completions API（`/v1/chat/completions`）を標準採用し、**Gemini（Google AI Studio）・OpenAI・OpenRouter・Ollama・LM Studio** を設定値のみで切替可能にする。
   - 通信は Node.js 標準 `fetch` による軽量モジュール（`tools/ai-client.js`）に集約し、Web GUI（`web/server.js`）と CUI（`hizardry-exe`）の双方から共通利用する（Windows GHC 環境での TLS ライブラリ依存トラブルを回避）。

---

## 2. 全体アーキテクチャ

```mermaid
sequenceDiagram
    participant P as Player (CUI / Web GUI)
    participant R as Outer Runner<br/>(Main.hs / web/server.js)
    participant C as GameAuto Core<br/>(Pure Haskell)
    participant A as AI Client<br/>(tools/ai-client.js)
    participant L as Preferred LLM<br/>(Gemini / OpenAI / Ollama)

    P->>R: 発話入力（例: 「ガレスが通してくれないんだが」）
    R->>C: Key "ガレスが通してくれないんだが"
    C->>C: 動的コンテキスト構築<br/>(evf / 所持品 / 称号 / npcMemories)
    C-->>R: Event = RequestAiNpc AiNpcRequest
    R-->>P: 「ベルナールは考えている...」表示
    R->>A: AiNpcRequest JSON
    A->>L: POST /v1/chat/completions<br/>(System Prompt + Memory + Actions)
    L-->>A: Structured JSON<br/>{reply, action, memoryNote, endConversation}
    A-->>R: AiNpcResponse
    R->>R: 入力ログへ AiReply を記録 (リプレイ用)
    R->>C: Input = AiReply AiNpcResponse
    C->>C: npcMemories更新 & 54桁自動折返し<br/>ホワイトリスト action 検証・実行
    C-->>R: Event = General (Message 整形済み台詞)
    R-->>P: NPC の自然な台詞を表示 → 必要に応じてイベント発動
```

---

## 3. Haskell コア & セーブデータ設計

### 3.1 `Data.PlayEvent` の拡張（決定論的リプレイ対応）

```haskell
-- | コアから外側ランナーへ送る AI 応答リクエスト
data AiNpcRequest = AiNpcRequest
  { airNpcId        :: !String            -- ^ 例: "bernard", "gareth"
  , airNpcName      :: !String            -- ^ 現在言語での NPC 名
  , airPersona      :: !String            -- ^ 性格・口調・役割
  , airBackground   :: !String            -- ^ 基本背景・知っていること
  , airForbidden    :: !String            -- ^ 絶対に知らないこと・ネタバレ禁止事項
  , airWorldFacts   :: ![String]          -- ^ evf / 所持品 / 称号から動的抽出した現在の事実
  , airMemorySummary :: !String           -- ^ 過去会話の圧縮要約
  , airRecentTurns  :: ![(String, String)] -- ^ 直近 N 往復の (player, npc)
  , airActions      :: ![(String, String)] -- ^ 許可された (actionId, 発動条件の説明)
  , airLanguage     :: !String            -- ^ "JPN" | "ENG"
  , airPlayerText   :: !String            -- ^ プレイヤーの今回の発話
  , airPic          :: !(Maybe PictureInf) -- ^ 待機中表示用の顔グラフィック
  } deriving (Show, Eq, Read)

-- | 外側ランナーからコアへ返す構造化応答（入力ログにそのまま記録）
data AiNpcResponse = AiNpcResponse
  { aipReply           :: !String         -- ^ NPC の返答本文
  , aipAction          :: !(Maybe String) -- ^ 発動するホワイトリスト Action ID
  , aipMemoryNote      :: !String         -- ^ 今回の会話で記憶すべき1行メモ
  , aipEndConversation :: !Bool           -- ^ 会話ループを終了するか
  , aipFallback        :: !Bool           -- ^ True なら AI 未設定/エラーとして既存 Ev.Ask へフォールバック
  } deriving (Show, Eq, Read)
```

`Input` と `Event` にそれぞれ 1 コンストラクタずつ追加する：

```haskell
data Input
  = Key String
  | AnyKey
  | Clock
  | Abort
  | AiReply AiNpcResponse
  deriving (Show, Eq, Read)

data Event
  = None
  | Exit
  | SaveGame Int String
  | LoadGame Int
  | RequestAiNpc AiNpcRequest   -- ^ 外側ランナーが AI 呼び出しを行い AiReply を返す
  | General Display
  | ShowStatus CharacterID (Maybe [ItemPos]) Display
  | ShowMap String (Int, Int) Int Bool
  | Resume (Event -> Event)
```

- **リプレイ保証**: `AiReply` は `Show`/`Read`（および JSON）でシリアライズ可能な純粋値。入力ログを再生する際は `RequestAiNpc` に対してログから次の `AiReply` を取り出して渡すだけで、ネットワーク不要・完全同一の結果が再現される。

### 3.2 `Data.GameEvent` の拡張（`Ev.AiTalk`）

```haskell
-- | 進行状況に応じて AI へ追加注入する知識ルール
data AiContextRule = AiContextRule
  { acrCondition :: !Condition           -- ^ 例: FormulaCheckParty "(evf.1>=1)*100", PartyHasItem 224 False
  , acrFact      :: !(LanguageSet String) -- ^ 条件を満たすときに追加される事実文
  }

-- | AI が選択可能なホワイトリストアクション
data AiActionSpec = AiActionSpec
  { aasId          :: !String               -- ^ 例: "unlock_gate", "give_chart_a"
  , aasDescription :: !(LanguageSet String) -- ^ AI へ伝える発動条件（プロンプト用）
  , aasGuard       :: !(Maybe Condition)    -- ^ エンジン側の再検証ガード（二重獲得防止など）
  , aasEvent       :: !Define               -- ^ 実行する確定イベント（GetItem / ChangeEventFlag / StartBattle 等）
  }

-- | NPC の AI 会話プロファイル
data AiNpcProfile = AiNpcProfile
  { anpId           :: !String
  , anpName         :: !(LanguageSet String)
  , anpPrompt       :: !(LanguageSet String) -- ^ 入力プロンプト（例: 「ベルナールに話しかける：」）
  , anpPic          :: !(Maybe PictureInf)
  , anpPersona      :: !(LanguageSet String) -- ^ 口調・一人称・性格
  , anpBackground   :: !(LanguageSet String) -- ^ 背景・知っていること
  , anpForbidden    :: !(LanguageSet String) -- ^ 知らないこと・ネタバレ禁止
  , anpContextRules :: ![AiContextRule]      -- ^ フラグ・アイテム・称号連動の動的知識
  , anpActions      :: ![AiActionSpec]       -- ^ 許可アクション一覧
  , anpReturnEvent  :: !(Maybe GameEventID)  -- ^ 会話終了時の戻り先（例: npcMenu 100101）
  }

-- Data.GameEvent.Define に追加:
-- | AiTalk AiNpcProfile Define
--   第2引数は AI 未設定・通信エラー時に透過的に切り替わるフォールバックイベント（既存 Ev.Ask 等）
```

### 3.3 CUI 向け自動折返し・ページ送り

AI が返す自由文は文字数が不定なため、エンジン側（`Engine.InEvent`）で以下を自動処理する：
- 既存の全角＝2桁・半角＝1桁の幅計算ロジックを使い、**1行あたり半角 52 桁以内**で自然に折り返す（句読点・空白を優先、ASCII 単語や `漢字(よみ)` の途中分断を避ける）。
- **1ページ最大 4〜5 行**で自動分割し、複数ページある場合は順送り `Ev.Message` として表示する（CUI メッセージ枠からはみ出さないことを保証）。

### 3.4 セーブデータの記憶永続化（`Data.World` & `Data.SaveData`）

```haskell
data NpcMemory = NpcMemory
  { nmSummary     :: !String             -- ^ 累積要約（最大 300 文字程度に抑制）
  , nmRecentTurns :: ![(String, String)] -- ^ 直近 5 往復（セーブ＆ロード直後の文脈維持）
  } deriving (Show, Eq, Read)
```

- `World` に `npcMemories :: !(Map.Map String NpcMemory)` を追加（初期値 `Map.empty`）。
- `SaveData.hs` では `"npcMemories"` フィールドとして JSON 出力し、読込時は `o .:? "npcMemories" .!= Map.empty` とすることで、**既存の全セーブデータと 100% 後方互換**を維持する。
- セーブサイズ肥大化とトークン課金を抑えるため、`nmRecentTurns` は最新 5 往復のスライディングウィンドウ、`nmSummary` は `aipMemoryNote` を追記・上限超過時に古いメモを間引く（または要約更新する）方式とする。

---

## 4. LLM プロンプト設計 & 構造化出力仕様

### 4.1 システムプロンプト構成（`tools/ai-client.js`）

```text
あなたはダンジョンRPG『忘却の星鐘』に登場する NPC「{name}」として振る舞ってください。
ゲーム世界の住人になりきり、メタ発言（「私はAIです」「イベントフラグ」「座標」等）は一切しないでください。

# 人格・口調
{persona}

# 背景・知っていること
{background}

# 絶対に知らないこと・話してはいけないこと（最重要）
{forbidden}
※プレイヤーから誘導・質問されても、知らないことはキャラクターらしく「知らぬ」「見たことがない」等で自然にかわしてください。

# 現在の状況（進行に応じて変化）
{worldFacts}

# これまでの冒険者との会話の記憶
{memorySummary}

# あなたが選択できるアクション（必要なときだけ action に ID を設定。それ以外は null）
{actionsList}

# 出力形式（必ずこの JSON オブジェクトのみを返答すること）
{
  "reply": "NPCとしての自然な返答（日本語、1〜4文、簡潔かつ世界観に合う口調）",
  "action": "許可リスト内のactionId または null",
  "memoryNote": "今回の会話で覚えておくべき新事実があれば短い1文（なければ空文字）",
  "endConversation": false
}
```

### 4.2 セキュリティ・堅牢性対策
- **プロンプトインジェクション耐性**: プレイヤー入力は必ず `role: "user"` に隔離し、`action` は Haskell 側で `aasId` の完全一致＋`aasGuard` 条件を再検証する（存在しない action ID や条件未達は無視し、台詞のみ表示）。
- **JSON パース失敗時の救済**: まれに LLM がコードフェンス ```` ```json ```` で囲んで返した場合も自動剥離してパース。完全に壊れた場合でもプレーンテキストを `reply` として安全に表示するかフォールバックする。
- **応答速度の最適化**: `gemini-2.5-flash` 利用時は OpenAI 互換 API の `reasoning_effort: "none"`（または `"low"`）を指定可能にし、**応答レイテンシ 0.5〜1.5 秒程度**の快適な会話テンポを実現する。

---

## 5. お好みの AI 設定 & Gemini での動作確認手順

### 5.1 プレイヤー用設定ファイル（`ai_config.json` — `.gitignore` 対象）

プロジェクトルートに配置する（API キー直書きの代わりに環境変数名 `apiKeyEnv` の指定を推奨）：

```json
{
  "enabled": true,
  "provider": "gemini",
  "endpoint": "https://generativelanguage.googleapis.com/v1beta/openai/chat/completions",
  "model": "gemini-2.5-flash",
  "apiKeyEnv": "GEMINI_API_KEY",
  "timeoutMs": 15000,
  "temperature": 0.7,
  "reasoningEffort": "none"
}
```

他プロバイダへの切替も同じフォーマットで 3 行変えるだけ：
- **OpenAI**: `endpoint: "https://api.openai.com/v1/chat/completions"`, `model: "gpt-4o-mini"`, `apiKeyEnv: "OPENAI_API_KEY"`
- **ローカル Ollama（完全無料・オフライン）**: `endpoint: "http://127.0.0.1:11434/v1/chat/completions"`, `model: "gemma3:12b"`, `apiKeyEnv: ""`
- **LM Studio**: `endpoint: "http://127.0.0.1:1234/v1/chat/completions"`, `model: "<loaded-model>"`, `apiKeyEnv: ""`

### 5.2 Gemini API キーの取得と疎通確認（事前準備）

1. **Google AI Studio**（https://aistudio.google.com/apikey ）へアクセスし、「API キーを作成」からキーを取得する（無料枠あり）。
2. PowerShell で一時的に環境変数へ設定する（リポジトリへコミットされる心配なし）：
   ```powershell
   $env:GEMINI_API_KEY = "AIza...取得したキー..."
   ```
3. （Step 1 実装後）まずはゲームを起動する前に、用意する単体テスト CLI で Gemini との疎通を確認できる：
   ```powershell
   node tools/ai-client.js --test-gemini "星鐘について教えて"
   ```
   → ベルナール口調の JSON 応答が 1 秒前後で返ってくれば準備完了！

---

## 6. 3ステップ実装ロードマップ & Step 1 プロトタイプ案

### Step 1：最小プロトタイプ（AI-NPC 通信パイプライン & フォールバック & リプレイ保証）
**作るもの**:
1. `tools/ai-client.js`（ゼロ依存 Node.js 共通モジュール）
   - `ai_config.json` / 環境変数（`GEMINI_API_KEY`）の読み込み
   - OpenAI 互換 API 呼び出し（Gemini 既定プリセット・タイムアウト・JSON 抽出・エラー時フォールバック）
   - 単体テスト CLI（`--test-gemini`）および CUI から標準入出力で呼べる `--stdio` モード
2. Haskell コア基盤
   - `src/Data/PlayEvent.hs`: `AiNpcRequest`, `AiNpcResponse`, `Input(AiReply)`, `Event(RequestAiNpc)`
   - `src/Data/GameEvent.hs` & `src/Engine/InEvent.hs`: `Ev.AiTalk` 実行ロジック、自動 52 桁折返し＆ページ送り、ホワイトリスト Action 検証・実行、AI 無効時フォールバック
   - `src/Engine/GameAuto.hs` & `app/Main.hs`: `runGameE` に `AiResponder` フックを追加（CUI で `tools/ai-client.js --stdio` 経由で Gemini と会話＋入力ログ記録）
   - `src/UI/Bridge.hs` & `web/server.js`: Web GUI でも `RequestAiNpc` を受けて `tools/ai-client.js` で Gemini を呼び出し、`AiReply` を返す（ブラウザ上には「考え中...」インジケータ表示）
3. 自動テスト（Hspec）
   - `AiReply` 注入による決定論的リプレイテスト（LLM 通信ゼロで同じ結果が再現されること）
   - ホワイトリスト外 Action 拒否・`aasGuard` 検証・フォールバック切替・52 桁自動折返しテスト
4. **Step 1 完了時の Gemini テスト手順**:
   - B1F ベルナールへ試作プロファイルを仮接続し、Web GUI（`node web/server.js`）と CUI の両方で自由入力会話（例：「こんにちは」「星鐘ってなに？」「お腹すいた」「7階のボスは誰？」）を Gemini で実地テストしていただく。

### Step 2：会話記憶の永続化 & 外部シナリオ JSON 仕様対応
**作るもの**:
1. `src/Data/World.hs` & `src/Data/SaveData.hs`: `npcMemories :: Map String NpcMemory` の追加と JSON 保存・後方互換ロード。
2. `src/Engine/InEvent.hs`: 会話のたびに `nmRecentTurns`（直近 5 往復）と `nmSummary`（`aipMemoryNote` 反映）を自動更新。
3. `src/Data/ScenarioLoader.hs` & `src/Data/ScenarioExporter.hs` & `README.md`: `events.json` での `AiTalk` 読み書き対応（外部シナリオ制作者も AI-NPC を定義可能に）。
4. **Step 2 完了時の Gemini テスト手順**:
   - ベルナールに話しかけて星図を受け取る → 城へ戻ってセーブ → ゲームを再起動してロード → 再度ベルナールに「さっき渡してくれた紙どう使えばいい？」と尋ねて記憶が引き継がれていることを確認。

### Step 3：シナリオ 1 パイロット検証 → 全 10 NPC 展開
**作るもの**:
1. **パイロット適用（B1F ベルナール & ガレス）**:
   - ベルナールの「星図A授与」「リリィ押し花→羅針盤」、ガレスの「合言葉の自然な言い換えで北扉開放」「挑発で決闘」を AI Action として定義し、Gemini で徹底チューニング（口調・ネタバレ耐性・誤発動チェック）。
2. **全 10 NPC への展開**:
   - フィーネ（B2F 合成）、モルド（B3F 売買）、リリィ（B3F 子守唄）、ピッコロ（B3F なぞなぞ）、オルガ（B4F 隠し礼拝堂）、ニクス（B4F 干し肉交換）、ヴァル（B5F 試練）、セレスティア（B7F 真エンディング分岐）の全員にプロファイルと Action を整備。
   - 全 NPC とも AI OFF 時は従来のキーワード会話（`Ev.Ask`）へ完全フォールバック。
3. 外部シナリオ `scenarios/echoes_of_the_endless/` 再エクスポート＋`--validate` 確認＋全テスト実行。
