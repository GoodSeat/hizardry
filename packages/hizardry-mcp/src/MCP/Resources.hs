module MCP.Resources
  ( mcpInstructions
  , resourceDefinitions
  , readResourceContent
  , readResourceContentIO
  , promptDefinitions
  , getPromptContent
  , dungeonDesignGuideText
  , scenarioSpecGuideText
  , eventsAndTrapsGuideText
  , loadMiniCryptExampleText
  ) where

import PreludeL
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.List (intercalate)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist)

import qualified Data.Enemies as Enemy
import Data.Primitive (LanguageSet (..))
import Engine.InTreasureChest (trapAliases, trapName)
import MCP.Json

-- | Short guidance returned in MCP @initialize@ (@result.instructions@) so any
--   connected AI client knows where to read scenario & dungeon authoring rules.
mcpInstructions :: String
mcpInstructions = unlines
  [ "Hizardry MCP Server (Wizardry-like dungeon RPG engine)."
  , "When creating or editing external scenarios under scenarios/<name>/:"
  , "1. Read MCP resources 'hizardry://docs/dungeon-design', 'hizardry://docs/scenario-spec', 'hizardry://docs/events-and-traps', and 'hizardry://examples/mini-crypt' (or call tool 'get_authoring_guide') BEFORE designing maps or JSON files."
  , "2. Room battles (玄室戦闘) are the ONLY source of treasure chests! A roomBattle at (x,y) triggers ONLY when stepping into (x,y) through a Door, SecretDoor, or OneWay face (behind-face /= Passage). Always enclose rooms with walls & doors, place roomBattles on the tile immediately inside each door, and group multi-door rooms in 'rooms'."
  , "3. After every edit, run 'validate_scenario' until warningCount == 0, and verify each floor's 'mazes[]' stats (doors, enclosedRooms, validRoomBattles, unreachableTiles) before playtesting with 'start_game'."
  ]

resourceDefinitions :: JValue
resourceDefinitions = JArr
  [ JObj
      [ "uri"         .= JStr "hizardry://docs/dungeon-design"
      , "name"        .= JStr "Dungeon & Room-Battle Design Guide"
      , "description" .= JStr "Engine mechanics for room battles (玄室), door triggers, exact ASCII coordinate math, roomBattles, and multi-door 'rooms' groups."
      , "mimeType"    .= JStr "text/markdown"
      ]
  , JObj
      [ "uri"         .= JStr "hizardry://docs/scenario-spec"
      , "name"        .= JStr "External Scenario JSON Specification"
      , "description" .= JStr "Exact JSON schema, allowed formula variables (e.g. 'luk'), spell targets/effects, equip slots, and asset conventions for scenarios/<name>/."
      , "mimeType"    .= JStr "text/markdown"
      ]
  , JObj
      [ "uri"         .= JStr "hizardry://docs/events-and-traps"
      , "name"        .= JStr "Events DSL & Chest Traps Reference"
      , "description" .= JStr "Complete events.json hooks, GameEvent kinds, Condition kinds, and built-in chest trap definitions."
      , "mimeType"    .= JStr "text/markdown"
      ]
  , JObj
      [ "uri"         .= JStr "hizardry://examples/mini-crypt"
      , "name"        .= JStr "Minimal Working Scenario Example (mini_crypt)"
      , "description" .= JStr "Live, test-verified JSON files from scenarios/mini_crypt/ demonstrating finite + infinite floors, flagPatches, rooms, roomBattles, and events."
      , "mimeType"    .= JStr "text/markdown"
      ]
  ]

-- | Pure lookup for static built-in documentation resources.
readResourceContent :: String -> Maybe (String, String)
readResourceContent uri = case uri of
  "hizardry://docs/dungeon-design"   -> Just ("text/markdown", dungeonDesignGuideText)
  "hizardry://docs/scenario-spec"    -> Just ("text/markdown", scenarioSpecGuideText)
  "hizardry://docs/events-and-traps" -> Just ("text/markdown", eventsAndTrapsGuideText)
  _                                  -> Nothing

-- | Full resource reader supporting both static docs and live disk-backed examples.
readResourceContentIO :: String -> IO (Maybe (String, String))
readResourceContentIO "hizardry://examples/mini-crypt" = do
  txt <- loadMiniCryptExampleText
  return (Just ("text/markdown", txt))
readResourceContentIO uri = return (readResourceContent uri)

dungeonDesignGuideText :: String
dungeonDesignGuideText = unlines
  [ "# Hizardry Dungeon & Room-Battle (玄室) Design Guide"
  , ""
  , "## 1. Exact Engine Mechanics for Room Battles & Treasure Chests"
  , "- **Treasure chests drop ONLY from room battles (`roomBattles`)**, NEVER from corridor random encounters (`encounters`). A floor with 0 valid `roomBattles` has no treasure-hunting loop!"
  , "- When the party steps onto coordinate `(x, y)` on floor `z`:"
  , "  - If the face directly BEHIND the party (the face just stepped through) is `Door`, `SecretDoor`, or one-way entry `Wall` (`B /= Passage`), the engine rolls `roomBattles` at `(x, y)` (default `prob: 75`)."
  , "  - If the party walks onto `(x, y)` from an open `Passage`, it rolls normal corridor `encounters` instead, and marks `(x, y)` (and its `rooms` group) as visited/cleared (`roomBattled`) for the current expedition."
  , "  - If the party flees from a room battle, the engine pushes them back outside the door so the room remains active for retry."
  , "  - Returning to town clears `roomBattled`, respawning all room battles for the next run (classic Wizardry loop)."
  , ""
  , "## 2. Placing `roomBattles` and Multi-Door `rooms` Correctly"
  , "- **CRITICAL**: Every `(x, y)` in `roomBattles` MUST be the tile **immediately inside a door/secret door/one-way entry** (NOT the center of a 3x3 room with no adjacent door!)."
  , "- If a room has **multiple doors** (e.g. North door entering `(5, 7)` and South door entering `(5, 5)` inside a 3x3 room `x=4..6, y=5..7`):"
  , "  1. Add BOTH entry tiles `(5, 7)` and `(5, 5)` to `roomBattles`."
  , "  2. Group the entire room in `\"rooms\"` using either a rectangle `{\"x\": 4, \"y\": 5, \"w\": 3, \"h\": 3}` or explicit coordinate list `[[4,5], ...]`."
  , "  - That way, kicking EITHER door triggers the room battle, and once cleared/visited, entering through the other door will NOT trigger a second battle in the same room."
  , ""
  , "## 3. Exact ASCII Map Coordinate Mapping (`lines` <-> `(x, y)`)"
  , "Given `origin: [ox, oy]` and `size: [w, h]`:"
  , "- `lines` has `2 * h + 1` rows (0-indexed from top), each of length `3 * w + 1`."
  , "- Tile `(x, y)` (`ox <= x < ox + w`, `oy <= y < oy + h`) sits at:"
  , "  - `lx = x - ox`, `ly = y - oy`"
  , "  - Center row index: `row = (h - 1 - ly) * 2 + 1`"
  , "  - Center col range: `col = lx * 3 + 1` (2 chars wide: `lines[row][col .. col+1]`)"
  , "  - North face: `lines[row - 1][col .. col+1]` (`--` wall, `++` door, `ss` secret door, `^^`/`vv` one-way passage, `^-`/`v-` one-way door, `  ` passage)"
  , "  - South face: `lines[row + 1][col .. col+1]`"
  , "  - West  face: `lines[row][col - 1]` (`|` wall, `=` door, `S` secret door, `<`/`>` one-way passage, `K`/`D` one-way door, ` ` passage)"
  , "  - East  face: `lines[row][col + 2]`"
  , "  - Tile notices inside `[col .. col+1]`: `~` Up stairs, `_` Down stairs, `##` Dark zone, `[]` Solid rock (Stone)."
  , ""
  , "## 4. Verification & Design Notes"
  , "- **Enclose every room completely**: Double-check all 4 perimeter sides of every room so walls never accidentally leak into corridors."
  , "- **Give every door a purpose**: Doors typically serve as an entrance to a room (`roomBattles` or event room), a locked/flag-patched gate, a shortcut, or a one-way trap. Avoid leaving stray partition doors with no role."
  , "- **Always verify with `validate_scenario`**: Confirm `warningCount == 0` and inspect `mazes[]` (`doors`, `enclosedRooms`, `roomBattles`, `validRoomBattles`, `roomGroups`, `unreachableTiles`) to make sure every stair, event, and room battle is reachable."
  ]

scenarioSpecGuideText :: String
scenarioSpecGuideText = unlines
  [ "# Hizardry External Scenario JSON Specification"
  , ""
  , "## 1. Directory Layout (`scenarios/<name>/`)"
  , "- Required: `scenario.json`, `races.json`, `jobs.json`, `spells.json`, `items.json`, `enemies.json`, `mazes/*.json`"
  , "- Optional: `events.json`, `assets.json`, `audio.json`, `pictures/<PictureID>.(png|webp|jpg|txt)`, `textures/<theme>/(wall|floor|ceiling|door|secret_door|stairs_up|stairs_down).png`, `audio/<id>.(ogg|mp3|wav)`"
  , "- See `hizardry://examples/mini-crypt` for a complete, minimal working set of JSON files."
  , ""
  , "## 2. Formula Variables & Rules"
  , "- Character variables: `lv`, `hp`, `maxhp`, `ac`, `str`, `iq`, `pie`, `vit`, `agi`, `luk`, `age`, `exp`, `gold`, `marks`, `rips`, `pos`."
  , "- Opponent prefix: `o.` (e.g. `o.lv`, `o.ac`, `o.luk`)."
  , "- Party/encounter variables: `partySize`, `enemyCount`, `floor`, `partyLvSum`, `enemyLvSum`, `demoralized`, `evf.0`..`evf.99`."
  , "- **Important**: The luck variable is ALWAYS `luk` (both in JSON params and in formulas). Never write `luc`."
  , "- Guard dynamic dice faces with `max(1, ...)` so dice like `1d(iq/5)` never evaluate to `1d0`."
  , ""
  , "## 3. Exact Enum Names"
  , "- **Job `battleCommands`**: `\"Fight\"`, `\"Parry\"`, `\"Spell\"`, `\"UseItem\"`, `\"Run\"`, `\"Hide\"`, `\"Ambush\"`, `{\"kind\":\"Dispel\",\"formula\":\"...\"}`, `{\"kind\":\"EnableWhen\",\"cmd\":...,\"when\":\"...\"}`."
  , "- **Enemy `actions`**: `Fight`, `Spelling`, `Breath`, `{\"kind\":\"CallBackup\",\"prob\":\"...\"}`, `Run`."
  , "- **Spell `target`**: `OpponentSingle`, `OpponentGroup`, `OpponentAll`, `AllyOwn`, `AllySingle`, `AllyGroup`, `AllyAll`, `Party`."
  , "- **Spell `effect.kind`**: `Damage`, `Cure`, `Resurrection`, `ChangeParam`, `AddStatusError`, `AddLight`, `CheckLocation`, `MoveLocation`, `IdentifyTrap`, `Event`."
  , "- **Spell `lv`**: integer `1..7`; `Damage` and `IdentifyTrap` cannot enable `InCamp`."
  , "- **Item `itemType`**: `\"Equip\"` or `\"Misc\"`; **Equip `slot`**: `Weapon`, `Shield`, `Helmet`, `Armour`, `Gauntlet`, `Accessory`."
  , "- **Item `usingEffect` / `spEffect`**: `{\"kind\":\"EqSpell\",\"spellId\":N,\"breakProb\":P,\"whenBroken\":\"Lost\"|{\"itemId\":M}}` or `{\"kind\":\"Happens\",\"eventId\":N,...}`."
  , "- **Item `attributes`**: `\"CantDrop\"`, `\"Cursed\"`, `{\"kind\":\"Heal\",\"amount\":N,\"onlyWhenEquip\":true}`."
  , ""
  , "## 4. `scenario.json` Extensible Rules"
  , "- `capabilities`: `uiModes` (`cui`, `gui2d`, `gui3d`), `inputModes` (`direct_key`, `cursor_menu`)."
  , "- `townNames`: optional `{castle, tavern, inn, tradingPost, temple, edgeOfTown, trainingGrounds}` (`{en, jp}`)."
  , "- `formulas`: optional overrides for trap, flee, alignment, temple resurrection/fees, surprise, hide, initiative, STR hit/damage bonuses."
  , "- `innPlans`: optional array of `{key, name, healPerWeek, costPerWeek, daysPerTick}`."
  , ""
  , "## 5. `mazes/*.json` Key Fields"
  , "- Finite floor: `z`, `name`, `origin: [ox, oy]`, `size: [w, h]`, `lines`, optional `theme`, `flagPatches`, `encounters`, `roomBattles`, `rooms` (array of `[x,y]` lists or `{x,y,w,h}` rects)."
  , "- Infinite floor: `z`, `name`, `infinite: true`, `generator` (`periodic_pillars` or `periodic_solid_pillars`), `encounters`."
  ]

eventsAndTrapsGuideText :: String
eventsAndTrapsGuideText = unlines $
  [ "# Hizardry Events DSL (`events.json`) & Chest Traps Reference"
  , ""
  , "## 1. Top-Level Structure of `events.json`"
  , "- `events`: array of `{ \"id\": Int, \"body\": <GameEvent> }`."
  , "- `eventMap`: tile entry triggers `{ \"coord\": [x, y, z], \"eventId\": Int }`."
  , "- `eventMapDir`: directional tile entry `{ \"position\": { \"direction\": \"N\"|\"E\"|\"S\"|\"W\", \"x\": x, \"y\": y, \"z\": z }, \"eventId\": Int }`."
  , "- `eventInspect`: wall/direction inspect triggers `{ \"position\": { ... }, \"eventId\": Int }`."
  , "- `castleReturnEventId`: optional `Int` event ID run whenever the party returns to town/castle (useful for clear/ending checks)."
  , ""
  , "## 2. `GameEvent` Kinds (`body.kind`)"
  , "- **Movement**: `ReturnCastle`, `MoveTo` (`coord`), `StairsToUpper` (`coord`), `StairsToLower` (`coord`)."
  , "- **Text & Prompts**:"
  , "  - `Message` (`text`, optional `pic`), `MessageTime` (`text`, `ms`, optional `pic`)"
  , "  - `FlashMessage` (`text`), `FlashMessageTime` (`text`, `ms`)"
  , "  - `Select` / `Ask` (`text`, optional `pic`, `branches: [{ \"match\": \"y\", \"event\": ... }]`)"
  , "  - `SelectC` / `AskC` (adds `cmd`), `MessageT` / `MessageTimeT` / `SelectT` / `AskT` (adds `targetIndex`)"
  , "  - `SelectItem` (`text`, `branches: [{ \"itemId\": \"<formula>\"|null, \"event\": ... }]`)"
  , "  - `SelectRandom` (`count`, `text`, `choices: [{ \"label\": {en,jp}, \"event\": ... }]`)"
  , "  - `AiTalk` (`profile`, `fallback`): AI-powered free-text NPC dialogue with deterministic classic fallback when AI is OFF/unavailable. `profile` fields: `id` (unique snake_case memory key), `name` (`{en,jp}`), `prompt` (`{en,jp}`), optional `pic`, `persona` (`{en,jp}`), `background` (`{en,jp}`), `forbidden` (`{en,jp}` anti-spoiler rules), `contextRules` (`[{ \"when\": <Condition>, \"fact\": {en,jp} }]`), `actions` (`[{ \"id\": String, \"description\": {en,jp}, optional \"guard\": <Condition>, \"event\": <GameEvent> }]`), optional `returnEventId` (`Int`). `fallback` is a `<GameEvent>` (typically `{\"kind\":\"Reference\",\"eventId\":...}` pointing to a classic `Ask` event) which seamlessly receives the player's text with zero re-prompting when AI is disabled."
  , "  - `AiReact` (`profileEventId`, `situation`, `fallback`): Single-turn AI reaction reusing an existing `AiTalk` event's profile & persistent `npcMemories` (with `actions` disabled for safety). Ideal for `SelectItem` (Give/Show Item) and Fight reactions; inside `SelectItem`, `{item}` in `situation` expands automatically to the shown item's identified name or safe `nameUndetermined` (preventing spoilers). Falls back transparently to `fallback` when AI is OFF/unavailable."
  , "- **Control Flow**:"
  , "  - `Events` (`steps: [<GameEvent>, ...]`) — run sequentially"
  , "  - `Switch` (`cases: [{ \"when\": <Condition>, \"event\": <GameEvent> }]`) — first matching case runs"
  , "  - `Reference` (`eventId`) — call another event by ID"
  , "  - `Escape` — stop and skip remaining tile events (use this on cancel branches instead of `End`!)"
  , "  - `End` — terminate current event block (allows subsequent tile events to run)"
  , "- **Party / Character / Flags** (`target` is `\"Leader\"` or `\"All\"`):"
  , "  - `GetItem` (`target`, `itemId` formula, `identified`, optional `onResult`), `LostItem` (`target`, `itemId`, optional `onResult`), `StripItems` (`target`, `includeDead`)"
  , "  - `GetGold` / `LostGold` / `SetGold` (`target`, `amount` formula)"
  , "  - `ChangeHP` (`target`, `amount`), `ChangeMP` (`target`, `spellKind`: `\"M\"`|`\"P\"`, `levels`: `[1..7]`, `amount`), `ChangeLevel` (`target`, `delta`)"
  , "  - `ChangeJob` (`target`, `jobId`), `LearningSpell` (`target`, `spellId` formula), `ForgetSpell` (`target`, `spellId` int)"
  , "  - `GiveTitle` / `RemoveTitle` (`target`, `title`: `{en, jp}`)"
  , "  - `ChangeEventFlag` (`index`: `0..99`, `value` formula), `ChangeLeader` (`pos`: `F1`..`B6`)"
  , "- **Combat, Spells & Audio**:"
  , "  - `StartBattle` (`enemyId` formula, optional `onWin`, optional `onRun`), `DismissEnemies` (`withRewards`: bool)"
  , "  - `AsSpell` (`spellId` int), `ApplySpellEffect` (`target`, `effect`), `LocateInMaze` (`noTargetMsg`, `promptMsg`)"
  , "  - `PlaySoundEffect` (`id`), `PlayBGM` (`id`, optional `loop`: bool)"
  , "  - Built-in Engine RTP event BGM IDs: `\"title\"`, `\"event_calm\"` (`res/bgm/eventCalm.mp3`), `\"getItem\"` (`res/se/getItem.wav`), `\"fanfare1\"`, `\"fanfare2\"`, `\"inMaze1\"`, `\"inMaze2\"`, `\"inBattle1\"`, plus `\"Ambient\"` (restore floor/place BGM) and `\"TurnOff\"`."
  , "  - Scenarios only need to specify overrides in `audio.json` (e.g. `bgmDefaults.title` -> `\"audio/title.mp3\"`, `bgmMazeFloors`, `bgmBattleBoss`, `bgmEvents`); unlisted tracks automatically inherit from Engine RTP. Dropping `audio/title.(ogg|mp3|wav)` into the scenario also overrides the title BGM by convention."
  , ""
  , "## 3. `Condition` Kinds (`Switch.cases[].when`)"
  , "- `\"Otherwise\"` (or `{\"kind\":\"Otherwise\"}`)"
  , "- `PartyHasItem` (`itemId`, optional `identified`), `PartyHasTitle` (`title`: `{en, jp}`)"
  , "- `PartyExistAlignment` / `PartyNotExistAlignment` (`alignments`: `[\"G\",\"N\",\"E\"]`)"
  , "- `PartyPositionIs` (`positions`: `[Position]`)"
  , "- `LeaderKnowSpell` / `AnyOneKnowSpell` (`spellId`), `LeaderIsJobOf` / `AnyOneIsJobOf` (`jobs`: `[jobId]`)"
  , "- `FormulaCheckParty` / `FormulaCheckLeader` (`formula` evaluating to 0..100% probability; write deterministic checks as `\"(evf.1 >= 1) * 100\"`)"
  , "- `And` / `Or` (`conditions`: `[<Condition>]`)"
  , ""
  , "## 4. Built-In Chest Traps (Engine Standard)"
  , "Trap inspection/disarm success uses Job `inspectTrapAbility` / `disarmTrapAbility` and `scenario.json` `formulas.invokeTrapInspectProb` / `invokeTrapDisarmProb`."
  ] ++ map formatTrapLine Enemy.allTraps
  where
    formatTrapLine t =
      let (en, jp) = case trapName t of
            EnJp e j -> (e, j)
            En e     -> (e, e)
            Jp j     -> (j, j)
      in "- `" ++ show t ++ "` (" ++ en ++ " / " ++ jp ++ ") — aliases: " ++ intercalate ", " (trapAliases t)

miniCryptExampleFiles :: [FilePath]
miniCryptExampleFiles =
  [ "scenario.json"
  , "races.json"
  , "jobs.json"
  , "spells.json"
  , "items.json"
  , "enemies.json"
  , "events.json"
  , "mazes/b1f.json"
  , "mazes/b2f.json"
  , "assets.json"
  , "audio.json"
  ]

-- | Dynamically load the live, test-verified files from @scenarios/mini_crypt/@
--   so example documentation never drifts out of sync with the engine.
loadMiniCryptExampleText :: IO String
loadMiniCryptExampleText = do
  let root = "scenarios/mini_crypt"
  sections <- forM miniCryptExampleFiles $ \rel -> do
    let full = root ++ "/" ++ rel
    ex <- doesFileExist full
    if not ex
      then return Nothing
      else do
        bs <- BS.readFile full
        let body = case TE.decodeUtf8' bs of
                     Right tx -> T.unpack (T.stripEnd tx)
                     Left  _  -> "(binary or non-UTF-8 file)"
        return $ Just $ unlines
          [ "## `" ++ rel ++ "`"
          , "```json"
          , body
          , "```"
          ]
  let present = [ s | Just s <- sections ]
  return $ if null present
    then "# Minimal Scenario Example (`scenarios/mini_crypt/`)\n\n`scenarios/mini_crypt/` was not found relative to the current working directory.\n"
    else unlines
      [ "# Minimal Working Scenario Example (`scenarios/mini_crypt/`)"
      , ""
      , "Loaded live from `scenarios/mini_crypt/` (continuously verified by `stack test` with 0 warnings)."
      , ""
      ] ++ unlines present

-- ==========================================================================
-- MCP Prompts (prompts/list, prompts/get)
-- ==========================================================================

promptArg :: String -> String -> Bool -> JValue
promptArg nm desc req = JObj
  [ "name"        .= JStr nm
  , "description" .= JStr desc
  , "required"    .= JBool req
  ]

promptDef :: String -> String -> [JValue] -> JValue
promptDef nm desc args = JObj
  [ "name"        .= JStr nm
  , "description" .= JStr desc
  , "arguments"   .= JArr args
  ]

promptDefinitions :: JValue
promptDefinitions = JArr
  [ promptDef "create_scenario"
      "Guided end-to-end workflow to design, validate, and playtest a new external Hizardry scenario."
      [ promptArg "scenarioName" "Folder name under scenarios/ (e.g. 'crimson_spire')." False
      , promptArg "theme"        "Optional premise, floor count, or gameplay theme." False
      ]
  , promptDef "design_maze_floor"
      "Guided workflow to design or audit a finite dungeon floor with wall-enclosed rooms, door-adjacent roomBattles, and verified BFS reachability."
      [ promptArg "scenarioPath" "Target scenario path (e.g. 'scenarios/my_dungeon')." False
      , promptArg "floorZ"       "Floor index z (0 = B1F, 1 = B2F, ...)." False
      ]
  , promptDef "playtest_scenario"
      "Guided workflow to validate, launch, and playtest a scenario via MCP tools (balance, rooms, chests, and events)."
      [ promptArg "scenarioPath" "Target scenario path (defaults to scenarios/echoes_of_the_endless)." False
      , promptArg "seed"         "Optional RNG seed for reproducible playtesting." False
      ]
  ]

-- | Build the MCP @prompts/get@ result payload for a named prompt and arguments object.
getPromptContent :: String -> JValue -> Maybe JValue
getPromptContent name args = case name of
  "create_scenario" ->
    let scName = maybe "my_dungeon" id (jLookupStr "scenarioName" args)
        thm    = maybe "(ask the user or propose a cohesive Wizardry-style dungeon premise)" id (jLookupStr "theme" args)
        txt    = unlines
          [ "Create a new external Hizardry scenario under `scenarios/" ++ scName ++ "/`."
          , "Theme / brief: " ++ thm
          , ""
          , "Follow these steps:"
          , "1. Read MCP resources `hizardry://docs/dungeon-design`, `hizardry://docs/scenario-spec`, `hizardry://docs/events-and-traps`, and `hizardry://examples/mini-crypt` (or call `get_authoring_guide`)."
          , "2. Draft `scenario.json`, `races.json`, `jobs.json`, `spells.json`, `items.json`, `enemies.json`, `events.json`, and `mazes/*.json`."
          , "   - Enclose every treasure-hunting room with walls & doors, put `roomBattles` on the tile immediately inside each door, and group multi-door rooms in `rooms`."
          , "   - Use `luk` (never `luc`) in all parameters and formulas, and use `Escape` (not `End`) on cancel branches of tile events."
          , "3. Run `validate_scenario(path: \"scenarios/" ++ scName ++ "\")` until `warningCount == 0`, confirming every finite floor has `unreachableTiles == 0` and `validRoomBattles == roomBattles`."
          , "4. Launch `start_game(scenarioPath: \"scenarios/" ++ scName ++ "\")` and verify town menus, stairs, events, and at least one room battle / treasure chest."
          ]
    in Just $ promptResult "Create a new external Hizardry scenario" txt

  "design_maze_floor" ->
    let scPath = maybe "scenarios/my_dungeon" id (jLookupStr "scenarioPath" args)
        fz     = maybe "0" id (jLookupStr "floorZ" args)
        txt    = unlines
          [ "Design or review floor `z=" ++ fz ++ "` of `" ++ scPath ++ "`."
          , ""
          , "Follow these steps:"
          , "1. Read `hizardry://docs/dungeon-design` for exact ASCII `lines` <-> `(x, y)` coordinate math and room-battle trigger rules (`B /= Passage`)."
          , "2. Inspect the current floor layout, events, and room groups (`get_maze_info` or reading the floor JSON & `events.json`)."
          , "3. Ensure walls enclose every room cleanly, doors serve a clear purpose (room entry, gated vault, shortcut, or one-way), every `roomBattle` sits immediately inside an enterable door, and multi-door rooms are grouped in `rooms`."
          , "4. Run `validate_scenario(path: \"" ++ scPath ++ "\")` and verify `warningCount == 0`, `unreachableTiles == 0`, and `validRoomBattles == roomBattles` for floor `z=" ++ fz ++ "`."
          ]
    in Just $ promptResult "Design and validate a Hizardry maze floor" txt

  "playtest_scenario" ->
    let scPath = maybe "scenarios/echoes_of_the_endless" id (jLookupStr "scenarioPath" args)
        mSeed  = jLookupStr "seed" args
        seedNote = maybe "" (\sd -> " with seed `" ++ sd ++ "`") mSeed
        txt    = unlines
          [ "Playtest `" ++ scPath ++ "`" ++ seedNote ++ " using the Hizardry MCP tools."
          , ""
          , "Follow these steps:"
          , "1. Call `validate_scenario(path: \"" ++ scPath ++ "\")` first and report any warnings or floor stats."
          , "2. Call `start_game(scenarioPath: \"" ++ scPath ++ "\")` and `inspect_database(category: \"summary\")`."
          , "3. Inspect floors with `get_maze_info`, enter the dungeon (or use `teleport` / `update_character` / `give_item` for targeted level testing), and verify room battles, treasure chests, and key events (`inspect_database(category: \"events\")`)."
          , "4. Summarize combat pacing, progression clarity, and any issues found."
          ]
    in Just $ promptResult "Validate and playtest a Hizardry scenario" txt

  _ -> Nothing
  where
    promptResult desc txt = JObj
      [ "description" .= JStr desc
      , "messages" .= JArr
          [ JObj
              [ "role"    .= JStr "user"
              , "content" .= JObj
                  [ "type" .= JStr "text"
                  , "text" .= JStr txt
                  ]
              ]
          ]
      ]
