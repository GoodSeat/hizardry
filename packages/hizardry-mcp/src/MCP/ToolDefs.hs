module MCP.ToolDefs
  ( toolDefinitions
  ) where

import PreludeL
import MCP.Json

-- ==========================================================================
-- Tool Definitions & MCP Annotations
-- ==========================================================================

data ToolHint = HintReadOnly | HintSessionMutate | HintDiskWrite

annotationsFor :: ToolHint -> JValue
annotationsFor HintReadOnly = JObj
  [ "readOnlyHint"    .= JBool True
  , "destructiveHint" .= JBool False
  , "idempotentHint"  .= JBool True
  , "openWorldHint"   .= JBool False
  ]
annotationsFor HintSessionMutate = JObj
  [ "readOnlyHint"    .= JBool False
  , "destructiveHint" .= JBool False
  , "idempotentHint"  .= JBool False
  , "openWorldHint"   .= JBool False
  ]
annotationsFor HintDiskWrite = JObj
  [ "readOnlyHint"    .= JBool False
  , "destructiveHint" .= JBool True
  , "idempotentHint"  .= JBool True
  , "openWorldHint"   .= JBool False
  ]

prop :: String -> String -> String -> (String, JValue)
prop name typ desc = name .= JObj ["type" .= JStr typ, "description" .= JStr desc]

toolDef :: ToolHint -> String -> String -> [(String, JValue)] -> [String] -> JValue
toolDef hint name desc props req = JObj
  [ "name"        .= JStr name
  , "description" .= JStr desc
  , "annotations" .= annotationsFor hint
  , "inputSchema" .= JObj
      [ "type"       .= JStr "object"
      , "properties" .= JObj props
      , "required"   .= jStrList req
      ]
  ]

toolDefinitions :: JValue
toolDefinitions = JArr
  [ toolDef HintReadOnly "get_authoring_guide"
      "Read the built-in Hizardry scenario authoring, dungeon/room-battle (玄室), events/traps guides, or live mini_crypt example JSON (same content as MCP resources hizardry://docs/* and hizardry://examples/mini-crypt)."
      [ prop "topic" "string" "Optional guide topic: 'dungeon-design', 'scenario-spec', 'events-and-traps', 'mini-crypt', or 'all' (default: all 3 docs)."
      ]
      []
  , toolDef HintReadOnly "list_scenarios"
      "List available scenarios (plain directories and encrypted .hizpack archives under scenarios/, defaulting to scenarios/echoes_of_the_endless)."
      []
      []
  , toolDef HintReadOnly "validate_scenario"
      "Load and validate an external scenario pack (plain directory or .hizpack) from disk, reporting parse errors, broken ID/formula references, unreachable stairs/events/roomBattles, and per-floor door/room summaries."
      [ prop "path" "string" "Path to scenario directory (e.g. 'scenarios/my_dungeon') or .hizpack file."
      , prop "key"  "string" "Optional encryption key for custom-keyed .hizpack files."
      ]
      ["path"]
  , toolDef HintDiskWrite "pack_scenario"
      "Package a plain external scenario directory into a self-contained encrypted .hizpack archive. By default bundles all scenario JSON plus only referenced assets (automatically supplementing missing pictures/AA/textures/audio from shared res/)."
      [ prop "sourceDir"             "string"  "Source scenario directory (e.g. 'scenarios/my_dungeon')."
      , prop "outputPath"            "string"  "Destination .hizpack file path (e.g. 'scenarios/my_dungeon.hizpack')."
      , prop "key"                   "string"  "Optional custom encryption key (defaults to engine standard pack key)."
      , prop "includeUnusedScenario" "boolean" "If true, also include unreferenced asset files under sourceDir (default false)."
      , prop "includeUnusedRtp"      "boolean" "If true, also include unreferenced asset files under res/ (default false)."
      ]
      ["sourceDir", "outputPath"]
  , toolDef HintDiskWrite "create_scenario"
      "Create a new editable plain scenario directory by copying a template (default: scenarios/mini_crypt). Uses the shared ScenarioEditor store so GUI editors see it immediately."
      [ prop "slug"         "string" "New directory slug under scenarios/ (ASCII alphanumeric, '_' or '-')."
      , prop "id"           "string" "Optional scenario ID written to scenario.json (defaults to slug)."
      , prop "title"        "string" "Optional display title for enteringMazeMessage."
      , prop "templatePath" "string" "Optional template scenario directory (defaults to 'scenarios/mini_crypt')."
      ]
      ["slug"]
  , toolDef HintReadOnly "get_scenario_overview"
      "Inspect an editable scenario directory: file list with per-file revision hashes (ETags), maze floor list, live validation warnings, and recent human/AI edit history."
      [ prop "scenarioPath" "string" "Scenario directory path (e.g. 'scenarios/my_dungeon')."
      ]
      ["scenarioPath"]
  , toolDef HintReadOnly "read_scenario_json"
      "Read a JSON file inside an editable scenario directory alongside its current revision hash (ETag) for optimistic concurrency control."
      [ prop "scenarioPath" "string" "Scenario directory path (e.g. 'scenarios/my_dungeon')."
      , prop "file"         "string" "Relative JSON path inside scenario (e.g. 'enemies.json', 'events.json', 'mazes/b1f.json')."
      ]
      ["scenarioPath", "file"]
  , toolDef HintDiskWrite "write_scenario_json"
      "Atomically write a JSON file in an editable scenario directory with locking, optional expectedRevision conflict check, undoable history snapshot (actor='ai'), and instant validation."
      [ prop "scenarioPath"     "string" "Scenario directory path."
      , prop "file"             "string" "Relative JSON path inside scenario (e.g. 'enemies.json')."
      , "content" .= JObj ["description" .= JStr "Full JSON value to write."]
      , prop "expectedRevision" "string" "Optional ETag revision from read_scenario_json to prevent overwriting concurrent human edits."
      , prop "summary"          "string" "Short human-readable summary recorded in edit history."
      ]
      ["scenarioPath", "file", "content"]
  , toolDef HintReadOnly "get_maze_editable"
      "Read a maze floor JSON in structured editable form: decoded cells (n/e/s/w faces + notices), ASCII lines, flagPatches, roomBattles, rooms, encounters, event pins on this floor, validation summary, and revision ETag."
      [ prop "scenarioPath" "string" "Scenario directory path."
      , prop "file"         "string" "Maze file name or relative path (e.g. 'b1f.json' or 'mazes/b1f.json')."
      ]
      ["scenarioPath", "file"]
  , toolDef HintDiskWrite "patch_maze_floor"
      "Atomically patch a maze floor using structured operations (setEdges, setNotices, setCells, resize, flagPatches, roomBattles, rooms, encounters, name, theme, lines) with locking, ETag conflict check, undoable history (actor='ai'), and live validation."
      [ prop "scenarioPath"     "string" "Scenario directory path."
      , prop "file"             "string" "Maze file name or relative path (e.g. 'mazes/b1f.json')."
      , "patch" .= JObj ["type" .= JStr "object", "description" .= JStr "Patch object: optional name, theme, z, resize:{origin,size}, setEdges:[{x,y,dir,face,oneWay?}], setNotices:[{x,y,notices}], setCells:[...], flagPatches, roomBattles, rooms, encounters, lines."]
      , prop "expectedRevision" "string" "Optional ETag revision from get_maze_editable to prevent overwriting concurrent human edits."
      , prop "summary"          "string" "Short human-readable summary recorded in edit history."
      ]
      ["scenarioPath", "file", "patch"]
  , toolDef HintDiskWrite "create_maze_floor"
      "Create a new finite maze floor JSON under mazes/ with outer walls and an initial up-stair at (0,0), recorded in edit history."
      [ prop "scenarioPath" "string"  "Scenario directory path."
      , prop "file"         "string"  "New maze filename (e.g. 'b3f.json' or 'mazes/b3f.json')."
      , prop "z"            "integer" "Floor index (0 = B1F, 1 = B2F, ...)."
      , prop "nameEn"       "string"  "English floor name."
      , prop "nameJp"       "string"  "Japanese floor name."
      , prop "width"        "integer" "Floor width (1..80, default 10)."
      , prop "height"       "integer" "Floor height (1..80, default 10)."
      , prop "theme"        "string"  "Optional dungeon theme name."
      ]
      ["scenarioPath", "file", "z"]
  , toolDef HintReadOnly "list_edit_history"
      "List recent human and AI edit history entries for a scenario directory."
      [ prop "scenarioPath" "string"  "Scenario directory path."
      , prop "limit"        "integer" "Max entries to return (default 25, max 100)."
      ]
      ["scenarioPath"]
  , toolDef HintDiskWrite "rollback_edit"
      "Roll back a scenario file to its state immediately before a given historyId (works for both AI and human edits, and is itself recorded in history)."
      [ prop "scenarioPath" "string" "Scenario directory path."
      , prop "historyId"    "string" "History entry ID from list_edit_history."
      ]
      ["scenarioPath", "historyId"]
  , toolDef HintDiskWrite "upsert_db_entity"
      "Atomically insert or update a single database entity (enemy, item, spell, job, or race) by its 'id' without rewriting the whole file manually, with locking, optional expectedRevision conflict check, undoable history (actor='ai'), and instant validation."
      [ prop "scenarioPath"     "string" "Scenario directory path."
      , prop "category"         "string" "One of: 'enemies', 'items', 'spells', 'jobs', 'races'."
      , "entity" .= JObj ["type" .= JStr "object", "description" .= JStr "Complete JSON object for the entity including its 'id' field."]
      , prop "expectedRevision" "string" "Optional file ETag revision to prevent overwriting concurrent human edits."
      , prop "summary"          "string" "Optional short summary recorded in edit history."
      ]
      ["scenarioPath", "category", "entity"]
  , toolDef HintDiskWrite "delete_db_entity"
      "Atomically delete a single database entity (enemy, item, spell, job, or race) by its 'id', with locking, optional expectedRevision conflict check, undoable history (actor='ai'), and instant validation."
      [ prop "scenarioPath"     "string" "Scenario directory path."
      , prop "category"         "string" "One of: 'enemies', 'items', 'spells', 'jobs', 'races'."
      , "id" .= JObj ["description" .= JStr "Numeric ID (for enemies/items/spells) or string ID (for jobs/races)."]
      , prop "expectedRevision" "string" "Optional file ETag revision to prevent overwriting concurrent human edits."
      , prop "summary"          "string" "Optional short summary recorded in edit history."
      ]
      ["scenarioPath", "category", "id"]
  , toolDef HintReadOnly "list_scenario_assets"
      "List available PictureID images (scenario pictures/ + engine RTP res/pictures/), dungeon textures, audio (BGM/SE), and backgrounds for a scenario."
      [ prop "scenarioPath" "string" "Scenario directory path."
      ]
      ["scenarioPath"]
  , toolDef HintReadOnly "eval_formula"
      "Parse and simulate a Hizardry dice/stat formula (e.g. '3d8+8', '(lv)d10', 'max(5, 80 - agi * 3)') returning min, avg, max, and referenced variables."
      [ prop "expr" "string" "Formula expression string."
      , "vars" .= JObj ["type" .= JStr "object", "description" .= JStr "Optional integer variable bindings (e.g. {\"lv\": 5, \"agi\": 14})."]
      ]
      ["expr"]
  , toolDef HintReadOnly "get_events_editable"
      "Read events.json (all event definitions, eventMap, eventMapDir, eventInspect, castleReturnEventId) alongside its current revision ETag."
      [ prop "scenarioPath" "string" "Scenario directory path."
      ]
      ["scenarioPath"]
  , toolDef HintDiskWrite "upsert_event"
      "Atomically insert or update a single event definition by numeric 'id' in events.json without rewriting the entire file, with locking, optional expectedRevision conflict check, undoable history (actor='ai'), and instant validation."
      [ prop "scenarioPath"     "string"  "Scenario directory path."
      , prop "id"               "integer" "Numeric GameEventID."
      , "body" .= JObj ["type" .= JStr "object", "description" .= JStr "GameEvent JSON object (Message, Select, Switch, Events, StartBattle, AiTalk, etc.)."]
      , prop "expectedRevision" "string"  "Optional events.json ETag revision to prevent overwriting concurrent human edits."
      , prop "summary"          "string"  "Optional short summary recorded in edit history."
      ]
      ["scenarioPath", "id", "body"]
  , toolDef HintDiskWrite "delete_event"
      "Atomically delete an event definition by numeric 'id' from events.json (optionally cleaning up eventMap/eventMapDir/eventInspect hooks pointing to it), with ETag conflict check and undoable history."
      [ prop "scenarioPath"     "string"  "Scenario directory path."
      , prop "id"               "integer" "Numeric GameEventID to delete."
      , prop "cleanHooks"       "boolean" "If true (default), also remove hooks referencing this event ID."
      , prop "expectedRevision" "string"  "Optional events.json ETag revision."
      , prop "summary"          "string"  "Optional short summary."
      ]
      ["scenarioPath", "id"]
  , toolDef HintDiskWrite "set_event_hooks"
      "Atomically update eventMap, eventMapDir, eventInspect, and/or castleReturnEventId in events.json with ETag conflict check, undoable history (actor='ai'), and instant validation."
      [ prop "scenarioPath"     "string" "Scenario directory path."
      , "hooks" .= JObj ["type" .= JStr "object", "description" .= JStr "Object with optional keys: eventMap, eventMapDir, eventInspect, castleReturnEventId (null to clear)."]
      , prop "expectedRevision" "string" "Optional events.json ETag revision."
      , prop "summary"          "string" "Optional short summary."
      ]
      ["scenarioPath", "hooks"]
  , toolDef HintSessionMutate "start_game"
      "Start or restart a Hizardry game session in memory, hot-reloading the scenario pack from disk without restarting MCP."
      [ prop "scenarioPath" "string"  "Optional path to scenario dir or .hizpack (hot-reloads from disk!). Omit or pass '' / 'builtin' for default scenario (scenarios/echoes_of_the_endless)."
      , prop "key"          "string"  "Optional encryption key when loading a custom-keyed .hizpack."
      , prop "seed"         "integer" "Optional RNG seed for deterministic playtesting."
      , prop "language"     "string"  "UI language: 'JPN' or 'ENG'."
      , prop "debugMode"    "boolean" "Enable debugMode (default true)."
      , prop "autoSkipWait" "boolean" "Automatically advance WaitClock events until player input is needed (default true)."
      , prop "logWaitMode"  "string"  "Live viewer WaitClock logging mode: 'messages' (default, deduplicated completed messages), 'all' (every frame including typewriter), or 'off'."
      , prop "loadFile"     "string"  "Optional save file path to load as initial world state."
      ]
      []
  , toolDef HintSessionMutate "send_input"
      "Send a single key or text input to the active game session and return the updated screen and event."
      [ prop "input" "string"  "Key or text to send. Special names: 'ESC', 'ENTER', 'SPACE', 'CLOCK'."
      , prop "raw"   "boolean" "If true, send the exact string as Key without special-name translation."
      ]
      ["input"]
  , toolDef HintSessionMutate "send_inputs"
      "Send a sequence of inputs in order (useful for fast navigation or batch testing) and return the final screen plus event summaries."
      [ "inputs" .= JObj
          [ "type" .= JStr "array"
          , "items" .= JObj ["type" .= JStr "string"]
          , "description" .= JStr "Sequence of inputs (same format as send_input)."
          ]
      , prop "raw" "boolean" "If true, treat each entry as a literal Key string."
      ]
      ["inputs"]
  , toolDef HintSessionMutate "advance_clock"
      "Send Clock events explicitly to step through timed messages or animations."
      [ prop "steps" "integer" "Number of Clock ticks to advance (default 1, max 200)."
      ]
      []
  , toolDef HintReadOnly "get_screen"
      "Render the current game screen as plain UTF-8 text (no ANSI codes) alongside structured Event metadata."
      []
      []
  , toolDef HintReadOnly "get_state"
      "Return structured JSON of the full World state: place, party stats/items/spells, battle enemies, flags, shop stock, options."
      []
      []
  , toolDef HintReadOnly "get_maze_info"
      "Inspect a maze floor: ASCII map, dimensions, event tiles, encounter tiles, room battle tiles, multi-door room groups, and cleared roomBattled tiles."
      [ prop "z" "integer" "Floor index (0 = B1F, 1 = B2F, ...). Defaults to current floor or 0."
      ]
      []
  , toolDef HintReadOnly "inspect_database"
      "Inspect immutable scenario definitions for balance analysis, event debugging, and tuning."
      [ prop "category" "string"  "One of: summary, formulas, enemies, items, spells, events, traps, jobs, races."
      , prop "id"       "integer" "Optional numeric ID to fetch a single enemy, item, spell, event (full body), or trap index."
      ]
      ["category"]
  , toolDef HintSessionMutate "save_snapshot"
      "Save the current in-memory session (including automaton continuation and RNG state) under a name for rollback or A/B testing."
      [ prop "name" "string" "Snapshot name."
      ]
      ["name"]
  , toolDef HintSessionMutate "load_snapshot"
      "Restore a previously saved in-memory snapshot."
      [ prop "name" "string" "Snapshot name."
      ]
      ["name"]
  , toolDef HintReadOnly "list_snapshots"
      "List all saved in-memory snapshot names."
      []
      []
  , toolDef HintDiskWrite "save_to_file"
      "Write the current World state to a standard Hizardry save file."
      [ prop "path" "string" "Destination file path."
      ]
      ["path"]
  , toolDef HintSessionMutate "load_from_file"
      "Load a World state from a standard Hizardry save file and restart at Castle or Edge of Town."
      [ prop "path" "string" "Source file path."
      ]
      ["path"]
  , toolDef HintReadOnly "get_input_log"
      "Return the recorded input sequence for the current session for bug reproduction or regression testing."
      []
      []
  , toolDef HintSessionMutate "replay_inputs"
      "Restart a new game with a given seed and replay an input list to reproduce a state or test a scenario change."
      [ prop "seed"         "integer" "RNG seed for the replay."
      , prop "language"     "string"  "Optional UI language: 'JPN' or 'ENG'."
      , prop "debugMode"    "boolean" "Optional debugMode flag."
      , "inputs" .= JObj
          [ "type" .= JStr "array"
          , "items" .= JObj ["type" .= JStr "string"]
          , "description" .= JStr "Input sequence to replay."
          ]
      ]
      ["seed", "inputs"]
  , toolDef HintSessionMutate "teleport"
      "Jump directly to Castle, Edge of Town, or a maze coordinate with synchronized automaton state (for testing/tuning)."
      [ prop "destination" "string"  "Optional: 'castle', 'edge_of_town', or 'maze' (default 'maze' if x/y/z given)."
      , prop "x"           "integer" "Maze X coordinate."
      , prop "y"           "integer" "Maze Y coordinate."
      , prop "z"           "integer" "Maze floor index (0 = B1F)."
      , prop "direction"   "string"  "Facing direction: 'N', 'E', 'S', or 'W' (default 'N')."
      ]
      []
  , toolDef HintSessionMutate "start_battle"
      "Force an encounter with a specific EnemyID (useful for combat balance testing and drop verification)."
      [ prop "enemyId"      "integer" "Enemy ID to encounter."
      , prop "isRoomBattle" "boolean" "Whether this counts as a room battle (default false)."
      ]
      ["enemyId"]
  , toolDef HintSessionMutate "update_character"
      "Directly modify a character's stats, HP, MP, gold, exp, level, status errors, or full heal (for testing/tuning)."
      [ prop "characterId"     "integer" "Target CharacterID."
      , prop "hp"              "integer" "Set HP."
      , prop "maxhp"           "integer" "Set MaxHP."
      , prop "gold"            "integer" "Set gold."
      , prop "exp"             "integer" "Set experience points."
      , prop "lv"              "integer" "Set level."
      , prop "age"             "integer" "Set age."
      , prop "fullHeal"        "boolean" "If true, restore HP to MaxHP, MP to MaxMP, and clear status errors."
      , prop "clearStatus"     "boolean" "If true, clear all status errors."
      , prop "str"             "integer" "Set strength."
      , prop "iq"              "integer" "Set I.Q."
      , prop "pie"             "integer" "Set piety."
      , prop "vit"             "integer" "Set vitality."
      , prop "agi"             "integer" "Set agility."
      , prop "luk"             "integer" "Set luck."
      ]
      ["characterId"]
  , toolDef HintSessionMutate "give_item"
      "Give an item to a character (respecting or checking the 10-item limit)."
      [ prop "characterId" "integer" "Target CharacterID."
      , prop "itemId"      "integer" "ItemID to grant."
      , prop "identified"  "boolean" "Whether the item is identified (default true)."
      ]
      ["characterId", "itemId"]
  , toolDef HintSessionMutate "remove_item"
      "Remove an item from a character by 0-based inventory index."
      [ prop "characterId" "integer" "Target CharacterID."
      , prop "index"       "integer" "0-based inventory index."
      ]
      ["characterId", "index"]
  , toolDef HintSessionMutate "set_event_flag"
      "Set a global scenario event flag value by index."
      [ prop "index" "integer" "Flag index (>= 0)."
      , prop "value" "integer" "New integer value."
      ]
      ["index", "value"]
  , toolDef HintSessionMutate "set_option"
      "Adjust WorldOption / debug flags on the active session."
      [ prop "language"         "string"  "'JPN' or 'ENG'."
      , prop "minimapType"      "string"  "'Disable', 'Normal', or 'AlwaysN'."
      , prop "hpHealType"       "string"  "'Classic', 'CureWhenInn', or 'CureWhenReturnCastle'."
      , prop "ignoreAlignment"  "boolean" "Allow mixing Good and Evil in party."
      , prop "waitTimeInBattle" "integer" "Battle message wait time in ms (0 = wait for key)."
      , prop "debugMode"        "boolean" "Toggle debugMode."
      , prop "autoSkipWait"     "boolean" "Toggle automatic WaitClock skipping in MCP."
      , prop "logWaitMode"      "string"  "Live viewer WaitClock logging mode: 'messages', 'all', or 'off'."
      ]
      []
  , toolDef HintSessionMutate "set_random_seed"
      "Replace the current World's RNG seed for controlled probability testing."
      [ prop "seed" "integer" "New integer RNG seed."
      ]
      ["seed"]
  ]
