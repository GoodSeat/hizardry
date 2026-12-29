module MCP.Resources
  ( mcpInstructions
  , resourceDefinitions
  , readResourceContent
  , dungeonDesignGuideText
  , scenarioSpecGuideText
  ) where

import PreludeL
import MCP.Json

-- | Short guidance returned in MCP @initialize@ (@result.instructions@) so any
--   connected AI client knows where to read scenario & dungeon authoring rules.
mcpInstructions :: String
mcpInstructions = unlines
  [ "Hizardry MCP Server (Wizardry-like dungeon RPG engine)."
  , "When creating or editing external scenarios under scenarios/<name>/:"
  , "1. Read MCP resources 'hizardry://docs/dungeon-design' and 'hizardry://docs/scenario-spec' (or call tool 'get_authoring_guide') BEFORE designing maps or JSON files."
  , "2. Room battles (玄室戦闘) are the ONLY source of treasure chests! A roomBattle at (x,y) triggers ONLY when stepping into (x,y) through a Door, SecretDoor, or OneWay face (behind-face /= Passage). Always enclose rooms with walls & doors, place roomBattles on the tile immediately inside each door, and group multi-door rooms in 'rooms'."
  , "3. After every edit, run 'validate_scenario' until warningCount == 0, and verify each floor's 'mazes[]' stats (doors, enclosedRooms, validRoomBattles) before playtesting with 'start_game'."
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
      , "description" .= JStr "Exact JSON schema, allowed formula variables (e.g. 'luk'), spell targets/effects, events ('Escape' vs 'End', 0..100% conditions), and asset conventions for scenarios/<name>/."
      , "mimeType"    .= JStr "text/markdown"
      ]
  ]

readResourceContent :: String -> Maybe (String, String)
readResourceContent uri = case uri of
  "hizardry://docs/dungeon-design" -> Just ("text/markdown", dungeonDesignGuideText)
  "hizardry://docs/scenario-spec"  -> Just ("text/markdown", scenarioSpecGuideText)
  _                                -> Nothing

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
  , "  - North face: `lines[row - 1][col .. col+1]` (`--` wall, `++` door, `ss` secret door, `^^`/`vv` one-way, `  ` passage)"
  , "  - South face: `lines[row + 1][col .. col+1]`"
  , "  - West  face: `lines[row][col - 1]` (`|` wall, `=` door, `S` secret door, `<`/`>` one-way, ` ` passage)"
  , "  - East  face: `lines[row][col + 2]`"
  , "  - Tile notices inside `[col .. col+1]`: `~` Up stairs, `_` Down stairs, `##` Dark zone, `[]` Solid rock (Stone)."
  , ""
  , "## 4. Verification & Design Notes"
  , "- **Enclose every room completely**: Double-check all 4 perimeter sides of every room so walls never accidentally leak into corridors."
  , "- **Give every door a purpose**: Doors typically serve as an entrance to a room (`roomBattles` or event room), a locked/flag-patched gate, a shortcut, or a one-way trap. Avoid leaving stray partition doors with no role."
  , "- **Always verify with `validate_scenario`**: Confirm `warningCount == 0` and inspect `mazes[]` (`doors`, `enclosedRooms`, `roomBattles`, `validRoomBattles`, `roomGroups`) to make sure every intended room battle is reachable."
  ]

scenarioSpecGuideText :: String
scenarioSpecGuideText = unlines
  [ "# Hizardry External Scenario JSON Specification"
  , ""
  , "## 1. Directory Layout (`scenarios/<name>/`)"
  , "- Required: `scenario.json`, `races.json`, `jobs.json`, `spells.json`, `items.json`, `enemies.json`, `mazes/*.json`"
  , "- Optional: `events.json`, `assets.json`, `audio.json`, `pictures/<PictureID>.(png|webp|jpg|txt)`, `textures/<theme>/(wall|floor|ceiling|door|secret_door|stairs_up|stairs_down).png`, `audio/<id>.(ogg|mp3|wav)`"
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
  , "- **Item `itemType`**: `\"Equip\"` or `\"Misc\"`; `usingEffect` / `spEffect` kinds: `\"EqSpell\"` (`spellId`) or `\"Happens\"` (`eventId`)."
  , ""
  , "## 4. `scenario.json` Extensible Rules"
  , "- `capabilities`: `uiModes` (`cui`, `gui2d`, `gui3d`), `inputModes` (`direct_key`, `cursor_menu`)."
  , "- `townNames`: optional `{castle, tavern, inn, tradingPost, temple, edgeOfTown, trainingGrounds}` (`{en, jp}`)."
  , "- `formulas`: optional overrides for trap, flee, alignment, temple resurrection/fees, surprise, hide, initiative, STR hit/damage bonuses."
  , "- `innPlans`: optional array of `{key, name, healPerWeek, costPerWeek, daysPerTick}`."
  , ""
  , "## 5. `events.json` Pitfalls to Avoid"
  , "- Use `{\"kind\": \"Escape\"}` (NOT `End`) to cancel out of a tile event without re-triggering the same tile."
  , "- `FormulaCheckParty` / `FormulaCheckLeader` evaluate as 0..100% probability: write deterministic checks as `\"(evf.1 >= 1) * 100\"`."
  , ""
  , "## 6. `mazes/*.json` Key Fields"
  , "- Finite floor: `z`, `name`, `origin: [ox, oy]`, `size: [w, h]`, `lines`, optional `theme`, `flagPatches`, `encounters`, `roomBattles`, `rooms` (array of `[x,y]` lists or `{x,y,w,h}` rects)."
  , "- Infinite floor: `z`, `name`, `infinite: true`, `generator` (`periodic_pillars` or `periodic_solid_pillars`), `encounters`."
  ]
