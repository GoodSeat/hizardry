module MCP.Serialize
  ( stripMarkup
  , craphicToText
  , craphicToStyledText
  , renderEventText
  , renderEventTextAndStyle
  , serializeInputType
  , serializeEvent
  , serializePlace
  , serializeCharacter
  , serializeWorldOption
  , serializeWorld
  , serializeMazeInfo
  , serializeDatabase
  , langText
  ) where

import PreludeL
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, find)
import Data.Maybe (fromMaybe)
import qualified Data.Map as Map
import qualified Data.IntMap.Strict as IntMap

import Control.CUI (Craphic (..), Dot (..), Size, fromSGR, len)
import Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Formula as Formula
import qualified Data.Items as Item
import Data.Maze
import Data.PlayEvent
import Data.Primitive
import qualified Data.Spells as Spell
import Data.World
import Engine.GameAuto (InnPlan (..), Scenario (..), ScenarioFormulas (..), nextInputType, runGameState)
import qualified Engine.GameAuto as GA
import Engine.Utils (acOf, mazeInfAt, paramOf, switchL')
import MCP.Json
import UI.CuiRender (cuiRender)

-- | Strip UI highlight markup characters ('^' and '`').
stripMarkup :: String -> String
stripMarkup = filter (\c -> c /= '^' && c /= '`')

langText :: World -> LanguageSet String -> String
langText w = switchL' (language $ worldOption w)

-- | Convert a Craphic buffer into plain UTF-8 text without ANSI codes.
craphicToText :: Size -> Craphic -> String
craphicToText sz g = fst (craphicToStyledText sz g)

-- | Convert a Craphic buffer into (plainText, sgrCodeLines) with 1-to-1 character alignment.
--   Each char in sgrCodeLines corresponds to the same-index char in plainText ('.' = default).
--   Trailing plain (' ', '.') cells are trimmed, while colored background spaces (e.g. minimap)
--   are preserved intact.
craphicToStyledText :: Size -> Craphic -> (String, String)
craphicToStyledText (w, h) g =
  let rows = [trimRight (renderRow r [1..w]) | r <- [1..h]]
      rows' = dropWhileEnd null rows
      txtLines = map (map fst) rows'
      sgrLines = map (map snd) rows'
  in (unlines txtLines, unlines sgrLines)
  where
    renderRow _ []     = []
    renderRow r (c:cs) =
      let dot1 = at g (c, r)
          dot2 = at g (c + 1, r)
          dot  = if len (show dot1) > 1 && dot2 /= NoDraw then Draw ' ' else dot1
      in case dot of
           Blank          -> (' ', '.')       : renderRow r cs
           Draw ch        -> (ch,  '.')       : renderRow r cs
           DrawSGR ch sgr -> (ch, fromSGR sgr) : renderRow r cs
           NoDraw         -> renderRow r cs
    trimRight = dropWhileEnd (== (' ', '.'))

-- | Render a game Event into plain text using the existing cuiRender layout.
renderEventText :: Scenario -> (Maybe PictureInf -> Craphic) -> Event -> World -> IO String
renderEventText s picOf ev w = fst <$> renderEventTextAndStyle s picOf ev w

-- | Render a game Event into (plainText, sgrCodeLines) preserving all CUI ANSI/SGR colors.
renderEventTextAndStyle :: Scenario -> (Maybe PictureInf -> Craphic) -> Event -> World -> IO (String, String)
renderEventTextAndStyle _ _ Exit _       = return ("(game exited)", replicate 13 '.')
renderEventTextAndStyle _ _ (Resume _) _ = return ("(resume event)", replicate 14 '.')
renderEventTextAndStyle s picOf ev w = do
  ref <- newIORef mempty
  let rm _ g = writeIORef ref g
  cuiRender rm picOf s ev w
  g <- readIORef ref
  return (craphicToStyledText (77, 42) g)

-- ==========================================================================
-- Input / Event
-- ==========================================================================

serializeInputType :: InputType -> JValue
serializeInputType SingleKey =
  JObj ["kind" .= JStr "single_key"]
serializeInputType SequenceKey =
  JObj ["kind" .= JStr "sequence_key"]
serializeInputType (WaitClock n) =
  JObj ["kind" .= JStr "wait_clock", "ms" .= jIntVal n, "skippable" .= JBool (n < 0)]

serializeSE :: SEType -> String
serializeSE NoSE         = "NoSE"
serializeSE (EventSE s)  = "EventSE:" ++ s
serializeSE se           = show se

serializeBGM :: BGMType -> String
serializeBGM Ambient           = "Ambient"
serializeBGM (EventBGM s)      = "EventBGM:" ++ s
serializeBGM (EventBGMOnce s)  = "EventBGMOnce:" ++ s
serializeBGM bgm               = show bgm

serializeMenuOption :: MenuOption -> JValue
serializeMenuOption o = JObj
  [ "key"       .= JStr (optKey o)
  , "label"     .= JStr (optLabel o)
  , "enabled"   .= JBool (optEnabled o)
  , "isDefault" .= JBool (optDefault o)
  ]

serializeDisplay :: Display -> JValue
serializeDisplay d = jObjClean
  [ ("messageBox" , JStr . stripMarkup <$> messageBox d)
  , ("commandBox" , JStr . stripMarkup <$> commandBox d)
  , ("flashBox"   , JStr . stripMarkup <$> flashBox d)
  , ("waitTime"      , jIntVal <$> waitTime d)
  , ("needPhrase"    , Just (JBool (needPhrase d)))
  , ("phrasePrefill" , JStr <$> phrasePrefill d)
  , ("hasPicture"    , Just (JBool (picture d /= Nothing)))
  , ("typeSE"     , Just (JStr (serializeSE (typeSE d))))
  , ("typeBGM"    , Just (JStr (serializeBGM (typeBGM d))))
  , ("promptMode" , Just (JStr (show (promptMode d))))
  , ("menuOptions", if null (menuOptions d) then Nothing else Just (JArr (map serializeMenuOption (menuOptions d))))
  ]

serializeEvent :: Event -> JValue
serializeEvent ev = case ev of
  None -> JObj
    [ "type" .= JStr "None"
    , "inputType" .= serializeInputType (nextInputType ev)
    ]
  Exit -> JObj
    [ "type" .= JStr "Exit"
    ]
  SaveGame slot tag -> JObj
    [ "type" .= JStr "SaveGame"
    , "slot" .= jIntVal slot
    , "tag"  .= JStr tag
    , "inputType" .= serializeInputType (nextInputType ev)
    ]
  LoadGame slot -> JObj
    [ "type" .= JStr "LoadGame"
    , "slot" .= jIntVal slot
    , "inputType" .= serializeInputType (nextInputType ev)
    ]
  General d -> JObj
    [ "type" .= JStr "General"
    , "display" .= serializeDisplay d
    , "inputType" .= serializeInputType (nextInputType ev)
    ]
  ShowStatus cid his d -> JObj
    [ "type" .= JStr "ShowStatus"
    , "characterId" .= jIntVal (characterId cid)
    , "highlightItems" .= jMaybe (JArr . map (JStr . itemPosToText)) his
    , "display" .= serializeDisplay d
    , "inputType" .= serializeInputType (nextInputType ev)
    ]
  ShowMap msg (dx, dy) z mark -> JObj
    [ "type" .= JStr "ShowMap"
    , "message" .= JStr (stripMarkup msg)
    , "offset" .= JObj ["dx" .= jIntVal dx, "dy" .= jIntVal dy]
    , "z" .= jIntVal z
    , "showMark" .= JBool mark
    , "inputType" .= serializeInputType (nextInputType ev)
    ]
  Resume _ -> JObj
    [ "type" .= JStr "Resume"
    , "inputType" .= serializeInputType (nextInputType ev)
    ]

-- ==========================================================================
-- World / Characters / Enemies
-- ==========================================================================

serializePosition :: Position -> JValue
serializePosition p = JObj
  [ "direction" .= JStr (show (direction p))
  , "x" .= jIntVal (x p)
  , "y" .= jIntVal (y p)
  , "z" .= jIntVal (z p)
  ]

serializePlace :: Place -> JValue
serializePlace p = case p of
  InCastle               -> JObj ["name" .= JStr "InCastle"]
  Tavern                 -> JObj ["name" .= JStr "Tavern"]
  Inn                    -> JObj ["name" .= JStr "Inn"]
  TradingPost            -> JObj ["name" .= JStr "TradingPost"]
  Temple                 -> JObj ["name" .= JStr "Temple"]
  InEdgeOfTown           -> JObj ["name" .= JStr "InEdgeOfTown"]
  TrainingGrounds        -> JObj ["name" .= JStr "TrainingGrounds"]
  EnteringMaze           -> JObj ["name" .= JStr "EnteringMaze"]
  TotalAnnihilation      -> JObj ["name" .= JStr "TotalAnnihilation"]
  InMaze pos             -> JObj ["name" .= JStr "InMaze", "position" .= serializePosition pos]
  InBattle pos ess       -> JObj ["name" .= JStr "InBattle", "position" .= serializePosition pos, "enemyGroups" .= jIntVal (length ess)]
  FindTreasureChest pos opened ->
    JObj ["name" .= JStr "FindTreasureChest", "position" .= serializePosition pos, "opened" .= JBool opened]
  Camping pos title      ->
    JObj ["name" .= JStr "Camping", "position" .= serializePosition pos, "title" .= JStr title]

serializeParam :: Parameter -> JValue
serializeParam p = JObj
  [ "str" .= jIntVal (strength p)
  , "iq"  .= jIntVal (iq p)
  , "pie" .= jIntVal (piety p)
  , "vit" .= jIntVal (vitality p)
  , "agi" .= jIntVal (agility p)
  , "luk" .= jIntVal (luck p)
  ]

serializeStatusError :: StatusError -> JValue
serializeStatusError (Command s) = JStr s
serializeStatusError se          = JStr (show se)

serializeItemEntry :: Scenario -> World -> [Int] -> (Int, ItemInf) -> JValue
serializeItemEntry s w eqIndices (idx, inf@(ItemInf iid isId)) =
  let mDef = Map.lookup iid (GA.items s)
      nm   = maybe "" (langText w . Item.name) mDef
      unm  = maybe "" (langText w . Item.nameUndetermined) mDef
      slot = if idx < 10 then itemPosToText (toEnum idx) else show idx
  in JObj
    [ "slot" .= JStr slot
    , "index" .= jIntVal idx
    , "itemId" .= jIntVal (itemId iid)
    , "name" .= JStr nm
    , "nameUndetermined" .= JStr unm
    , "identified" .= JBool isId
    , "equipped" .= JBool (idx `elem` eqIndices)
    , "canEquip" .= JBool (maybe False (\d -> canEquip' d) mDef)
    ]
  where
    canEquip' d = Item.itemType d == Item.Equip

serializeCharacter :: Scenario -> World -> CharacterID -> Chara.Character -> JValue
serializeCharacter s w cid c =
  let acVal = case runGameState s w (acOf (Left c)) of
        (Right v, _) -> v
        _            -> 99
      effParam = case runGameState s w (paramOf (Left c)) of
        (Right v, _) -> v
        _            -> Chara.param c
      eqIndices = map fromEnum (equipPoss c)
      itemList = map (serializeItemEntry s w eqIndices) (zip [0..] (Chara.items c))
      spellList = [ JObj
                      [ "spellId" .= jIntVal (spellId sid)
                      , "name" .= JStr (maybe "" Spell.name (Map.lookup sid (GA.spells s)))
                      , "kind" .= JStr (maybe "" (show . Spell.kind) (Map.lookup sid (GA.spells s)))
                      , "lv" .= jMaybe (jIntVal . Spell.lv) (Map.lookup sid (GA.spells s))
                      ]
                  | sid <- Chara.spells c
                  ]
      nextLvExp = totalExpToLv (Chara.job c) (Chara.lv c + 1)
      mBattleCmd = case [cmd | Command cmd <- Chara.statusErrors c] of
        (cmd:_) -> Just cmd
        []      -> Nothing
      realStatusErrs = filter (not . (`areSameStatusError` Command "")) (Chara.statusErrors c)
      localizedStatus = langText w (EnJp (toStatusTextEN realStatusErrs) (toStatusText realStatusErrs))
  in JObj
    [ "id" .= jIntVal (characterId cid)
    , "name" .= JStr (Chara.name c)
    , "race" .= JStr (raceID (Chara.race c))
    , "job" .= JStr (jobID (Chara.job c))
    , "alignment" .= JStr (show (Chara.alignment c))
    , "lv" .= jIntVal (Chara.lv c)
    , "effectiveLv" .= jIntVal (lvOf c)
    , "exp" .= jIntVal (Chara.exp c)
    , "nextLvExp" .= jIntVal nextLvExp
    , "canLevelUp" .= JBool (Chara.exp c >= nextLvExp)
    , "gold" .= jIntVal (Chara.gold c)
    , "hp" .= jIntVal (Chara.hp c)
    , "maxhp" .= jIntVal (Chara.maxhp c)
    , "ac" .= jIntVal acVal
    , "age" .= jIntVal (Chara.age c)
    , "days" .= jIntVal (Chara.days c)
    , "marks" .= jIntVal (Chara.marks c)
    , "rips" .= jIntVal (Chara.rips c)
    , "baseParam" .= serializeParam (Chara.param c)
    , "effectiveParam" .= serializeParam effParam
    , "statusErrors" .= JArr (map serializeStatusError (Chara.statusErrors c))
    , "statusText" .= JStr localizedStatus
    , "battleCommand" .= jMaybe JStr mBattleCmd
    , "mp" .= JObj
        [ "mage"   .= JArr (map jIntVal (fst (Chara.mp c)))
        , "priest" .= JArr (map jIntVal (snd (Chara.mp c)))
        ]
    , "maxmp" .= JObj
        [ "mage"   .= JArr (map jIntVal (fst (Chara.maxmp c)))
        , "priest" .= JArr (map jIntVal (snd (Chara.maxmp c)))
        ]
    , "items" .= JArr itemList
    , "spells" .= JArr spellList
    , "titles" .= JArr (map JStr (Chara.titles c))
    ]

serializeEnemyInstance :: World -> Enemy.Instance -> JValue
serializeEnemyInstance w ei =
  let def = Enemy.define ei
  in JObj
    [ "noId" .= jIntVal (Enemy.noID ei)
    , "enemyId" .= jIntVal (enemyID (Enemy.id ei))
    , "name" .= JStr (langText w (Enemy.name def))
    , "nameUndetermined" .= JStr (langText w (Enemy.nameUndetermined def))
    , "determined" .= JBool (Enemy.determined ei)
    , "hp" .= jIntVal (Enemy.hp ei)
    , "maxhp" .= jIntVal (Enemy.maxhp ei)
    , "lv" .= jIntVal (Enemy.lv def)
    , "ac" .= jIntVal (Enemy.ac def + deltaAC (Enemy.modParam ei))
    , "statusErrors" .= JArr (map serializeStatusError (Enemy.statusErrors ei))
    , "maybeDropItem" .= JBool (Enemy.maybeDropItem ei)
    ]

serializeBattleEnemies :: World -> Place -> JValue
serializeBattleEnemies w (InBattle _ ess) =
  JArr [ JObj
           [ "line" .= jIntVal lineNo
           , "count" .= jIntVal (length es)
           , "activeCount" .= jIntVal (length (filter (null . Enemy.statusErrors) es))
           , "instances" .= JArr (map (serializeEnemyInstance w) es)
           ]
       | (lineNo, es) <- zip [1..] ess
       ]
serializeBattleEnemies _ _ = JNull

serializeWorldOption :: WorldOption -> JValue
serializeWorldOption o = JObj
  [ "effectDumapic" .= JStr (show (effectDumapic o))
  , "minimapType" .= JStr (show (minimapType o))
  , "hpHealType" .= JStr (show (hpHealType o))
  , "ignoreAlignment" .= JBool (ignoreAlignment o)
  , "switchSE" .= JBool (switchSE o)
  , "switchBGM" .= JBool (switchBGM o)
  , "waitTimeInBattle" .= jIntVal (waitTimeInBattle o)
  , "language" .= JStr (show (language o))
  , "preferredUI" .= JStr (show (preferredUI o))
  , "preferredInput" .= JStr (show (preferredInput o))
  ]

serializeWorld :: Scenario -> World -> JValue
serializeWorld s w =
  let partyChars =
        [ serializeCharacter s w cid c
        | cid <- party w
        , Just c <- [Map.lookup cid (allCharacters w)]
        ]
      tavernList =
        [ JObj
            [ "id" .= jIntVal (characterId cid)
            , "name" .= JStr (maybe "" Chara.name (Map.lookup cid (allCharacters w)))
            , "job" .= JStr (maybe "" (jobID . Chara.job) (Map.lookup cid (allCharacters w)))
            , "lv" .= jMaybe (jIntVal . Chara.lv) (Map.lookup cid (allCharacters w))
            , "statusErrors" .= JArr (maybe [] (map serializeStatusError . Chara.statusErrors) (Map.lookup cid (allCharacters w)))
            ]
        | cid <- inTavernMember w
        ]
      mazeMemberList =
        [ JObj
            [ "id" .= jIntVal (characterId cid)
            , "name" .= JStr (maybe "" Chara.name (Map.lookup cid (allCharacters w)))
            , "position" .= serializePosition pos
            ]
        | (cid, pos) <- inMazeMember w
        ]
      shopList =
        [ JObj
            [ "itemId" .= jIntVal (itemId iid)
            , "name" .= JStr (maybe "" (langText w . Item.name) (Map.lookup iid (GA.items s)))
            , "stock" .= jIntVal stock
            , "price" .= jMaybe (jIntVal . Item.valueInShop) (Map.lookup iid (GA.items s))
            ]
        | (iid, stock) <- Map.toList (shopItems w)
        ]
      nonZeroFlags =
        [ JObj ["index" .= jIntVal idx, "value" .= jIntVal val]
        | (idx, val) <- IntMap.toAscList (eventFlags w)
        , val /= 0
        ]
      visited = [JObj ["x" .= jIntVal vx, "y" .= jIntVal vy, "z" .= jIntVal vz]
                | ((vx, vy, vz), True) <- Map.toList (visitHistory w)]
      roomBat = [JObj ["x" .= jIntVal rx, "y" .= jIntVal ry, "z" .= jIntVal rz]
                | (rx, ry, rz) <- roomBattled w]
      itemComp = [JObj ["itemId" .= jIntVal (itemId iid), "identified" .= JBool isId, "obtained" .= jIntVal cnt]
                 | (iid, (isId, cnt)) <- Map.toList (itemCompendium w)]
      enemyComp = [JObj ["enemyId" .= jIntVal (enemyID eid), "determined" .= JBool isDet, "encountered" .= jIntVal enc, "defeated" .= jIntVal def]
                  | (eid, (isDet, enc, def)) <- Map.toList (enemyCompendium w)]
  in JObj
    [ "scenario" .= JStr (scenarioName s)
    , "place" .= serializePlace (place w)
    , "party" .= JArr partyChars
    , "enemies" .= serializeBattleEnemies w (place w)
    , "partyLight" .= jIntVal (partyLight w)
    , "partyLightSuper" .= jIntVal (partyLight' w)
    , "globalTime" .= jIntVal (globalTime w)
    , "inTavernMember" .= JArr tavernList
    , "inMazeMember" .= JArr mazeMemberList
    , "shopItems" .= JArr shopList
    , "roomBattled" .= JArr roomBat
    , "visitedCount" .= jIntVal (length visited)
    , "nonZeroEventFlags" .= JArr nonZeroFlags
    , "itemCompendium" .= JArr itemComp
    , "enemyCompendium" .= JArr enemyComp
    , "worldOption" .= serializeWorldOption (worldOption w)
    , "guideOn" .= JBool (guideOn w)
    , "statusOn" .= JBool (statusOn w)
    , "debugMode" .= JBool (debugMode w)
    , "recentDebugMessages" .= jStrList (take 20 (debugMessage w))
    ]

-- ==========================================================================
-- Maze Info
-- ==========================================================================

serializeMazeInfo :: Scenario -> World -> Maybe Int -> JValue
serializeMazeInfo s w mZ =
  let curPos = case place w of
        InMaze p              -> Just p
        InBattle p _          -> Just p
        FindTreasureChest p _ -> Just p
        Camping p _           -> Just p
        _                     -> Nothing
      targetZ = fromMaybe (maybe 0 z curPos) mZ
      mInfo = case runGameState s w (mazes s targetZ) of
        (Right (Just inf), _) -> Just inf
        _                     -> Nothing
  in case mInfo of
    Nothing -> JObj ["error" .= JStr ("no maze at z=" ++ show targetZ)]
    Just (mName, mSize, mz) ->
      let viewPos = fromMaybe (Position Data.Maze.N 0 0 targetZ) curPos
          asciiLines = case mSize of
            Just sz -> showMaze sz viewPos mz
            Nothing ->
              let w' = 15
                  h' = 15
                  sz = ((x viewPos - w' `div` 2, y viewPos - h' `div` 2), (w', h'))
              in showMaze sz viewPos mz
          sizeJson = case mSize of
            Just ((x0, y0), (mw, mh)) -> JObj
              [ "originX" .= jIntVal x0
              , "originY" .= jIntVal y0
              , "width"   .= jIntVal mw
              , "height"  .= jIntVal mh
              ]
            Nothing -> JStr "infinite"
          evCoords =
            [ JObj ["x" .= jIntVal ex, "y" .= jIntVal ey, "z" .= jIntVal ez, "eventId" .= jIntVal (mazeEventID eid)]
            | ((ex, ey, ez), eid) <- Map.toList (eventMap s)
            , ez == targetZ
            ]
          evDirCoords =
            [ JObj ["position" .= serializePosition p, "eventId" .= jIntVal (mazeEventID eid)]
            | (p, eid) <- Map.toList (eventMapDir s)
            , z p == targetZ
            ]
          evInspectCoords =
            [ JObj ["position" .= serializePosition p, "eventId" .= jIntVal (mazeEventID eid)]
            | (p, eid) <- Map.toList (eventInspect s)
            , z p == targetZ
            ]
          -- Sample encounter / room battle tiles for finite mazes
          (encTiles, rbTiles) = case mSize of
            Just ((x0, y0), (mw, mh)) ->
              let coords = [(cx, cy, targetZ) | cx <- [x0 .. x0 + mw - 1], cy <- [y0 .. y0 + mh - 1]]
                  enc = [ JObj
                            [ "x" .= jIntVal cx, "y" .= jIntVal cy
                            , "prob" .= jIntVal prob
                            , "enemyIds" .= JArr (map (jIntVal . enemyID) eids)
                            ]
                        | c@(cx, cy, _) <- coords
                        , Just (prob, eids) <- [encountMap s c]
                        ]
                  rb  = [ JObj
                            [ "x" .= jIntVal cx, "y" .= jIntVal cy
                            , "prob" .= jIntVal prob
                            , "enemyIds" .= JArr (map (jIntVal . enemyID) eids)
                            ]
                        | c@(cx, cy, _) <- coords
                        , Just (prob, eids) <- [roomBattleMap s c]
                        ]
              in (enc, rb)
            Nothing -> ([], [])
      in JObj
        [ "z" .= jIntVal targetZ
        , "name" .= JStr mName
        , "size" .= sizeJson
        , "asciiMap" .= JStr (unlines asciiLines)
        , "events" .= JArr evCoords
        , "directionalEvents" .= JArr evDirCoords
        , "inspectEvents" .= JArr evInspectCoords
        , "encounters" .= JArr encTiles
        , "roomBattles" .= JArr rbTiles
        ]

-- ==========================================================================
-- Scenario Database
-- ==========================================================================

serializeDatabase :: Scenario -> World -> String -> Maybe Int -> JValue
serializeDatabase s w category mId = case category of
  "summary" ->
    let caps = GA.scenarioCapabilities (GA.scenarioOption s)
    in JObj
    [ "scenarioName" .= JStr (scenarioName s)
    , "scenarioVersion" .= JArr (map jIntVal (scenarioVersion s))
    , "enemyCount" .= jIntVal (Map.size (enemies s))
    , "itemCount" .= jIntVal (Map.size (GA.items s))
    , "spellCount" .= jIntVal (Map.size (GA.spells s))
    , "jobCount" .= jIntVal (length (jobs s))
    , "raceCount" .= jIntVal (length (races s))
    , "capabilities" .= JObj
        [ "supportedUIModes"    .= jStrList (map show (GA.supportedUIModes caps))
        , "defaultUIMode"       .= JStr (show (GA.defaultUIMode caps))
        , "supportedInputModes" .= jStrList (map show (GA.supportedInputModes caps))
        , "defaultInputMode"    .= JStr (show (GA.defaultInputMode caps))
        ]
    , "formulas" .= serializeFormulas (scenarioFormulas s)
    ]
  "formulas" -> serializeFormulas (scenarioFormulas s)
  "enemies" -> case mId of
    Just i -> case Map.lookup (EnemyID i) (enemies s) of
      Just def -> serializeEnemyDef w (EnemyID i) def
      Nothing  -> JObj ["error" .= JStr ("enemy not found: " ++ show i)]
    Nothing -> JArr [serializeEnemyDef w eid def | (eid, def) <- Map.toList (enemies s)]
  "items" -> case mId of
    Just i -> case Map.lookup (ItemID i) (GA.items s) of
      Just def -> serializeItemDef w (ItemID i) def
      Nothing  -> JObj ["error" .= JStr ("item not found: " ++ show i)]
    Nothing -> JArr [serializeItemDef w iid def | (iid, def) <- Map.toList (GA.items s)]
  "spells" -> case mId of
    Just i -> case Map.lookup (SpellID i) (GA.spells s) of
      Just def -> serializeSpellDef w (SpellID i) def
      Nothing  -> JObj ["error" .= JStr ("spell not found: " ++ show i)]
    Nothing -> JArr [serializeSpellDef w sid def | (sid, def) <- Map.toList (GA.spells s)]
  "jobs" -> JArr [serializeJobDef w j | j <- jobs s]
  "races" -> JArr [serializeRaceDef w r | r <- races s]
  other -> JObj ["error" .= JStr ("unknown category: " ++ other ++ " (expected: summary|formulas|enemies|items|spells|jobs|races)")]

serializeFormulas :: ScenarioFormulas -> JValue
serializeFormulas f = JObj
  [ "invokeTrapInspectProb"   .= JStr (show (invokeTrapInspectProb f))
  , "invokeTrapDisarmProb"    .= JStr (show (invokeTrapDisarmProb f))
  , "fleeSucceedProb"         .= JStr (show (fleeSucceedProb f))
  , "changeAlignmentProb"     .= JStr (show (changeAlignmentProb f))
  , "templeResurrectDeadProb" .= JStr (show (templeResurrectDeadProb f))
  , "templeResurrectAshProb"  .= JStr (show (templeResurrectAshProb f))
  , "templeFeeDead"           .= JStr (show (templeFeeDead f))
  , "templeFeeAsh"            .= JStr (show (templeFeeAsh f))
  , "templeFeeStoned"         .= JStr (show (templeFeeStoned f))
  , "templeFeeParalysis"      .= JStr (show (templeFeeParalysis f))
  , "partySurpriseProb"       .= JStr (show (partySurpriseProb f))
  , "enemySurpriseProb"       .= JStr (show (enemySurpriseProb f))
  , "hideSucceedProb"         .= JStr (show (hideSucceedProb f))
  , "initiativeFormula"       .= JStr (show (initiativeFormula f))
  , "strHitBonus"             .= JStr (show (strHitBonus f))
  , "strDamageBonus"          .= JStr (show (strDamageBonus f))
  , "innPlans"                .= JArr
      [ JObj
          [ "key"         .= JStr (innPlanKey p)
          , "healPerWeek" .= jIntVal (innPlanHealPerWeek p)
          , "costPerWeek" .= jIntVal (innPlanCostPerWeek p)
          , "daysPerTick" .= jIntVal (innPlanDaysPerTick p)
          ]
      | p <- innPlans f
      ]
  ]

serializeEnemyDef :: World -> EnemyID -> Enemy.Define -> JValue
serializeEnemyDef w eid d = JObj
  [ "enemyId" .= jIntVal (enemyID eid)
  , "name" .= JStr (langText w (Enemy.name d))
  , "nameUndetermined" .= JStr (langText w (Enemy.nameUndetermined d))
  , "lv" .= jIntVal (Enemy.lv d)
  , "hpFormula" .= JStr (show (Enemy.hpFormula d))
  , "ac" .= jIntVal (Enemy.ac d)
  , "exp" .= jIntVal (Enemy.exp d)
  , "param" .= serializeParam (Enemy.param d)
  , "friendlyProb" .= jIntVal (Enemy.friendlyProb d)
  , "numOfOccurrences" .= JStr (show (Enemy.numOfOccurrences d))
  , "healPerTurn" .= jIntVal (Enemy.healPerTurn d)
  , "enableRun" .= JBool (Enemy.enableRun d)
  , "dropGold" .= JStr (show (Enemy.dropGold d))
  , "dropItem" .= JArr [JObj ["prob" .= jIntVal p, "itemFormula" .= JStr (show f)] | (p, f) <- Enemy.dropItem d]
  , "actions" .= jStrList (map show (Enemy.actions d))
  , "attrLabels" .= jStrList (map enemyLabel (Enemy.attrLabels d))
  ]

serializeItemDef :: World -> ItemID -> Item.Define -> JValue
serializeItemDef w iid d = JObj
  [ "itemId" .= jIntVal (itemId iid)
  , "name" .= JStr (langText w (Item.name d))
  , "nameUndetermined" .= JStr (langText w (Item.nameUndetermined d))
  , "itemType" .= JStr (show (Item.itemType d))
  , "valueInShop" .= jIntVal (Item.valueInShop d)
  , "itemLv" .= jIntVal (Item.itemLv d)
  , "enableToEquip" .= JStr (show (Item.enableToEquip d))
  , "enableToUse" .= JStr (show (Item.enableToUse d))
  , "equipType" .= JStr (show (Item.equipType d))
  , "attributes" .= jStrList (map show (Item.attributes d))
  , "usingEffect" .= JStr (show (Item.usingEffect d))
  , "spEffect" .= JStr (show (Item.spEffect d))
  , "information" .= JStr (langText w (fst (Item.itemInformation d)))
  ]

serializeSpellDef :: World -> SpellID -> Spell.Define -> JValue
serializeSpellDef w sid d = JObj
  [ "spellId" .= jIntVal (spellId sid)
  , "name" .= JStr (Spell.name d)
  , "kind" .= JStr (show (Spell.kind d))
  , "lv" .= jIntVal (Spell.lv d)
  , "target" .= JStr (show (Spell.target d))
  , "effect" .= JStr (show (Spell.effect d))
  , "enableIn" .= jStrList (map show (Spell.enableIn d))
  , "information" .= JStr (langText w (Spell.information d))
  ]

serializeJobDef :: World -> Job -> JValue
serializeJobDef w j = JObj
  [ "jobId" .= JStr (jobID j)
  , "jobName" .= JStr (langText w (jobName j))
  , "enableAlignments" .= jStrList (map show (enableAlignments j))
  , "needParameter" .= serializeParam (needParameter j)
  , "fightTryCount" .= JStr (show (fightTryCount j))
  , "fightHitBonus" .= JStr (show (fightHitBonus j))
  , "baseAC" .= JStr (show (baseAC j))
  , "hpFormula" .= JStr (show (hpFormula j))
  , "inspectTrapAbility" .= JStr (show (inspectTrapAbility j))
  , "disarmTrapAbility" .= JStr (show (disarmTrapAbility j))
  , "lvupExps" .= JArr (map jIntVal (take 20 (lvupExps j)))
  ]

serializeRaceDef :: World -> Race -> JValue
serializeRaceDef w r = JObj
  [ "raceId" .= JStr (raceID r)
  , "raceName" .= JStr (langText w (raceName r))
  , "initialParam" .= serializeParam (initialParam r)
  , "maxParam" .= serializeParam (maxParam r)
  , "initialBonus" .= JStr (show (initialBonus r))
  ]
