module MCP.Serialize
  ( stripMarkup
  , craphicToText
  , craphicToStyledText
  , renderEventText
  , renderEventTextAndStyle
  , serializeInputType
  , serializeAiNpcRequest
  , parseAiNpcResponseJson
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
import qualified Data.GameEvent as GE
import qualified Data.Items as Item
import Data.Maze
import Data.PlayEvent
import Data.Primitive
import qualified Data.Spells as Spell
import Data.World
import Engine.GameAuto (InnPlan (..), Scenario (..), ScenarioFormulas (..), TownNames (..), nextInputType, runGameState)
import qualified Engine.GameAuto as GA
import Engine.InTreasureChest (trapAliases, trapName)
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

serializeAiNpcRequest :: AiNpcRequest -> JValue
serializeAiNpcRequest req = JObj
  [ "npcId"         .= JStr (airNpcId req)
  , "npcName"       .= JStr (airNpcName req)
  , "persona"       .= JStr (airPersona req)
  , "background"    .= JStr (airBackground req)
  , "forbidden"     .= JStr (airForbidden req)
  , "worldFacts"    .= jStrList (airWorldFacts req)
  , "memorySummary" .= JStr (airMemorySummary req)
  , "recentTurns"   .= JArr [ JObj ["player" .= JStr p, "npc" .= JStr n] | (p, n) <- airRecentTurns req ]
  , "actions"       .= JArr [ JObj ["id" .= JStr aid, "description" .= JStr desc] | (aid, desc) <- airActions req ]
  , "language"      .= JStr (airLanguage req)
  , "playerText"    .= JStr (airPlayerText req)
  ]

parseAiNpcResponseJson :: JValue -> AiNpcResponse
parseAiNpcResponseJson jv =
  let rep   = fromMaybe "" (jLookupStr "reply" jv)
      mAct  = case jLookupStr "action" jv of
                Just s | not (null s) && s /= "null" -> Just s
                _                                    -> Nothing
      note  = fromMaybe "" (jLookupStr "memoryNote" jv)
      endC  = fromMaybe False (jLookupBool "endConversation" jv)
      fb    = fromMaybe False (jLookupBool "fallback" jv)
  in AiNpcResponse
       { aipReply           = rep
       , aipAction          = mAct
       , aipMemoryNote      = note
       , aipEndConversation = endC
       , aipFallback        = fb
       }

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
  RequestAiNpc req -> JObj
    [ "type" .= JStr "RequestAiNpc"
    , "npcId" .= JStr (airNpcId req)
    , "npcName" .= JStr (airNpcName req)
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
      npcMems =
        [ JObj
            [ "npcId"       .= JStr nid
            , "summary"     .= JStr (nmSummary mem)
            , "recentTurns" .= JArr [ JObj ["player" .= JStr p, "npc" .= JStr n]
                                    | (p, n) <- nmRecentTurns mem ]
            ]
        | (nid, mem) <- Map.toAscList (npcMemories w)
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
    , "npcMemories" .= JArr npcMems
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
          floorRooms =
            [ JArr [ JObj ["x" .= jIntVal rx, "y" .= jIntVal ry]
                   | (rx, ry, rz) <- grp, rz == targetZ
                   ]
            | grp <- roomDefine s
            , any (\(_, _, rz) -> rz == targetZ) grp
            ]
          floorRoomBattled =
            [ JObj ["x" .= jIntVal rx, "y" .= jIntVal ry]
            | (rx, ry, rz) <- roomBattled w
            , rz == targetZ
            ]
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
        , "rooms" .= JArr floorRooms
        , "roomBattled" .= JArr floorRoomBattled
        ]

-- ==========================================================================
-- Scenario Database
-- ==========================================================================

serializeDatabase :: Scenario -> World -> String -> Maybe Int -> JValue
serializeDatabase s w category mId = case category of
  "summary" ->
    let caps = GA.scenarioCapabilities (GA.scenarioOption s)
        tn   = GA.scenarioTownNames (GA.scenarioOption s)
        sp   = GA.scenarioPictures (GA.scenarioOption s)
    in JObj
    [ "scenarioName" .= JStr (scenarioName s)
    , "scenarioVersion" .= JArr (map jIntVal (scenarioVersion s))
    , "enemyCount" .= jIntVal (Map.size (enemies s))
    , "itemCount" .= jIntVal (Map.size (GA.items s))
    , "spellCount" .= jIntVal (Map.size (GA.spells s))
    , "eventCount" .= jIntVal (Map.size (mazeEvents s))
    , "roomGroupCount" .= jIntVal (length (roomDefine s))
    , "castleReturnEventId" .= jMaybe (jIntVal . mazeEventID) (castleReturnEvent s)
    , "jobCount" .= jIntVal (length (jobs s))
    , "raceCount" .= jIntVal (length (races s))
    , "townNames" .= JObj
        [ "castle"          .= JStr (langText w (townCastle tn))
        , "tavern"          .= JStr (langText w (townTavern tn))
        , "inn"             .= JStr (langText w (townInn tn))
        , "tradingPost"     .= JStr (langText w (townTradingPost tn))
        , "temple"          .= JStr (langText w (townTemple tn))
        , "edgeOfTown"      .= JStr (langText w (townEdgeOfTown tn))
        , "trainingGrounds" .= JStr (langText w (townTrainingGrounds tn))
        ]
    , "pictures" .= JObj
        [ "castle"              .= jIntVal (pictureID (GA.picCastle sp))
        , "tavern"              .= jIntVal (pictureID (GA.picTavern sp))
        , "inn"                 .= jIntVal (pictureID (GA.picInn sp))
        , "tradingPost"         .= jIntVal (pictureID (GA.picTradingPost sp))
        , "temple"              .= jIntVal (pictureID (GA.picTemple sp))
        , "edgeOfTown"          .= jIntVal (pictureID (GA.picEdgeOfTown sp))
        , "trainingGrounds"     .= jIntVal (pictureID (GA.picTrainingGrounds sp))
        , "annihilation"        .= jIntVal (pictureID (GA.picAnnihilation sp))
        , "treasureChestClosed" .= jIntVal (pictureID (GA.picTreasureChestClosed sp))
        , "treasureChestOpened" .= jIntVal (pictureID (GA.picTreasureChestOpened sp))
        ]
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
  "events" -> case mId of
    Just i -> case Map.lookup (GameEventID i) (mazeEvents s) of
      Just def -> serializeEventEntry s w (GameEventID i) def True
      Nothing  -> JObj ["error" .= JStr ("event not found: " ++ show i)]
    Nothing -> JArr [serializeEventEntry s w gid def False | (gid, def) <- Map.toList (mazeEvents s)]
  "traps" ->
    let trapObjs = [ serializeTrapDef idx t | (idx, t) <- zip [0..] Enemy.allTraps ]
    in case mId of
      Just i  -> if i >= 0 && i < length trapObjs
                   then trapObjs !! i
                   else JObj ["error" .= JStr ("trap index out of range: " ++ show i)]
      Nothing -> JArr trapObjs
  "jobs" -> JArr [serializeJobDef w j | j <- jobs s]
  "races" -> JArr [serializeRaceDef w r | r <- races s]
  other -> JObj ["error" .= JStr ("unknown category: " ++ other ++ " (expected: summary|formulas|enemies|items|spells|events|traps|jobs|races)")]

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

serializeTrapDef :: Int -> Enemy.Trap -> JValue
serializeTrapDef idx t =
  let (en, jp) = case trapName t of
        EnJp e j -> (e, j)
        En e     -> (e, e)
        Jp j     -> (j, j)
  in JObj
    [ "index"   .= jIntVal idx
    , "id"      .= JStr (show t)
    , "nameEn"  .= JStr en
    , "nameJp"  .= JStr jp
    , "aliases" .= jStrList (trapAliases t)
    ]

eventKindName :: GE.Define -> String
eventKindName ev = case ev of
  GE.ReturnCastle       -> "ReturnCastle"
  GE.MoveTo _           -> "MoveTo"
  GE.StairsToUpper _    -> "StairsToUpper"
  GE.StairsToLower _    -> "StairsToLower"
  GE.Message _ _        -> "Message"
  GE.MessageTime _ _ _  -> "MessageTime"
  GE.Select _ _ _       -> "Select"
  GE.Ask _ _ _          -> "Ask"
  GE.SelectC _ _ _ _    -> "SelectC"
  GE.AskC _ _ _ _       -> "AskC"
  GE.MessageT _ _ _     -> "MessageT"
  GE.MessageTimeT _ _ _ _ -> "MessageTimeT"
  GE.SelectT _ _ _ _    -> "SelectT"
  GE.AskT _ _ _ _       -> "AskT"
  GE.FlashMessage _     -> "FlashMessage"
  GE.FlashMessageTime _ _ -> "FlashMessageTime"
  GE.SelectItem _ _ _   -> "SelectItem"
  GE.SelectRandom _ _ _ _ -> "SelectRandom"
  GE.Switch _           -> "Switch"
  GE.GetItem _ _ _ _    -> "GetItem"
  GE.LostItem _ _ _     -> "LostItem"
  GE.StripItems _ _     -> "StripItems"
  GE.GetGold _ _        -> "GetGold"
  GE.LostGold _ _ _     -> "LostGold"
  GE.SetGold _ _        -> "SetGold"
  GE.ChangeHP _ _       -> "ChangeHP"
  GE.ChangeMP _ _ _ _   -> "ChangeMP"
  GE.ChangeLevel _ _    -> "ChangeLevel"
  GE.ChangeJob _ _      -> "ChangeJob"
  GE.LearningSpell _ _  -> "LearningSpell"
  GE.ForgetSpell _ _    -> "ForgetSpell"
  GE.GiveTitle _ _      -> "GiveTitle"
  GE.RemoveTitle _ _    -> "RemoveTitle"
  GE.ChangeEventFlag _ _ -> "ChangeEventFlag"
  GE.ChangeLeader _     -> "ChangeLeader"
  GE.PlaySoundEffect _  -> "PlaySoundEffect"
  GE.PlayBGM _          -> "PlayBGM"
  GE.StartBattle _ _ _  -> "StartBattle"
  GE.DismissEnemies _   -> "DismissEnemies"
  GE.AsSpell _          -> "AsSpell"
  GE.ApplySpellEffect _ _ -> "ApplySpellEffect"
  GE.LocateInMaze _ _   -> "LocateInMaze"
  GE.AiTalk _ _         -> "AiTalk"
  GE.Reference _        -> "Reference"
  GE.End                -> "End"
  GE.Escape             -> "Escape"
  GE.Events _           -> "Events"

serializeEventHooks :: Scenario -> GameEventID -> JValue
serializeEventHooks s gid = JArr $ concat
  [ [ JObj ["type" .= JStr "eventMap", "x" .= jIntVal cx, "y" .= jIntVal cy, "z" .= jIntVal cz]
    | ((cx, cy, cz), eid) <- Map.toList (eventMap s), eid == gid
    ]
  , [ JObj ["type" .= JStr "eventMapDir", "position" .= serializePosition p]
    | (p, eid) <- Map.toList (eventMapDir s), eid == gid
    ]
  , [ JObj ["type" .= JStr "eventInspect", "position" .= serializePosition p]
    | (p, eid) <- Map.toList (eventInspect s), eid == gid
    ]
  , [ JObj ["type" .= JStr "castleReturn"]
    | castleReturnEvent s == Just gid
    ]
  ]

serializeEventEntry :: Scenario -> World -> GameEventID -> GE.Define -> Bool -> JValue
serializeEventEntry s w gid def includeBody =
  let base =
        [ "eventId" .= jIntVal (mazeEventID gid)
        , "kind"    .= JStr (eventKindName def)
        , "hooks"   .= serializeEventHooks s gid
        ]
  in JObj $ if includeBody
              then base ++ ["body" .= serializeGameEventDef w def]
              else base

serializeConditionDef :: World -> GE.Condition -> JValue
serializeConditionDef w cond = case cond of
  GE.Otherwise                -> JStr "Otherwise"
  GE.PartyHasItem iid isId    -> JObj ["kind" .= JStr "PartyHasItem", "itemId" .= jIntVal (itemId iid), "identified" .= JBool isId]
  GE.PartyHasTitle ttl        -> JObj ["kind" .= JStr "PartyHasTitle", "title" .= JStr (langText w ttl)]
  GE.PartyExistAlignment as   -> JObj ["kind" .= JStr "PartyExistAlignment", "alignments" .= jStrList (map show as)]
  GE.PartyNotExistAlignment as -> JObj ["kind" .= JStr "PartyNotExistAlignment", "alignments" .= jStrList (map show as)]
  GE.PartyPositionIs ps       -> JObj ["kind" .= JStr "PartyPositionIs", "positions" .= JArr (map serializePosition ps)]
  GE.LeaderKnowSpell sid      -> JObj ["kind" .= JStr "LeaderKnowSpell", "spellId" .= jIntVal (spellId sid)]
  GE.AnyOneKnowSpell sid      -> JObj ["kind" .= JStr "AnyOneKnowSpell", "spellId" .= jIntVal (spellId sid)]
  GE.LeaderIsJobOf js         -> JObj ["kind" .= JStr "LeaderIsJobOf", "jobs" .= jStrList js]
  GE.AnyOneIsJobOf js         -> JObj ["kind" .= JStr "AnyOneIsJobOf", "jobs" .= jStrList js]
  GE.FormulaCheckParty f      -> JObj ["kind" .= JStr "FormulaCheckParty", "formula" .= JStr (show f)]
  GE.FormulaCheckLeader f     -> JObj ["kind" .= JStr "FormulaCheckLeader", "formula" .= JStr (show f)]
  GE.And cs                   -> JObj ["kind" .= JStr "And", "conditions" .= JArr (map (serializeConditionDef w) cs)]
  GE.Or cs                    -> JObj ["kind" .= JStr "Or", "conditions" .= JArr (map (serializeConditionDef w) cs)]

serializeGameEventDef :: World -> GE.Define -> JValue
serializeGameEventDef w ev =
  let coordJ (cx, cy, cz) = JArr [jIntVal cx, jIntVal cy, jIntVal cz]
      tgtJ t = JStr (show t)
      brJ (m, sub) = JObj ["match" .= JStr m, "event" .= serializeGameEventDef w sub]
  in case ev of
    GE.ReturnCastle         -> JObj ["kind" .= JStr "ReturnCastle"]
    GE.MoveTo c             -> JObj ["kind" .= JStr "MoveTo", "coord" .= coordJ c]
    GE.StairsToUpper c      -> JObj ["kind" .= JStr "StairsToUpper", "coord" .= coordJ c]
    GE.StairsToLower c      -> JObj ["kind" .= JStr "StairsToLower", "coord" .= coordJ c]
    GE.Message txt _        -> JObj ["kind" .= JStr "Message", "text" .= JStr (langText w txt)]
    GE.MessageTime txt _ ms -> JObj ["kind" .= JStr "MessageTime", "text" .= JStr (langText w txt), "ms" .= jIntVal ms]
    GE.FlashMessage txt     -> JObj ["kind" .= JStr "FlashMessage", "text" .= JStr (langText w txt)]
    GE.FlashMessageTime txt ms -> JObj ["kind" .= JStr "FlashMessageTime", "text" .= JStr (langText w txt), "ms" .= jIntVal ms]
    GE.Select txt _ bs      -> JObj ["kind" .= JStr "Select", "text" .= JStr (langText w txt), "branches" .= JArr (map brJ bs)]
    GE.Ask txt _ bs         -> JObj ["kind" .= JStr "Ask", "text" .= JStr (langText w txt), "branches" .= JArr (map brJ bs)]
    GE.SelectC txt cmd _ bs -> JObj ["kind" .= JStr "SelectC", "text" .= JStr (langText w txt), "cmd" .= JStr (langText w cmd), "branches" .= JArr (map brJ bs)]
    GE.AskC txt cmd _ bs    -> JObj ["kind" .= JStr "AskC", "text" .= JStr (langText w txt), "cmd" .= JStr (langText w cmd), "branches" .= JArr (map brJ bs)]
    GE.MessageT ti txt _    -> JObj ["kind" .= JStr "MessageT", "targetIndex" .= jIntVal ti, "text" .= JStr (langText w txt)]
    GE.MessageTimeT ti txt _ ms -> JObj ["kind" .= JStr "MessageTimeT", "targetIndex" .= jIntVal ti, "text" .= JStr (langText w txt), "ms" .= jIntVal ms]
    GE.SelectT ti txt _ bs  -> JObj ["kind" .= JStr "SelectT", "targetIndex" .= jIntVal ti, "text" .= JStr (langText w txt), "branches" .= JArr (map brJ bs)]
    GE.AskT ti txt _ bs     -> JObj ["kind" .= JStr "AskT", "targetIndex" .= jIntVal ti, "text" .= JStr (langText w txt), "branches" .= JArr (map brJ bs)]
    GE.SelectItem txt _ bs  -> JObj ["kind" .= JStr "SelectItem", "text" .= JStr (langText w txt), "branches" .= JArr [JObj ["itemId" .= jMaybe (JStr . show) mf, "event" .= serializeGameEventDef w sub] | (mf, sub) <- bs]]
    GE.SelectRandom n txt _ cs -> JObj ["kind" .= JStr "SelectRandom", "count" .= jIntVal n, "text" .= JStr (langText w txt), "choices" .= JArr [JObj ["label" .= JStr (langText w lbl), "event" .= serializeGameEventDef w sub] | (lbl, sub) <- cs]]
    GE.Switch cs            -> JObj ["kind" .= JStr "Switch", "cases" .= JArr [JObj ["when" .= serializeConditionDef w c, "event" .= serializeGameEventDef w sub] | (c, sub) <- cs]]
    GE.GetItem t f isId subs -> JObj ["kind" .= JStr "GetItem", "target" .= tgtJ t, "itemId" .= JStr (show f), "identified" .= JBool isId, "onResult" .= JArr (map (serializeGameEventDef w) subs)]
    GE.LostItem t f subs    -> JObj ["kind" .= JStr "LostItem", "target" .= tgtJ t, "itemId" .= JStr (show f), "onResult" .= JArr (map (serializeGameEventDef w) subs)]
    GE.StripItems t incD    -> JObj ["kind" .= JStr "StripItems", "target" .= tgtJ t, "includeDead" .= JBool incD]
    GE.GetGold t f          -> JObj ["kind" .= JStr "GetGold", "target" .= tgtJ t, "amount" .= JStr (show f)]
    GE.LostGold t f subs    -> JObj ["kind" .= JStr "LostGold", "target" .= tgtJ t, "amount" .= JStr (show f), "onResult" .= JArr (map (serializeGameEventDef w) subs)]
    GE.SetGold t f          -> JObj ["kind" .= JStr "SetGold", "target" .= tgtJ t, "amount" .= JStr (show f)]
    GE.ChangeHP t f         -> JObj ["kind" .= JStr "ChangeHP", "target" .= tgtJ t, "amount" .= JStr (show f)]
    GE.ChangeMP t k lvs f   -> JObj ["kind" .= JStr "ChangeMP", "target" .= tgtJ t, "spellKind" .= JStr (show k), "levels" .= JArr (map jIntVal lvs), "amount" .= JStr (show f)]
    GE.ChangeLevel t f      -> JObj ["kind" .= JStr "ChangeLevel", "target" .= tgtJ t, "delta" .= JStr (show f)]
    GE.ChangeJob t jid      -> JObj ["kind" .= JStr "ChangeJob", "target" .= tgtJ t, "jobId" .= JStr jid]
    GE.LearningSpell t f    -> JObj ["kind" .= JStr "LearningSpell", "target" .= tgtJ t, "spellId" .= JStr (show f)]
    GE.ForgetSpell t sid    -> JObj ["kind" .= JStr "ForgetSpell", "target" .= tgtJ t, "spellId" .= jIntVal (spellId sid)]
    GE.GiveTitle t ttl      -> JObj ["kind" .= JStr "GiveTitle", "target" .= tgtJ t, "title" .= JStr (langText w ttl)]
    GE.RemoveTitle t ttl    -> JObj ["kind" .= JStr "RemoveTitle", "target" .= tgtJ t, "title" .= JStr (langText w ttl)]
    GE.ChangeEventFlag idx f -> JObj ["kind" .= JStr "ChangeEventFlag", "index" .= jIntVal idx, "value" .= JStr (show f)]
    GE.ChangeLeader pos     -> JObj ["kind" .= JStr "ChangeLeader", "pos" .= JStr (show pos)]
    GE.PlaySoundEffect se   -> JObj ["kind" .= JStr "PlaySoundEffect", "id" .= JStr (serializeSE se)]
    GE.PlayBGM bgm          -> JObj ["kind" .= JStr "PlayBGM", "id" .= JStr (serializeBGM bgm)]
    GE.StartBattle f onW onR -> JObj ["kind" .= JStr "StartBattle", "enemyId" .= JStr (show f), "onWin" .= serializeGameEventDef w onW, "onRun" .= serializeGameEventDef w onR]
    GE.DismissEnemies rw    -> JObj ["kind" .= JStr "DismissEnemies", "withRewards" .= JBool rw]
    GE.AsSpell sid          -> JObj ["kind" .= JStr "AsSpell", "spellId" .= jIntVal (spellId sid)]
    GE.ApplySpellEffect t e -> JObj ["kind" .= JStr "ApplySpellEffect", "target" .= JStr (show t), "effect" .= JStr (show e)]
    GE.LocateInMaze m1 m2   -> JObj ["kind" .= JStr "LocateInMaze", "noTargetMsg" .= JStr (langText w m1), "promptMsg" .= JStr (langText w m2)]
    GE.AiTalk prof fb       -> JObj
      [ "kind" .= JStr "AiTalk"
      , "npcId" .= JStr (GE.anpId prof)
      , "npcName" .= JStr (langText w (GE.anpName prof))
      , "actions" .= jStrList (map GE.aasId (GE.anpActions prof))
      , "returnEventId" .= jMaybe (jIntVal . mazeEventID) (GE.anpReturnEvent prof)
      , "fallbackKind" .= JStr (eventKindName fb)
      ]
    GE.Reference gid        -> JObj ["kind" .= JStr "Reference", "eventId" .= jIntVal (mazeEventID gid)]
    GE.End                  -> JObj ["kind" .= JStr "End"]
    GE.Escape               -> JObj ["kind" .= JStr "Escape"]
    GE.Events subs          -> JObj ["kind" .= JStr "Events", "steps" .= JArr (map (serializeGameEventDef w) subs)]
