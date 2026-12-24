{-# LANGUAGE TupleSections #-}
module Engine.InMaze (openCamp, enterWithoutEncount, encountEnemy) where

import PreludeL
import Control.Monad (when)
import Control.Monad.State (modify, forM_, guard, gets)
import Control.Monad.Reader (asks)
import Data.Function ((&))
import Data.List (find, nub)
import Data.Maybe (fromMaybe, catMaybes)
import Data.Char (toLower)
import qualified Data.Map as Map

import Engine.GameAuto
import Engine.Utils
import Engine.InBattle (startBattle, startBattle')
import Engine.InEvent (doEventMaybeEncountEnemy)
import Engine.CharacterAction (inspectCharacter)
import Data.World
import Data.Maze
import Data.Primitive
import qualified Data.Spells as Spell
import qualified Data.Characters as Chara
import qualified Data.GameEvent as Ev

import Control.CUI (translate)

-- =======================================================================
-- depends on Scenario.

enterWithoutEncount :: Event -> Position -> GameMachine
enterWithoutEncount evMoved p = GameAuto $ do
  ev <- eventOn p
  run $ enterGrid ev False evMoved p

enterMaybeEncount :: Event -> Position -> GameMachine
enterMaybeEncount evMoved p = GameAuto $ do
  ev <- eventOn p
  run $ enterGrid ev True evMoved p

enterMaybeEncount' :: Event -> Position -> GameMachine
enterMaybeEncount' evMoved p = GameAuto $ do
  ev <- eventOn' p
  run $ enterGrid ev True evMoved p

eventOn :: Position -> GameState (Maybe Ev.Define)
eventOn p = do
  evMap <- asks eventMap
  evDB  <- asks mazeEvents
  case Map.lookup (x p, y p, z p) evMap of
    Nothing  -> eventOn' p
    Just eid -> return $ Map.lookup eid evDB

eventOn' :: Position -> GameState (Maybe Ev.Define)
eventOn' p = do
  evMap <- asks eventMapDir
  evDB  <- asks mazeEvents
  case Map.lookup p evMap of
    Nothing  -> return Nothing
    Just eid -> return $ Map.lookup eid evDB

-- =======================================================================

toBattle :: Position -> EnemyID -> (GameMachine, GameMachine) -> GameMachine
toBattle p eid (g1, g2) = startBattle' eid True False False (with [movePlace $ InMaze p] g1, with [movePlace $ InMaze p] g2) 0 []

enterGrid :: Maybe Ev.Define -- ^ happened event.
          -> Bool            -- ^ probably encount enemy.
          -> Event           -- ^ event when moved.
          -> Position        -- ^ moved position.
          -> GameMachine
enterGrid e probEncount evMoved p = GameAuto $ do
    movePlace $ InMaze p
    resetEffectInOnlyBattle
    -- record visit history.
    modify $ \w -> w { visitHitory = Map.insert (coordOf p) True (visitHitory w) }
    lab <- mazeAt $ z p
    if Stone `elem` noticesInView lab p 0 0 then run enterStone
    else do
      when (Dark `elem` noticesInView lab p 0 0) $ setLightValue False 0
      txt <- switchL (EnJp "Cannot cast spells here." "ここでその呪文を唱えることはできない。") 
      let c = coordOf p
          cantSpelling _ = events [message txt]
      encount <- if probEncount then
                   if visiblityAt lab p 0 0 B /= Passage then checkRoomBattle c
                   else fmap (,False) <$> checkEncount c False
                 else return Nothing
      case e of Just edef -> run $ doEventMaybeEncountEnemy Nothing edef (escapeEvent evMoved) (endEvent evMoved) cantSpelling (toBattle p)
                Nothing   -> case encount of
                  Nothing         -> run $ with [updateRoomVisit] (select evMoved $ moves p)
                  Just (ei, isRB) -> run $ encountEnemy ei isRB
              
enterStone :: GameMachine
enterStone = events [General emptyDisplay] $ totalAnnihilation False Lost

checkRoomBattle :: Coord -> GameState (Maybe (EnemyID, Bool))
checkRoomBattle c = do
    isRB <- notElem c . roomBattled <$> world
    res  <- checkEncount c isRB
    return $ (,isRB) <$> res

checkEncount :: Coord -> Bool -> GameState (Maybe EnemyID)
checkEncount c checkRoomBattle = do
    emap <- if checkRoomBattle then asks roomBattleMap else asks encountMap
    r    <- randomNext 1 100
    let es' = do {
        (prob, es) <- emap c;
        guard $ r < prob;
        return es
        }
    case es' of Nothing -> return Nothing
                Just es -> Just <$> randomIn es

ouch :: Position -> GameMachine
ouch p = GameAuto $ do
    txt <- switchL (EnJp " Ouch !! " " いてっ !! ")
    let ouch1 = with [d1] $ select (withSE HitWall $ flashMessage' ( -30) txt) $ (Clock, ouch2) : moves'
        ouch2 = with [d2] $ select (flashMessage' ( -20) txt) $ (Clock, ouch3) : moves'
        ouch3 = with [d3] $ select (flashMessage' ( -30) txt) $ (Clock, ouch4) : moves'
        ouch4 = with [d4] $ select (flashMessage' (-330) txt) $ moves p
    run ouch1
  where
    moves' = map ((\f (a, b) -> (a, f b)) $ with [d4]) (moves p)
    d1  = modify $ \w ->  w { frameTrans = frameTrans w . translate ( 0,  1)
                            , sceneTrans = sceneTrans w . translate ( 0,  1) }
    d2  = modify $ \w ->  w { frameTrans = frameTrans w . translate (-1,  0)
                            , sceneTrans = sceneTrans w . translate (-1,  0) }
    d3  = modify $ \w ->  w { frameTrans = frameTrans w . translate ( 2, -1)
                            , sceneTrans = sceneTrans w . translate ( 2, -1) }
    d4  = modify $ \w ->  w { frameTrans = id 
                            , sceneTrans = id }


flashMoveView :: String -> Event
flashMoveView = flashMessage' (-100)

moves :: Position -> [(Input, GameMachine)]
moves p = [(Key "a", enterMaybeEncount' (withSE TurnLeftOrRight $ flashMoveView " ← ") $ turnLeft p)
          ,(Key "d", enterMaybeEncount' (withSE TurnLeftOrRight $ flashMoveView " → ") $ turnRight p)
          ,(Key "w", goStraight p walkForward)
          ,(Key "k", goStraight p kickForward)
          ,(Key "c", openCamp p)
          ,(Key "q", suspendMazing p)
          ,(Key "i", inspect p)
          ,(Key "s", with [modify (\w -> w { statusOn = not $ statusOn w })] (select None $ moves p))
          ,(Key "o", with [modify (\w -> w { guideOn  = not $ guideOn  w })] (select None $ moves p))
          ,(Key "m", with [nextMiniMap] (select None $ moves p))
          ,(Key " "   , select None $ moves p)
          ,(Key "\ESC", select None $ moves p)
          ,(Clock     , select None $ moves p)
          ]
  where
    goStraight p f = GameAuto $ do
        w <- world
        modify $ \w -> w { globalTime = globalTime w + 1 }
        (_, size, lab) <- mazeInfAt $ z p
        case f lab p of
          Nothing -> run $ ouch p
          Just p' -> do 
            let ((x0, y0), (sw, sh)) = fromMaybe ((0, 0), (-1, -1)) size
            let x' | sw < x0         = x p'
                   | x p' <  x0      = x0 + sw - 1
                   | x p' >= x0 + sw = x0
                   | otherwise       = x p'
            let y' | sh < y0         = y p'
                   | y p' <  y0      = y0 + sh - 1
                   | y p' >= y0 + sh = y0
                   | otherwise       = y p'
            let p'' = p' { x = x', y = y' }

            -- update milwa effect.
            setLightValueWith True  (\n -> n - 1)
            setLightValueWith False (\n -> n - 1)
            -- update party status.
            ps <- party <$> world
            forM_ ps (`updateCharacterWith` whenWalking)
            forM_ ps applyItemHeal
            let se = case walkForward lab p of Nothing -> KickDoor
                                               _       -> Walk
            sortPartyAuto

            allDead <- isTotalAnnihilation
            run $ if allDead then totalAnnihilation False Dead
                  else enterMaybeEncount (withSE se $ flashMoveView " ↑ ") p''


nextMiniMap :: GameState ()
nextMiniMap = do
    o  <- minimapType . worldOption <$> world
    os <- enableMinimapType <$> option
    let nm = if length os <= 1 then o
                               else next o os os
    modify (\w -> w { worldOption = (worldOption w) { minimapType = nm } })
  where
    next a org []  = head org
    next a org [n] = head org
    next a org (n:ns) | n == a = head ns
                      | n /= a = next a org ns

-- =======================================================================

inspect :: Position -> GameMachine
inspect p = GameAuto $ do
    txt1 <- switchL (EnJp "Inspect" "調査")
    txt2 <- switchL (EnJp "^S)earch character\n^I)nspect surroundings\n^L)eave `[`E`S`C`]"
                          "^S)仲間を捜す\n^I)周辺を調査する\n^L)離れる `[`E`S`C`]")
    movePlace (Camping p txt1)
    run $ selectWhenEsc (message txt2)
          [(Key "l", enterWithoutEncount None p, True)
          ,(Key "s", searchCharacter p, True)
          ,(Key "i", searchSurroundings p, True)
          ]

searchSurroundings :: Position -> GameMachine
searchSurroundings p = GameAuto $ do
    eventMap <- asks eventInspect
    txt1     <- switchL (EnJp "You found nothing." "何も見つからなかった。")
    msgs     <- searchMsgs
    let foundNothing = events (msgs ++ [message txt1]) (inspect p)
    case Map.lookup p eventMap of
        Nothing -> run foundNothing
        Just eid -> do
            evDef <- asks ((Map.! eid) . mazeEvents)
            let returnToInspect _ = inspect p
                cantSpelling _ _  = inspect p
            run $ events msgs (doEventMaybeEncountEnemy Nothing evDef returnToInspect returnToInspect cantSpelling (toBattle p))

searchCharacter :: Position -> GameMachine
searchCharacter p = GameAuto $ do
    cs <- gets inMazeMember
    ps <- candidatePoss p
    ms <- searchMsgs
    let ts = fst <$> filter ((`elem` (coordOf <$> ps)) . (coordOf . snd)) cs
    run $ events ms (editParty p 0 ts)
  where
    candidatePoss p = do
        m <- mazeAt $ z p
        return $ catMaybes [
              Just p
            , walkForward m . turnBack =<< kickForward m . turnBack =<< walkForward m p
            , walkForward m . turnBack =<< kickForward m . turnBack =<< walkForward m (turnLeft p)
            , walkForward m . turnBack =<< kickForward m . turnBack =<< walkForward m (turnBack p)
            , walkForward m . turnBack =<< kickForward m . turnBack =<< walkForward m (turnRight p)
            ]
    turnBack = turnLeft . turnLeft

searchMsgs = do
  txt <- switchL (EnJp " Searching" "探査中")
  return [ messageTime 400 (" " ++ txt ++ ".    ") Nothing
         , messageTime 400 (" " ++ txt ++ "..   ") Nothing
         , messageTime 400 (" " ++ txt ++ "...  ") Nothing
         , messageTime 400 (" " ++ txt ++ ".... ") Nothing
         , messageTime 400 (" " ++ txt ++ ".....") Nothing
         ]

editParty :: Position -> Int -> [CharacterID] -> GameMachine
editParty p page ts = let mxPage = max 0 ((length ts - 1) `div` 10) in
    if      page < 0      then editParty p mxPage ts
    else if page > mxPage then editParty p 0 ts
    else GameAuto $ do
      txt1 <- switchL (EnJp "\n Nobody found." "\n 誰も見つからなかった。")
      txt2 <- switchL (EnJp "You found ...\n\n" "見つかったのは ...\n\n")
      txt3 <- switchL (EnJp ("^A~)Add to party  ^#)Remove from party \n" ++ 
                             "^N)ext list  ^P)revious list  ^L)eave `[`E`S`C`]\n")
                            ("^A~)パーティに追加  ^#)パーティから除外 \n" ++ 
                             "^N)次のリストへ  ^P)前のリストへ  ^L)離れる `[`E`S`C`]\n"))
      let ts' = if null ts then [] else take 10 $ drop (page*10) ts 
      ns <- zipWith (++) (('^':) . (++")") <$> ms) <$> mapM (fmap (Chara.toText 28) <$> characterByID) ts'
      let cmdRemoves = cmdNums 6 (removeFromParty p ts page)
          cmdAdds = zip (Key <$> (fmap toLower <$> ms))
                        ((\cid -> addToParty p cid ts page) <$> ts')
          msg = if null ns then txt1 else txt2 ++ unlines ns
      run $ selectEsc (message $ msg ++ "\n\n" ++
            "\n======================(" ++ show (page+1) ++ "/" ++ show (mxPage+1) ++ ")======================\n\n" ++ txt3
            )
          ([(Key "l", enterWithoutEncount None p)
           ,(Key "n", editParty p (page + 1) ts)
           ,(Key "p", editParty p (page - 1) ts)
           ] ++ cmdRemoves ++ cmdAdds)
  where
    ms = ["A", "B", "C", "D", "E", "F", "G", "H", "I", "J"]

addToParty :: Position -> CharacterID -> [CharacterID] -> Int -> GameMachine
addToParty p cid ts page = GameAuto $ do
    ps <- gets party
    if length ps >= 6 then run $ editParty p page ts
    else do
      modify $ \w -> w {
          party = party w ++ [cid]
        , inMazeMember = filter ((/= cid) . fst) (inMazeMember w)
        }
      run $ editParty p page (filter (/= cid) ts)

removeFromParty :: Position -> [CharacterID] -> Int -> Int -> GameMachine
removeFromParty p ts page n = GameAuto $ do
    ps <- gets party
    if length ps < n || length ps == 1 then run $ editParty p page ts
    else do
      let cid = ps !! (n - 1)
      modify $ \w -> w {
          party = take (n - 1) ps ++ drop n ps
        , inMazeMember = inMazeMember w ++ [(cid, p)]
        }
      run $ editParty p page (ts ++ [cid])

-- =======================================================================

encountEnemy :: EnemyID -> Bool -> GameMachine
encountEnemy id isRB = startBattle id isRB (with [updateRoomVisit, whenEndBattle]      (escapeEvent None False)
                                           ,with [when isRB backfoward, whenEndBattle] (escapeEvent None False))


whenEndBattle :: GameState ()
whenEndBattle = do
    ps <- party <$> world
    forM_ ps (`updateCharacterWith` whenBattleEnd)

updateRoomVisit :: GameState ()
updateRoomVisit = do
    c  <- coordOf <$> currentPosition
    rd <- asks roomDefine
    let cas = fromMaybe [c] $ find (elem c) rd
    modify $ \w -> w { roomBattled = nub $ cas ++ roomBattled w }

-- =======================================================================

openCamp :: Position -> GameMachine
openCamp p = GameAuto $ do
    movePlace (Camping p "")
    np   <- length . party <$> world
    txt1 <- switchL (EnJp "^#)Inspect\n^R)eorder Party\n^L)eave Camp `[`E`S`C`]"
                          "^#)調べる\n^R)隊列の変更\n^L)離れる `[`E`S`C`]")
    run $ selectWhenEsc (message txt1)
          [(Key "l", enterWithoutEncount None p, True)
          ,(Key "r", reorderParty [] p, np > 1)
          ,(Key "1", inspectCharacter resumeCamp True F1, np >= 1)
          ,(Key "2", inspectCharacter resumeCamp True F2, np >= 2)
          ,(Key "3", inspectCharacter resumeCamp True F3, np >= 3)
          ,(Key "4", inspectCharacter resumeCamp True B4, np >= 4)
          ,(Key "5", inspectCharacter resumeCamp True B5, np >= 5)
          ,(Key "6", inspectCharacter resumeCamp True B6, np >= 6)
          ]
  where
    resumeCamp = GameAuto $ do
        p <- currentPosition
        run $ openCamp p

reorderParty :: [Int] -> Position -> GameMachine
reorderParty ns p = GameAuto $ do
    txt1 <- switchL (EnJp "Reorder Party" "隊列の変更")
    txt2 <- switchL (EnJp "New order?" "新しい隊列を指定")
    txt3 <- switchL (EnJp "^L)eave" "^L)離れる")
    movePlace (Camping p txt1)
    cids <- party <$> world
    let np = length cids
    if np == length ns then do
        modify $ \w -> w { party = sortIds ns cids }
        run $ openCamp p
    else do
        let cids' = (\i -> cids !! (i - 1)) <$> ns
        ts <- fmap (Chara.toText 28) <$> mapM characterByID cids'
        let ts' = take 7 $ zipWith (\n t -> show n ++ "  " ++ t ) ns ts ++ repeat ""
            msg = message $ txt2 ++ " (1-" ++ show np ++ ")\n\n" ++ txt3 ++ " `[`E`S`C`]\n =======================================================\n\n"
                          ++ unlines ts'
        run $ selectEsc msg $ (Key "l", openCamp p) : cmdNums np (doReorder ns p)
  where
    sortIds :: [Int] -> [CharacterID] -> [CharacterID]
    sortIds [] _ = []
    sortIds (n:ns) cids = cids !! (n - 1) : sortIds ns cids

doReorder :: [Int] -> Position -> Int -> GameMachine
doReorder ns p n = reorderParty ns' p
  where ns' = if n `elem` ns then filter (/= n) ns else ns ++ [n]

-- =======================================================================

endEvent :: Event -> Bool -> GameMachine
endEvent ev isHidden = GameAuto $ do
    p <- currentPosition
    run $ if isHidden then enterWithoutEncount ev   p
                      else enterWithoutEncount None p

escapeEvent :: Event -> Bool -> GameMachine
escapeEvent ev isHidden = GameAuto $ do
    p <- currentPosition
    run $ if isHidden then enterGrid Nothing False ev p
                      else enterGrid Nothing False None p

backfoward :: GameState ()
backfoward = sortPartyAuto >> ((movePlace . InMaze) . moveBack =<< currentPosition)


-- =======================================================================





