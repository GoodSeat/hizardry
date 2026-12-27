module Engine.InEvent (
    doEvent, doEventMaybeEncountEnemy, doEventInBattle
) where

import PreludeL
import Control.Monad (when, filterM, foldM_, forM)
import Control.Monad.State (modify, gets, forM_)
import Control.Monad.Reader (asks)
import Data.Function ((&))
import Data.List (sort, find, deleteBy)
import Data.Maybe (fromMaybe)
import qualified Data.Map as Map

import Data.Maze
import Data.World
import Data.Primitive
import Data.Formula
import Engine.GameAuto
import Engine.Utils
import qualified Data.GameEvent as Ev
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Spells as Spell

import Control.CUI (translate)

-- =======================================================================

type IsImplicit = Bool

doEvent :: Maybe CharacterID
        -> Ev.Define
        -> (IsImplicit -> GameMachine)                  -- ^ when Escape Event
        -> (IsImplicit -> GameMachine)                  -- ^ when End Event
        -> (Spell.Define -> GameMachine -> GameMachine) -- ^ GameMachine for spelling
        -> GameMachine
doEvent cidRep edef whenEscape whenEnd spelling = 
    doEventMaybeEncountEnemy cidRep edef whenEscape whenEnd spelling (\_ _ -> GameAuto (err "Battles at this time are not supported."))

doEventInBattle :: Maybe CharacterID
                -> Ev.Define
                -> (IsImplicit -> GameMachine)                  -- ^ when Escape Event
                -> (IsImplicit -> GameMachine)                  -- ^ when End Event
                -> (Spell.Define -> GameMachine -> GameMachine) -- ^ GameMachine for spelling
                -> GameMachine                                  -- ^ dismissBattle (exit battle without rewards)
                -> GameMachine
doEventInBattle cidRep edef whenEscape whenEnd spelling dismissBattle = GameAuto $ do
    cid <- characterIDInPartyAt F1
    run $ doEventInner True (fromMaybe cid cidRep) edef whenEscape whenEnd spelling
                       (\_ _ -> GameAuto (err "Battles at this time are not supported."))
                       (Just dismissBattle)
    
doEventMaybeEncountEnemy :: Maybe CharacterID
                         -> Ev.Define
                         -> (IsImplicit -> GameMachine)                            -- ^ when Escape Event
                         -> (IsImplicit -> GameMachine)                            -- ^ when End Event
                         -> (Spell.Define -> GameMachine -> GameMachine)           -- ^ GameMachine for spelling
                         -> (EnemyID -> (GameMachine, GameMachine) -> GameMachine) -- ^ GameMachine to battle
                         -> GameMachine
doEventMaybeEncountEnemy cidRep edef whenEscape whenEnd spelling toBattle = GameAuto $ do
    cid <- characterIDInPartyAt F1
    run $ doEventInner True (fromMaybe cid cidRep) edef whenEscape whenEnd spelling toBattle Nothing

doEventInner :: IsImplicit                                   -- ^ player can't notice this event or not (= implicit event or not)
             -> CharacterID
             -> Ev.Define
             -> (IsImplicit -> GameMachine)                            -- ^ when Escape Event
             -> (IsImplicit -> GameMachine)                            -- ^ when End Event
             -> (Spell.Define -> GameMachine -> GameMachine)           -- ^ GameMachine for spelling
             -> (EnemyID -> (GameMachine, GameMachine) -> GameMachine) -- ^ GameMachine to battle
             -> Maybe GameMachine                                      -- ^ optional dismissBattle
             -> GameMachine
doEventInner isHidden cidRep edef whenEscape whenEnd spelling toBattle dismissBattle = doEvent' edef whenEscape
  where
    candidates :: [(String, Ev.Define)] -> [(Input, GameMachine)]
    candidates = concatMap (\(m, edef) -> [(Key x, doEventInner False cidRep edef whenEscape whenEnd spelling toBattle dismissBattle)
                                          | x <- if m == "" || m == "\n" then [m] else if m == "\r" then ["\n"] else lines m])

    doEvent' :: Ev.Define -> (IsImplicit -> GameMachine) -> GameMachine
    -- moving
    doEvent' Ev.ReturnCastle _ = GameAuto $ do
        toCastle <- home
        returnToCastle >> run toCastle
    doEvent' (Ev.MoveTo (x', y', z')) next = GameAuto $ do
        p <- currentPosition
        let p' = p { x = x', y = y', z = z' }
        when (z' /= z p) resetRoomBattle
        movePlace (InMaze p') >> run (next isHidden)
    doEvent' (Ev.StairsToUpper (x', y', z')) next = GameAuto $ do
        p <- currentPosition
        let p' = p { x = x', y = y', z = z' }
        when (z' /= z p) resetRoomBattle
        run $ events' (updownEffect p' True) (next False)
    doEvent' (Ev.StairsToLower (x', y', z')) next = GameAuto $ do
        p <- currentPosition
        let p' = p { x = x', y = y', z = z' }
        when (z' /= z p) resetRoomBattle
        run $ events' (updownEffect p' False) (next False)

    -- interactive
    doEvent' (Ev.Message     msg picID     ) next = GameAuto $ do
        m <- switchL msg
        run $ events [messagePic m picID] (next False)
    doEvent' (Ev.MessageTime msg picID t   ) next = GameAuto $ do
        m <- switchL msg
        run $ events [messageTime t m picID] (next False)
    doEvent' (Ev.Select      msg picID ways) next = GameAuto $ do
        m <- switchL msg
        run $ select (messagePic m picID) (candidates ways)
    doEvent' (Ev.Ask         msg picID ways) next = GameAuto $ do
        m <- switchL msg
        run $ select (ask m picID) (candidates ways)
    doEvent' (Ev.SelectC     msg cmd picID ways) next = GameAuto $ do
        m <- switchL msg
        c <- switchL cmd
        run $ select (changeCommand c $ messagePic m picID) (candidates ways)
    doEvent' (Ev.AskC        msg cmd picID ways) next = GameAuto $ do
        m <- switchL msg
        c <- switchL cmd
        run $ select (changeCommand c $ ask m picID) (candidates ways)

    doEvent' (Ev.MessageT     dt msg picID     ) next = GameAuto $ do
        m <- switchL msg
        run $ talk m dt picID (next False)
    doEvent' (Ev.MessageTimeT dt msg picID t   ) next = GameAuto $ do
        m <- switchL msg
        run $ talkSelect m dt picID $ const (events [messageTime t m picID] (next False))
    doEvent' (Ev.SelectT      dt msg picID ways) next = GameAuto $ do
        m <- switchL msg
        run $ talkSelect m dt picID (`select` candidates ways)
    doEvent' (Ev.AskT         dt msg picID ways) next = GameAuto $ do
        m <- switchL msg
        run $ talkSelect m dt picID $ const (select (ask m picID) (candidates ways))

    doEvent' (Ev.FlashMessage     msg)   next = GameAuto $ do
        m <- switchL msg
        run $ events [flashMessageInf m] (next False)
    doEvent' (Ev.FlashMessageTime msg t) next = GameAuto $ do
        m <- switchL msg
        run $ events [flashMessage (-1500) m] (next False)

    doEvent' (Ev.SelectItem msg picID cds) next = GameAuto $ do
        m <- switchL msg
        cmdTxt <- switchL $ EnJp "^#)Select character.\n^L)eave `[`E`S`C`]"
                                 "^#)キャラクターを選択\n^L)離れる `[`E`S`C`]"
        cmds <- cmdNumParties $ \(i, c) -> selectItem (withPicture picID . changeMessage m . battleCommand) (const $ return True)
                                           (onItem i) c (doEvent' (Ev.SelectItem msg picID cds) next)
        run $ selectEsc (withPicture picID . changeMessage m $ battleCommand cmdTxt)
                      $ (Key "l", next isHidden) : cmds
      where
        findEv :: [(Maybe Formula, Ev.Define)] -> Chara.Character -> ItemID -> GameState (Maybe Ev.Define)
        findEv [] _ _ = return Nothing
        findEv ((f, def):last) c iid = case f of
          Nothing -> return (Just def)
          Just f' -> do
            map <- formulaMapC c
            tid <- evalWith map f'
            if iid == ItemID tid then return (Just def) else findEv last c iid
        onItem :: PartyPos -> Chara.Character -> Chara.ItemPos -> GameMachine -> GameMachine
        onItem pos c i nextStep = GameAuto $ do
            let inf     = Chara.itemInfAt c i
            ev <- findEv cds c (Chara.itemAt c i)
            run $ case ev of Nothing -> next isHidden
                             Just e  -> doEvent' (Ev.Events [Ev.ChangeLeader pos, e]) next

    doEvent' (Ev.SelectRandom count msg picID choices) next = GameAuto $ do
        picked <- pickRandomN count choices
        if null picked then run $ next isHidden
        else do
            header <- switchL msg
            labels <- mapM (switchL . fst) picked
            let menuLines = [ "  ^" ++ show i ++ ") " ++ lbl | (i, lbl) <- zip [1..] labels ]
                menuText  = (if null header then "" else header ++ "\n\n") ++ unlines menuLines
                ways      = [ (Key (show i), doEventInner False cidRep ev whenEscape whenEnd spelling toBattle dismissBattle)
                            | (i, (_, ev)) <- zip [1..] picked ]
            run $ select (messagePic menuText picID) ways

    -- happens
    doEvent' (Ev.Switch []) next = next isHidden
    doEvent' (Ev.Switch (c:cs)) next = GameAuto $ do
        match <- matchCondition cidRep (fst c)
        run $ if match then doEvent' (snd c)        next
                       else doEvent' (Ev.Switch cs) next

    doEvent' (Ev.GetItem targetType itemIdF isDetermined ns) next = 
        let next1 = if null ns then next isHidden else doEvent' (head ns) next
            next2 = if length ns <= 1 then next1 else doEvent' (ns !! 1) next
        in doEventToCharacterAny targetType next1 next2 $ \cid -> do
            c   <- characterByID cid
            map <- formulaMapC c
            iid <- ItemID <$> evalWith map itemIdF
            item <- itemByID iid
            if Chara.hasMaxCountItem c then return False
            else updateCharacterWith cid (\c -> c { Chara.items = Chara.items c ++ [ItemInf iid isDetermined] })
                 >> recordItemObtained iid isDetermined
                 >> return True
    doEvent' (Ev.LostItem targetType itemIdF ns) next =
        let next1 = if null ns then next isHidden else doEvent' (head ns) next
            next2 = if length ns <= 1 then next1 else doEvent' (ns !! 1) next
        in doEventToCharacterAny targetType next1 next2 $ \cid -> do
            c   <- characterByID cid
            map <- formulaMapC c
            iid <- ItemID <$> evalWith map itemIdF
            let p (ItemInf iid' _) = iid' == iid
            if not (any p (Chara.items c)) then return False
            else do
                updateCharacterWith cid (\c' -> c' {
                    Chara.items = deleteBy (\(ItemInf iid1 _) (ItemInf iid2 _) -> iid1 == iid2) (ItemInf iid True) (Chara.items c')
                })
                return True
    doEvent' (Ev.StripItems targetType includeDead) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c <- characterByID cid
        let isDeadOrAsh = any (`elem` statusErrorsOf c) [Dead, Ash, Lost]
        when (includeDead || not isDeadOrAsh) $
            updateCharacterWith cid (\c' -> c' { Chara.items = [], Chara.equips = [] })
    doEvent' (Ev.GetGold targetType valF) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c <- characterByID cid
        n <- flip evalWith valF =<< formulaMapC c
        updateCharacterWith cid (Chara.getGold n)
    doEvent' (Ev.LostGold Ev.Leader valF ns) next =
        let next1 = if null ns then next isHidden else doEvent' (head ns) next
            next2 = if length ns <= 1 then next1 else doEvent' (ns !! 1) next
        in doEventToCharacterAny Ev.Leader next1 next2 $ \cid -> do
            c <- characterByID cid
            n <- flip evalWith valF =<< formulaMapC c
            let g = Chara.gold c
            if g < n then return False
            else updateCharacterWith cid (\c' -> c' { Chara.gold = g - n }) >> return True
    doEvent' (Ev.LostGold Ev.All valF ns) next =
        let next1 = if null ns then next isHidden else doEvent' (head ns) next
            next2 = if length ns <= 1 then next1 else doEvent' (ns !! 1) next
        in GameAuto $ do
            c    <- characterByID cidRep
            n    <- flip evalWith valF =<< formulaMapC c
            cids <- party <$> world
            gs   <- fmap Chara.gold <$> mapM characterByID cids
            let g = sum gs
            if g < n then run next2
                     else foldM_ (\n' cid -> do
                            gc <- Chara.gold <$> characterByID cid
                            if gc >= n' then spentGold cid n' >> return 0
                                        else spentGold cid gc >> return (n' - gc)
                          ) n cids >> run next1
    doEvent' (Ev.SetGold targetType valF) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c <- characterByID cid
        n <- max 0 <$> (flip evalWith valF =<< formulaMapC c)
        updateCharacterWith cid (\c' -> c' { Chara.gold = n })
    doEvent' (Ev.ChangeHP targetType valF) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c   <- characterByID cid
        map <- formulaMapC c
        n   <- evalWith map valF
        updateCharacterWith cid (setHp (Chara.hp c + n))
    doEvent' (Ev.ChangeMP targetType kind lvs valF) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c   <- characterByID cid
        map <- formulaMapC c
        n   <- evalWith map valF
        updateCharacterWith cid (\c' ->
            let (mageMps, priestMps) = Chara.mp c'
                (maxMageMps, maxPriestMps) = Chara.maxmp c'

                updateAt :: Int -> (a -> a) -> [a] -> [a]
                updateAt idx f xs = take idx xs ++ [f (xs !! idx)] ++ drop (idx + 1) xs

                updateLevels :: [Int] -> [Int] -> [Int] -> [Int]
                updateLevels targetLvs currentLvMps maxLvMps = foldl (\mps lv ->
                    let current = mps !! (lv - 1)
                        maxi    = maxLvMps !! (lv - 1)
                        new     = max 0 (min maxi (current + n))
                    in updateAt (lv - 1) (const new) mps
                    ) currentLvMps targetLvs

                newMps = case kind of
                    Spell.M -> (updateLevels lvs mageMps maxMageMps, priestMps)
                    Spell.P -> (mageMps, updateLevels lvs priestMps maxPriestMps)
            in c' { Chara.mp = newMps })
    doEvent' (Ev.ChangeLevel targetType valF) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c <- characterByID cid
        d <- flip evalWith valF =<< formulaMapC c
        let nl = max 1 (Chara.lv c + d)
        updateCharacterWith cid (\c' -> c' { Chara.lv = nl, Chara.exp = Chara.totalExpToLv (Chara.job c') nl })
    doEvent' (Ev.ChangeJob targetType jobId) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        j <- asks $ find ((== jobId) . Chara.jobID) . jobs
        case j of Just j' -> updateCharacterWith cid (\c -> c { Chara.equips = [], Chara.job = j' })
                  Nothing -> return ()
    doEvent' (Ev.LearningSpell targetType spellIdF) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        c   <- characterByID cid
        map <- formulaMapC c
        sid <- SpellID <$> evalWith map spellIdF
        s   <- spellByID sid
        case s of
            Nothing -> return ()
            Just spell -> do
                let (mageMpFormula, priestMpFormula) = Chara.mpFormula (Chara.job c)
                    canLearn = case Spell.kind spell of
                        Spell.M -> not $ null mageMpFormula
                        Spell.P -> not $ null priestMpFormula
                    hasLearned = sid `elem` Chara.spells c
                when (canLearn && not hasLearned) $ do
                    updateCharacterWith cid (\c' -> c' { Chara.spells = sort (sid : Chara.spells c') })
    doEvent' (Ev.ForgetSpell targetType sid) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        updateCharacterWith cid (\c' -> c' { Chara.spells = filter (/= sid) (Chara.spells c') })
    doEvent' (Ev.GiveTitle targetType titleLs) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        t <- switchL titleLs
        updateCharacterWith cid (Chara.addTitle t)
    doEvent' (Ev.RemoveTitle targetType titleLs) next = doEventToCharacter targetType (next isHidden) $ \cid -> do
        let tEn = switchL' ENG titleLs
            tJp = switchL' JPN titleLs
        updateCharacterWith cid (Chara.removeTitle tEn . Chara.removeTitle tJp)

    doEvent' (Ev.ChangeEventFlag idx f) next = GameAuto $ do
        efs <- eventFlags <$> world
        map <- formulaMapP
        n   <- evalWith map f
        modify $ \w -> w { eventFlags = take idx efs ++ [n] ++ drop (idx + 1) efs }
        run $ next isHidden

    doEvent' (Ev.ChangeLeader pos) next = next isHidden --MEMO:this event has no mean in this timing.

    doEvent' (Ev.PlaySoundEffect s) next = addEff (withSE s) (next isHidden)
    doEvent' (Ev.PlayBGM Ambient) next   = addEff (withBGM TurnOff) (events [Resume (changeWaitTime 1)]
                                         $ addEff (withBGM Ambient) (next isHidden))
    doEvent' (Ev.PlayBGM s) next         = addEff (withBGM s) (next isHidden)

    doEvent' (Ev.StartBattle f nextWin nextRun) next = GameAuto $ do
        map <- formulaMapP
        eid <- EnemyID <$> evalWith map f
        run $ toBattle eid (doEvent' nextWin next, doEvent' nextRun next)
    doEvent' (Ev.DismissEnemies awardRewards) next = GameAuto $ do
        p <- place <$> world
        case p of
          InBattle pos ess ->
            if awardRewards then do
              forM_ (concat ess) $ \e ->
                when (Enemy.hp e > 0) $
                  updateEnemy e (\e' -> addStatusError Dead (e' { Enemy.hp = 0 }))
              run $ next isHidden
            else do
              movePlace (InBattle pos [])
              case dismissBattle of
                Just esc -> run esc
                Nothing  -> run $ next isHidden
          _ -> run $ next isHidden

    -- others
    doEvent' (Ev.AsSpell sid) next = GameAuto $ do
        s' <- spellByID sid
        run $ case s' of Just s  -> spelling s (next isHidden)
                         Nothing -> next isHidden
    doEvent' (Ev.ApplySpellEffect tgt eff) next =
        let sdef = Spell.Define {
                  Spell.name        = ""
                , Spell.kind        = Spell.M
                , Spell.lv          = 0
                , Spell.attrLabels  = []
                , Spell.target      = tgt
                , Spell.effect      = eff
                , Spell.enableIn    = [Spell.InCamp, Spell.InBattle]
                , Spell.information = EnJp "" ""
            }
        in spelling sdef (next isHidden)
    doEvent' (Ev.LocateInMaze noTargetMsg promptMsg) next = locateInMazePage 0 noTargetMsg promptMsg (next False)

    doEvent' (Ev.Reference eid) next = GameAuto $ do
        evDB  <- asks mazeEvents
        case Map.lookup eid evDB of Nothing   -> run $ next isHidden
                                    Just edef -> run $ doEvent' edef next
    doEvent' Ev.End    _ = whenEnd    isHidden
    doEvent' Ev.Escape _ = whenEscape isHidden

    doEvent' (Ev.Events [])         next = next isHidden
    doEvent' (Ev.Events (Ev.End   :_)) _ = whenEnd    isHidden
    doEvent' (Ev.Events (Ev.Escape:_)) _ = whenEscape isHidden
    doEvent' (Ev.Events (Ev.ChangeLeader pos:es)) next = GameAuto $ do
        cid <- characterIDInPartyAtS pos
        run $ doEventInner isHidden (fromMaybe cidRep cid) (Ev.Events es) whenEscape whenEnd spelling toBattle dismissBattle
    doEvent' (Ev.Events (edef:es)) next = doEvent' edef $ \isHidden' -> doEvent' (Ev.Events es) next

    
    doEventToCharacter :: Ev.TargetType -> GameMachine -> (CharacterID -> GameState()) -> GameMachine
    doEventToCharacter Ev.Leader next' e = with [e cidRep] next'
    doEventToCharacter Ev.All    next' e = GameAuto $ do
        cids <- party <$> world
        run $ with (e <$> cids) next'

    doEventToCharacterAny :: Ev.TargetType -> GameMachine -> GameMachine -> (CharacterID -> GameState Bool) -> GameMachine
    doEventToCharacterAny Ev.Leader next1 next2 e = GameAuto $ do
        suc <- e cidRep
        run $ if suc then next1 else next2
    doEventToCharacterAny Ev.All    next1 next2 e = GameAuto $ do
        cids <- party <$> world
        run $ doEventToCharacterAny' next1 next2 e cids
    doEventToCharacterAny' next1 next2 e [] = next2
    doEventToCharacterAny' next1 next2 e (cid:cids) = GameAuto $ do
        suc <- e cid
        run $ if suc then next1 else doEventToCharacterAny' next1 next2 e cids


matchCondition :: CharacterID -> Ev.Condition -> GameState Bool
matchCondition _ (Ev.PartyHasItem iid mustIdentified) = do
    os  <- mapM characterByID . party =<< world
    let is = concatMap Chara.items os
    return $ any (\(ItemInf id identified) -> id == iid && (not mustIdentified || identified)) is
matchCondition _ (Ev.PartyHasTitle titleLs) = do
    os  <- mapM characterByID . party =<< world
    let tEn = switchL' ENG titleLs
        tJp = switchL' JPN titleLs
        ts  = concatMap Chara.titles os
    return $ any (\t -> t == tEn || t == tJp) ts
matchCondition _ (Ev.PartyExistAlignment as) = do
    os  <- mapM characterByID . party =<< world
    return $ any (`elem` as) (Chara.alignment <$> os)
matchCondition _ (Ev.PartyNotExistAlignment as) = do
    os  <- mapM characterByID . party =<< world
    return $ all (`notElem` as) (Chara.alignment <$> os)
matchCondition _ (Ev.PartyPositionIs ps) = flip elem ps <$> currentPosition
matchCondition _ (Ev.FormulaCheckParty f) = do
    os  <- mapM characterByID . party =<< world
    map <- formulaMapP
    n   <- evalWith map f
    happens n
matchCondition cidRep (Ev.FormulaCheckLeader f) = do
    c   <- characterByID cidRep
    map <- formulaMapC c
    n   <- evalWith map f
    happens n
matchCondition cidRep (Ev.And cs) = and <$> mapM (matchCondition cidRep) cs
matchCondition cidRep (Ev.Or  cs) = or  <$> mapM (matchCondition cidRep) cs
matchCondition _ Ev.Otherwise = return True
matchCondition cidRep (Ev.LeaderKnowSpell sid) = knowSpell cidRep sid
matchCondition _ (Ev.AnyOneKnowSpell sid) = do
    cids <- party <$> world
    known <- filterM (`knowSpell` sid) cids
    return $ not (null known)
matchCondition cidRep (Ev.LeaderIsJobOf js) = do
    c   <- characterByID cidRep
    return $ Chara.jobID (Chara.job c) `elem` js
matchCondition _ (Ev.AnyOneIsJobOf js) = do
    cids <- party <$> world
    matched <- filterM (\cid -> do
        c <- characterByID cid
        return $ Chara.jobID (Chara.job c) `elem` js
        ) cids
    return $ not (null matched)


updownEffect :: Position -> Bool -> [(GameState (), Event)]
updownEffect p toUp =[(upStep 3, wait  75 Nothing)
                     , (upStep 2, wait  75 Nothing)
                     , (upStep 2, wait  50 Nothing)
                     , (upStep 1, wait  75 Nothing)
                     , (upStep 2, wait  90 Nothing)
                     , (upStep 1, wait 150 Nothing)
                     , (upStep 3, wait  60 Nothing)
                     , (upStep 1, wait  70 Nothing)
                     , (upStep 2, wait  80 Nothing)
                     , (upStep 1, wait 150 Nothing)
                     , (upStep 1, wait  80 Nothing)
                     , (upStep 1, wait  80 Nothing)
                     ] ++ 
                     [(upRest >> movePlace (InMaze p), wait 150 Nothing)] ++ 
                     [
                       (upStep 3, wait  50 Nothing)
                     , (upStep 2, wait  75 Nothing)
                     , (upStep 2, wait  75 Nothing)
                     , (upStep 1, wait  75 Nothing)
                     , (upStep 2, wait  90 Nothing)
                     , (upStep 1, wait 140 Nothing)
                     , (upStep 3, wait  80 Nothing)
                     , (upStep 1, wait 250 Nothing)
                     , (upStep 2, wait  80 Nothing)
                     , (upStep 4, wait  80 Nothing)
                     , (upStep 2, wait  60 Nothing)
                     , (upStep (-3), wait  80 Nothing)
                     ]
  where
    r = if toUp then 1 else -1
    upStep :: Int -> GameState ()
    upStep n = modify (\w -> w { sceneTrans = sceneTrans w . translate (0, n * r) })
    upRest   = modify (\w -> w { sceneTrans = translate (0, -20 * r) })

pickRandomN :: Int -> [a] -> GameState [a]
pickRandomN n xs
    | n <= 0 || null xs = return []
    | otherwise = do
        idx <- randomNext 0 (length xs - 1)
        let picked = xs !! idx
            rest   = take idx xs ++ drop (idx + 1) xs
        (picked :) <$> pickRandomN (n - 1) rest

locateInMazePage :: Int -> LanguageSet String -> LanguageSet String -> GameMachine -> GameMachine
locateInMazePage page noTargetMsg promptMsg next = GameAuto $ do
    missing <- inMazeMember <$> world
    if null missing then do
        m <- switchL noTargetMsg
        run $ events [message m] next
    else if page /= 0 && page * 9 >= length missing then
        run $ locateInMazePage 0 noTargetMsg promptMsg next
    else if page < 0 then
        run $ locateInMazePage ((length missing - 1) `div` 9) noTargetMsg promptMsg next
    else do
        let slice = take 9 . drop (page * 9) $ missing
        cs  <- mapM (characterByID . fst) slice
        hdr <- switchL promptMsg
        ctl <- switchL $ EnJp "^#)Select  ^N)ext  ^P)rev  ^L)eave `[`E`S`C`]\n\n"
                              "^#)選択  ^N)次へ  ^P)前へ  ^L)離れる `[`E`S`C`]\n\n"
        let rows = [ show i ++ ") " ++ Chara.name c | (i, c) <- zip [1..] cs ]
            msg  = (if null hdr then "" else hdr ++ "\n") ++ ctl ++ unlines rows
            ways = (Key "l", next)
                 : (Key "n", locateInMazePage (page + 1) noTargetMsg promptMsg next)
                 : (Key "p", locateInMazePage (page - 1) noTargetMsg promptMsg next)
                 : cmdNums (length slice) (\i -> showLocated (slice !! (i - 1)) next)
        run $ selectEsc (message msg) ways
  where
    showLocated :: (CharacterID, Position) -> GameMachine -> GameMachine
    showLocated (cid, mpos) cont = GameAuto $ do
        c   <- characterByID cid
        cur <- currentPosition
        let cname = Chara.name c
        hint <- if z mpos == z cur then do
            let dx   = x mpos - x cur
                dy   = y mpos - y cur
                dist = max (abs dx) (abs dy)
            if dx == 0 && dy == 0 then
                switchL $ EnJp (cname ++ " is sensed right here at this spot.")
                               (cname ++ " の気配はすぐ足元に感じる。")
            else do
                let (dirEn, dirJp) = compassDir dx dy
                    (dstEn, dstJp)
                      | dist <= 3  = ("nearby", "すぐ近く")
                      | dist <= 10 = ("some distance away", "やや離れた場所")
                      | otherwise  = ("far away", "遠く")
                switchL $ EnJp (cname ++ " is sensed " ++ dstEn ++ " to the " ++ dirEn ++ " on this floor.")
                               (cname ++ " の気配はこの階の" ++ dirJp ++ "（" ++ dstJp ++ "）に感じる。")
        else do
            ex <- existMazeInfAt (z mpos)
            fname <- if ex then fst3 <$> mazeInfAt (z mpos)
                           else return ("B" ++ show (z mpos + 1) ++ "F")
            let (depEn, depJp) = if z mpos > z cur then ("deeper below", "さらに深い階層")
                                                   else ("higher up", "より浅い階層")
            switchL $ EnJp (cname ++ " is sensed " ++ depEn ++ " (around " ++ fname ++ ").")
                           (cname ++ " の気配は" ++ depJp ++ "（" ++ fname ++ "付近）に感じる。")
        run $ events [message hint] cont

    compassDir :: Int -> Int -> (String, String)
    compassDir dx dy
        | abs dx * 2 < abs dy = if dy > 0 then ("north", "北") else ("south", "南")
        | abs dy * 2 < abs dx = if dx > 0 then ("east", "東") else ("west", "西")
        | dy > 0 && dx > 0    = ("northeast", "北東")
        | dy > 0 && dx < 0    = ("northwest", "北西")
        | dy < 0 && dx > 0    = ("southeast", "南東")
        | otherwise           = ("southwest", "南西")
