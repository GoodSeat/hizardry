module Engine.InEvent (
    doEvent, doEventMaybeEncountEnemy, doEventInBattle
  , wrapDisplayLines, paginateReply
) where

import PreludeL
import Control.Monad (when, filterM, foldM_, forM)
import Control.Monad.State (modify, gets, forM_)
import Control.Monad.Reader (asks)
import Data.Char (isAscii, isSpace)
import Data.Function ((&))
import Data.List (sort, find, deleteBy, intercalate, isPrefixOf)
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
import qualified Data.Items as Item
import qualified Data.Spells as Spell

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
doEventInner isHidden cidRep edef whenEscape whenEnd spelling toBattle dismissBattle =
    doEventInnerCtx isHidden Nothing cidRep edef whenEscape whenEscape whenEnd spelling toBattle dismissBattle

doEventInnerCtx :: IsImplicit
                -> Maybe (LanguageSet String)                              -- ^ item just shown in SelectItem (safe identified/unidentified name)
                -> CharacterID
                -> Ev.Define
                -> (IsImplicit -> GameMachine)                            -- ^ when normal completion (no End/Escape)
                -> (IsImplicit -> GameMachine)                            -- ^ when Escape Event
                -> (IsImplicit -> GameMachine)                            -- ^ when End Event
                -> (Spell.Define -> GameMachine -> GameMachine)           -- ^ GameMachine for spelling
                -> (EnemyID -> (GameMachine, GameMachine) -> GameMachine) -- ^ GameMachine to battle
                -> Maybe GameMachine                                      -- ^ optional dismissBattle
                -> GameMachine
doEventInnerCtx isHidden mShownItem cidRep edef whenFinish whenEscape whenEnd spelling toBattle dismissBattle = doEvent' edef whenFinish
  where
    candidates :: [(String, Ev.Define)] -> [(Input, GameMachine)]
    candidates = concatMap (\(m, edef) -> [(Key x, doEventInnerCtx False mShownItem cidRep edef whenEscape whenEscape whenEnd spelling toBattle dismissBattle)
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
            let ItemInf iid isDet = Chara.itemInfAt c i
            item <- itemByID iid
            let shownLs = if isDet then Item.name item else Item.nameUndetermined item
            ev <- findEv cds c iid
            run $ case ev of Nothing -> next isHidden
                             Just e  -> doEventInnerCtx False (Just shownLs) cidRep (Ev.Events [Ev.ChangeLeader pos, e]) next whenEscape whenEnd spelling toBattle dismissBattle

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
        map <- formulaMapP
        n   <- evalWith map f
        modify (setEventFlag idx n)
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

    doEvent' (Ev.AiTalk prof fallbackEv) next = GameAuto $ do
        promptTxt <- switchL (Ev.anpPrompt prof)
        let exitToReturn = case Ev.anpReturnEvent prof of
              Just gid -> doEvent' (Ev.Reference gid) next
              Nothing  -> next False
            trim s = reverse . dropWhile isSpace . reverse . dropWhile isSpace $ s
            onPlayerInput (Key raw)
              | raw == "\ESC" || raw == "\n" || null (trim raw) = exitToReturn
              | otherwise = buildAndRequestAi (trim raw)
            onPlayerInput _ = exitToReturn
            buildAndRequestAi playerTxt = GameAuto $ do
              w <- world
              npcNm <- switchL (Ev.anpName prof)
              persona <- switchL (Ev.anpPersona prof)
              bg <- switchL (Ev.anpBackground prof)
              forb <- switchL (Ev.anpForbidden prof)
              matchedRules <- filterM (matchCondition cidRep . Ev.acrCondition) (Ev.anpContextRules prof)
              facts <- mapM (switchL . Ev.acrFact) matchedRules
              activeSpecs <- filterM (\sp -> case Ev.aasGuard sp of
                  Nothing   -> return True
                  Just cond -> matchCondition cidRep cond) (Ev.anpActions prof)
              actionPairs <- forM activeSpecs $ \sp -> do
                desc <- switchL (Ev.aasDescription sp)
                return (Ev.aasId sp, desc)
              let langStr = case language (worldOption w) of
                              ENG -> "ENG"
                              JPN -> "JPN"
                  mem = Map.findWithDefault emptyNpcMemory (Ev.anpId prof) (npcMemories w)
                  req = AiNpcRequest
                    { airNpcId         = Ev.anpId prof
                    , airNpcName       = npcNm
                    , airPersona       = persona
                    , airBackground    = bg
                    , airForbidden     = forb
                    , airWorldFacts    = facts
                    , airMemorySummary = nmSummary mem
                    , airRecentTurns   = nmRecentTurns mem
                    , airActions       = actionPairs
                    , airLanguage      = langStr
                    , airPlayerText    = playerTxt
                    , airPic           = Ev.anpPic prof
                    }
              return (RequestAiNpc req, handleAiReply playerTxt)
            handleAiReply playerTxt (AiReply resp)
              | aipFallback resp = GameAuto $ do
                  (fbEv, fbNext) <- run (doEvent' fallbackEv next)
                  case fbEv of
                    General d | needPhrase d -> run (fbNext (Key playerTxt))
                    _                        -> return (fbEv, fbNext)
              | otherwise = GameAuto $ do
                  modify (recordNpcMemory (Ev.anpId prof) playerTxt (aipReply resp) (aipMemoryNote resp))
                  let pages = paginateReply 52 4 (aipReply resp)
                      afterDialogue = if aipEndConversation resp
                                        then exitToReturn
                                        else doEvent' (Ev.AiTalk prof fallbackEv) next
                  -- Defense-in-depth: re-verify action ID & guard condition inside Haskell
                  mValidAction <- case aipAction resp of
                    Nothing -> return Nothing
                    Just aid -> case find ((== aid) . Ev.aasId) (Ev.anpActions prof) of
                      Nothing -> return Nothing
                      Just spec -> do
                        ok <- case Ev.aasGuard spec of
                          Nothing   -> return True
                          Just cond -> matchCondition cidRep cond
                        return $ if ok then Just (Ev.aasEvent spec) else Nothing
                  let afterPages = case mValidAction of
                        Nothing  -> afterDialogue
                        Just evA -> doEventInnerCtx False mShownItem cidRep evA (const afterDialogue) whenEscape (const afterDialogue) spelling toBattle dismissBattle
                  run $ talkPages (-12) (Ev.anpPic prof) pages afterPages
            handleAiReply _ _ = doEvent' fallbackEv next
        return (ask promptTxt (Ev.anpPic prof), onPlayerInput)

    doEvent' (Ev.AiReact profEvId sitLs fallbackEv) next = GameAuto $ do
        evDB <- asks mazeEvents
        case Map.lookup profEvId evDB of
          Just (Ev.AiTalk prof _) -> do
            w <- world
            npcNm   <- switchL (Ev.anpName prof)
            persona <- switchL (Ev.anpPersona prof)
            bg      <- switchL (Ev.anpBackground prof)
            forb    <- switchL (Ev.anpForbidden prof)
            rawSit  <- switchL sitLs
            itemTxt <- maybe (return "") switchL mShownItem
            let sitTxt = replaceSubstr "{item}" itemTxt rawSit
            matchedRules <- filterM (matchCondition cidRep . Ev.acrCondition) (Ev.anpContextRules prof)
            facts <- mapM (switchL . Ev.acrFact) matchedRules
            let langStr = case language (worldOption w) of
                            ENG -> "ENG"
                            JPN -> "JPN"
                mem = Map.findWithDefault emptyNpcMemory (Ev.anpId prof) (npcMemories w)
                req = AiNpcRequest
                  { airNpcId         = Ev.anpId prof
                  , airNpcName       = npcNm
                  , airPersona       = persona
                  , airBackground    = bg
                  , airForbidden     = forb
                  , airWorldFacts    = facts
                  , airMemorySummary = nmSummary mem
                  , airRecentTurns   = nmRecentTurns mem
                  , airActions       = []
                  , airLanguage      = langStr
                  , airPlayerText    = sitTxt
                  , airPic           = Ev.anpPic prof
                  }
                handleReact (AiReply resp)
                  | aipFallback resp || all isSpace (aipReply resp) = doEvent' fallbackEv next
                  | otherwise = GameAuto $ do
                      modify (recordNpcMemory (Ev.anpId prof) sitTxt (aipReply resp) (aipMemoryNote resp))
                      let pages = paginateReply 52 4 (aipReply resp)
                          cont  = next False
                      run $ talkPages (-12) (Ev.anpPic prof) pages cont
                handleReact _ = doEvent' fallbackEv next
            return (RequestAiNpc req, handleReact)
          _ -> run (doEvent' fallbackEv next)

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
        run $ doEventInnerCtx isHidden mShownItem (fromMaybe cidRep cid) (Ev.Events es) next whenEscape whenEnd spelling toBattle dismissBattle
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
updownEffect p toUp =
       [ (return (), withVisualEffect (stairsEffect toUp (y * r)) (wait ms Nothing))
       | (y, ms) <- zip (tail (scanl (+) 0 (fst <$> preSteps))) (snd <$> preSteps)
       ]
    ++ [ (movePlace (InMaze p), withVisualEffect (stairsEffect toUp (-20 * r)) (wait 150 Nothing)) ]
    ++ [ (return (), withVisualEffect (stairsEffect toUp (y * r)) (wait ms Nothing))
       | (y, ms) <- zip (tail (scanl (+) (-20) (fst <$> postSteps))) (snd <$> postSteps)
       ]
  where
    r = if toUp then 1 else -1
    preSteps  = [(3, 75), (2, 75), (2, 50), (1, 75), (2, 90), (1, 150), (3, 60), (1, 70), (2, 80), (1, 150), (1, 80), (1, 80)]
    postSteps = [(3, 50), (2, 75), (2, 75), (1, 75), (2, 90), (1, 140), (3, 80), (1, 250), (2, 80), (4, 80), (2, 60), (-3, 80)]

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

-- =======================================================================
-- CUI Display-Width Line Wrapping & Pagination for Free-Form AI Replies
-- =======================================================================

charDisplayWidth :: Char -> Int
charDisplayWidth c
  | c == '\t' = 2
  | isAscii c = 1
  | otherwise = 2

strDisplayWidth :: String -> Int
strDisplayWidth = sum . map charDisplayWidth

-- | Wrap text into lines whose display width never exceeds @maxCols@ (half-width
--   ASCII = 1, full-width CJK = 2), preserving explicit newlines and preferring
--   natural break points (spaces, Japanese punctuation, keeping ASCII words intact).
wrapDisplayLines :: Int -> String -> [String]
wrapDisplayLines maxCols txt
  | maxCols <= 2 = lines txt
  | null txt     = []
  | otherwise    = concatMap (wrapParagraph maxCols) (splitNewlines txt)
  where
    splitNewlines "" = []
    splitNewlines s =
      let (l, r) = break (== '\n') s
          l' = filter (/= '\r') l
      in case r of
           []     -> [l']
           (_:rs) -> l' : splitNewlines rs

    wrapParagraph _ "" = [""]
    wrapParagraph lim para = go "" 0 (tokenize para)
      where
        go cur _ [] = [trimRight cur]
        go cur w (tok:rest)
          | null cur && tw <= lim = go tok tw rest
          | w + tw <= lim         = go (cur ++ tok) (w + tw) rest
          | tw > lim              =
              let prefix = if null cur then [] else [trimRight cur]
                  chunks = hardSplit lim tok
              in case reverse chunks of
                   []     -> prefix ++ go "" 0 rest
                   (lastC:initRev) ->
                     prefix ++ reverse initRev ++ go lastC (strDisplayWidth lastC) rest
          | otherwise             =
              trimRight cur : go (dropWhile (== ' ') tok) (strDisplayWidth (dropWhile (== ' ') tok)) rest
          where
            tw = strDisplayWidth tok

        trimRight = reverse . dropWhile (== ' ') . reverse

        -- Group ASCII words and parenthetical furigana like "(せいず)" together
        tokenize [] = []
        tokenize (c:cs)
          | c == ' ' = " " : tokenize cs
          | c == '(' || c == '（' =
              let closeCh = if c == '(' then ')' else '）'
                  (inner, after) = break (== closeCh) cs
              in case after of
                   (cl:rs) | length inner <= 12 -> (c : inner ++ [cl]) : tokenize rs
                   _                            -> [c] : tokenize cs
          | isAsciiWord c =
              let (wTail, after) = span isAsciiWord cs
              in (c : wTail) : tokenize after
          | otherwise = [c] : tokenize cs

        isAsciiWord ch = isAscii ch && not (isSpace ch) && ch /= '(' && ch /= ')'

        hardSplit _ [] = []
        hardSplit lim' xs =
          let (taken, rem') = takeWidth lim' xs
          in taken : hardSplit lim' rem'

        takeWidth _ [] = ([], [])
        takeWidth remW (c:cs) =
          let cw = charDisplayWidth c
          in if cw > remW
               then ([], c:cs)
               else let (t, r) = takeWidth (remW - cw) cs in (c:t, r)

-- | Render paginated AI dialogue pages character-by-character using 'talk'
--   (negative @dt@ enables instant key-skip, matching classic 'Ev.MessageT').
talkPages :: Int -> Maybe PictureInf -> [String] -> GameMachine -> GameMachine
talkPages _  _   []        cont = cont
talkPages dt pic (pg:rest) cont
  | null pg   = talkPages dt pic rest cont
  | otherwise = talk pg dt pic (talkPages dt pic rest cont)

-- | Split wrapped lines into pages of at most @maxLinesPerPage@ lines each.
paginateReply :: Int -> Int -> String -> [String]
paginateReply maxCols maxLinesPerPage txt =
  let ls = dropWhile null . reverse . dropWhile null . reverse $ wrapDisplayLines maxCols txt
  in if null ls
       then []
       else map (intercalate "\n") (chunksOf (max 1 maxLinesPerPage) ls)
  where
    chunksOf _ [] = []
    chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | Replace all non-overlapping occurrences of @needle@ in @haystack@ with @rep@.
replaceSubstr :: String -> String -> String -> String
replaceSubstr [] _ haystack = haystack
replaceSubstr needle rep haystack = go haystack
  where
    nLen = length needle
    go [] = []
    go s@(c:cs)
      | needle `isPrefixOf` s = rep ++ go (drop nLen s)
      | otherwise             = c : go cs
