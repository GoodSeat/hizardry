{-# LANGUAGE TupleSections #-}
module Engine.CharacterAction
where

import PreludeL hiding (lookup)
import Control.Monad (when, join, forM, forM_, filterM)
import Control.Monad.Reader (asks)
import Control.Monad.State (gets, modify)
import Data.Map hiding (filter, null, foldl, take, drop)
import Data.Function ((&), on)
import Data.List (isInfixOf, unlines, sortBy, groupBy, intercalate, find, findIndex)
import Data.Maybe (catMaybes, isJust, isNothing, fromJust)

import Engine.GameAuto
import Engine.Utils
import Engine.InEvent
import Data.Primitive
import Data.World
import Data.Maze
import Data.Formula
import Data.Bifunctor (bimap)
import Data.Char (toLower)
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Spells as Spell
import qualified Data.Items as Item


-- =================================================================================
-- character inspection.
-- ---------------------------------------------------------------------------------

inspectCharacter :: GameMachine -> Bool -> PartyPos -> GameMachine
inspectCharacter h canSpell i = GameAuto $ do
    cid <- characterIDInPartyAt i
    c   <- characterInPartyAt i
    cmdsInspect <- cmdNumPartiesWhen $ bimap (inspectCharacter h canSpell) (const True)
    let job = Chara.job c
        canIdentify = isJust (Chara.identifyItemChance (Chara.job c)) && not (c `hasStatusError` Fear 0) && hpOf c > 0
        canSpell' = canSpell && hpOf c > 0 && not (any (c `hasStatusError`) cantSpellStatus)
        cancel = inspectCharacter h canSpell i
        canUsePos pos = do
            def <- itemByID $ Chara.itemAt c pos
            return $ Chara.canUse c def
        canHandle inf = do
          def <- itemByID $ itemID inf
          return $ Chara.canUse c def && identified inf
    eips <- filterM canUsePos [(Chara.ItemA)..(toEnum $ length (Chara.items c) - 1)] 
    let iCast  = askInStatus cid
        sCast  = showStatus cid
    sItemA <- switchL (EnJp (const (sCast $ "Select item (" ++ textItemCandidate c ++ ").  ^L)eave"))
                          (const (sCast $ "アイテムを選択(" ++ textItemCandidate c ++ ").  ^L)離れる")))
    sItem  <- switchL (EnJp (const (showStatusEquip cid eips $ "Select item (" ++ textItemCandidate c ++ ").  ^L)eave"))
                          (const (showStatusEquip cid eips $ "アイテムを選択(" ++ textItemCandidate c ++ ").  ^L)離れる")))
    let dItem  = sCast
        eItem  = showStatusEquip cid
        msgENG
         | canSpell' && not canIdentify =
                   "^U)se Item     ^D)rop Item    ^T)rade Item    ^E)quip  \n" ++
                   "^R)ead Spell   ^S)pell        ^P)ool Money             \n" ++
                   "^#)Inspect     ^?)Check Item  ^L)eave `[`E`S`C`]         "
         | not canSpell' && not canIdentify =
                   "^U)se Item     ^D)rop Item    ^T)rade Item   ^E)quip   \n" ++
                   "^R)ead Spell   ^P)ool Money   ^#)Inspect               \n" ++
                   "^?)Check Item  ^L)eave `[`E`S`C`]                        "
         | canSpell' && canIdentify =
                   "^U)se Item     ^D)rop Item    ^T)rade Item   ^E)quip   \n" ++
                   "^R)ead Spell   ^S)pell        ^P)ool Money   ^I)dentify\n" ++
                   "^#)Inspect     ^?)Check Item  ^L)eave `[`E`S`C`]         "
         | otherwise =
                   "^U)se Item     ^D)rop Item    ^T)rade Item   ^E)quip   \n" ++
                   "^R)ead Spell   ^P)ool Money   ^I)dentify               \n" ++
                   "^#)Inspect     ^?)Check Item  ^L)eave `[`E`S`C`]         "
        msgJPN
         | canSpell' && not canIdentify =
                   "^U)使用する     ^D)捨てる       ^T)交換する    ^E)装備する\n" ++
                   "^R)呪文書を読む ^S)呪文を唱える ^P)集金する               \n" ++
                   "^#)他のメンバー ^?)アイテム確認 ^L)離れる `[`E`S`C`]        "
         | not canSpell' && not canIdentify =
                   "^U)使用する     ^D)捨てる       ^T)交換する    ^E)装備する\n" ++
                   "^R)呪文書を読む ^P)集金する     ^#)他のメンバー           \n" ++
                   "^?)アイテム確認 ^L)離れる `[`E`S`C`]                        "
         | canSpell' && canIdentify =
                   "^U)使用する     ^D)捨てる       ^T)交換する    ^E)装備する\n" ++
                   "^R)呪文書を読む ^S)呪文を唱える ^P)集金する    ^I)識別する\n" ++
                   "^#)他のメンバー ^?)アイテム確認 ^L)離れる `[`E`S`C`]        "
         | otherwise =
                   "^U)使用する     ^D)捨てる       ^T)交換する    ^E)装備する\n" ++
                   "^R)呪文書を読む ^I)識別する                               \n" ++
                   "^#)他のメンバー ^?)アイテム確認 ^L)離れる `[`E`S`C`]        "
    msg <- switchL (EnJp msgENG msgJPN)
    run $ selectWhenEsc (showStatus cid msg)
                      $ (Key "l", h, True)
                      : (Key "s", inputSpell Spell.InCamp (Just cid) c iCast sCast (spellInCamp i cancel) cancel, canSpell')
                      : (Key "u", selectItem sItem canHandle (useItem sCast (useItemInCamp i cancel)) c cancel, True)
                      : (Key "d", selectDropItem dItem i c cancel, True)
                      : (Key "t", selectTradeItem eItem i cancel, True)
                      : (Key "e", equip           eItem i c cancel, True)
                      : (Key "i", identifyItem    dItem i c cancel, canIdentify)
                      : (Key "r", readSpell cancel cid, True)
                      : (Key "g", with [msgDebug $ show (Chara.spells c)] cancel, True)
                      : (Key "p", GameAuto (poolGoldTo cid >> run cancel), True)
                      : (Key "\16128", selectItem sItemA (const $ return True) checkItem c cancel, True)
                      : (Key "?"     , selectItem sItemA (const $ return True) checkItem c cancel, True)
                      : cmdsInspect

checkItem :: Chara.Character -> Chara.ItemPos -> GameMachine -> GameMachine
checkItem c i next = GameAuto $ do
    txt1 <- switchL (EnJp "** You must identify what it is. **" "** 識別されていません。 **")
    let known = identified $ Chara.itemInfAt c i
    if not known then
      run $ events [Resume (changeFlash txt1)] next
    else do
      def <- itemByID $ Chara.itemAt c i
      let (ifm, pic) = Item.itemInformation def
      msg <- switchL ifm
      run $ events [Resume (changeFlash msg . withPicture (Just pic))] next

identifyItem :: (String -> Event)
             -> PartyPos
             -> Chara.Character
             -> GameMachine
             -> GameMachine
identifyItem msgForSelect src c cancel = GameAuto $ do
    cid <- characterIDInPartyAt src
    txt1 <- switchL (EnJp "No unidentified items." "未識別のアイテムはありません。") 
    txt2 <- switchL (EnJp ("Select target item (" ++ textItemCandidate c ++ ").\n^L)eave `[`E`S`C`]")
                          ("対象のアイテムを選択(" ++ textItemCandidate c ++ ").\n^L)離れる `[`E`S`C`]"))
    let unidentifiedItems = filter (not . identified) (Chara.items c)
    run $ if null unidentifiedItems then
            events [msgForSelect txt1] cancel
          else
            selectItem (const $ msgForSelect txt2) (return . not . identified) (doIdentifyItem cid cancel) c cancel

doIdentifyItem :: CharacterID
               -> GameMachine
               -> Chara.Character
               -> Chara.ItemPos
               -> GameMachine
               -> GameMachine
doIdentifyItem cid cancel _ i _ = GameAuto $ do
    c   <- characterByID cid
    job <- Chara.job <$> characterByID cid
    let inf = Chara.itemInfAt c i
    itemDef <- itemByID (itemID inf)
    let charLv = Chara.lv c
    let ilv  = Item.itemLv itemDef
        isC  = Item.Cursed `elem` Item.attributes itemDef
        etyp = Item.equipType itemDef

    let es = Chara.equips c
    items <- mapM itemByID (itemID <$> es)
    let es' = snd <$> filter ((/= Item.equipType itemDef) . Item.equipType . fst) (zip items es)
    let forceEquip = updateCharacter cid $ c { Chara.equips = inf : es' }

    txt1 <- switchL (EnJp "You cannot identify items." "あなたにアイテムの識別はできない。") 
    txt2 <- switchL (EnJp "Identified." "識別に成功した。") 
    txt3 <- switchL (EnJp "Identification failed." "何の手掛かりもない。") 
    txt4 <- switchL (EnJp "Oops! You touched the item!" "おっと ! 触ってしまった !") 

    case Chara.identifyItemChance job of
        Nothing -> run $ events [showStatus cid txt1] cancel
        Just formula -> do
            m <- formulaMapSO (Left c) (Left c) -- self-targeting for formula evaluation
            successChance <- evalWith (insert "itemLv" ilv m) formula
            roll <- happens successChance
            if roll then do
                let newInf = inf { identified = True }
                updateCharacter cid (c { Chara.items = replaceItemAt (Chara.items c) i newInf })
                recordItemIdentified (itemID inf)
                run $ events [showStatus cid txt2] cancel
            else do
                beFear <- happens 20
                if not beFear then
                    run $ events [showStatus cid txt3] cancel
                else do
                    updateCharacterWith cid $ addStatusError (Fear 30)
                    when (isC && isJust etyp) forceEquip
                    run $ events [showStatus cid txt4] cancel


replaceItemAt :: [ItemInf] -> Chara.ItemPos -> ItemInf -> [ItemInf]
replaceItemAt items pos newInf =
    let idx = fromEnum pos
    in take idx items ++ [newInf] ++ drop (idx + 1) items


readSpell :: GameMachine -> CharacterID -> GameMachine
readSpell cancel cid = GameAuto $ do
    c  <- characterByID cid
    ss <- catMaybes <$> mapM spellByID (Chara.spells c)
    ac <- msgInReadSpell cid Nothing
    let hasMageSpell   = any (\s -> Spell.kind s == Spell.M) ss
        hasPriestSpell = any (\s -> Spell.kind s == Spell.P) ss
    msg <- switchL (EnJp "Select spell type:\n  ^M)age Spells  ^P)riest Spells  ^L)eave `[`E`S`C`]"
                         "呪文タイプの選択:\n  ^M)魔術呪文  ^P)僧侶呪文  ^L)離れる `[`E`S`C`]")
    run $ selectWhenEsc (showStatusAlt cid msg ac)
                        [ (Key "l", cancel, True)
                        , (Key "m", selectSpellLevel (readSpell cancel cid) cid Spell.M, hasMageSpell)
                        , (Key "p", selectSpellLevel (readSpell cancel cid) cid Spell.P, hasPriestSpell)
                        ]

selectSpellLevel :: GameMachine -> CharacterID -> Spell.Kind -> GameMachine
selectSpellLevel cancel cid kind = GameAuto $ do
    ac  <- msgInReadSpell cid Nothing
    msg <- switchL (EnJp "Select spell level:\n  ^1~^7)Select Lv  ^L)eave `[`E`S`C`]"
                         "呪文レベルの選択:\n  ^1~^7)レベルの指定  ^L)離れる `[`E`S`C`]")
        -- Generate keybindings for levels 1-7
    let levelCmds = [(Key (show lv), showSpellListForInfo (selectSpellLevel cancel cid kind) cid kind lv) | lv <- [1..7]]
    run $ selectEsc (showStatusAlt cid msg ac) ((Key "l", cancel) : levelCmds)

showSpellListForInfo :: GameMachine -> CharacterID -> Spell.Kind -> Int -> GameMachine
showSpellListForInfo cancel cid kind level = GameAuto $ do
    c <- characterByID cid
    spellDB <- asks spells
    let sids = Chara.spells c
        allLearned = catMaybes $ flip lookup spellDB <$> sids
        -- Filter spells by the selected kind and level
        filteredSpells = filter (\s -> Spell.kind s == kind && Spell.lv s == level) allLearned

    if null filteredSpells then run cancel else do
        ac  <- msgInReadSpell cid (Just (kind, level))
        msg <- switchL (EnJp "Select spell:\n  ^A~^Z)Show Info  ^L)eave `[`E`S`C`]"
                             "呪文の選択:\n  ^A~^Z)説明を見る  ^L)離れる `[`E`S`C`]")
        l   <- language . worldOption <$> world
        let indexedSpells = zip ['A'..'Z'] filteredSpells
            infoCmds = flip fmap indexedSpells $ \(key, spellDef) ->
              let info = switchL' l (Spell.information spellDef)
                  -- After showing info, return to this same spell list
                  nextMachine = if null info
                                  then showSpellListForInfo cancel cid kind level
                                  else events [showStatusAlt' cid msg ac info] (showSpellListForInfo cancel cid kind level)
              in (Key [toLower key], nextMachine)

        run $ selectEsc (showStatusAlt cid msg ac) ((Key "l", cancel) : infoCmds)

msgInReadSpell :: CharacterID -> Maybe (Spell.Kind, Int) -> GameState String
msgInReadSpell cid tgt = do
    c       <- characterByID cid
    spellDB <- asks spells
    txt1    <- switchL (EnJp "\nNo spells learned." "\n何の呪文も覚えていない。")
    txt2    <- switchL (EnJp "MAGE SPELLS" "魔術呪文")
    txt3    <- switchL (EnJp "PRIEST SPELLS" "僧侶呪文")
    let learnedSpells = catMaybes $ flip lookup spellDB <$> Chara.spells c
        (kind, lvl) = case tgt of Nothing     -> (Spell.M, 0)
                                  Just (k, l) -> (k, l)
    return $ if null learnedSpells then txt1 else let
      -- Sort by kind (Mage/Priest) then by level
      sortedSpells = sortBy (compare `on` (\s -> (Spell.kind s, Spell.lv s))) learnedSpells
      -- Group by kind
      groupedByKind = groupBy ((==) `on` Spell.kind) sortedSpells

      formatGroup group =
        let kindName = if Spell.kind (head group) == Spell.M then txt2 else txt3
            -- Group by level within the kind
            groupedByLv = groupBy ((==) `on` Spell.lv) group
            snames = fmap Spell.name
            names lvGroup = if Spell.lv (head lvGroup) == lvl && Spell.kind (head group) == kind then
                foldl (\acc (a, b) -> acc ++ " ^" ++ (a : "`)" ++ b)) "" (zip ['A'..'Z'] (snames lvGroup))
              else
                "   " ++ intercalate "   " (snames lvGroup)
            formatLvGroup lvGroup = " LV" ++ show (Spell.lv (head lvGroup)) ++ ": " ++ names lvGroup
        in kindName : fmap formatLvGroup groupedByLv

      in "\n" ++ unlines (intercalate [""] (fmap formatGroup groupedByKind))

-- =================================================================================
-- for item.
-- ---------------------------------------------------------------------------------

useItemInCamp :: PartyPos -> GameMachine -> Chara.ItemPos -> SpellTarget -> GameMachine
useItemInCamp src next i (Left dst) = GameAuto $ do
    cid  <- characterIDInPartyAt src
    c    <- characterInPartyAt src
    txt1 <- switchL (EnJp "Nothing happened." "何も起こらなかった。")
    txt2 <- switchL (EnJp "Cannot use it here." "ここで使うことはできない。")
    def  <- itemByID $ Chara.itemAt c i
    case Item.usingEffect def of
      Nothing                     -> run $ events [showStatus cid txt1] next
      Just (Item.EqSpell ids, bp) -> do
         sdef' <- spellByID ids
         case sdef' of
           Just sdef -> if Spell.InCamp `elem` Spell.enableIn sdef then
                          run $ spellInCampNoCost sdef src dst (with [breakItem bp cid i] next)
                        else
                          run $ events [showStatus cid txt2] next
           Nothing   -> error "invalid spellId in useItemInCamp"
      Just (Item.Happens eid, bp) -> do
         let next' = with [breakItem bp cid i] next
         edef' <- asks (lookup eid . mazeEvents)
         case edef' of Nothing   -> run next'
                       Just edef -> run $ doEvent (Just cid) edef (const next') (const next')
                                                  (\sdef n -> if Spell.InCamp `elem` Spell.enableIn sdef then
                                                                spellInCampNoCost sdef src dst (with [breakItem bp cid i] n)
                                                              else
                                                                events [showStatus cid txt2] n)
useItemInCamp src next _ _ = GameAuto $ do
    cid <- characterIDInPartyAt src
    txt <- switchL (EnJp "Cannot use it here." "ここで使うことはできない。")
    run $ events [showStatus cid txt] next


useItem :: (String -> Event)
        -> (Chara.ItemPos -> SpellTarget -> GameMachine)
        -> Chara.Character
        -> Chara.ItemPos
        -> GameMachine
        -> GameMachine
useItem msgForTargeting next c i cancel = GameAuto $ do
    ps  <- party <$> world
    def <- itemByID $ Chara.itemAt c i
    case Item.usingEffect def of
      Nothing                    -> run $ next i (Left F1) -- MEMO:target should be ignored...
      Just (Item.Happens _, _)   -> run $ next i (Left F1) -- MEMO:target should be ignored...
      Just (Item.EqSpell ids, _) -> do
         sdef' <- spellByID ids
         case sdef' of
           Just sdef -> run $ selectSpellTarget sdef c False (next i) msgForTargeting cancel
           Nothing   -> err $ "invalid spellId in useItem: " ++ show ids


selectDropItem :: (String -> Event)
               -> PartyPos
               -> Chara.Character
               -> GameMachine
               -> GameMachine
selectDropItem msgForSelect src c next = GameAuto $ do
    txt1 <- switchL (EnJp ("Select drop item (" ++ textItemCandidate c ++ ").\n^L)eave `[`E`S`C`]")
                          ("捨てるアイテムを選択(" ++ textItemCandidate c ++ ")\n^L)離れる `[`E`S`C`]"))
    run $ selectItem (const $ msgForSelect txt1) (return . const True) drop c next
  where
    drop :: Chara.Character -> Chara.ItemPos -> GameMachine -> GameMachine
    drop c i cancel = GameAuto $ do
        txt1 <- switchL (EnJp "You cannot drop it." "それを捨てることはできない。")
        txt2 <- switchL (EnJp "You are equipped with it." "装備中のものを捨てることはできない。")
        let inf     = Chara.itemInfAt c i
            isEquip = inf `elem` Chara.equips c && (length . filter (==inf)) (Chara.items c) <= 1
        def <- itemByID $ Chara.itemAt c i
        run $ if Item.CantDrop `elem` Item.attributes def then
                events [msgForSelect txt1] (selectDropItem msgForSelect src c cancel)
              else if isEquip then
                events [msgForSelect txt2] (selectDropItem msgForSelect src c cancel)
              else
                with [dropItem src i] cancel




selectTradeItem :: ([Chara.ItemPos] -> String -> Event)
                -> PartyPos
                -> GameMachine
                -> GameMachine
selectTradeItem msgForSelect src cancel = GameAuto $ do
    ps   <- party <$> world
    c    <- characterByID =<< characterIDInPartyAt src
    cmds <- cmdNumPartiesID (\(i, cid) -> tradeTo cid)
    txt1 <- switchL (EnJp ("Select target character (^1~^" ++ show (length ps) ++ ").\n^L)eave `[`E`S`C`]")
                          ("渡す相手を選択(^1~^" ++ show (length ps) ++ ")\n^L)離れる `[`E`S`C`]"))
    run $ if null (Chara.items c) then cancel
          else selectEsc (msgForSelect [(Chara.ItemA)..(Chara.ItemJ)] txt1) ((Key "l", cancel) : cmds)
  where
    canPoss c = filter (`notElem` Chara.equipPoss c) [(Chara.ItemA)..(Chara.ItemJ)]
    tradeTo dst = GameAuto $ do
        c'   <- characterByID =<< characterIDInPartyAt src
        cdst <- characterByID dst
        txt1 <- switchL (EnJp ("Select item to trade to " ++ Chara.name cdst ++ " (" ++ textItemCandidate c' ++ ").\n^L)eave `[`E`S`C`]")
                              (Chara.name cdst ++ "に渡すアイテムを選択(" ++ textItemCandidate c' ++ ")\n^L)離れる `[`E`S`C`]"))
        let msg = const $ msgForSelect (canPoss c') txt1
        run $ if      null (Chara.items c')      then cancel
              else if Chara.hasMaxCountItem cdst then selectTradeItem msgForSelect src cancel
                                                 else selectItem msg (return . const True) (trade dst) c' cancel
    trade :: CharacterID -> Chara.Character -> Chara.ItemPos -> GameMachine -> GameMachine
    trade dst c i cancel = GameAuto $ do
        let inf = Chara.itemInfAt c i
        when (i `notElem` Chara.equipPoss c) $ dropItem src i >> gainItem dst inf
        run $ tradeTo dst
        



breakItem :: (Int, Item.WhenBroken) -> CharacterID -> Chara.ItemPos -> GameState ()
breakItem (prob, to) cid i = do
    broken <- happens prob
    when broken $ do
      p <- characterByID cid
      let is = Chara.items p
          es = if i `elem` Chara.equipPoss p then delete1st (Chara.itemInfAt p i) (Chara.equips p)
               else Chara.equips p
          ix = fromEnum i
          is' = case to of Item.Lost        -> take ix is ++ drop (ix + 1) is
                           Item.ChangeTo i' -> take ix is ++ [i'] ++ drop (ix + 1) is
      updateCharacter cid (p { Chara.items = is', Chara.equips = es })
  where
    delete1st :: Eq a => a -> [a] -> [a]
    delete1st _ [] = []
    delete1st a (b:bs) = if a == b then bs else b : delete1st a bs

dropItem :: PartyPos -> Chara.ItemPos -> GameState ()
dropItem src pos = do
  cid <- characterIDInPartyAt src
  breakItem (100, Item.Lost) cid pos

gainItem :: CharacterID -> ItemInf -> GameState ()
gainItem cid inf = do
    c' <- characterByID cid
    let itms = Chara.items c'
    updateCharacter cid (c' { Chara.items = itms ++ [inf] })



-- =================================================================================
-- for sp releasing.
-- =================================================================================

askReleaseSP :: ([Chara.ItemPos] -> String -> Event)
             -> PartyPos
             -> Chara.Character
             -> GameMachine
             -> GameMachine
askReleaseSP msgForSelect src c next = GameAuto $ do
    releasable <- spReleasableItems c
    txt1 <- switchL (EnJp "Release special power of this item? (^Y/^N`[`E`s`c`])" "アイテムに秘められた力を解放しますか? (^Y/^N`[`E`s`c`])")
    run $ if null releasable then next else
            selectEsc (msgForSelect (fst <$> releasable) txt1)
                [ (Key "n", next)
                , (Key "y", releaseSP msgForSelect src c next)
                ]

releaseSP :: ([Chara.ItemPos] -> String -> Event)
          -> PartyPos
          -> Chara.Character
          -> GameMachine
          -> GameMachine
releaseSP msgForSelect src c cancel = GameAuto $ do
    cid  <- characterIDInPartyAt src
    txt1 <- switchL (EnJp "No items have special power." "秘められた力を持つアイテムが存在しない。")
    txt2 <- switchL (EnJp ("Select item to release SP (" ++ textItemCandidate c ++ ").\n^L)eave `[`E`S`C`]")
                          ("秘められた力を解放するアイテムを選択(" ++ textItemCandidate c ++ ")\n^L)離れる `[`E`S`C`]"))
    releasable <- spReleasableItems c
    let releasableIDs = fmap (itemID . snd) releasable
    run $ if null releasable then
            events [msgForSelect [] txt1] cancel
          else
            selectItem (const $ msgForSelect (fst <$> releasable) txt2)
                       (\inf -> return $ itemID inf `elem` releasableIDs)
                       (doReleaseSP cid cancel) c cancel

spReleasableItems :: Chara.Character -> GameState [(Chara.ItemPos, ItemInf)]
spReleasableItems c = do
    let indexedItems = zip [Chara.ItemA ..] (Chara.items c)
    fmap catMaybes $ forM indexedItems $ \(pos, inf) -> do
        def <- itemByID $ itemID inf
        return $ if isJust (Item.spEffect def) then Just (pos, inf) else Nothing

doReleaseSP :: CharacterID
            -> GameMachine
            -> Chara.Character
            -> Chara.ItemPos
            -> GameMachine
            -> GameMachine
doReleaseSP cid cancel c i _ = GameAuto $ do
    let inf = Chara.itemInfAt c i
    itemDef <- itemByID (itemID inf)
    txt1 <- switchL (EnJp "This item has no special power." "このアイテムに秘められた力は存在しない。")
    txt2 <- switchL (EnJp "Failed to release special power." "秘められた力の解放に失敗した。")
    case Item.spEffect itemDef of
        Nothing -> run $ events [showStatus cid txt1] cancel
        Just (effect, breakInfo) -> do
            let success = True -- NOTE: For now, success is guaranteed.
            if success then do
                game <- triggerSPEffect cid effect cancel
                run $ with [breakItem breakInfo cid i] game
            else do
                run $ events [showStatus cid txt2] cancel


triggerSPEffect :: CharacterID -> Item.Effect -> GameMachine -> GameState GameMachine
triggerSPEffect cid (Item.EqSpell spellId) next = do
    c <- characterByID cid
    sdef' <- spellByID spellId
    txt1  <- switchL (EnJp "Cannot use this power here." "この力をここで使うことはできない。")
    case sdef' of
        Just sdef ->
            if Spell.InCamp `elem` Spell.enableIn sdef then do
                pos <- partyPosOf c
                return $ spellInCampNoCost sdef pos pos next
            else
                return $ events [showStatus cid txt1] next
        Nothing -> error $ "Invalid spellId in triggerSPEffect: " ++ show spellId

triggerSPEffect cid (Item.Happens eventId) next = do
    edef' <- asks (lookup eventId . mazeEvents)
    txt1  <- switchL (EnJp "Cannot use this power here." "この力をここで使うことはできない。")
    case edef' of
        Nothing -> return next
        Just edef -> do
            pos <- partyPosOf =<< characterByID cid
            return $ doEvent (Just cid) edef (const next) (const next)
                (\sdef n ->
                    if Spell.InCamp `elem` Spell.enableIn sdef then
                        spellInCampNoCost sdef pos pos n
                    else
                        events [showStatus cid txt1] n)


partyPosOf :: Chara.Character -> GameState PartyPos
partyPosOf c = do
    ps <- party <$> world
    cs <- mapM characterByID ps
    case Data.List.findIndex ((== Chara.name c) . Chara.name) cs of
        Just i  -> return $ toPartyPos (i + 1)
        Nothing -> error $ "Character not in party: " ++ Chara.name c


-- =================================================================================
-- for equipment.
-- ---------------------------------------------------------------------------------
equip :: ([Chara.ItemPos] -> String -> Event)
      -> PartyPos
      -> Chara.Character
      -> GameMachine
      -> GameMachine
equip msgForSelect src c next = GameAuto $ do
    let finalContinuation = GameAuto $ do
            c' <- characterInPartyAt src
            run $ askReleaseSP msgForSelect src c' next
    cads <- switchL (EnJp [(Item.isWeapon,    "weapon")
                          ,(Item.isShield,    "shield")
                          ,(Item.isHelmet,    "helmet")
                          ,(Item.isArmour,    "armour")
                          ,(Item.isGauntlet,  "gauntlet")
                          ,(Item.isAccessory, "accessory")
                          ]
                          [(Item.isWeapon,    "武器")
                          ,(Item.isShield,    "盾")
                          ,(Item.isHelmet,    "兜")
                          ,(Item.isArmour,    "鎧")
                          ,(Item.isGauntlet,  "小手")
                          ,(Item.isAccessory, "アクセサリ")
                          ])
    run $ equip' msgForSelect src c cads finalContinuation

equip' :: ([Chara.ItemPos] -> String -> Event)
       -> PartyPos
       -> Chara.Character
       -> [(Item.Define -> Bool, String)]
       -> GameMachine
       -> GameMachine
equip' _ _ _ [] next = next
equip' msgForSelect src c ((isTarget, typeText):rest) next = GameAuto $ do
    let ids = (\(a, b) -> (a, itemID b)) <$> filter (identified . snd) (zip (toEnum <$> [0..]) $ Chara.items c)
    items   <- mapM itemByID (snd <$> ids)
    msgBase <- switchL (EnJp ("Select " ++ typeText ++ " to equip (" ++ textItemCandidate c ++ ").\n  N)othing `[`E`S`C`]")
                             ("装備する" ++ typeText ++ "を選択(" ++ textItemCandidate c ++ ")\n  N)装備しない`[`E`S`C`]"))
    txt1    <- switchL (EnJp ("* Your " ++ typeText ++ " is cursed and cannot be removed. *")
                             ("* あなたの" ++ typeText ++ "は呪われているため外すことができない *"))
    txt2    <- switchL (EnJp "* The item is cursed. *" "* このアイテムは呪われている *")
    let idset = zipWith (\(a, b) c -> (a, b, c)) ids items
        tgts  = filter (Chara.canEquip c . thd3) . filter (isTarget . thd3) $ idset
        eps   = Chara.equipPoss c
        isCursed = any (\(p, _, def) -> p `elem` eps && Item.Cursed `elem` Item.attributes def) tgts
    let eq item = GameAuto $ do
                  cid <- characterIDInPartyAt src
                  let iid = itemID <$> item
                  isC  <- case iid of Nothing   -> return False
                                      Just iid' -> (Item.Cursed `elem`) . Item.attributes <$> itemByID iid'
                  let es = Chara.equips c
                  items <- mapM itemByID (itemID <$> es)
                  let es'  = snd <$> filter (not . isTarget. fst) (zip items es)
                      es'' = case item of Nothing -> es'
                                          Just i  -> i : es'
                      c'   = c { Chara.equips = es'' }
                  updateCharacter cid c'
                  run $ events [showStatusFlash cid msgBase txt2 | isC] (equip' msgForSelect src c' rest next)
    let selectEq c pos next = eq $ Just (Chara.itemInfAt c pos)
    run $ if null tgts then equip' msgForSelect src c rest next
          else if isCursed then events [msgForSelect [] txt1] $ equip' msgForSelect src c rest next
          else selectItem' "n" (const $ msgForSelect (fst3 <$> tgts) msgBase)
                          (return . (`elem` (snd3 <$> tgts)) . itemID) selectEq c (eq Nothing)



-- =================================================================================
-- for spelling.
-- ---------------------------------------------------------------------------------

inputSpell :: Spell.CastPlace
           -> Maybe CharacterID
           -> Chara.Character
           -> (String -> Event)
           -> (String -> Event)
           -> (Spell.Name -> SpellTarget -> GameMachine)
           -> GameMachine
           -> GameMachine
inputSpell castPlace mCid c msgForCasting msgForSelecting next cancel = GameAuto $ do
    useMenu <- isCursorMenuMode
    if not useMenu
      then run (directInput "")
      else do
        learned <- catMaybes <$> mapM spellByID (Chara.spells c)
        let usable = sortBy (compare `on` (\d -> (Spell.kind d, Spell.lv d, Spell.name d)))
                   $ filter (\d -> castPlace `elem` Spell.enableIn d) learned
            mageUsable   = filter (\d -> Spell.kind d == Spell.M) usable
            priestUsable = filter (\d -> Spell.kind d == Spell.P) usable
        case (null mageUsable, null priestUsable) of
          (True,  True)  -> run (emptySpellMenu)
          (False, True)  -> run (selectLevel Spell.M mageUsable cancel)
          (True,  False) -> run (selectLevel Spell.P priestUsable cancel)
          (False, False) -> run (selectKind mageUsable priestUsable)
  where
    mpAt kind lv =
      let mps = case kind of Spell.M -> fst (Chara.mp c); Spell.P -> snd (Chara.mp c)
      in if lv >= 1 && lv <= length mps then mps !! (lv - 1) else 0
    maxMpAt kind lv =
      let mps = case kind of Spell.M -> fst (Chara.maxmp c); Spell.P -> snd (Chara.maxmp c)
      in if lv >= 1 && lv <= length mps then mps !! (lv - 1) else 0

    kindTitle Spell.M = EnJp "Mage Spells"   "魔術呪文"
    kindTitle Spell.P = EnJp "Priest Spells" "僧侶呪文"
    kindShort Spell.M = EnJp "Mage"   "魔術"
    kindShort Spell.P = EnJp "Priest" "僧侶"

    directInput :: String -> GameMachine
    directInput pfx = GameAuto $ do
      msg <- directInputPrompt pfx msgForInputSpellInCamp (EnJp "Input spell." "呪文名を入力。")
      let ev = withPhrasePrefill (if null pfx then Nothing else Just pfx) (msgForCasting msg)
      return (ev, \(Key s) -> if isNullKey s then cancel else selectCastTargetWithPrefix pfx s next)

    emptySpellMenu :: GameMachine
    emptySpellMenu = GameAuto $ do
      hdr <- switchL (EnJp "No usable spells." "使える呪文がありません。")
      let renderPg _ _ itemsBlk navBlk = case mCid of
            Just cid -> showStatusAlt cid (hdr ++ "\n" ++ navBlk) ("\n" ++ itemsBlk)
            Nothing  -> battleCommand (hdr ++ "\n" ++ navBlk)
      run $ selectPaginatedMenu 8 (isNothing mCid) renderPg [] directInput cancel

    selectKind :: [Spell.Define] -> [Spell.Define] -> GameMachine
    selectKind mageUsable priestUsable = GameAuto $ do
      mName <- switchL (kindTitle Spell.M)
      pName <- switchL (kindTitle Spell.P)
      let choices =
            [ PaginatedChoice mName True (selectLevel Spell.M mageUsable (selectKind mageUsable priestUsable))
            , PaginatedChoice pName True (selectLevel Spell.P priestUsable (selectKind mageUsable priestUsable))
            ]
      hdr <- switchL (EnJp "Spell Type" "呪文系統")
      ov  <- case mCid of
               Just cid -> msgInReadSpell cid Nothing
               Nothing  -> return ""
      let renderPg _ _ itemsBlk navBlk = case mCid of
            Just cid -> showStatusAlt cid (hdr ++ "\n" ++ itemsBlk ++ "\n" ++ navBlk) ov
            Nothing  -> battleCommand (hdr ++ "\n" ++ itemsBlk ++ "\n" ++ navBlk)
      run $ selectPaginatedMenu 8 (isNothing mCid) renderPg choices directInput cancel

    selectLevel :: Spell.Kind -> [Spell.Define] -> GameMachine -> GameMachine
    selectLevel kind usableByKind backMachine = GameAuto $ do
      kTitle <- switchL (kindTitle kind)
      hdr    <- switchL (EnJp (kTitle ++ " - LV") (kTitle ++ " LV選択"))
      let lvGroups = [ (lv, sp) | lv <- [1..7], let sp = filter (\d -> Spell.lv d == lv) usableByKind, not (null sp) ]
          mkRow (lv, sp) =
            let cur = mpAt kind lv
                mx  = maxMpAt kind lv
                mpTxt = "LV" ++ show lv ++ " (" ++ show cur ++ "/" ++ show mx ++ ")"
                lbl = case mCid of
                        Just _  -> mpTxt ++ ": " ++ intercalate " " (fmap Spell.name sp)
                        Nothing -> mpTxt
            in (lv, lbl, cur > 0, sp)
          rows = fmap mkRow lvGroups
          itemsBlk = unlines [ "^" ++ show lv ++ ")" ++ lbl | (lv, lbl, _, _) <- rows ]
          dropNL s = case reverse s of ('\n':rs) -> reverse rs; _ -> s
      navTxt <- if isNothing mCid
        then switchL (EnJp "^/)Type Name\n^-)Leave `[`E`S`C`]" "^/)直接入力\n^-)戻る `[`E`S`C`]")
        else switchL (EnJp "^/)Type Name  ^-)Leave `[`E`S`C`]" "^/)直接入力  ^-)戻る `[`E`S`C`]")
      let ev = case mCid of
                 Just cid -> showStatusAlt cid (hdr ++ "\n" ++ navTxt) ("\n" ++ kTitle ++ "\n" ++ dropNL itemsBlk)
                 Nothing  -> battleCommand (hdr ++ "\n" ++ dropNL itemsBlk ++ "\n" ++ navTxt)
          lvCmds = [ (Key (show lv), selectSpellInLevel kind lv sp (selectLevel kind usableByKind backMachine), en)
                   | (lv, _, en, sp) <- rows
                   ]
          cmds = [ (Key "\ESC", backMachine, True)
                 , (Key "-", backMachine, True)
                 , (Key "/", directInput "", True)
                 ] ++ lvCmds ++ alphaDirectKeys directInput
      run $ selectWhen ev cmds

    selectSpellInLevel :: Spell.Kind -> Int -> [Spell.Define] -> GameMachine -> GameMachine
    selectSpellInLevel kind lv lvSpells backMachine = GameAuto $ do
      kShort <- switchL (kindShort kind)
      let cur = mpAt kind lv
          choices = [ PaginatedChoice (Spell.name d) (cur > 0) (selectCastTarget (Spell.name d) next)
                    | d <- lvSpells
                    ]
      hdrBase <- switchL (EnJp (kShort ++ " LV" ++ show lv ++ " (MP:" ++ show cur ++ ")")
                               (kShort ++ " LV" ++ show lv ++ " (残" ++ show cur ++ ")"))
      let renderPg pg tot itemsBlk navBlk =
            let pgTag = if tot > 1 then " (" ++ show pg ++ "/" ++ show tot ++ ")" else ""
            in case mCid of
                 Just cid -> showStatusAlt cid (hdrBase ++ pgTag ++ "\n" ++ navBlk) ("\n" ++ hdrBase ++ pgTag ++ "\n\n" ++ itemsBlk)
                 Nothing  -> battleCommand (hdrBase ++ pgTag ++ "\n" ++ itemsBlk ++ "\n" ++ navBlk)
      run $ selectPaginatedMenu 8 (isNothing mCid) renderPg choices directInput backMachine

    selectCastTargetWithPrefix :: String -> String -> (String -> SpellTarget -> GameMachine) -> GameMachine
    selectCastTargetWithPrefix pfx raw next' = GameAuto $ do
        mDef <- resolveSpellByNameWithPrefix pfx raw
        let resolvedName = maybe raw Spell.name mDef
        run $ selectCastTarget resolvedName next'

    selectCastTarget :: String -> (String -> SpellTarget -> GameMachine) -> GameMachine
    selectCastTarget s next = GameAuto $ do
        ps   <- party <$> world
        def' <- spellByName s
        case def' of
          Nothing  -> run $ next s (Left F1) -- MEMO:target should be ignored...
          Just def -> run $ selectSpellTarget def c True (next s) msgForSelecting cancel

selectSpellTarget :: Spell.Define -> Chara.Character -> Bool
                  -> (SpellTarget -> GameMachine)
                  -> (String -> Event)
                  -> GameMachine
                  -> GameMachine
selectSpellTarget def c checkKnow next msgForSelecting cancel = GameAuto $ do
    know <- if checkKnow then knowSpell' c def else return True
    ps   <- party <$> world
    (toEnemy, mx) <- case Spell.target def of
      Spell.OpponentSingle -> (True,) . length <$> lastEnemies
      Spell.OpponentGroup  -> (True,) . length <$> lastEnemies
      Spell.OpponentAll    -> return (True , 1) -- MEMO:target should be ignored...
      Spell.AllySingle     -> return (False, length ps)
      _                    -> return (False, 1) -- MEMO:target should be ignored...

    inENG <- switchL (EnJp True False)
    let select toEnemy mx nextWith =
            let toDst = if toEnemy then Right . toEnemyLine else Left . toPartyPos in
            if mx <= 1 then
              run (nextWith $ toDst 1)
            else
              let txt1 | inENG     = if toEnemy then "Target group? (^1~^"     ++ show mx ++ ")\n\n^C)ancel `[`E`S`C`]"
                                                else "Target character? (^1~^" ++ show mx ++ ")\n\n^C)ancel `[`E`S`C`]"
                       | otherwise = if toEnemy then "対象とする敵グループを選択 (^1~^" ++ show mx ++ ")\n\n^C)キャンセル `[`E`S`C`]"
                                                else "対象とする味方を選択 (^1~^"       ++ show mx ++ ")\n\n^C)キャンセル `[`E`S`C`]"
              in run $ selectEsc (msgForSelecting txt1) $ (Key "c", cancel) : cmdNums mx (nextWith.toDst)
    select toEnemy (if know then mx else 1) next


showStatusSpellingCamp :: CharacterID -> String -> GameState Event
showStatusSpellingCamp cid s = do
    msg <- switchL msgForInputSpellInCamp
    return $ showStatusFlash cid msg s

msgForInputSpellInCamp :: LanguageSet String
msgForInputSpellInCamp = EnJp "Input spell.\n(Empty to cancel.)" "呪文名を入力。\n(空入力でキャンセル)"

spellInCamp :: PartyPos -> GameMachine -> Spell.Name -> SpellTarget -> GameMachine
spellInCamp src next s (Left dst) = GameAuto $ do
    cid      <- characterIDInPartyAt src
    spellDef <- spellByName s
    ev1      <- showStatusSpellingCamp cid =<< switchL (EnJp "Cannot cast it here." "ここで唱えることはできない。")
    ev2      <- showStatusSpellingCamp cid =<< switchL (EnJp "What?" "なに ?")
    run $ if s == "\n" then next else case spellDef of
      Just def -> if Spell.InCamp `elem` Spell.enableIn def then
                    spellInCamp' def src dst next
                  else
                    events [ev1] next
      Nothing  -> events [ev2] next
spellInCamp src next s (Right dst) = GameAuto $ do
    cid <- characterIDInPartyAt src
    ev1 <- showStatusSpellingCamp cid =<< switchL (EnJp "Cannot cast it here." "ここで唱えることはできない。")
    run $ events [ev1] next

spellInCamp' :: Spell.Define -> PartyPos -> PartyPos -> GameMachine -> GameMachine
spellInCamp' def src dst next = GameAuto $ do
    cid  <- characterIDInPartyAt src
    c    <- characterInPartyAt src
    know <- knowSpell' c def
    can  <- canSpell'  c def
    ev1  <- showStatusSpellingCamp cid =<< switchL (EnJp "Cannot cast it here." "ここで唱えることはできない。")
    ev2  <- showStatusSpellingCamp cid =<< switchL (EnJp "Not enough MP." "MPが足りない。")
    if      not know then
      run $ events [ev1] next
    else if not can  then
      run $ events [ev2] next
    else do
      join $ updateCharacter <$> characterIDInPartyAt src <*> costSpell' c def
      run $ addEff (withSE Spelled) $ spellInCampNoCost def src dst next

spellInCampNoCost :: Spell.Define -> PartyPos -> PartyPos -> GameMachine -> GameMachine
spellInCampNoCost def src dst next = GameAuto $ do
    pn   <- length . party <$> world
    c    <- characterInPartyAt src
    txt1    <- switchL (EnJp "Cannot use it here." "ここで使うことはできない。")
    txtDone <- switchL (EnJp "Done." "完了。")
    let tgt = case Spell.target def of
                Spell.AllyOwn    -> [src]
                Spell.AllySingle -> [dst]
                Spell.AllyAll    -> toPartyPos <$> [1..pn]
                _                -> []
        showResult efs = let msgs = snd4 <$> efs
                         in if null msgs then txtDone else intercalate "\n" msgs
    case Spell.effect def of
      Spell.Damage _  -> run $ events [Resume $ changeMessage txt1] next
      Spell.Cure f ss -> do
        efs <- castCureSpell f ss (Left c) (Left tgt)
        run $ with (fst4 <$> efs) (events [Resume $ changeMessage (showResult efs)] next)
      Spell.Resurrection hp ts -> do
        efs <- castResurrectionSpell hp ts (Left c) (Left tgt)
        run $ with (fst4 <$> efs) (events [Resume $ changeMessage (showResult efs)] next)
      Spell.ChangeParam ad term etxt -> do
        efs <- castParamChangeSpell ad term etxt (Left c) (Left tgt)
        run $ with (fst4 <$> efs) (events [Resume $ changeMessage (showResult efs)] next)
      Spell.AddLight n s -> do
        efs <- castAddLight n s (Left c) (Left tgt)
        run $ with (fst4 <$> efs) (events [Resume $ changeMessage (showResult efs)] next)
      Spell.AddStatusError effs -> do
        efs <- castAddStatusErrorSpell effs (Left c) (Left tgt)
        run $ with (fst4 <$> efs) (events [Resume $ changeMessage (showResult efs)] next)
      Spell.Event eid -> do
        edef' <- asks (lookup eid . mazeEvents)
        cid   <- characterIDInPartyAt src
        run $ case edef' of Nothing   -> next
                            Just edef -> doEvent (Just cid) edef (const next) (const next)
                                                 (\sdef n -> if Spell.InCamp `elem` Spell.enableIn sdef then
                                                               spellInCampNoCost sdef src dst n
                                                             else
                                                               events [Resume $ changeMessage txt1] n)
      Spell.CheckLocation t -> do
        cid <- characterIDInPartyAt src
        run $ checkLocation t (events [showStatus cid txtDone] next)
      Spell.MoveLocation t -> case t of
          Spell.OnlyCoord -> run $ inputMove      (0, 0, 0) (moveTo next) $ events [Resume $ changeMessage txtDone] next
          Spell.ViewMap   -> run $ showMapForMove (0, 0, 0) (moveTo next) $ events [Resume $ changeMessage txtDone] next
      Spell.IdentifyTrap _ -> run $ events [Resume $ changeMessage txt1] next

moveTo :: GameMachine -> (Int, Int, Int) -> GameMachine
moveTo next (x', y', z') = GameAuto $ do
    p <- currentPosition
    let p' = p { x = x', y = y', z = z' }
    when (z' /= z p) resetRoomBattle
    exist <- existMazeInfAt z'
    movePlace (InMaze p')
    txt1    <- switchL (EnJp "You jumped into the void!"      "虚無に飛び込んでしまった !")
    txt2    <- switchL (EnJp "You've been cast into the sky!" "上空で実体化してしまった !")
    txtDone <- switchL (EnJp "Done." "完了。")
    if      not exist && z' > 0 then
      run $ events [flashMessageInf txt1] $ totalAnnihilation False Lost
    else if not exist && z' <= 0 then
      run $ events [flashMessageInf txt2] $ totalAnnihilation True Dead
    else do
      run $ events [Resume $ changeMessage txtDone] next

checkLocation :: Spell.CheckLocationType -> GameMachine -> GameMachine
checkLocation t next = GameAuto $ do
    p          <- currentPosition
    (fn, _, m) <- mazeInfAt $ z p
    let pos = fn ++ "(" ++ show (x p) ++ ", " ++ show (y p) ++ ": " ++ show (direction p) ++ ")"
    msg <- switchL (EnJp ("You are at " ++ pos ++ ".") ("あなたは "   ++ pos ++ " にいる。"))
    run $ case t of
      Spell.OnlyCoord -> events [Resume $ changeMessage msg] next
      Spell.ViewMap   -> showMap msg (0, 0) (z p) next

showMap :: String -> (Int, Int) -> Int -> GameMachine -> GameMachine
showMap msg (x,y) z next = GameAuto $ do
    txt <- switchL (EnJp "\n ^A-^W-^S-^D  ^L)eave `[`E`S`C`]" "\n ^A-^W-^S-^D  ^L)離れる `[`E`S`C`]")
    run $ selectEsc (ShowMap (msg ++ txt) (x,y) z False)
                    [(Key "l", next)
                    ,(Key "a", showMap msg (x-1,y) z next)
                    ,(Key "s", showMap msg (x,y-1) z next)
                    ,(Key "d", showMap msg (x+1,y) z next)
                    ,(Key "w", showMap msg (x,y+1) z next)
                    ]

inputMove :: (Int, Int, Int) -> ((Int, Int, Int) -> GameMachine) -> GameMachine -> GameMachine
inputMove (dx,dy,dz) next cancel = GameAuto $ do
    p  <- currentPosition
    let ew1  = if dx >= 0 then "East"  else "West"
        ns1  = if dy >= 0 then "North" else "South"
        ud1  = if dz >= 0 then "Below" else "Above"
        msg1 = "^M)ove " ++ show (abs dx) ++ " " ++ ew1 ++ " and "
                         ++ show (abs dy) ++ " " ++ ns1 ++ ", "
                         ++ show (abs dz) ++ " " ++ ud1 ++ " floor \n" ++
               " ^A-^W-^S-^D  ^N)ext Floor  ^P)revious Floor  ^L)eave `[`E`S`C`]"
    let ew2  = if dx >= 0 then "東へ" else "西へ"
        ns2  = if dy >= 0 then "北へ" else "南へ"
        ud2  = if dz >= 0 then "下へ" else "上へ"
        msg2 = "^M)移動実行 " ++ ew2 ++ show (abs dx) ++ "  "
                              ++ ns2 ++ show (abs dy) ++ "  "
                              ++ ud2 ++ show (abs dz) ++ " \n" ++
               " ^A-^W-^S-^D  ^N)下の階  ^P)上の階  ^L)離れる `[`E`S`C`]"
    msg <- switchL (EnJp msg1 msg2)
    run $ selectEsc (Resume (withNoPhrase . changeFlash msg))
          [(Key "l", cancel)
          ,(Key "a", inputMove (dx-1,dy,dz) next cancel)
          ,(Key "s", inputMove (dx,dy-1,dz) next cancel)
          ,(Key "d", inputMove (dx+1,dy,dz) next cancel)
          ,(Key "w", inputMove (dx,dy+1,dz) next cancel)
          ,(Key "n", inputMove (dx,dy,dz+1) next cancel)
          ,(Key "p", inputMove (dx,dy,dz-1) next cancel)
          ,(Key "m", next (x p + dx, y p + dy, z p + dz))
          ]
    

showMapForMove :: (Int, Int, Int) -> ((Int, Int, Int) -> GameMachine) -> GameMachine -> GameMachine
showMapForMove (dx,dy,dz) next cancel = GameAuto $ do
    p  <- currentPosition
    ms <- asks mazes
    ds <- forM [0..1000] ms
    let zc = z p
        zt = zc + dz
        ds'  = (\(z, d) -> (z, fromJust d)) <$> filter (isJust . snd) (zip [0..1000] ds)
        tags = filter ((== zt) . fst) ds'
        aboves = fst <$> (reverse . filter ((< zt) . fst)) ds'
        belows = fst <$> (          filter ((> zt) . fst)) ds'
        nam  = fst3 . snd $ head tags
    let inf = "[" ++ nam ++ "] (" ++ show (x p + dx) ++ ", " ++ show (y p + dy) ++ ")"
    txt <- switchL (EnJp ("^M)ove to " ++ inf ++ "\n" ++ " ^A-^W-^S-^D  ^N)ext Floor  ^P)revious Floor  ^L)eave `[`E`S`C`]")
                         ("^M)移動実行 : " ++ inf ++ "へ\n" ++ " ^A-^W-^S-^D  ^N)下の階  ^P)上の階  ^L)離れる `[`E`S`C`]"))
    run $ selectWhenEsc (ShowMap txt (dx,dy) zt True)
                        [(Key "l", cancel, True)
                        ,(Key "a", showMapForMove (dx-1,dy,dz) next cancel, True)
                        ,(Key "s", showMapForMove (dx,dy-1,dz) next cancel, True)
                        ,(Key "d", showMapForMove (dx+1,dy,dz) next cancel, True)
                        ,(Key "w", showMapForMove (dx,dy+1,dz) next cancel, True)
                        ,(Key "n", showMapForMove (dx,dy,head belows - zc) next cancel, not (null belows))
                        ,(Key "p", showMapForMove (dx,dy,head aboves - zc) next cancel, not (null aboves))
                        ,(Key "m", next (x p + dx, y p + dy, z p + dz), True)
                        ]

-- --------------------------------------------------------------------------------

type CastAction = (Either Chara.Character Enemy.Instance           -- ^ src
                -> Either [PartyPos] [Enemy.Instance]              -- ^ dst (if it is empty, target is party)
                -> GameState [(GameState (), String, Bool, Bool)]) -- ^ effect (effect, message, damage occured, killed)

castCureSpell :: Formula -> [StatusError] -> CastAction
castCureSpell f ss (Left src) (Left is) = do
    ps <- party <$> world
    ts <- forM is $ \i -> do
      dst <- characterInPartyAt i
      id  <- characterIDInPartyAt i
      let ssc = statusErrorsOf dst
      if any (`elem` ssc) [Dead, Ash, Lost] || (hpOf dst == 0 && all (`notElem` ssc) ss) then return []
      else do
        m <- formulaMapSO (Left src) (Left dst)
        d <- evalWith m f
        let dst' = foldl (&) (setHp (hpOf dst + d) dst) (removeStatusError <$> ss)
        txt1 <- switchL (EnJp (" healed for " ++ show (hpOf dst' - hpOf dst) ++ " points.")
                              (" のHPは " ++ show (hpOf dst' - hpOf dst) ++ " 回復した。"))
        txt2 <- switchL (EnJp " was cured." " は癒された。")
        n'   <- switchL $ nameOf dst
        let msg = n' ++ (if hpOf dst /= hpOf dst' then txt1 else txt2)
        return [(updateCharacter id dst', msg, False, False)]
    return $ concat ts
castCureSpell f ss (Right src) (Right is) = do
    ts <- forM is $ \dst -> do
      let ssc = statusErrorsOf dst
      if hpOf dst == 0 && all (`notElem` ssc) ss then return []
      else do
        m <- formulaMapSO (Right src) (Right dst)
        d <- evalWith m f
        let dst' = foldl (&) (setHp (hpOf dst + d) dst) (removeStatusError <$> ss)
        txt1 <- switchL (EnJp (" healed for " ++ show (hpOf dst' - hpOf dst) ++ " points.")
                              (" のHPは " ++ show (hpOf dst' - hpOf dst) ++ " 回復した。"))
        txt2 <- switchL (EnJp " was cured." " は癒された。")
        n'   <- switchL $ nameOf dst
        let msg = n' ++ (if hpOf dst /= hpOf dst' then txt1 else txt2)
        return [(updateEnemy dst (const dst'), msg, False, False)]
    return $ concat ts
castCureSpell _ _ _ _ = err "castCureSpell: mismatched source/target sides"


castResurrectionSpell :: Formula -> [(StatusError, Formula)] -> CastAction
castResurrectionSpell hpF sesF (Left src) (Left is) = do
    txt1 <- switchL (EnJp " has been lost." " は消失した。")
    txt2 <- switchL (EnJp "Nothing happened." "何も起こらなかった。")
    txt3 <- switchL (EnJp " has been resurrected." " は蘇った。")
    txt4 <- switchL (EnJp " could not be resurrected." " が蘇ることはなかった。")
    ts <- forM is $ \i -> do
      dst <- characterInPartyAt i
      id  <- characterIDInPartyAt i
      n'  <- switchL $ nameOf dst
      let ssc = statusErrorsOf dst
          targetSes = filter ((`elem` ssc) . fst) sesF
      if      Lost `elem` ssc then return [(return (), n' ++ txt1, False, False)]
      else if null targetSes then return [(return (), txt2, False, False) | length is == 1]
      else do
        let (_, probF) = head targetSes
        m       <- formulaMapSO (Left src) (Left dst)
        prob    <- evalWith m probF
        success <- happens prob
        if success then do
            hp <- evalWith m hpF
            let dst' = setHp hp (removeStatusError Dead $ removeStatusError Ash dst)
            return [(updateCharacter id dst', n' ++ txt3, False, False)]
        else
            return [(return (), n' ++ txt4, False, False)]
    let res = concat ts
    return $ if null res && length is > 1 then [(return (), txt2, False, False)] else res
castResurrectionSpell _ _ _ _ = err "castResurrectionSpell: mismatched source/target sides"


castAddStatusErrorSpell :: [(StatusError, Formula, LanguageSet String)] -> CastAction
castAddStatusErrorSpell ses src (Right es) = do
    pp <- partyParamDelta <$> world
    let pierce = any ((== "pierce_resist") . effectName . snd) pp
    concat <$> forM es (\e -> do
        if Enemy.hp e <= 0 then return []
        else do
            m <- formulaMapSO src (Right e)
            results <- forM ses $ \(se, prob, msg) -> do
                p <- evalWith m prob
                resist  <- if pierce || p > 100 then return False
                           else resistStatusError m se (Enemy.resistError $ Enemy.define e)
                success <- (&&) <$> happens p <*> pure (not resist)
                txt1      <- statusErrorMessage se
                customMsg <- switchL msg
                txt2      <- switchL (EnJp " resisted." " は抵抗した。")
                n'        <- switchL $ nameOf e
                if success then do
                    let e' = addStatusError se e
                    let message = if null customMsg then n' ++ txt1 else n' ++ customMsg
                    return [(updateEnemy e (const e'), message, False, se >= Dead)]
                else
                    return [(return (), n' ++ txt2, False, False)]
            return $ concat results
        )
castAddStatusErrorSpell ses src (Left cs) = concat <$> forM cs (\i -> do
    c <- characterInPartyAt i
    if Chara.hp c <= 0 then return []
    else do
        cid <- characterIDInPartyAt i
        m <- formulaMapSO src (Left c)
        results <- forM ses $ \(se, prob, msg) -> do
            eats <- allValidEquipAttrs c
            p <- evalWith m prob
            resist  <- resistStatusError m se (concatMap Item.resistError eats)
            success <- (&&) <$> happens p <*> pure (not resist)
            txt1      <- statusErrorMessage se
            customMsg <- switchL msg
            txt2      <- switchL (EnJp " resisted." " は抵抗した。")
            n'        <- switchL $ nameOf c
            if success then do
                let c' = addStatusError se c
                let message = if null customMsg then n' ++ txt1 else n' ++ customMsg
                return [(updateCharacter cid c', message, False, se >= Dead)]
            else
                return [(return (), n' ++ txt2, False, False)]
        return $ concat results
    )



castParamChangeSpell :: AdParam -> Term -> LanguageSet String -> CastAction
castParamChangeSpell ad term etxt src (Left is)
    | null is = do
          prmc     <- toParamChange src src ad
          etxt'    <- switchL etxt
          fallback <- switchL (EnJp "The party is affected." "パーティに効果が現れた。")
          let msg = if null etxt' then fallback else etxt'
          return [(modify $ \w -> w { partyParamDelta = Spell.applyChangeParam term prmc (partyParamDelta w) }
                  , msg, False, False)]
    | otherwise = concat <$> forM is (\i -> do
          dst      <- characterIDInPartyAt i
          cdst     <- characterInPartyAt i
          n'       <- switchL $ nameOf cdst
          etxt'    <- switchL etxt
          fallback <- switchL (EnJp " is affected." " に効果が現れた。")
          prmc     <- toParamChange src (Left cdst) ad
          let msg = if null etxt' then n' ++ fallback else n' ++ etxt'
          if hpOf cdst == 0 then return []
          else return [(updateCharacter dst $ cdst { Chara.paramDelta = Spell.applyChangeParam term prmc (Chara.paramDelta cdst) }
                      , msg, False, False)]
          )
castParamChangeSpell ad term etxt src (Right is) = concat <$> forM is (\dst -> do
    prmc     <- toParamChange src (Right dst) ad
    n'       <- switchL $ nameOf dst
    etxt'    <- switchL etxt
    fallback <- switchL (EnJp " is affected." " に効果が現れた。")
    let msg = if null etxt' then n' ++ fallback else n' ++ etxt'
    if hpOf dst == 0 then return []
    else return [(updateEnemy dst $ const dst { Enemy.modParams = Spell.applyChangeParam term prmc (Enemy.modParams dst) }
                , msg, False, False)]
    )

castDamageSpell :: Formula -> [EffectLabel] -> CastAction
castDamageSpell f attrs (Left c) (Right es) = do
    ts <- forM es $ \e -> do
      m <- formulaMapSO (Left c) (Right e)
      if Enemy.hp e <= 0 then return []
      else do
        vs <- vsEffectLabelsOf (Right e)
        d  <- evalWith m f
        d' <- applyVsEffect attrs vs (Left c) (Right e) d
        let e' = damageHp d' e
            noDamage = d /= 0 && d' == 0
        txt1 <- switchL (EnJp " resisted." " は抵抗した。")
        txt2 <- switchL (EnJp (" takes " ++ show d' ++ " damage.") (" は " ++ show d' ++ " のダメージを受けた。"))
        txt3 <- switchL (EnJp " is killed." " は死んだ。")
        n'   <- switchL $ nameOf e
        let msg = if noDamage then n' ++ txt1 else n' ++ txt2
        return $ (updateEnemy e (const e'), msg, not noDamage, False)
               : [(return (), msg ++ "\n" ++ n' ++ txt3, False, True) | Enemy.hp e' <= 0]
    return $ concat ts
castDamageSpell f attrs s@(Right e) (Left is) = do
    ts <- forM is $ \i -> do
      c <- characterInPartyAt i
      m <- formulaMapSO (Right e) (Left c)
      if hpOf c == 0 then return []
      else do
        vs <- vsEffectLabelsOf (Left c)
        d  <- evalWith m f
        d' <- applyVsEffect attrs vs s (Left c)  d
        let c' = damageHp d' c
            noDamage = d /= 0 && d' == 0
        txt1 <- switchL (EnJp " resisted." " は抵抗した。")
        txt2 <- switchL (EnJp (" takes " ++ show d' ++ " damage.") (" は " ++ show d' ++ " のダメージを受けた。"))
        txt3 <- switchL (EnJp " is killed." " は死んだ。")
        n'   <- switchL $ nameOf c
        let msg = if noDamage then n' ++ txt1 else n' ++ txt2
        cid <- characterIDInPartyAt i
        return $ (updateCharacter cid c', msg, not noDamage, False)
               : [(return (), msg ++ "\n" ++ n' ++ txt3, False, True) | hpOf c' <= 0]
    return $ concat ts
castDamageSpell f attrs src dst = error $ "castDamageSpell:" ++ show f ++ ", src=" ++ show src ++ ", dst=" ++ show dst


castAddLight :: Int -> Bool -> CastAction
castAddLight n s _ _ = do
  txt <- switchL (EnJp "The area is brightly lit." "明るく照らされた。")
  return [(setLightValue s n, txt, False, False)]


