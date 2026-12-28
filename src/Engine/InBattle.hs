{-# LANGUAGE TupleSections #-}
module Engine.InBattle (startBattle, startBattle', distributeBattleExp) where

import PreludeL
import Data.List hiding ((!!))
import Data.Maybe (isJust, fromJust)
import qualified Data.Map as Map
import Control.Monad
import Control.Monad.State
import Control.Monad.Reader (asks)

import Engine.GameAuto
import Engine.Utils
import Engine.BattleAction
import Engine.CharacterAction (inputSpell, useItem, checkItem, castDamageSpell, readSpell)
import Engine.InTreasureChest (actionForTreasureChest, TreasureCondition (TreasureCondition), getTreasures)
import Data.World
import Data.Primitive
import Data.Formula (parse', Formula)
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Spells as Spell
import qualified Data.Items as Item

data BattleAction = ByParties CharacterID Action
                  | ByEnemies Int Enemy.Instance Enemy.Action
    deriving (Show)

data Action = Fight EnemyLine
            | Spell String SpellTarget
            | Hide
            | Ambush EnemyLine
            | Dispell Formula EnemyLine
            | Run
            | Parry
            | UseItem Chara.ItemPos SpellTarget
            | CantMove
    deriving (Show, Eq)

data Surprise = PartySurprise | EnemySurprise | NoSurprise deriving (Eq)

data Condition = Condition {
      afterWin     :: GameMachine
    , afterRun     :: GameMachine
    , gotExps      :: Int
    , dropGold     :: Int
    , dropItems    :: [Int]
    , traps        :: [Enemy.Trap]
    , defaultOrder :: [CharacterID] -- ^ party order when battle started.
    , isRoomBattle :: Bool
    }

-- ==========================================================================
decideEnemyInstance :: EnemyID -> GameState [[Enemy.Instance]]
decideEnemyInstance e = decideEnemyInstance' 1 e >>= tryDetermineEnemies
  where
    decideEnemyInstance' :: Int -> EnemyID -> GameState [[Enemy.Instance]]
    decideEnemyInstance' l eid = if l > 4 then return [] else do
        def <- enemyDefineByID eid
        n   <- eval $ Enemy.numOfOccurrences def
        withBack <- happens $ Enemy.withBackProb def
        bl  <- if withBack then decideEnemyInstance' (l + 1) . EnemyID =<< eval (Enemy.backEnemyID def)
                           else return []
        el  <- createEnemyInstances n l eid True
        return $ el : bl

createEnemyInstances :: Int     -- ^ num of create instaces.
                     -> Int     -- ^ belong line no.
                     -> EnemyID -- ^ target id of enemy.
                     -> Bool    -- ^ maybe drop item or not.
                     -> GameState [Enemy.Instance]
createEnemyInstances 0 _ _ _              = return []
createEnemyInstances n l eid dropItem = do
    def <- enemyDefineByID eid
    es  <- createEnemyInstances (n - 1) l eid False
    mhp <- eval $ Enemy.hpFormula def
    let e = Enemy.Instance {
        Enemy.id            = eid
      , Enemy.define        = def
      , Enemy.noID          = n + 10 * l
      , Enemy.determined    = False
      , Enemy.hp            = mhp
      , Enemy.maxhp         = mhp
      , Enemy.statusErrors  = []
      , Enemy.maybeDropItem = dropItem
      , Enemy.modParams     = []
    }
    return $ e : es

tryDetermineEnemies :: [[Enemy.Instance]] -> GameState [[Enemy.Instance]]
tryDetermineEnemies ess = do
    w  <- world
    cs <- mapM characterByID (party w)
    let hasLatumapic = any ((== "identify") . effectName . snd) (partyParamDelta w)
    forM ess $ \es -> do
      determine <- if hasLatumapic
                     then return True
                     else (<=) <$> randomNext 1 10 <*> pure (length $ filter (not . mustGotoTemple) cs)
      when (determine && not (null es)) $ recordEnemyDetermined (Enemy.id (head es))
      return $ if determine then fmap (\e -> e { Enemy.determined = True }) es else es

-- ==========================================================================
startBattle :: EnemyID                    -- ^ encounted enemy.
            -> Bool                       -- ^ is room battle or not.
            -> (GameMachine, GameMachine) -- ^ after battle won, run from battle.
            -> GameMachine
startBattle eid isRB gms = startBattle' eid isRB True True gms 0 []

startBattle' :: EnemyID                    -- ^ encounted enemy.
             -> Bool                       -- ^ is room battle or not.
             -> Bool                       -- ^ maybe friendly
             -> Bool                       -- ^ maybe surprise
             -> (GameMachine, GameMachine) -- ^ after battle won, run from battle.
             -> Int                        -- ^ pre gained gold.
             -> [Int]                      -- ^ pre gained items.
             -> GameMachine
startBattle' eid isRB maybeFriendly maybeSurprise (g1, g2) gold items = GameAuto $ do
    es <- decideEnemyInstance eid
    forM_ es $ \grp -> unless (null grp) $
      recordEnemyEncounter (Enemy.id (head grp)) (Enemy.determined (head grp))
    ps <- party <$> world
    isFriendly <- happens $ (Enemy.friendlyProb . Enemy.define . head . head) es
    surprise   <- if not maybeSurprise || (maybeFriendly && isFriendly) then return NoSurprise else do
        r <- randomNext 0 99
        let partySurpriseProb = 32 - length ps * 2
            enemySurpriseProb = 22 - length ps
        return $ if      r < partySurpriseProb                     then PartySurprise
                 else if r < partySurpriseProb + enemySurpriseProb then EnemySurprise
                 else                                                   NoSurprise
    txt1 <- switchL $ EnJp "    * Encounter! *    "                   " 何者かに遭遇した !! "
    txt2 <- switchL $ EnJp "    The monsters are unaware of you.    " " モンスターはまだパーティに気づいていない "
    txt3 <- switchL $ EnJp "    The monsters surprised you!    "      " モンスターが突然襲い掛かってきた ! "
    let msg = withBGM Encounter $ flashMessage (-1000) txt1
        con = Condition {
                afterWin = g1', afterRun = g2', gotExps = 0, dropGold = gold, dropItems = items, traps = [], defaultOrder = ps, isRoomBattle = isRB
              }
    run $ case surprise of
        PartySurprise -> events [msg, flashMessage (-3000) txt2]
                         (with [moveToBattle es] $ addEff (specialBGM es) $ selectBattleCommand 1 [] con (Just PartySurprise))
        EnemySurprise -> events [msg, flashMessage (-3000) txt3]
                         (with [moveToBattle es] $ addEff (specialBGM es) $ startProgressBattle [] con (Just EnemySurprise))
        NoSurprise    -> events [msg]
                         (startBattleMaybeFriendly isFriendly es con g1')
  where
    g1' = stopSpecialBGM g1
    g2' = stopSpecialBGM g2

startBattleMaybeFriendly :: Bool -> [[Enemy.Instance]] -> Condition -> GameMachine -> GameMachine
startBattleMaybeFriendly isFriendly es con whenLeave = if not isFriendly then core else GameAuto $ do
    en  <- switchL $ nameOf (head . head $ es)
    msg <- switchL $ EnJp (msgENG en) (msgJPN en)
    run $ select (message msg) [(Key "a", with [mayChangeAlignmentTo Chara.E] core)
                               ,(Key "l", with [mayChangeAlignmentTo Chara.G] whenLeave)]
  where
    msgENG en = "A friendly group of " ++ en ++ ".\nThey hail you in welcome!\n\n^A)ttack!\n^L)eave in Peace"
    msgJPN en = "友好的な " ++ en ++ " だ。\n彼らに敵対心はないようだ。\n\n^A)攻撃する\n^L)立ち去る"
    core   = with [moveToBattle es] $ addEff (specialBGM es) $ selectBattleCommand 1 [] con (Just NoSurprise)
  
mayChangeAlignmentTo :: Chara.Alignment -> GameState ()
mayChangeAlignmentTo align = do
  cids <- party <$> world
  forM_ cids $ \cid -> do
    c <- characterByID cid
    m <- formulaMapC c
    change <- happens =<< evalWith m . parse' =<< asks (changeAlignmentProb . scenarioFormulas)
    when (Chara.alignment c /= Chara.N && change) $ updateCharacter cid (c { Chara.alignment = align })

specialBGM :: [[Enemy.Instance]] -> (Event -> Event)
specialBGM es = let bs = filter isJust (Enemy.enemyBGM . Enemy.define <$> concat es)
                in if null bs then id
                   else withBGM $ EventBGM (head $ fromJust <$> bs)

stopSpecialBGM :: GameMachine -> GameMachine
stopSpecialBGM = addEff (withBGM TurnOff) . events [Resume (changeWaitTime 1)]

moveToBattle :: [[Enemy.Instance]] -> GameState ()
moveToBattle es = movePlace =<< InBattle <$> currentPosition <*> pure es

selectBattleCommand :: Int -- ^ character index in party(start from 1).
                    -> [(CharacterID, Action)]
                    -> Condition
                    -> Maybe Surprise
                    -> GameMachine
selectBattleCommand i cmds con surprise = GameAuto $ do
    if null cmds then resetCommand else updateCommand cmds
    p   <- party <$> world
    if length p < i then
      run $ confirmBattle cmds con surprise
    else do
      let cid = p !! (i - 1)
      c   <- characterByID cid
      wep <- weaponAttrOf c
      ess <- lastEnemies
      let els = take (length ess) $ toEnemyLine <$> [1..]
          fts = filter (`elem` els) $ if i <= 3 then Item.targetF wep else Item.targetB wep
          fts'= filter (`elem` els) $ Item.targetF wep
      cs <- concat <$> mapM (toValidCommand c) (Chara.enableBattleCommands $ Chara.job c)
      let cs' = filter (if null fts  then (/= Chara.Fight) else const True)
              . filter (if null fts' then (/= Chara.Ambush) else const True)
              . filter (if any (hasStatusError c) cantSpellStatus then (/= Chara.Spell) else const True)
              . filter (if not (hasStatusError c Hidden) then (/= Chara.Ambush) else const True)
              . filter (if hasStatusError c Hidden then (/= Chara.Hide) else const True)
              . filter (if hasStatusError c Found  then (`notElem` [Chara.Hide, Chara.Ambush]) else const True)
              . filter (if surprise == Just PartySurprise then (/= Chara.Spell) else const True)
              $ cs
          canHandle inf = do
            def <- itemByID $ itemID inf
            return $ Chara.canUse c def && identified inf
      let next a  = selectBattleCommand (i + 1) ((cid, a) : cmds) con surprise
          cancel  = selectBattleCommand i cmds con surprise
      msgItem    <- switchL (EnJp ("Select item (" ++ textItemCandidate c ++ ")  ^L)eave")
                                  ("アイテムを選択(" ++ textItemCandidate c ++ ")  ^L)離れる"))
      msgInspect <- switchL (EnJp "^R)ead Spell   ^?)Check Item   ^L)eave `[`E`S`C`]"
                                  "^R)呪文書を読む  ^?)アイテム確認  ^L)離れる `[`E`S`C`]")
      inENG      <- switchL (EnJp True False)
      if isCantFight c then
        run $ next CantMove
      else
        let inspect = selectEsc (showStatus cid msgInspect)
                                [(Key "l", cancel)
                                ,(Key "r", readSpell inspect cid)
                                ,(Key "\16128", selectItem (const $ showStatus cid msgItem) (const $ return True) checkItem c cancel)
                                ,(Key "?"     , selectItem (const $ showStatus cid msgItem) (const $ return True) checkItem c cancel)
                                ]
            cms = [( Key "a", selectFightTarget c fts' next cancel, Chara.Ambush `elem` cs')
                  ,( Key "f", selectFightTarget c fts  next cancel, Chara.Fight `elem` cs')
                  ,( Key "h", next Hide , Chara.Hide  `elem` cs')
                  ,( Key "p", next Parry, Chara.Parry `elem` cs')
                  ,( Key "d", selectDispellTarget c (dispellProb cs') next cancel, any isDispellCmd cs')
                  ,( Key "s"
                   , inputSpell c spellCommand battleCommand (\s l -> next $ Spell s l) cancel
                   , Chara.Spell `elem` cs')
                  ,( Key "u"
                   , selectItem battleCommand canHandle
                       (useItem battleCommand (\i l -> next $ UseItem i l)) c cancel
                   , Chara.UseItem `elem` cs')
                  ,( Key "r", tryRun c con surprise, Chara.Run `elem` cs')
                  ,( Key "\16128", inspect, True) -- code of "?" ?
                  ,( Key "?", inspect, True)
                  ,( Key "\ESC", events [None] cancel, True)
                  ,( Key "b", with [resetCommand] $ selectBattleCommand (i - 1) (drop 1 cmds) con surprise, i > 1)
                  ]
            toMsg cmd = case cmd of
              Chara.Fight          -> let lbl = if inENG then "^F)ight" else "^F)戦う"
                                      in if Chara.Ambush `elem` cs' then lbl ++ "\n" else lbl ++ "`*\n"
              Chara.Spell          -> if inENG then "^S)pell\n"    else "^S)呪文\n"
              Chara.Hide           -> let lbl = if inENG then "^H)ide" else "^H)隠れる"
                                      in if Chara.Fight `elem` cs' then lbl ++ "\n" else lbl ++ "`*\n"
              Chara.Ambush         -> if inENG then "^A)mbush`*\n" else "^A)奇襲`*\n"
              Chara.Dispell _      -> if inENG then "^D)ispell\n"  else "^D)解呪\n"
              Chara.Run            -> if inENG then "^R)un\n"      else "^R)逃げる\n"
              Chara.Parry          -> let lbl = if inENG then "^P)arry" else "^P)防御"
                                      in if Chara.Fight `elem` cs' || Chara.Hide `elem` cs' || Chara.Ambush `elem` cs'
                                           then lbl ++ "\n" else lbl ++ "`*\n"
              Chara.UseItem        -> if inENG then "^U)se Item\n" else "^U)アイテム\n"
              Chara.EnableWhen _ _ -> error "logic error"
            hdr  = if inENG then Chara.name c ++ "'s Option\n\n" else Chara.name c ++ " の行動\n\n"
            back = if i == 1 then "" else if inENG then "^B)ack\n" else "^B)戻る\n"
        in run $ selectWhen1 (battleCommand $ hdr ++ concatMap toMsg cs' ++ back) cms
  where
    toValidCommand :: Chara.Character -> Chara.BattleCommand -> GameState [Chara.BattleCommand]
    toValidCommand c (Chara.EnableWhen cmd judge) = do
        enable <- flip evalWith judge =<< formulaMapC c
        return [cmd | enable /= 0]
    toValidCommand _ cmd = return [cmd]
    dispellProb :: [Chara.BattleCommand] -> Formula
    dispellProb []     = read "0"
    dispellProb (c:cs) = case c of Chara.Dispell f -> f
                                   _               -> dispellProb cs
    isDispellCmd c = case c of Chara.Dispell _ -> True
                               _               -> False
    

selectFightTarget :: Chara.Character -> [EnemyLine] -> (Action -> GameMachine) -> GameMachine -> GameMachine
selectFightTarget c fts next cancel = GameAuto $ do
    ess   <- lastEnemies
    wattr <- weaponAttrOf c
    let cmds = cmdNumsWhen (length ess) $ \i -> ((next . Fight . toEnemyLine) i, toEnemyLine i `elem` fts)
        minl = enemyLineToNum $ minimum fts
        maxl = enemyLineToNum $ maximum fts
    msg <- switchL (EnJp ("Target group?\n(^" ++ show minl ++ "`*~^" ++ show maxl ++ ")\n\n^L)eave `[`E`S`C`]")
                         ("どのグループを攻撃？\n(^" ++ show minl ++ "`*~^" ++ show maxl ++ ")\n\n^L)戻る `[`E`S`C`]"))
    run $ if length ess == 1 || Item.targetRange wattr == Item.ToAll then next (Fight L1)
          else selectWhen1 (battleCommand msg)
                           (cmds ++ [(Key "l", cancel, True), (Key "\ESC", cancel, True)])

selectDispellTarget :: Chara.Character -> Formula -> (Action -> GameMachine) -> GameMachine -> GameMachine
selectDispellTarget c f next cancel = GameAuto $ do
    el <- length <$> lastEnemies
    let cmds = cmdNums el (next . Dispell f . toEnemyLine)
    msg <- switchL (EnJp ("Target group?\n(^1`*~^" ++ show el ++ ")\n\n^L)eave `[`E`S`C`]")
                         ("どのグループを解呪？\n(^1`*~^" ++ show el ++ ")\n\n^L)戻る `[`E`S`C`]"))
    run $ if el == 1 then next (Dispell f L1)
          else select1 (battleCommand msg)
                       (cmds ++ [(Key "l", cancel), (Key "\ESC", cancel)])

tryRun :: Chara.Character -> Condition -> Maybe Surprise -> GameMachine
tryRun c con surprised = GameAuto $ do
    msgF <- messageF
    resetCommand
    es   <- filter (\e -> Enemy.hp e > 0) . concat <$> lastEnemies
    m    <- formulaMapP
    let canFlee = all (Enemy.enableRun . Enemy.define) es
    suc <- if surprised == Just PartySurprise then return True
           else happens =<< evalWith m . parse' =<< asks (fleeSucceedProb . scenarioFormulas)
    bm      <- switchL (EnJp (Chara.name c ++ " flees.") (Chara.name c ++ " たちは逃げ出した。"))
    failMsg <- switchL (EnJp "\n\nBut failed!!" "\n\nしかし逃げ切れなかった！")
    if suc && canFlee then run $ events [msgF bm] (afterRun con)
                      else run $ events [msgF bm, msgF $ bm ++ failMsg] (startProgressBattle [] con Nothing)

resetCommand :: GameState ()
resetCommand = do
    ps <- party <$> world
    forM_ ps $ flip updateCharacterWith (removeStatusError (Command ""))

updateCommand :: [(CharacterID, Action)] -> GameState ()
updateCommand [] = return ()
updateCommand ((cid, act):cs) = do
    s <- switchL (toS act)
    c <- characterByID cid
    unless (null s) $ updateCharacterWith cid (addStatusError (Command s))
    updateCommand cs
  where
    toS (Fight _)     = EnJp "Fight"   "戦う"
    toS (Dispell _ _) = EnJp "Dispell" "解呪"
    toS (Spell s _)   = EnJp s s
    toS Hide          = EnJp "Hide"    "隠れる"
    toS (Ambush _)    = EnJp "Ambush"  "奇襲"
    toS Parry         = EnJp "Parry"   "防御"
    toS (UseItem _ _) = EnJp "Item"    "アイテム"
    toS _             = EnJp ""        ""


confirmBattle :: [(CharacterID, Action)]
              -> Condition
              -> Maybe Surprise
              -> GameMachine
confirmBattle cmds con surprise = GameAuto $ do
    msg <- switchL (EnJp "Are you OK?\n\n^F)ight`*\n^T)ake Back"
                         "これでよろしいですか？\n\n^F)戦う`*\n^T)やり直す")
    run $ select1 (battleCommand msg)
                  [(Key "f", startProgressBattle cmds con surprise)
                  ,(Key "t", selectBattleCommand 1 [] con surprise)
                  ]

-- ==========================================================================

nextTurn :: Condition -> GameMachine
nextTurn con = GameAuto $ do
    w <- world
    modify $ \w -> w { globalTime = globalTime w + 1 }

    -- update enemy condition.
    ess1 <- lastEnemies
    forM_ ess1 $ \es -> forM_ es $ \e -> do
      r     <- randomNext 0 100
      param <- paramOf (Right e)
      when (Enemy.hp e > 0) $ updateEnemy e (damageHp (-(Enemy.healPerTurn $ Enemy.define e)) . whenToNextTurn r 0 param)

    con' <- updateCondition con
    ess  <- execState (do
                modify $ fmap $ filter (\e -> Enemy.hp e > 0) -- remove dead or fleed enemy.
                modify $ filter (not . null)                  -- remove null line.
            ) <$> lastEnemies

    msgF <- messageF
    (msgs1, ess') <- (\(a, b, _) -> (a, b)) <$> foldM (\(msgac, ess0, l) e -> do
                         mf      <- happens $ Enemy.moveFrontProb $ Enemy.define (head e)
                         en      <- switchL $ nameOf (head e)
                         stepMsg <- switchL (EnJp (en ++ " has stepped forward.") (en ++ " が前に出てきた。"))
                         return $ if l <= 0 || not mf then
                           (msgac, ess0, l + 1)
                         else
                           (msgac ++ [msgF stepMsg], [ess0 !! l] ++ take l ess0 ++ drop (l + 1) ess0, l + 1)
                     ) ([], ess, 0) ess

    ess'' <- tryDetermineEnemies ess'

    ps <- party <$> world
    fcs <- flip filterM ps $ \cid -> do
      c     <- characterByID cid
      r     <- randomNext 1 100
      param <- paramOf (Left c)
      updateCharacter cid $ whenToNextTurn r (sum $ length <$> ess'') param c
      applyItemHeal cid
      c'    <- characterByID cid
      return $ hasStatusError c Found /= hasStatusError c' Found

    msgs2 <- forM fcs $ \cid -> do
      cn       <- switchL . nameOf =<< characterByID cid
      foundMsg <- switchL (EnJp (cn ++ " was found by enemies.") (cn ++ " は敵に見つかってしまった。"))
      return $ msgF foundMsg

    sortPartyAutoWith (defaultOrder con)

    allDead <- isTotalAnnihilation
    if allDead then
      run $ totalAnnihilation False Dead
    else do
      moveToBattle ess''
      run $ if null ess'' then wonBattle con' else events (msgs1 ++ msgs2) (selectBattleCommand 1 [] con' Nothing)

updateCondition :: Condition -> GameState Condition
updateCondition con = do
    ess   <- lastEnemies
    drops <- forM (concat ess) (\e -> do
        let edef = Enemy.define e
        if notElem Dead $ Enemy.statusErrors e then return (0, 0, [], [])
        else do
          recordEnemyDefeated (Enemy.id e)
          (,,,) <$> eval (Enemy.dropGold edef) <*> pure (Enemy.exp edef) <*> drops edef <*> pure (Enemy.trapCandidate edef))
    let (g, exp, is, ts) = foldl' (\(g1, e1, is1, ts1) (g2, e2, is2, ts2) -> (g1 + g2, e1 + e2, is1 ++ is2, ts1 ++ ts2)) (0, 0, [], []) drops
    return $ con { dropGold = dropGold con + g, gotExps = gotExps con + exp, dropItems = dropItems con ++ is, traps = traps con ++ ts }
  where
    drops edef = concat <$> forM (Enemy.dropItem edef) (\(prob, f) -> do
      dropped <- happens prob
      itemID  <- eval f
      return [itemID | dropped && isRoomBattle con]
      )


-- | Distribute battle experience points equally among surviving party members
--   (HP > 0 and not afflicted by Paralysis, Stoned, Dead, Ash, or Lost).
--   Returns the experience points awarded to each survivor.
distributeBattleExp :: Int -> GameState Int
distributeBattleExp totalExp = do
    survivors <- survivingPartyMembers
    let eachExp = if null survivors then 0 else totalExp `div` length survivors
    forM_ survivors $ flip updateCharacterWith (Chara.getExp eachExp)
    return eachExp


wonBattle :: Condition -> GameMachine
wonBattle con = GameAuto $ do
    e <- distributeBattleExp (gotExps con)
    let ft = isRoomBattle con && (dropGold con > 0 || not (null $ dropItems con))
    epMsg <- switchL (EnJp ("Each survivor got " ++ show e ++ " E.P.")
                           ("生存者はそれぞれ " ++ show e ++ " の経験値を得た。"))
    run $ events [withBGM WinBattle $ message epMsg]
                 (if ft then findTreasureChest con else findTreasures con)

findTreasureChest :: Condition -> GameMachine
findTreasureChest con = GameAuto $ do
    trap <- randomIn $ [Enemy.DropDirectly | null $ traps con] ++ traps con
    movePlace =<< FindTreasureChest <$> currentPosition <*> pure False
    let whenAlarm eid = startBattle' eid False False False (afterWin con, afterRun con) (dropGold con) (dropItems con)
    run $ actionForTreasureChest (TreasureCondition (afterWin con) (dropGold con) (dropItems con) trap whenAlarm) []

findTreasures :: Condition -> GameMachine
findTreasures con = getTreasures $ TreasureCondition (afterWin con) (dropGold con) (dropItems con) undefined undefined



-- ==========================================================================
startProgressBattle :: [(CharacterID, Action)]
                    -> Condition
                    -> Maybe Surprise
                    -> GameMachine
startProgressBattle cmds con surprise = GameAuto $ run =<< nextProgressBattle <$> determineActions cmds surprise <*> pure con


nextProgressBattle :: [BattleAction]
                   -> Condition
                   -> GameMachine
nextProgressBattle as con = foldr (act $ afterRun con) (nextTurn con) as


act :: GameMachine -> BattleAction -> GameMachine -> GameMachine
act escape (ByParties id a) next = GameAuto $ do
    cantFight <- isCantFight <$> characterByID id
    run $ if cantFight then next else case a of
        Fight l     -> fightOfCharacter id l next
        Spell s l   -> spell escape s (Left id) l next
        Dispell f l -> dispellOfCharacter f id l next
        Parry       -> with [updateCharacterWith id $ \c -> c { Chara.paramDelta = Spell.applyChangeParam (TillPastTime 1) parryParamChange (Chara.paramDelta c) }] next
        Run         -> next
        CantMove    -> next
        UseItem i l -> useItemInBattle escape i (Left id) l next
        Hide        -> hideOfCharacter id next
        Ambush l    -> ambushOfCharacter id l next
act escape (ByEnemies l e a) next = GameAuto $ do
    msgF <- messageF
    e_ <- currentEnemyByNo $ Enemy.noID e
    case e_ of
      Nothing -> run next
      Just e' -> do
        en  <- switchL $ nameOf e'
        if isCantFight e' then run next
        else case a of
          Enemy.Fight n d t effs -> run $ fightOfEnemy e' n d t effs next
          Enemy.Spelling f       -> do
              s' <- spellByID . SpellID =<< eval f
              np <- length . party <$> world
              cp <- randomIn $ toPartyPos <$> [1..np]
              case s' of
                Just sdef -> do
                   let tt = Spell.target sdef
                       s  = Spell.name sdef
                   if tt == Spell.OpponentSingle ||
                      tt == Spell.OpponentGroup  ||
                      tt == Spell.OpponentAll then
                      run $ spell escape s (Right e') (Left cp) next
                   else if tt == Spell.AllySingle ||
                           tt == Spell.AllyGroup then do
                      ess <- lastEnemies
                      el  <- randomIn $ toEnemyLine <$> [1..length ess]
                      run $ spell escape s (Right e') (Right el) next
                   else
                      run $ spell escape s (Right e') (Right L1) next
                Nothing -> run $ asSpell castUnknown "?" (Right e') (Left cp) next

          Enemy.Breath f attrs   -> do
              ps        <- party <$> world
              ts        <- castDamageSpell f attrs (Right e') (Left $ toPartyPos <$> [1..length ps])
              breathHdr <- switchL (EnJp (en ++ " breathes!\n") (en ++ " はブレスを吐いた！\n"))
              let acc (_, t, d, _) = let msg = breathHdr ++ t
                                     in if d then toEffect True msg else events [msgF msg] 
              run $ foldr acc (with (fst4 <$> ts) next) ((undefined, "", False, False) : ts)

          Enemy.CallBakup f      -> do
              ess <- lastEnemies
              let num = length $ ess !! (l - 1)
              m    <- Map.insert "num" num <$> formulaMapSO (Right e') (Right e')
              call <- happens =<< evalWith m f
              let nn = if call && num < 9 then 1 else 0
              
              nes <- createEnemyInstances nn l (Enemy.id e') False
              let noID' = maximum (Enemy.noID <$> concat ess) + 1
                  nes' = (\ei -> ei { Enemy.noID = noID', Enemy.determined = Enemy.determined e' }) <$> nes
                  ess'' = take (l - 1) ess ++ [(ess !! (l - 1)) ++ nes'] ++ drop l ess
              moveToBattle ess''
              msg1 <- switchL (EnJp (en ++ " called for backup.") (en ++ " は仲間を呼んだ。"))
              msg2 <- switchL (if null nes' then EnJp " -- but no one came." " しかし誰も来なかった。"
                                            else EnJp " -- and backup arrived!" " 仲間が現れた！")
              run $ events [msgF msg1, msgF (unlines [msg1, msg2])] next

          Enemy.Run              -> do
              updateEnemy e' $ const e' { Enemy.hp = 0 }
              runMsg <- switchL (EnJp (en ++ " flees.") (en ++ " は逃げ出した。"))
              run $ events [msgF runMsg] next


-- ==========================================================================
determineActions :: [(CharacterID, Action)]
                 -> Maybe Surprise
                 -> GameState [BattleAction]
determineActions cmds surprise = do
    pcs <- case surprise of
        Just EnemySurprise -> return []
        _                  -> mapM toCharacterAction cmds
    ecs <- case surprise of
        Just PartySurprise -> return []
        _                  -> do
            elss <- zip [1..] <$> lastEnemies
            concat <$> mapM (toEnemyAction surprise) (concatMap (\(l, es) -> map (l,) es) elss)
    return $ snd <$> sortOn fst (pcs ++ ecs)
  where
    toCharacterAction :: (CharacterID, Action) -> GameState (Int, BattleAction)
    toCharacterAction (id, act) = do
        c   <- characterByID id
        key <- agiBonus . agility =<< paramOf (Left c)
        return (if act == Parry then -9999 else key, ByParties id act)
    toEnemyAction :: Maybe Surprise -> (Int, Enemy.Instance) -> GameState [(Int, BattleAction)]
    toEnemyAction surprise (l, ei) = do
        key <- agiBonus . agility =<< paramOf (Right ei)
        let possibleActions = Enemy.actions (Enemy.define ei)
            actions' = case surprise of
                Just EnemySurprise -> filter (not . isSpellAction) possibleActions
                _                  -> possibleActions
        if null actions' then return []
        else do
            act <- randomIn actions'
            return [(key, ByEnemies l ei act)]
    isSpellAction :: Enemy.Action -> Bool
    isSpellAction (Enemy.Spelling _) = True
    isSpellAction _                  = False

agiBonus :: Int -> GameState Int
agiBonus agi = do
    b <- (+) <$> randomNext 1 10 <*> pure (bonus agi)
    return $ max 2 (min 10 b)
  where
    bonus agi | agi <=  3 =  3
              | agi <=  5 =  2
              | agi <=  7 =  1
              | agi <= 14 =  0
              | agi <= 15 = -1
              | agi <= 16 = -2
              | agi <= 17 = -3
              | agi <= 18 = -4
              | agi <= 19 = -5
              | agi <= 20 = -6
              | otherwise = -7

-- ==========================================================================

