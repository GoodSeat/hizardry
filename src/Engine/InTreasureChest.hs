module Engine.InTreasureChest
where

import PreludeL
import Control.Monad (forM, forM_, when, unless, join)
import Control.Monad.Reader (asks)
import Engine.GameAuto
import Engine.Utils
import Engine.CharacterAction (gainItem)
import Data.World
import Data.Primitive
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Items as Item
import qualified Data.Maze as Maze
import qualified Data.Map as Map
import qualified Data.Spells as Spell
import Data.Formula (parse')
import Data.List (find, sortBy)
import Data.Function (on)
import Data.Maybe (catMaybes)
import Data.Char (toLower)
import Data.Bifunctor (bimap)


data TreasureCondition = TreasureCondition {
      afterChest   :: GameMachine
    , dropGold     :: Int
    , dropItems    :: [Int]
    , trap         :: Enemy.Trap
    , whenAlarm    :: EnemyID -> GameMachine
    }

actionForTreasureChest :: TreasureCondition
                       -> [PartyPos]  -- ^ already inspect characters.
                       -> GameMachine
actionForTreasureChest con ps =
    if trap con == Enemy.DropDirectly then getTreasures con
    else GameAuto $ do
        msgCmd <- switchL $ EnJp "^I)nspect\n^S)pell\n^D)isarm Trap\n^O)pen\n^L)eave `[`E`s`c`]"
                                 "^I)調べる\n^S)呪文\n^D)罠を外す\n^O)開ける\n^L)立ち去る `[`E`s`c`]"
        run $ selectEsc (battleCommand msgCmd)
                       [ (Key "l", afterChest con                                       )
                       , (Key "i", inspectTreasureChest ps con                          )
                       , (Key "s", spellToTreasureChest ps con                          )
                       , (Key "d", disarmTrap con (actionForTreasureChest con ps)       )
                       , (Key "o", openTreasureChest con (actionForTreasureChest con ps))]

inspectTreasureChest :: [PartyPos] -> TreasureCondition -> GameMachine
inspectTreasureChest ps con = GameAuto $ do
    msg1 <- switchL $ EnJp "^#)Inspect\n^L)eave `[`E`S`C`]"
                           "^#)調べる\n^L)戻る `[`E`S`C`]"
    cmds <- cmdNumPartiesWhen $ bimap inspect' (not . isCantFight)
    run $ selectWhenEsc (message msg1) $ (Key "l", actionForTreasureChest con ps, True)
                                                                   : cmds
  where
    inspect' p = if p `elem` ps 
                 then GameAuto $ do
                     m <- switchL $ EnJp "Already inspected." "既に調べました。"
                     run $ events [message m] $ inspectTreasureChest ps con
                 else inspectTreasureChestBy p ps con

inspectTreasureChestBy :: PartyPos -> [PartyPos] -> TreasureCondition -> GameMachine
inspectTreasureChestBy i ps con = GameAuto $ do
    c <- characterInPartyAt i
    m <- formulaMapC c
    successed  <- happens =<< evalWith m (Chara.inspectTrapAbility $ Chara.job c)
    invokeTrap <- happens =<< evalWith m =<< asks (invokeTrapInspectProb . scenarioFormulas)
    trap'      <- randomIn [Enemy.NoTrap .. Enemy.Alarm]
    let afterInspect = actionForTreasureChest con $ i:ps
    msgTrue  <- inspectMessage (trap con)
    msgFalse <- inspectMessage trap'
    run $ if      successed  then events [message msgTrue] afterInspect
          else if invokeTrap then invokingTrap con i
          else                    events [message msgFalse] afterInspect

trapName :: Enemy.Trap -> LanguageSet String
trapName Enemy.NoTrap        = EnJp "No traps"       "罠なし"
trapName Enemy.DropDirectly  = EnJp "No traps"       "罠なし"
trapName Enemy.PoisonNeedle  = EnJp "Poison Needle"  "毒針"
trapName Enemy.GasBomb       = EnJp "Gas Bomb"       "ガス爆弾"
trapName Enemy.CrossbowBolt  = EnJp "Crossbow Bolt"  "石弓の矢"
trapName Enemy.ExplodingBox  = EnJp "Exploding Box"  "爆弾"
trapName Enemy.Stunner       = EnJp "Stunner"        "スタナー"
trapName Enemy.Teleporter    = EnJp "Teleporter"     "テレポーター"
trapName Enemy.MageBlaster   = EnJp "Mage Blaster"   "メイジブラスター"
trapName Enemy.PriestBlaster = EnJp "Priest Blaster" "プリーストブラスター"
trapName Enemy.Alarm         = EnJp "Alarm"          "警報"

trapAliases :: Enemy.Trap -> [String]
trapAliases Enemy.NoTrap        = ["notrap", "no trap", "no traps", "罠なし", "わななし", "なし"]
trapAliases Enemy.DropDirectly  = ["notrap", "no trap", "no traps", "罠なし", "わななし", "なし"]
trapAliases Enemy.PoisonNeedle  = ["poisonneedle", "poison needle", "毒針", "どくばり"]
trapAliases Enemy.GasBomb       = ["gasbomb", "gas bomb", "ガス爆弾", "がすばくだん"]
trapAliases Enemy.CrossbowBolt  = ["crossbowbolt", "crossbow bolt", "石弓の矢", "いしゆみのや"]
trapAliases Enemy.ExplodingBox  = ["explodingbox", "exploding box", "爆弾", "ばくだん"]
trapAliases Enemy.Stunner       = ["stunner", "スタナー", "すたなー"]
trapAliases Enemy.Teleporter    = ["teleporter", "テレポーター", "てれぽーたー"]
trapAliases Enemy.MageBlaster   = ["mageblaster", "mage blaster", "メイジブラスター", "めいじぶらすたー"]
trapAliases Enemy.PriestBlaster = ["priestblaster", "priest blaster", "プリーストブラスター", "ぷりーすとぶらすたー"]
trapAliases Enemy.Alarm         = ["alarm", "警報", "けいほう"]

inspectMessage :: Enemy.Trap -> GameState String
inspectMessage Enemy.NoTrap       = switchL $ EnJp "No traps." "罠は仕掛けられていない。"
inspectMessage Enemy.DropDirectly = switchL $ EnJp "No traps." "罠は仕掛けられていない。"
inspectMessage trap = do
    tn <- switchL $ trapName trap
    switchL $ EnJp (tn ++ ".") (tn ++ "。")

spellToTreasureChest :: [PartyPos] -> TreasureCondition -> GameMachine
spellToTreasureChest ps con = GameAuto $ do
    msg <- switchL $ EnJp "^#)Spell\n^L)eave `[`E`S`C`]"
                          "^#)呪文\n^L)戻る `[`E`S`C`]"
    cmds <- cmdNumPartiesWhen $ bimap spell' (not . isCantSpell)
    run $ selectWhenEsc (message msg) $ (Key "l", actionForTreasureChest con ps, True)
                                                                 : cmds
  where
    spell' p = spellToTreasureChestBy p ps con

-- | All selectable trap kinds for the paginated disarm menu.
--   Structured as a list so scenario-defined traps can be added cleanly later.
selectableTraps :: [Enemy.Trap]
selectableTraps = [Enemy.PoisonNeedle .. Enemy.Alarm] ++ [Enemy.NoTrap]

matchesAnyTrapAlias :: String -> Bool
matchesAnyTrapAlias raw =
  let cands = addHiragana raw
  in not (null raw) && any (\tr -> any (`elem` trapAliases tr) cands) selectableTraps

resolveTrapInputWithPrefix :: String -> String -> String
resolveTrapInputWithPrefix prefix raw
  | null prefix                          = raw
  | matchesAnyTrapAlias raw              = raw
  | matchesAnyTrapAlias (prefix ++ raw)  = prefix ++ raw
  | otherwise                            = raw

spellToTreasureChestBy :: PartyPos -> [PartyPos] -> TreasureCondition -> GameMachine
spellToTreasureChestBy i ps con = GameAuto $ do
    useMenu <- isCursorMenuMode
    if not useMenu
      then run (directSpell "")
      else do
        c <- characterInPartyAt i
        learned <- catMaybes <$> mapM spellByID (Chara.spells c)
        let trapSpells = sortBy (compare `on` (\d -> (Spell.kind d, Spell.lv d, Spell.name d)))
                       $ filter isIdentifyTrapSpell learned
        choices <- forM trapSpells $ \def -> do
          ok <- canSpell' c def
          let mpRem = mpAt c (Spell.kind def) (Spell.lv def)
          lbl <- switchL $ EnJp
            (Spell.name def ++ " (LV" ++ show (Spell.lv def) ++ " MP:" ++ show mpRem ++ ")")
            (Spell.name def ++ " (LV" ++ show (Spell.lv def) ++ " 残" ++ show mpRem ++ ")")
          return PaginatedChoice
            { pcLabel   = lbl
            , pcEnabled = ok
            , pcAction  = trySpell "" (Spell.name def)
            }
        hdrBase <- switchL $ EnJp "Select trap-identify spell" "罠識別の呪文を選択"
        let renderPg pg tot itemsBlk navBlk =
              let pgTag = if tot > 1 then " (" ++ show pg ++ "/" ++ show tot ++ ")" else ""
              in message (hdrBase ++ pgTag ++ "\n" ++ itemsBlk ++ "\n" ++ navBlk)
        run $ selectPaginatedMenu 8 False renderPg choices directSpell next
  where
    next = actionForTreasureChest con ps
    isIdentifyTrapSpell d = case Spell.effect d of
      Spell.IdentifyTrap _ -> True
      _                    -> False
    mpAt c kind lv =
      let mps = case kind of Spell.M -> fst (Chara.mp c); Spell.P -> snd (Chara.mp c)
      in if lv >= 1 && lv <= length mps then mps !! (lv - 1) else 0
    directSpell pfx = GameAuto $ do
      msgCmd <- directInputPrompt pfx
                  (EnJp "Input spell.\n(Empty to cancel.)" "呪文を入力してください。\n(空欄でキャンセル)")
                  (EnJp "Input spell." "呪文を入力してください。")
      let ev = withPhrasePrefill (if null pfx then Nothing else Just pfx) (spellCommand msgCmd)
      return (ev, \(Key s) -> if isNullKey s then next else trySpell pfx s)
    trySpell pfx s = GameAuto $ do
      spellDef <- resolveSpellByNameWithPrefix pfx s
      case spellDef of
        Nothing -> do
          msgWhat <- switchL $ EnJp "What?" "何？"
          run $ events [Resume $ changeMessage msgWhat] next
        Just def -> do
          c <- characterInPartyAt i
          know <- knowSpell' c def
          can  <- canSpell'  c def
          if not know then do
            msgCant <- switchL $ EnJp "You cannot cast it." "それを唱えることはできない。"
            run $ events [Resume $ changeMessage msgCant] next
          else if not can then do
            msgNoMP <- switchL $ EnJp "Not enough MP." "魔力が足りない。"
            run $ events [Resume $ changeMessage msgNoMP] next
          else do
            case Spell.effect def of
              Spell.IdentifyTrap t -> do
                join $ updateCharacter <$> characterIDInPartyAt i <*> costSpell' c def
                m <- formulaMapC c
                successed  <- happens =<< evalWith m t
                trap'      <- randomIn [Enemy.NoTrap .. Enemy.Alarm]
                let trapFound = if successed then trap con else trap'
                msgText <- inspectMessage trapFound
                run $ events [message msgText] next
              _ -> do
                msgCantUse <- switchL $ EnJp "Cannot use it here." "ここでは使えない。"
                run $ events [Resume $ changeMessage msgCantUse] next

disarmTrap :: TreasureCondition -> GameMachine -> GameMachine
disarmTrap con afterNotDisarm = GameAuto $ do
    msg <- switchL $ EnJp "^#)Disarm\n^L)eave `[`E`S`C`]"
                          "^#)罠を外す\n^L)戻る `[`E`S`C`]"
    cmds <- cmdNumPartiesWhen $ bimap disarm' (not . isCantFight)
    run $ selectWhenEsc (message msg) $ (Key "l", afterNotDisarm, True)
                                                                  : cmds
  where
    disarm' p = GameAuto $ do
        useMenu <- isCursorMenuMode
        if not useMenu
          then run (disarmDirect p "")
          else do
            choices <- forM selectableTraps $ \tr -> do
              nm <- switchL (trapName tr)
              let canon = case trapAliases tr of (a:_) -> a; [] -> nm
              return PaginatedChoice
                { pcLabel   = nm
                , pcEnabled = True
                , pcAction  = tryDisarm con canon p afterNotDisarm
                }
            hdrBase <- switchL $ EnJp "Select trap to disarm" "解除する罠を選択"
            let renderPg pg tot itemsBlk navBlk =
                  let pgTag = if tot > 1 then " (" ++ show pg ++ "/" ++ show tot ++ ")" else ""
                  in message (hdrBase ++ pgTag ++ "\n" ++ itemsBlk ++ "\n" ++ navBlk)
            run $ selectPaginatedMenu 8 False renderPg choices (disarmDirect p) afterNotDisarm
    disarmDirect p pfx = GameAuto $ do
        msgAsk <- directInputPrompt pfx
                    (EnJp "Input trap.\n(Empty to cancel.)" "罠の名前を入力してください。\n(空欄でキャンセル)")
                    (EnJp "Input trap." "罠の名前を入力してください。")
        let ev = withPhrasePrefill (if null pfx then Nothing else Just pfx) (ask msgAsk Nothing)
        return (ev,
                \(Key s) -> if isNullKey s
                              then afterNotDisarm
                              else tryDisarm con (resolveTrapInputWithPrefix pfx s) p afterNotDisarm)

tryDisarm :: TreasureCondition -> String -> PartyPos -> GameMachine -> GameMachine
tryDisarm con t i afterNotDisarm = GameAuto $ do
    c <- characterInPartyAt i
    m <- formulaMapC c
    let aliases   = trapAliases (trap con)
        cands     = addHiragana t
        matchTrap = not (null t) && any (`elem` aliases) cands
    sucessDisarming <- happens =<< evalWith m (Chara.disarmTrapAbility $ Chara.job c)
    invokeTrap      <- happens =<< evalWith m =<< asks (invokeTrapDisarmProb . scenarioFormulas)
    if not matchTrap 
    -- 罠が一致しない場合はトラップ作動
    then run $ invokingTrap con i
    else if sucessDisarming then do
        msgOk <- switchL $ EnJp "Trap successfully disarmed!" "罠の解除に成功した！"
        run $ events [message msgOk] (getTreasures con)
    else if invokeTrap then run $ invokingTrap con i
    else do
        msgFail <- switchL $ EnJp "The trap was not disarmed." "罠を解除できなかった。"
        run $ events [message msgFail] afterNotDisarm


openTreasureChest :: TreasureCondition -> GameMachine -> GameMachine
openTreasureChest con afterNotOpen = GameAuto $ do
    msg <- switchL $ EnJp "^#)Open\n^L)eave `[`E`S`C`]"
                          "^#)開ける\n^L)戻る `[`E`S`C`]"
    cmds <- cmdNumPartiesWhen $ bimap open' (not . isCantFight)
    run $ selectWhenEsc (message msg) $ (Key "l", afterNotOpen, True)
                                                                : cmds
  where
    open' p = tryDisarm con "" p (openTreasureChest con afterNotOpen)


invokingTrap :: TreasureCondition -> PartyPos -> GameMachine
invokingTrap con i = GameAuto $ do
    cid               <- characterIDInPartyAt i
    (msg, eid', gain) <- effectTrap cid $ trap con
    sortPartyAuto
    msgText <- switchL msg
    case eid' of
      Nothing  -> run $ events [message msgText] (if gain then getTreasures con else afterChest con)
      Just eid -> run $ events [message msgText] (whenAlarm con eid)


effectTrap :: CharacterID -> Enemy.Trap -> GameState (LanguageSet String, Maybe EnemyID, Bool)
effectTrap _ Enemy.NoTrap = return (EnJp "No traps were set." "罠は仕掛けられていなかった。", Nothing, True)
effectTrap _ Enemy.DropDirectly = err "effectTrap: DropDirectly should not invoke a trap"
effectTrap i Enemy.PoisonNeedle = do
    updateCharacterWith i (addPoison 1)
    return (EnJp "Ooops!! Poison Needle!!" "おおっと！！ 毒針だ！！", Nothing, True)
effectTrap i Enemy.GasBomb = do
    ps <- party <$> world
    forM_ ps $ \i -> do
      c   <- characterByID i
      m   <- formulaMapC c
      hit <- happens =<< evalWith m (parse' "100*(20-luk)/20")
      when hit $ updateCharacterWith i (addPoison 1)
    return (EnJp "Ooops!! Gas Bomb!!" "おおっと！！ ガス爆弾だ！！", Nothing, True)
effectTrap i Enemy.CrossbowBolt = do
    floor <- (+1) . Maze.z <$> currentPosition
    dmg <- eval (parse' $ show floor ++ "d8")
    updateCharacterWith i (damageHp dmg)
    return (EnJp "Ooops!! Crossbow Bolt!!" "おおっと！！ 石弓の矢だ！！", Nothing, True)
effectTrap i Enemy.ExplodingBox = do
    ps    <- party <$> world
    floor <- (+1) . Maze.z <$> currentPosition
    forM_ ps $ \i -> do
      hit <- happens 75
      flg <- happens 66
      dmg1 <- eval (parse' $ show floor ++ "d5")
      dmg2 <- eval (parse' $ show floor ++ "d8")
      when hit $ updateCharacterWith i (damageHp $ if flg then dmg1 else dmg2)
    return (EnJp "Ooops!! Exploding Box!!" "おおっと！！ 爆弾だ！！", Nothing, True)
effectTrap i Enemy.Stunner = do
    updateCharacterWith i (addStatusError Paralysis)
    return (EnJp "Ooops!! Stunner!!" "おおっと！！ スタナーだ！！", Nothing, True)
effectTrap _ Enemy.Teleporter = do
    p       <- currentPosition
    size    <- mazeSizeAt $ Maze.z p
    (x',y') <- case size of Just ((x0, y0), (w, h)) -> (,) <$> randomIn [x0..(x0+w-1)] <*> randomIn [y0..(y0+h-1)]
                            Nothing                 -> (,) <$> randomIn [(Maze.x p-100)..(Maze.x p+100)] <*> randomIn [(Maze.y p-100)..(Maze.y p+100)]
    movePlace $ FindTreasureChest (p { Maze.x = x', Maze.y = y' }) False
    return (EnJp "Ooops!! Teleporter!!" "おおっと！！ テレポーターだ！！", Nothing, False)
effectTrap _ Enemy.MageBlaster = do
    applyCasterBlaster ["Mage"] ["Bishop", "Samurai"]
    return (EnJp "Ooops!! Mage Blaster!!" "おおっと！！ メイジブラスターだ！！", Nothing, True)
effectTrap _ Enemy.PriestBlaster = do
    applyCasterBlaster ["Priest"] ["Bishop", "Lord"]
    return (EnJp "Ooops!! Priest Blaster!!" "おおっと！！ プリーストブラスターだ！！", Nothing, True)
effectTrap _ Enemy.Alarm = do
    c    <- Maze.coordOf <$> currentPosition
    emap <- asks roomBattleMap
    case emap c of
      Nothing      -> return (EnJp "No traps were set." "罠は仕掛けられていなかった。", Nothing, True)
      Just (_, es) -> do
        eid <- randomIn es
        return (EnJp "Ooops!! Alarm!!" "おおっと！！ 警報だ！！", Just eid, True)

-- | Wizardry 1 Anti-Mage / Anti-Priest chest trap resolution.
applyCasterBlaster :: [String] -> [String] -> GameState ()
applyCasterBlaster primaryJobs hybridJobs = do
    ps <- party <$> world
    forM_ ps $ \cid -> do
      c <- characterByID cid
      let jid       = Chara.jobID (Chara.job c)
          isPrimary = jid `elem` primaryJobs
          isHybrid  = jid `elem` hybridJobs
      when (hpOf c > 0 && not (c `hasStatusError` Stoned) && (isPrimary || isHybrid)) $ do
        prm  <- paramOf (Left c)
        eats <- allValidEquipAttrs c
        m    <- formulaMapC c
        let base     = if isPrimary then 15 else 10
            lvBonus  = (lvOf c `div` 5) * 5
            lukBonus = max 0 (min 15 ((luck prm - 6) * 15 `div` 12))
            saveProb = min 95 (base + lvBonus + lukBonus)
            resList  = concatMap Item.resistError eats
        saved <- happens saveProb
        if isPrimary then
          if not saved then do
            resStone <- resistStatusError m Stoned resList
            if not resStone then
              updateCharacterWith cid (addStatusError Stoned)
            else do
              resPara <- resistStatusError m Paralysis resList
              unless resPara $ updateCharacterWith cid (addStatusError Paralysis)
          else do
            resPara <- resistStatusError m Paralysis resList
            unless resPara $ updateCharacterWith cid (addStatusError Paralysis)
        else
          when (not saved) $ do
            resPara <- resistStatusError m Paralysis resList
            unless resPara $ updateCharacterWith cid (addStatusError Paralysis)


-- | Distribute treasure gold equally among surviving party members.
--   Returns the gold awarded to each survivor.
distributeTreasureGold :: Int -> GameState Int
distributeTreasureGold totalGold = do
    survivors <- survivingPartyMembers
    let gp = if null survivors then 0 else totalGold `div` length survivors
    forM_ survivors $ flip spentGold (-gp)
    return gp


getTreasures :: TreasureCondition -> GameMachine
getTreasures con = GameAuto $ do
    gp <- distributeTreasureGold (dropGold con)
    
    msg1 <- if gp > 0 
            then do
                m <- switchL $ EnJp ("Each survivor got " ++ show gp ++ "G.P.")
                                    ("生存者はそれぞれ " ++ show gp ++ "G.P. を得た。")
                return [message m]
            else return []
            
    itemsMsgs <- divideItems (dropItems con)
    msg2 <- forM itemsMsgs $ \lmsg -> do
        m <- switchL lmsg
        return $ message m
        
    movePlace =<< FindTreasureChest <$> currentPosition <*> pure True
    run $ events (msg2 ++ msg1) (afterChest con)


divideItems :: [Int] -> GameState [LanguageSet String]
divideItems [] = return []
divideItems (i:is) = do
    ids <- survivingPartyMembers
    ps  <- forM ids (\cid -> (,) cid <$> characterByID cid)
    case find (\(_, c) -> not (Chara.hasMaxCountItem c)) ps of
      Nothing         -> return []
      Just (cid', c') -> do
        gainItem cid' (ItemInf (ItemID i) False)
        recordItemObtained (ItemID i) False
        idef <- itemByID (ItemID i)
        rest <- divideItems is
        n    <- switchL $ Item.nameUndetermined idef
        return $ EnJp (Chara.name c' ++ " got " ++ n ++ ".")
                      (Chara.name c' ++ " は " ++ n ++ " を手に入れた。") : rest





