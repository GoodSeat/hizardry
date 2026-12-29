{-# LANGUAGE TupleSections #-}
module Engine.Utils where

import PreludeL
import System.Random
import Control.Monad.Except
import Control.Monad.State
import Control.Monad.Reader hiding (ask)

import Data.Char (toLower)
import Data.List (find, sort)
import Data.Map hiding (filter, null, foldl, drop, take, map)
import Data.Maybe (fromMaybe, isJust, fromJust, catMaybes)

import Engine.GameAuto
import Data.PlayEvent (MenuOption(..), withMenuOptions)
import Data.Primitive
import Data.World
import Data.Maze
import Data.Formula
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.Spells as Spell
import qualified Data.Items as Item


statusErrorMessage :: StatusError -> GameState String
statusErrorMessage Silence    = switchL $ EnJp " became unable to speak!"
                                               " は発声できなくなった !"
statusErrorMessage Paralysis  = switchL $ EnJp " is paralyzed!"
                                               " は麻痺してしまった !"
statusErrorMessage Stoned     = switchL $ EnJp " became petrified!"
                                               " は石化してしまった !"
statusErrorMessage (Poison _) = switchL $ EnJp " is poisoned!"
                                               " は毒に冒された !"
statusErrorMessage (Fear _)   = switchL $ EnJp " is horrified!"
                                               " は恐怖した !"
statusErrorMessage Sleep      = switchL $ EnJp " fell asleep!"
                                               " は眠ってしまった !"
statusErrorMessage (Drain n)  = switchL $ EnJp (" is drained " ++ show n ++ (if n == 1 then " level!" else " levels!"))
                                               (" は " ++ show n ++ " レベル下げられた !")
statusErrorMessage Dead       = switchL $ EnJp " is decapitated!"
                                               " は首をはねられた !"
statusErrorMessage Ash        = switchL $ EnJp " turned to ash!"
                                               " は灰になってしまった !"
statusErrorMessage Lost       = switchL $ EnJp " was lost forever!"
                                               " は消失した !"

-- =================================================================================
-- General
-- ---------------------------------------------------------------------------------

world :: GameState World
world = get

evFlag :: Int -> GameState Int
evFlag n = getEventFlag n <$> world

option :: GameState ScenarioOption
option = asks scenarioOption

home :: GameState GameMachine
home = asks scenarioHome

err :: String -> GameState a
err = throwError

msgDebug :: String -> GameState ()
msgDebug t = do
    w <- world
    when (debugMode w) $ put (appendDebugMessage t w)

parse'D :: String -> String -> (Formula -> GameMachine) -> GameMachine
parse'D s help next = GameAuto $ do
    w <- world
    if debugMode w then return (ask (help ++ "\n orginal:" ++ s ++ "\n (emtpy to use original.)") Nothing
                               , \(Key s') -> let s'' = filter (/= ' ') . filter (/= '\r') . filter (/= '\n') $ s'
                                              in next $ parse' (if null s'' then s else s'))
                   else run $ next (parse' s)

isNullKey :: String -> Bool
isNullKey = null . filter (/= '\n') . filter (/= '\r')

switchL :: LanguageSet a -> GameState a
switchL o = do
    l <- language . worldOption <$> world
    return $ switchL' l o

switchL' :: Language -> LanguageSet a -> a
switchL' l (EnJp s1 s2) = if l == ENG then s1 else s2
switchL' _ (En s1)      = s1
switchL' _ (Jp s1)      = s1


fst3 (t1,  _,  _) = t1
snd3 ( _, t2,  _) = t2
thd3 ( _,  _, t3) = t3

fst4 (t1,  _,  _,  _) = t1
snd4 ( _, t2,  _,  _) = t2
thd4 ( _,  _, t3,  _) = t3
fot4 ( _,  _,  _, t4) = t4

-- =================================================================================

eval :: Formula -> GameState Int
eval = evalWith empty

evalWith :: Map String Int -> Formula -> GameState Int
evalWith m f = do
    w <- world
    let (res, g') = evalFormula m f $ randomGen w
    put w { randomGen = g' }
--  msgDebug $ "    " ++ show f ++ " = " ++ show res
    case res of Right i   -> return i
                Left  msg -> err msg

-- =================================================================================
-- Random
-- ---------------------------------------------------------------------------------

happens :: Int -> GameState Bool
happens prob = (prob >=) <$> randomNext 1 100

randomNext :: Int -> Int -> GameState Int
randomNext min max = do
    w <- world
    let (v, g') = randomR (min, max) $ randomGen w
    put w { randomGen = g' }
    return v

randomIn :: [a] -> GameState a
randomIn as = do
    n <- randomNext 1 $ length as
    return $ as !! (n - 1)

randomsIn :: Int -> [a] -> GameState [a]
randomsIn _ [] = return []
randomsIn n as
     | n <= 0 = return []
     | otherwise = do
         n <- randomNext 1 $ length as
         let as' = take (n - 1) as ++ drop n as
         (:) (as !! (n - 1)) <$> randomsIn (n-1) as'

-- =================================================================================
-- General commands.
-- ---------------------------------------------------------------------------------

existMazeInfAt :: Int -> GameState Bool
existMazeInfAt z = isJust <$> join (asks mazes <*> pure z)

mazeInfAt :: Int -> GameState (String, Maybe (Coord2D, Size2D), Maze)
mazeInfAt z = fromJust <$> join (asks mazes <*> pure z)

mazeAt :: Int -> GameState Maze
mazeAt = fmap thd3 <$> mazeInfAt

mazeSizeAt :: Int -> GameState (Maybe (Coord2D, Size2D))
mazeSizeAt = fmap snd3 <$> mazeInfAt


movePlace :: Place -> GameState ()
movePlace p = modify $ \w -> w { place = p }


spellByID :: SpellID -> GameState (Maybe Spell.Define)
spellByID n = do
    ss <- asks spells
    return $ Data.Map.lookup n ss

spellByName :: String -> GameState (Maybe Spell.Define)
spellByName n = do
    ss <- asks spells
    case findOfficial ss n of
      Just def -> return (Just def)
      Nothing  -> do
        aliases <- asks spellAliases
        let cands = addHiragana n
        case catMaybes [ Data.Map.lookup cand aliases | cand <- cands ] of
          (canonical:_) -> return (findOfficial ss canonical)
          []            -> return Nothing
  where
    findOfficial ss nameStr =
      case Spell.findID ss nameStr of
        Just sid -> Just (ss ! sid)
        Nothing  ->
          let cands = addHiragana nameStr
          in find (\d -> map toLower (Spell.name d) `elem` cands) (elems ss)

itemByID :: ItemID -> GameState Item.Define
itemByID id = asks $ flip (!) id . items


-- =================================================================================
-- for Characters.
-- ---------------------------------------------------------------------------------

characterByID :: CharacterID -> GameState Chara.Character
characterByID id = do
    db <- allCharacters <$> world
    return $ db ! id

characterIDInPartyAtS :: PartyPos -> GameState (Maybe CharacterID)
characterIDInPartyAtS pos = do
    ps <- party <$> world
    let i = partyPosToNum pos - 1
    return $ if i < length ps then Just (ps !! i) else Nothing

characterIDInPartyAt :: PartyPos -> GameState CharacterID
characterIDInPartyAt pos = (!! (partyPosToNum pos - 1)) . party <$> world

characterInPartyAt :: PartyPos -> GameState Chara.Character
characterInPartyAt pos = characterByID =<< characterIDInPartyAt pos


addCharacterToParty :: CharacterID -> GameState ()
addCharacterToParty id = modify $ \w -> w {
      party           = party w ++ [id]
    , inTavernMember  = filter (/= id) $ inTavernMember w
    , inMazeMember    = filter (\(id', _) -> id' /= id) $ inMazeMember w
    }

deleteCharacter :: CharacterID -> GameState ()
deleteCharacter id = modify $ \w -> w {
      party           = filter (/= id) $ party w
    , inTavernMember  = filter (/= id) $ inTavernMember w
    , inMazeMember    = filter (\(id', _) -> id' /= id) $ inMazeMember w
    , allCharacters   = Data.Map.delete id $ allCharacters w
    }



updateCharacter :: CharacterID -> Chara.Character -> GameState ()
updateCharacter id c = modify $ \w -> w { allCharacters = insert id c (allCharacters w) }

updateCharacterWith :: CharacterID -> (Chara.Character -> Chara.Character) -> GameState ()
updateCharacterWith id f = do
    db <- allCharacters <$> world
    updateCharacter id (f $ db ! id)

addMarks :: CharacterID -> GameState ()
addMarks id = updateCharacterWith id $ \c -> c { Chara.marks = Chara.marks c + 1 }

poolGoldTo :: CharacterID -> GameState ()
poolGoldTo id = do
    ids <- party <$> world
    cs  <- mapM characterByID ids
    let gp = sum $ Chara.gold <$> cs
    forM_ ids $ \id' -> updateCharacterWith id' $ \c -> c { Chara.gold = if id' == id then gp else 0 }

divvyGold :: GameState ()
divvyGold = do
    ids <- party <$> world
    cs  <- mapM characterByID ids
    let ga = sum $ Chara.gold <$> cs
        n  = length cs
        gp = ga `div` n
        su = ga - gp * n
        gs = fmap (gp+) (replicate su 1 ++ repeat 0)
    forM_ (zip ids gs) $ \(id', g) -> updateCharacterWith id' $ \c -> c { Chara.gold = g }

canSpentGold :: CharacterID -> Int -> GameState Bool
canSpentGold cid gp = do
    c <- characterByID cid
    return $ gp <= Chara.gold c

spentGold :: CharacterID -> Int -> GameState ()
spentGold cid gp = updateCharacterWith cid $ \c -> c { Chara.gold = Chara.gold c - gp }

equipOf :: Chara.Character -> (Item.Define -> Bool) -> GameState (Maybe Item.Define)
equipOf c isTarget = do
    items <- mapM itemByID $ itemID <$> Chara.equips c
    let eqs = filter isTarget items
    return $ if null eqs then Nothing else Just (head eqs)

allValidEquipAttrs :: Chara.Character -> GameState [Item.EquipBaseAttr]
allValidEquipAttrs c = do
    eqis  <- filter (/= Nothing) <$> mapM (equipOf c) Item.allEquipTypeTest
    return $ Item.equipBaseAttr . fromJust . Item.equipType . fromJust <$> eqis

applyItemHeal :: CharacterID -> GameState ()
applyItemHeal cid = do
    c <- characterByID cid
    when (hpOf c > 0) $ do
      let eqInfs   = Chara.equips c
          unEqInfs = removeOnce eqInfs (Chara.items c)
      eqDefs   <- mapM (itemByID . itemID) eqInfs
      unEqDefs <- mapM (itemByID . itemID) unEqInfs
      let healVal onlyUnEq def = sum [v | Item.Heal v reqEq <- Item.attributes def, not onlyUnEq || not reqEq]
          delta = sum (healVal False <$> eqDefs) + sum (healVal True <$> unEqDefs)
      when (delta /= 0) $ updateCharacterWith cid (\ch -> setHp (hpOf ch + delta) ch)
  where
    removeOnce []     ys = ys
    removeOnce (x:xs) ys = removeOnce xs (delete1 x ys)
    delete1 _ [] = []
    delete1 x (y:ys) | x == y    = ys
                     | otherwise = y : delete1 x ys


knowSpell :: CharacterID -> SpellID -> GameState Bool
knowSpell cid sid = Chara.knowSpell sid <$> characterByID cid 

knowSpell' :: Chara.Character -> Spell.Define -> GameState Bool
knowSpell' c def = asks (Chara.knowSpell' . spells) <*> pure def <*> pure c

canSpell :: CharacterID -> SpellID -> GameState Bool
canSpell cid sid = asks (Chara.canSpell . spells) <*> pure sid <*> characterByID cid

canSpell' :: Chara.Character -> Spell.Define -> GameState Bool
canSpell' c def = asks (Chara.canSpell' . spells) <*> pure def <*> pure c

costSpell' :: Chara.Character -> Spell.Define -> GameState Chara.Character
costSpell' c def = asks (Chara.costSpell' . spells) <*> pure def <*> pure c


selectItem :: (String -> Event)
           -> (ItemInf -> GameState Bool)
           -> (Chara.Character -> Chara.ItemPos -> GameMachine -> GameMachine)
           -> Chara.Character
           -> GameMachine
           -> GameMachine
selectItem = selectItem' "l"

selectItem' :: String
            -> (String -> Event)
            -> (ItemInf -> GameState Bool)
            -> (Chara.Character -> Chara.ItemPos -> GameMachine -> GameMachine)
            -> Chara.Character
            -> GameMachine
            -> GameMachine
selectItem' cancelKey msgForSelect isTarget next c cancel = GameAuto $ do
    is <- asks items
    l  <- language . worldOption <$> world
    let nameOf inf = (if identified inf then Item.name else Item.nameUndetermined) (is ! itemID inf)
        its = Chara.items c
    cs  <- filterM (isTarget . snd) (zip (toEnum <$> [0..]) its)
    let msg = (\(t, inf) -> Chara.itemPosToText t ++ ")" ++ switchL' l (nameOf inf)) <$> cs
        next' = selectItem' cancelKey msgForSelect isTarget next c cancel
        itemOpts = [ MenuOption (map toLower (Chara.itemPosToText t))
                                (switchL' l (nameOf inf))
                                True
                                (idx == 0)
                   | (idx, (t, inf)) <- zip [(0 :: Int) ..] cs
                   ]
        cancelLbl = switchL' l (if map toLower cancelKey == "n"
                                  then EnJp "Nothing" "装備しない"
                                  else EnJp "Leave"   "離れる")
        menuOpts = itemOpts ++ [MenuOption (map toLower cancelKey) cancelLbl True (null itemOpts)]
    txt1 <- switchL $ EnJp ("Select item(" ++ textItemCandidate c ++ ").\n^L)eave `[`E`S`C`]\n\n")
                           ("選択(" ++ textItemCandidate c ++ ")\n^L)離れる `[`E`S`C`]\n\n")
    return (withMenuOptions menuOpts (msgForSelect $ txt1 ++ unlines msg),
            \(Key s) -> if map toLower s == map toLower cancelKey || s == "\ESC" then cancel
                        else case Chara.itemPosByChar s of
                          Nothing -> next'
                          Just i  -> if i `elem` (fst <$> cs) then next c i next'
                                     else next'
           )

textItemCandidate :: Chara.Character -> String
textItemCandidate c = "^A~^" ++ (Chara.itemPosToText . toEnum) (length (Chara.items c) - 1)


lvup :: Chara.Character -> GameState (String, Chara.Character)
lvup c = do
    toText <- switchL $ EnJp toTextENG toTextJPN
    ps     <- switchL $ EnJp psENG psJPN
    changes <- forM ps $ \(v, mv, dp, t) -> do
      d <- deltaParam v mv (Chara.age c)
      return (toText t d, dp d)
    let p' = foldl1 mappend $ Chara.param c : (snd <$> changes)
        c' = c { Chara.lv = Chara.lv c + 1, Chara.param = p' }

    (sn', maxmp') <- learnSpellsAndMps c'
    let ss' = sort $ Chara.spells c' ++ sn'

    m   <- formulaMapS $ Left c'
    hp' <- evalWith m (Chara.hpFormula $ Chara.job c)
    let maxhp' = max (Chara.maxhp c + 1) hp'
        uphp   = maxhp' - Chara.maxhp c
    ln1 <- switchL $ EnJp "You made the next level!\n\n" "レベルが上がった !\n\n"
    ln2 <- switchL $ EnJp ("You gained " ++ show uphp ++ " Hit Points.") ("HPが " ++ show uphp ++ " 上がった。")
    lnS <- switchL $ EnJp "\nYou have learned a new spell." "\n新しい呪文を覚えた。"
    let txt = ln1 ++ ln2 ++ foldl1 (++) (fst <$> changes) ++ if null sn' then "" else lnS
    return (txt, c' { Chara.maxhp = Chara.maxhp c + uphp
                    , Chara.hp    = Chara.hp c + uphp 
                    , Chara.maxmp = maxmp'
                    , Chara.mp    = maxmp'
                    , Chara.spells = ss'
                    })
  where
    toTextENG p (-1) = "\nYou lost "   ++ p ++ "."
    toTextENG p   1  = "\nYou gained " ++ p ++ "."
    toTextENG _   _  = ""

    toTextJPN p (-1) = "\n" ++ p ++ " を失った。"
    toTextJPN p   1  = "\n" ++ p ++ " を得た。"
    toTextJPN _   _  = ""

    cp = Chara.param c
    mp = Chara.maxParam $ Chara.race c
    psENG = [ (strength cp, strength mp, \n -> emptyParam { strength = n }, "strength")
            , (iq       cp, iq       mp, \n -> emptyParam { iq       = n }, "I.Q."    )
            , (piety    cp, piety    mp, \n -> emptyParam { piety    = n }, "piety"   )
            , (vitality cp, vitality mp, \n -> emptyParam { vitality = n }, "vitality")
            , (agility  cp, agility  mp, \n -> emptyParam { agility  = n }, "agility" )
            , (luck     cp, luck     mp, \n -> emptyParam { luck     = n }, "luck"    )
            ]
    psJPN = [ (strength cp, strength mp, \n -> emptyParam { strength = n }, "力"      )
            , (iq       cp, iq       mp, \n -> emptyParam { iq       = n }, "知恵"    )
            , (piety    cp, piety    mp, \n -> emptyParam { piety    = n }, "信仰心"  )
            , (vitality cp, vitality mp, \n -> emptyParam { vitality = n }, "体力"    )
            , (agility  cp, agility  mp, \n -> emptyParam { agility  = n }, "素早さ"  )
            , (luck     cp, luck     mp, \n -> emptyParam { luck     = n }, "運の良さ")
            ]
    deltaParam v maxv age = do
        n1 <- randomIn [1..4]
        n2 <- randomIn [0..130]
        n3 <- randomIn [1..6]
        if      n1 == 1  then return 0
        else if age < n2 && v < maxv then return 1
        else if age < n2             then return 0
        else if v >= maxv && n3 == 1 then return 0
        else if v < 2                then return 0
        else                              return (-1)

learnSpellsAndMps :: Chara.Character -> GameState ([SpellID], ([Int], [Int]))
learnSpellsAndMps c' = do
    let j = Chara.job c'
    m <- formulaMapS $ Left c'

    let ss = Chara.spells c'
    sn' <- fmap concat $ forM (Chara.learningSpells j) $ \(f, spells) -> do
        let so = filter (`elem`    ss) spells
            sn = filter (`notElem` ss) spells
        n' <- evalWith m f
        randomsIn (min n' (length spells) - length so) sn
    let ss' = sort $ ss ++ sn'
    spls' <- catMaybes <$> mapM spellByID ss'

    maxmp1' <- forM [1..(length . fst) (Chara.maxmp c')] $ \mlv -> do
      let m' = insert "mlv" mlv m
          nm = length $ filter ((== mlv) . Spell.lv) . filter ((== Spell.M) . Spell.kind) $ spls'
          mfs = fst (Chara.mpFormula j)
      mp' <- if length mfs < mlv then return 0 else evalWith m' $ mfs !! (mlv - 1)
      return $ max nm (max mp' (fst (Chara.maxmp c') !! (mlv - 1)))
    maxmp2' <- forM [1..(length . snd) (Chara.maxmp c')] $ \mlv -> do
      let m' = insert "mlv" mlv m
          nm = length $ filter ((== mlv) . Spell.lv) . filter ((== Spell.P) . Spell.kind) $ spls'
          mfs = snd (Chara.mpFormula j)
      mp' <- if length mfs < mlv then return 0 else evalWith m' $ mfs !! (mlv - 1)
      return $ max nm (max mp' (snd (Chara.maxmp c') !! (mlv - 1)))

    return (sort sn', (maxmp1', maxmp2'))


sortPartyAuto :: GameState ()
sortPartyAuto = sortPartyAutoWith . party =<< world

sortPartyAutoWith :: [CharacterID] -> GameState ()
sortPartyAutoWith psOrg = do
    w   <- world
    ps' <- zip psOrg <$> mapM characterByID psOrg
    let p2s = filter (isCantFight . snd) ps'
        p1s = filter (`notElem` p2s) ps'
    put $ w { party = fst <$> (p1s ++ p2s) }

isSurvivor :: Chara.Character -> Bool
isSurvivor c = hpOf c > 0 && not (mustGotoTemple c)

survivingPartyMembers :: GameState [CharacterID]
survivingPartyMembers = do
    ps <- party <$> world
    filterM (fmap isSurvivor . characterByID) ps

isTotalAnnihilation :: GameState Bool
isTotalAnnihilation = do
    cids <- party <$> world
    pcs  <- mapM characterByID cids
    return $ all mustGotoTemple pcs

-- =================================================================================
-- for Enemies.
-- ---------------------------------------------------------------------------------

enemyDefineByID :: EnemyID -> GameState Enemy.Define
enemyDefineByID eid = asks ((!) . enemies) <*> pure eid

------------------------------------------------------------------------------------
-- for Enemy Instance

lastEnemies :: GameState [[Enemy.Instance]]
lastEnemies = do
    p <- place <$> world
    case p of InBattle _ ess -> return ess
              _              -> return []

currentEnemyByNo :: Int -- ^ target enemy noID.
                 -> GameState (Maybe Enemy.Instance)
currentEnemyByNo no = do
    p <- place <$> world
    (pos, ess) <- case p of InBattle pos ess -> return (pos, ess)
                            _                -> err "invalid currentEnemyByNo."
    return $ find (\ei -> Enemy.noID ei == no) (concat ess)

findEnemyLine :: Enemy.Instance -- ^ target enemy.
              -> GameState (Maybe Int)
findEnemyLine e = do
    p <- place <$> world
    (_, ess) <- case p of InBattle pos ess -> return (pos, ess)
                          _                -> err "invalid findEnemyLine."
    return $ search 1 e ess
  where
    search _ _ []       = Nothing
    search l e (es:ess) = if e `elem` es then Just l else search (l + 1) e ess


updateEnemy :: Enemy.Instance -- ^ target enemy.
            -> (Enemy.Instance -> Enemy.Instance) -> GameState ()
updateEnemy e f = do
    l' <- findEnemyLine e
    case l' of
      Nothing -> err $ "updateEnemy: target enemy not found in battle (noID=" ++ show (Enemy.noID e) ++ ")"
      Just l  -> do
        p <- place <$> world
        (pos, ess) <- case p of InBattle pos ess -> return (pos, ess)
                                _                -> err "invalid updateEnemy."
        movePlace $ InBattle pos (updateEnemyLine l e ess f)
  where
    updateEnemyLine :: Int
                    -> Enemy.Instance
                    -> [[Enemy.Instance]]
                    -> (Enemy.Instance -> Enemy.Instance) -> [[Enemy.Instance]]
    updateEnemyLine _ _ [] _ = []
    updateEnemyLine l e (es:ess) f
        | l == 1    = updateEnemyInstance es e f : ess
        | otherwise = es : updateEnemyLine (l - 1) e ess f

    updateEnemyInstance :: [Enemy.Instance]
                        -> Enemy.Instance
                        -> (Enemy.Instance -> Enemy.Instance) -> [Enemy.Instance]
    updateEnemyInstance (e1:es) e f
        | e1 == e   = f e : es
        | otherwise = e1 : updateEnemyInstance es e f
    updateEnemyInstance [] _ _ = []


-- =================================================================================
-- for make number commands.
-- ---------------------------------------------------------------------------------

cmdNums :: Int -> (Int -> GameMachine) -> [(Input, GameMachine)]
cmdNums n f = rmv <$> cmdNumsWhen n ((,True).f)
  where rmv (a,b,_) = (a,b)


cmdNumParties :: ((PartyPos, Chara.Character) -> GameMachine)
              -> GameState [(Input, GameMachine)]
cmdNumParties f = fmap rmv <$> cmdNumPartiesWhen ((,True).f)
  where rmv (a,b,_) = (a,b)


cmdNumPartiesID :: ((PartyPos, CharacterID) -> GameMachine)
                    -> GameState [(Input, GameMachine)]
cmdNumPartiesID f = fmap rmv <$> cmdNumPartiesIDWhen ((,True).f)
  where rmv (a,b,_) = (a,b)


cmdNumsWhen :: Int -> (Int -> (GameMachine, Bool)) -> [(Input, GameMachine, Bool)]
cmdNumsWhen n f = [(Key (show i), fst (f i), snd (f i)) | i <- [1..n]]


cmdNumPartiesWhen :: ((PartyPos, Chara.Character) -> (GameMachine, Bool))
                  -> GameState [(Input, GameMachine, Bool)]
cmdNumPartiesWhen f = do
    np <- length . party <$> world
    cs <- mapM characterByID . party =<< world
    let f' x = f (toPartyPos x, cs !! (x - 1))
    return [(Key (show i), fst (f' i), snd (f' i)) | i <- [1..np]]


cmdNumPartiesIDWhen :: ((PartyPos, CharacterID) -> (GameMachine, Bool))
                    -> GameState [(Input, GameMachine, Bool)]
cmdNumPartiesIDWhen f = do
    np  <- length . party <$> world
    ids <- party <$> world
    let f' x = f (toPartyPos x, ids !! (x - 1))
    return [(Key (show i), fst (f' i), snd (f' i)) | i <- [1..np]]

-- =================================================================================
-- Character or Enemy as Target.
-- ---------------------------------------------------------------------------------

type TargetSO = Either Chara.Character Enemy.Instance

acOf :: TargetSO -> GameState Int
acOf (Right e) = return $ Enemy.ac (Enemy.define e) + deltaAC (Enemy.modParam e)
acOf s@(Left c) = do
    eats <- allValidEquipAttrs c
    m    <- formulaMapSBase s
    acEq <- sum <$> mapM (evalWith m . Item.ac) eats

    acBase <- evalWith m (Chara.baseAC (Chara.job c))
    ps     <- partyParamDelta <$> world
    let pss = deltaAC . snd <$> ps
    let acC = sum $ (acBase : (deltaAC . snd <$> Chara.paramDelta c)) ++ pss
    return $ acC + acEq


paramOf :: TargetSO -> GameState Parameter
paramOf (Right ei) = return $ Enemy.param (Enemy.define ei) <> deltaParam (Enemy.modParam ei)
paramOf (Left c) = do
    ps <- partyParamDelta <$> world
    let pss = deltaParam . snd <$> ps
    let p = foldl1 (<>) $ (Chara.param c : (deltaParam . snd <$> Chara.paramDelta c)) ++ pss
    return p


vsEffectLabelsOf :: TargetSO -> GameState [(EffectLabel, Formula)]
vsEffectLabelsOf (Right e) = do
    pp <- partyParamDelta <$> world
    let pierce = any ((== "pierce_resist") . effectName . snd) pp
    if pierce then return []
              else return $ Enemy.vsEffectLabels (Enemy.define e)
vsEffectLabelsOf (Left c) = concatMap Item.vsEffectLabels <$> allValidEquipAttrs c


applyVsEffect :: [EffectLabel] -> [(EffectLabel, Formula)] -> TargetSO -> TargetSO -> Int -> GameState Int
applyVsEffect es [] s o v = return v
applyVsEffect es (ev:evs) s o v = do
    m  <- insert "value" v <$> formulaMapSO s o
    v' <- if fst ev `elem` es then evalWith m $ snd ev
                              else return v
    applyVsEffect es evs s o v'


toParamChange :: TargetSO -> TargetSO -> AdParam -> GameState ParamChange
toParamChange s o ad = do
    m <- formulaMapSO s o
    str <- evalWith m (adStrength ad)
    iq  <- evalWith m (adIq       ad)
    pie <- evalWith m (adPiety    ad)
    vit <- evalWith m (adVitality ad)
    agi <- evalWith m (adAgility  ad)
    luk <- evalWith m (adLuck     ad)
    ac  <- evalWith m (adAC       ad)
    return $ ParamChange {
        deltaParam = Parameter {
          strength = str 
        , iq       = iq  
        , piety    = pie 
        , vitality = vit 
        , agility  = agi 
        , luck     = luk 
        }
        , deltaAC = ac
        , effectName = adName ad
    }


resistStatusError :: Map String Int -> StatusError -> [(StatusError, Formula)] -> GameState Bool
resistStatusError m s [] = return False
resistStatusError m s ((t, p):ts)
    | s == t = do
        resist <- happens =<< evalWith m p
        if resist then return True else resistStatusError m s ts
    | otherwise = resistStatusError m s ts

-- =================================================================================
-- for Formula map.
-- ---------------------------------------------------------------------------------

addParamToMap :: String -> TargetSO -> Map String Int -> GameState (Map String Int)
addParamToMap prefix s m = do
    ac  <- acOf s
    str <- strength <$> paramOf s
    iq  <- iq       <$> paramOf s
    pie <- piety    <$> paramOf s
    vit <- vitality <$> paramOf s
    agi <- agility  <$> paramOf s
    luk <- luck     <$> paramOf s
    return $ insert (prefix ++ "ac" ) ac
           . insert (prefix ++ "str") str
           . insert (prefix ++ "iq" ) iq
           . insert (prefix ++ "pie") pie
           . insert (prefix ++ "vit") vit
           . insert (prefix ++ "agi") agi
           . insert (prefix ++ "luk") luk
           $ m

addParamToMapBase :: String -> TargetSO -> Map String Int -> GameState (Map String Int)
addParamToMapBase prefix so m = case so of
    Left  s -> do 
        cids <- party <$> world
        ps   <- mapM characterByID cids
        let idx = elemIndex s ps 
        return $ addParamBase' prefix s . addParamBaseC prefix s . insert (prefix ++ "pos") idx $ m
    Right s -> return $ addParamBase' prefix s m
  where
    addParamBase' :: Object o => String -> o -> Map String Int -> Map String Int
    addParamBase' prefix o = insert (prefix ++ "lv"   ) (lvOf    o)
                           . insert (prefix ++ "hp"   ) (hpOf    o)
                           . insert (prefix ++ "maxhp") (maxhpOf o)
    addParamBaseC :: String -> Chara.Character -> Map String Int -> Map String Int
    addParamBaseC prefix o = insert (prefix ++ "age"  ) (Chara.age   o)
                           . insert (prefix ++ "exp"  ) (Chara.exp   o)
                           . insert (prefix ++ "gold" ) (Chara.gold  o)
                           . insert (prefix ++ "marks") (Chara.marks o)
                           . insert (prefix ++ "rips" ) (Chara.rips  o)
    elemIndex :: Eq a => a -> [a] -> Int
    elemIndex = elemIndex' 0
    elemIndex' _ _ []     = -1
    elemIndex' i a (b:bs) = if a == b then i else elemIndex' (i + 1) a bs

addBaseToMap :: Map String Int -> GameState (Map String Int)
addBaseToMap m = do
  w   <- world
  let psIds = party w
      n     = length psIds
      fl    = case place w of
                InMaze p              -> z p + 1
                InBattle p _          -> z p + 1
                FindTreasureChest p _ -> z p + 1
                Camping p _           -> z p + 1
                _                     -> 1
  pcs <- mapM characterByID psIds
  ess <- concat <$> lastEnemies
  let alivePartyLv = sum [lvOf c | c <- pcs, hpOf c > 0 && not (mustGotoTemple c)]
      aliveEnemies = filter (\e -> Enemy.hp e > 0) ess
      aliveEnemyLv = sum [lvOf e | e <- aliveEnemies]
      demoralized  = if alivePartyLv > aliveEnemyLv then 1 else 0
  return $ foldl (\acc i -> Data.Map.insert ("evf." ++ show i) (getEventFlag i w) acc)
           ( insert "partySize"   n
           . insert "enemyCount"  (length aliveEnemies)
           . insert "floor"       fl
           . insert "partyLvSum"  alivePartyLv
           . insert "enemyLvSum"  aliveEnemyLv
           . insert "demoralized" demoralized
           $ m) [0..99]

formulaMapS  :: TargetSO -> GameState (Map String Int)
formulaMapS s    = formulaMapSBase s >>= addParamToMap "" s
formulaMapSO :: TargetSO -> TargetSO -> GameState (Map String Int)
formulaMapSO s o = formulaMapSOBase s o >>= addParamToMap "" s >>= addParamToMap "o." o

formulaMapSBase  :: TargetSO -> GameState (Map String Int)
formulaMapSBase s    = addParamToMapBase "" s empty
formulaMapSOBase :: TargetSO -> TargetSO -> GameState (Map String Int)
formulaMapSOBase s o = addParamToMapBase "o." o =<< addParamToMapBase "" s empty

formulaMapC :: Chara.Character -> GameState (Map String Int)
formulaMapC o = formulaMapS (Left o)

formulaMapP :: GameState (Map String Int)
formulaMapP = addBaseToMap empty


-- =================================================================================
-- General GameMachine
-- ---------------------------------------------------------------------------------

totalAnnihilation :: Bool -> StatusError -> GameMachine
totalAnnihilation returnCastle se = GameAuto $ do
    p <- currentPosition
    txt1 <- switchL $ EnJp "The party was wiped out." "パーティは全滅しました"
    movePlace TotalAnnihilation
    ps <- party <$> world
    forM_ ps $ flip updateCharacterWith (addStatusError se)
    run $ events [withBGM AllDead $ message txt1]
          (if returnCastle then returnCastleSilent else suspendMazing p)

suspendMazing :: Position -> GameMachine
suspendMazing p = GameAuto $ do
    modify $ \w -> w { inMazeMember = inMazeMember w ++ ((,p) <$> party w), party = [] }
    toCastle <- home
    returnToCastle >> run toCastle

returnCastleSilent :: GameMachine
returnCastleSilent = GameAuto $ do
    modify $ \w -> w { inTavernMember = sort (inTavernMember w ++ party w), party = [] }
    toCastle <- home
    returnToCastle >> run toCastle

-- =================================================================================
-- Change World.
-- ---------------------------------------------------------------------------------

-- | state machine when return to castle.
returnToCastle :: GameState ()
returnToCastle = do
    resetRoomBattle
    setLightValue True  0
    setLightValue False 0

    resetEffectInOnlyBattle

    autoHeal <- (== CureWhenReturnCastle) <$> (hpHealType . worldOption <$> world)

    ps <- party <$> world
    forM_ ps $ \p -> do
      c <- characterByID p
      updateCharacter p c { Chara.paramDelta = [] }
      updateCharacterWith p whenReturnCastle
      when autoHeal $ updateCharacterWith p Chara.healMp
      when (autoHeal && Chara.hp c /= 0) $ updateCharacterWith p (Chara.healHp $ Chara.maxhp c)

    -- remove dead/stoned/staned characters etc.
    rcis <- flip filterM ps $ fmap mustGotoTemple . characterByID

    modify $ \w -> w {
        partyParamDelta = []
      , party           = filter (not . (`elem` rcis)) $ party w
      , inTavernMember  = sort $ inTavernMember w ++ rcis
      }


-- | remove effects that is valid in battle only.
resetEffectInOnlyBattle :: GameState ()
resetEffectInOnlyBattle = do
    ps <- party <$> world
    mapM_ (`updateCharacterWith` (\ca -> ca { Chara.paramDelta = filter ((/= OnlyInBattle) . fst) (Chara.paramDelta ca) })) ps
    w <- world
    modify $ \w -> w { partyParamDelta = filter ((/= OnlyInBattle) . fst) (partyParamDelta w) }



resetRoomBattle :: GameState ()
resetRoomBattle = modify $ \w -> w { roomBattled = [] }

setLightValue :: Bool -> Int -> GameState ()
setLightValue super n = modify $ \w -> if super then w { partyLight' = n }
                                                else w { partyLight = n }

setLightValueWith :: Bool -> (Int -> Int) -> GameState ()
setLightValueWith super f = do
    n <- gets (f . if super then partyLight' else partyLight)
    when (n >= 0) $ setLightValue super n

-- =================================================================================
-- Compendium recording helpers.
-- ---------------------------------------------------------------------------------

recordItemObtained :: ItemID -> Bool -> GameState ()
recordItemObtained iid isId = modify $ \w ->
    let upd Nothing           = Just (isId, 1)
        upd (Just (oldId, c)) = Just (oldId || isId, c + 1)
    in w { itemCompendium = alter upd iid (itemCompendium w) }

recordItemIdentified :: ItemID -> GameState ()
recordItemIdentified iid = modify $ \w ->
    let upd Nothing       = Just (True, 1)
        upd (Just (_, c)) = Just (True, max 1 c)
    in w { itemCompendium = alter upd iid (itemCompendium w) }

syncInventoryToItemCompendium :: GameState ()
syncInventoryToItemCompendium = modify $ \w ->
    let allInfs = concatMap Chara.items (elems (allCharacters w))
        step acc (ItemInf iid isId) =
          let upd Nothing           = Just (isId, 1)
              upd (Just (oldId, c)) = Just (oldId || isId, max 1 c)
          in alter upd iid acc
    in w { itemCompendium = foldl step (itemCompendium w) allInfs }

recordEnemyEncounter :: EnemyID -> Bool -> GameState ()
recordEnemyEncounter eid isDet = modify $ \w ->
    let upd Nothing                  = Just (isDet, 1, 0)
        upd (Just (oldDet, enc, df)) = Just (oldDet || isDet, enc + 1, df)
    in w { enemyCompendium = alter upd eid (enemyCompendium w) }

recordEnemyDetermined :: EnemyID -> GameState ()
recordEnemyDetermined eid = modify $ \w ->
    let upd Nothing             = Just (True, 1, 0)
        upd (Just (_, enc, df)) = Just (True, max 1 enc, df)
    in w { enemyCompendium = alter upd eid (enemyCompendium w) }

recordEnemyDefeated :: EnemyID -> GameState ()
recordEnemyDefeated eid = modify $ \w ->
    let upd Nothing             = Just (True, 1, 1)
        upd (Just (_, enc, df)) = Just (True, max 1 enc, df + 1)
    in w { enemyCompendium = alter upd eid (enemyCompendium w) }


-- =================================================================================
-- Other.
-- ---------------------------------------------------------------------------------

currentPosition :: GameState Position
currentPosition = do
    plc <- place <$> world
    case plc of InMaze p              -> return p
                InBattle p _          -> return p
                FindTreasureChest p _ -> return p
                Camping p _           -> return p
                _                     -> err "failed on currentPosition."
--              _                     -> return (Position N 0 0 0)

-- | Whether the current World/Scenario resolves to CursorMenu input mode.
isCursorMenuMode :: GameState Bool
isCursorMenuMode = do
    caps <- asks (scenarioCapabilities . scenarioOption)
    pref <- preferredInput . worldOption <$> world
    return $ resolveInputMode caps [DirectKey, CursorMenu] pref == CursorMenu

-- | One selectable row in a paginated cursor/key menu.
data PaginatedChoice = PaginatedChoice
  { pcLabel   :: !String
  , pcEnabled :: !Bool
  , pcAction  :: !GameMachine
  }

-- | Hidden alphabetic transitions that jump immediately into direct text input
--   with the typed letter as initial prefix. Because they are not rendered as
--   "^A)" tokens in the display text, they do not clutter cursor menu options.
alphaDirectKeys :: (String -> GameMachine) -> [(Input, GameMachine, Bool)]
alphaDirectKeys directInput = [ (Key [ch], directInput [ch], True) | ch <- ['a'..'z'] ]

-- | Reusable paginated menu (1..8 items per page, 9/0 page flip when multi-page,
--   '/' for blank direct input, 'a'..'z' for prefilled direct input, '-' / ESC to cancel).
selectPaginatedMenu
  :: Int                                           -- ^ items per page (clamped to 1..8)
  -> Bool                                          -- ^ compact nav layout (for narrow 24-col cmdBox)
  -> (Int -> Int -> String -> String -> Event)     -- ^ page1Based -> totalPages -> itemsBlock -> navBlock -> Event
  -> [PaginatedChoice]                             -- ^ all choices (supports arbitrary length / multi-page)
  -> (String -> GameMachine)                       -- ^ direct input handler receiving "" or [ch]
  -> GameMachine                                   -- ^ cancel / leave machine
  -> GameMachine
selectPaginatedMenu perPageRaw compact renderPage choices directInput cancel = go 0
  where
    perPage    = max 1 (min 8 perPageRaw)
    totalPages = max 1 ((length choices + perPage - 1) `div` perPage)
    go pageIdx = GameAuto $ do
      let p          = max 0 (min (totalPages - 1) pageIdx)
          pageItems  = take perPage (drop (p * perPage) choices)
          hasPrev    = totalPages > 1 && p > 0
          hasNext    = totalPages > 1 && p < totalPages - 1
      emptyTxt <- switchL (EnJp "(None)" "(なし)")
      navTxt   <- if compact
        then switchL $ EnJp
               ( (if totalPages > 1 then "^9)Prev ^0)Next\n" else "")
                 ++ "^/)Type Name\n^-)Leave `[`E`S`C`]" )
               ( (if totalPages > 1 then "^9)前へ ^0)次へ\n" else "")
                 ++ "^/)直接入力\n^-)戻る `[`E`S`C`]" )
        else switchL $ EnJp
               ( (if totalPages > 1 then "^9)Prev  ^0)Next  " else "")
                 ++ "^/)Type Name  ^-)Leave `[`E`S`C`]" )
               ( (if totalPages > 1 then "^9)前へ  ^0)次へ  " else "")
                 ++ "^/)直接入力  ^-)戻る `[`E`S`C`]" )
      let itemsBlock = if null pageItems
            then emptyTxt
            else unlines [ "^" ++ show idx ++ ")" ++ pcLabel item
                         | (idx, item) <- zip ([1..] :: [Int]) pageItems
                         ]
          ev = renderPage (p + 1) totalPages (dropTrailingNL itemsBlock) navTxt
          itemCmds = [ (Key (show idx), pcAction item, pcEnabled item)
                     | (idx, item) <- zip ([1..] :: [Int]) pageItems
                     ]
          pageCmds = [ (Key "9", go (p - 1), hasPrev)
                     , (Key "0", go (p + 1), hasNext)
                     ]
          cmds = [ (Key "\ESC", cancel, True)
                 , (Key "-", cancel, True)
                 , (Key "/", directInput "", True)
                 ] ++ itemCmds ++ pageCmds ++ alphaDirectKeys directInput
      run $ selectWhen ev cmds
    dropTrailingNL s = case reverse s of
      ('\n':rs) -> reverse rs
      _         -> s

-- | Build a localized direct-input prompt, noting an initial typed prefix if present.
directInputPrompt :: String -> LanguageSet String -> LanguageSet String -> GameState String
directInputPrompt prefix basePrompt baseLabel =
  if null prefix
    then switchL basePrompt
    else do
      lbl <- switchL baseLabel
      switchL $ EnJp
        (lbl ++ " (Starts with '" ++ prefix ++ "', or type full name / Empty to cancel.)")
        (lbl ++ " (先頭 '" ++ prefix ++ "' に続けて入力、または全文入力 / 空欄でキャンセル)")

-- | Resolve a spell name entered directly, trying the raw string first and
--   falling back to @prefix ++ raw@ when triggered via alphabetic jump.
resolveSpellByNameWithPrefix :: String -> String -> GameState (Maybe Spell.Define)
resolveSpellByNameWithPrefix prefix raw = do
  mExact <- spellByName raw
  case mExact of
    Just d  -> return (Just d)
    Nothing -> if null prefix
                 then return Nothing
                 else spellByName (prefix ++ raw)

