module Engine.Compendium
  ( itemCompendiumView
  , enemyCompendiumView
  ) where

import PreludeL
import Control.Monad.Reader (asks)
import Data.Char (toLower)
import Data.List (intercalate, nub, sortOn)
import Data.Maybe (catMaybes)
import Text.Read (readMaybe)
import qualified Data.Map as Map

import Engine.GameAuto
import Engine.Utils
import Data.World
import Data.Primitive
import Data.Formula
import qualified Data.Items as Item
import qualified Data.Enemies as Enemy
import qualified Data.Spells as Spell

len :: String -> Int
len = strWidth

-- ============================================================================
-- Common display helpers (safe for 75x40 CUI msgBox inner width ~57 cols)
-- ============================================================================

pageSize :: Int
pageSize = 10

rowKeys :: [String]
rowKeys = ["A", "B", "C", "D", "E", "F", "G", "H", "I", "J"]

padId :: Int -> String
padId n
  | n < 10    = "#00" ++ show n
  | n < 100   = "#0"  ++ show n
  | otherwise = "#"   ++ show n

padRightW :: Int -> String -> String
padRightW w s =
  let cut = takeByWidth w s
      pad = max 0 (w - len cut)
  in cut ++ replicate pad ' '

padLeftW :: Int -> String -> String
padLeftW w s =
  let pad = max 0 (w - len s)
  in replicate pad ' ' ++ s

takeByWidth :: Int -> String -> String
takeByWidth _ [] = []
takeByWidth w (c:cs)
  | w <= 0        = []
  | len [c] > w   = []
  | otherwise     = c : takeByWidth (w - len [c]) cs

wrapByWidth :: Int -> String -> [String]
wrapByWidth w txt = concatMap (wrapLine w) (lines txt)
  where
    wrapLine _ [] = [""]
    wrapLine lim s
      | len s <= lim = [s]
      | otherwise    =
          let chunk = takeByWidth lim s
              rest  = drop (length chunk) s
          in if null chunk then [take 1 s]
             else chunk : wrapLine lim rest

pctOf :: Int -> Int -> Int
pctOf _ 0 = 0
pctOf a b = (a * 100) `div` b

-- ============================================================================
-- Item Compendium
-- ============================================================================

data ItemFilter = AllItems | WeaponItems | ArmorItems | MiscItems
  deriving (Eq, Show)

nextItemFilter :: ItemFilter -> ItemFilter
nextItemFilter AllItems    = WeaponItems
nextItemFilter WeaponItems = ArmorItems
nextItemFilter ArmorItems  = MiscItems
nextItemFilter MiscItems   = AllItems

itemFilterLabel :: Bool -> ItemFilter -> String
itemFilterLabel isEn f = case f of
  AllItems    -> if isEn then "All"    else "全て"
  WeaponItems -> if isEn then "Weapon" else "武器"
  ArmorItems  -> if isEn then "Armor"  else "防具"
  MiscItems   -> if isEn then "Misc"   else "道具"

matchesItemFilter :: ItemFilter -> Item.Define -> Bool
matchesItemFilter AllItems    _   = True
matchesItemFilter WeaponItems def = Item.isWeapon def
matchesItemFilter ArmorItems  def = Item.isShield def || Item.isHelmet def || Item.isArmour def
                                 || Item.isGauntlet def || Item.isAccessory def
matchesItemFilter MiscItems   def = not (matchesItemFilter WeaponItems def || matchesItemFilter ArmorItems def)

itemCompendiumView :: GameMachine -> GameMachine
itemCompendiumView back = with [syncInventoryToItemCompendium] $ itemListPage back AllItems 0

itemListPage :: GameMachine -> ItemFilter -> Int -> GameMachine
itemListPage back flt page = GameAuto $ do
    w      <- world
    itemDB <- asks Engine.GameAuto.items
    let isEn     = language (worldOption w) == ENG
        l        = language (worldOption w)
        ic       = itemCompendium w
        allItems = sortOn fst (Map.toList itemDB)
        totalCnt = length allItems
        idCnt    = length [ () | (iid, _) <- allItems
                               , Just (True, _) <- [Map.lookup iid ic] ]
        filtered = filter (matchesItemFilter flt . snd) allItems
        mxPage   = max 0 ((length filtered - 1) `div` pageSize)
    if      page < 0      then run $ itemListPage back flt mxPage
    else if page > mxPage then run $ itemListPage back flt 0
    else do
      let slice = take pageSize (drop (page * pageSize) filtered)
          hdr   = if isEn
                  then "=== ITEM COMPENDIUM  " ++ show idCnt ++ "/" ++ show totalCnt
                       ++ " (" ++ show (pctOf idCnt totalCnt) ++ "%) ==="
                  else "=== アイテム図鑑  " ++ show idCnt ++ "/" ++ show totalCnt
                       ++ " (" ++ show (pctOf idCnt totalCnt) ++ "%) ==="
          renderRow (k, (iid, def)) =
            case Map.lookup iid ic of
              Nothing ->
                "   " ++ padId (itemId iid) ++ " ???"
              Just (False, cnt) ->
                let nm  = switchL' l (Item.nameUndetermined def)
                    tag = if isEn then "[Unid]" else "[未鑑定]"
                in "^" ++ k ++ ") " ++ padId (itemId iid) ++ " " ++ padRightW 34 nm ++ " " ++ padLeftW 8 tag
              Just (True, cnt) ->
                let nm  = switchL' l (Item.name def)
                    tag = "x" ++ show cnt
                in "^" ++ k ++ ") " ++ padId (itemId iid) ++ " " ++ padRightW 36 nm ++ " " ++ padLeftW 6 tag
          body = if null slice
                 then [if isEn then "  (No items in this category)" else "  (該当するアイテムはありません)"]
                 else map renderRow (zip rowKeys slice)
          sep  = "====================(" ++ show (page + 1) ++ "/" ++ show (mxPage + 1) ++ ")===================="
          ctrl = if isEn
                 then "^A-^J)Detail ^N)ext ^P)rev ^F)ilter:" ++ itemFilterLabel True flt ++ " ^L)Back`[`E`S`C`]"
                 else "^A-^J)詳細 ^N)次頁 ^P)前頁 ^F)絞込:" ++ itemFilterLabel False flt ++ " ^L)戻る`[`E`S`C`]"
          msg  = unlines ([hdr, ""] ++ body ++ ["", sep, ctrl])
          cmds = [ (Key (map toLower k), itemDetail back flt page filtered (page * pageSize + idx))
                 | (idx, (k, (iid, _))) <- zip [0..] (zip rowKeys slice)
                 , Map.member iid ic
                 ]
      run $ selectEsc (message msg) $
        [ (Key "l", back)
        , (Key "n", itemListPage back flt (page + 1))
        , (Key "p", itemListPage back flt (page - 1))
        , (Key "f", itemListPage back (nextItemFilter flt) 0)
        ] ++ cmds

itemDetail :: GameMachine -> ItemFilter -> Int -> [(ItemID, Item.Define)] -> Int -> GameMachine
itemDetail back flt page filtered idx = GameAuto $ do
    w       <- world
    spellDB <- asks Engine.GameAuto.spells
    let isEn = language (worldOption w) == ENG
        l    = language (worldOption w)
        ic   = itemCompendium w
        (iid, def) = filtered !! idx
        rec        = Map.lookup iid ic
        discIndices = [ i | (i, (k, _)) <- zip [0..] filtered, Map.member k ic ]
        nextIdx     = findNeighbor idx True  discIndices
        prevIdx     = findNeighbor idx False discIndices
        (_, picInf) = Item.itemInformation def
        hasPic      = picInf /= Null && maybe False fst rec
    let detailLines = case rec of
          Nothing -> [if isEn then "Undiscovered." else "未発見。"]
          Just (False, cnt) ->
            let unm = switchL' l (Item.nameUndetermined def)
            in if isEn
               then [ padId (itemId iid) ++ " " ++ unm ++ "  [Unidentified]"
                    , "Obtained: " ++ show cnt
                    , ""
                    , "Identify this item to reveal its details."
                    ]
               else [ padId (itemId iid) ++ " " ++ unm ++ "  [未鑑定]"
                    , "累計入手数: " ++ show cnt
                    , ""
                    , "鑑定すると詳細な性能が開示されます。"
                    ]
          Just (True, cnt) -> buildItemDetailLines isEn l spellDB iid def cnt
        ctrl = (if hasPic then (if isEn then "^V)Art  " else "^V)図版  ") else "")
            ++ (if isEn then "^N)Next  ^P)Prev  ^L)List `[`E`S`C`]"
                        else "^N)次へ  ^P)前へ  ^L)一覧 `[`E`S`C`]")
        msg  = unlines (detailLines ++ ["", ctrl])
        navCmds = [ (Key "l", itemListPage back flt (idx `div` pageSize)) ]
               ++ [ (Key "n", itemDetail back flt (n `div` pageSize) filtered n) | Just n <- [nextIdx] ]
               ++ [ (Key "p", itemDetail back flt (p `div` pageSize) filtered p) | Just p <- [prevIdx] ]
               ++ [ (Key "v", itemArtView back flt page filtered idx (switchL' l (Item.name def)) picInf) | hasPic ]
    run $ selectEsc (message msg) navCmds

itemArtView :: GameMachine -> ItemFilter -> Int -> [(ItemID, Item.Define)] -> Int -> String -> PictureInf -> GameMachine
itemArtView back flt page filtered idx title picInf = GameAuto $ do
    isEn <- switchL (EnJp True False)
    let hdr = title ++ "    " ++ (if isEn then "^L)Back `[`E`S`C`]" else "^L)戻る `[`E`S`C`]")
    run $ selectEsc (withHideScene $ messagePic hdr (Just picInf))
      [ (Key "l", itemDetail back flt page filtered idx)
      , (Key "v", itemDetail back flt page filtered idx)
      ]

buildItemDetailLines :: Bool -> Language -> Spell.DB -> ItemID -> Item.Define -> Int -> [String]
buildItemDetailLines isEn l spellDB iid def cnt =
  let nm     = switchL' l (Item.name def)
      cat    = itemCategoryLabel isEn def
      price  = Item.valueInShop def
      sellP  = price `div` 2
      jobs   = formatUserType isEn (Item.enableToEquip def)
      line1  = padId (itemId iid) ++ " " ++ nm ++ "  [" ++ cat ++ "]"
      line2  = if isEn
               then "Price: " ++ show price ++ " G.P. (Sell: " ++ show sellP ++ ")  Got: " ++ show cnt
               else "価格: " ++ show price ++ " G.P. (売却: " ++ show sellP ++ ")  入手: " ++ show cnt
      line3  = if isEn then "Equip: " ++ jobs else "装備可能: " ++ jobs
      eqLines = case Item.equipType def of
        Nothing -> []
        Just eo ->
          let ba  = Item.equipBaseAttr eo
              acS = show (Item.ac ba)
              stS = show (Item.st ba)
              atS = show (Item.at ba)
              statParts = catMaybes
                [ if acS /= "0" then Just ((if isEn then "AC:" else "AC:") ++ acS) else Nothing
                , if stS /= "0" then Just ((if isEn then "Hit:" else "命中:") ++ stS) else Nothing
                , if atS /= "0" then Just ((if isEn then "Atk:" else "回数:") ++ atS) else Nothing
                ]
              wepLines = case eo of
                Item.Weapon _ wa ->
                  let rng = weaponRangeLabel isEn (Item.targetRange wa)
                      dmgLine = (if isEn then "Dmg: " else "ダメージ: ") ++ cleanFormula (show (Item.damage wa))
                             ++ "  (" ++ rng ++ ")"
                      dbls = map (enemyLabelText isEn) (Item.doubleLabels wa)
                      adds = map (\(_, se, _) -> statusLabel isEn se) (Item.addStatusErrors wa)
                  in [dmgLine]
                  ++ [ (if isEn then "2x vs: " else "倍打: ") ++ intercalate ", " (nub dbls) | not (null dbls) ]
                  ++ [ (if isEn then "Inflict: " else "追加効果: ") ++ intercalate ", " (nub adds) | not (null adds) ]
                _ -> []
              rLabels = map (enemyLabelText isEn) (Item.resistLabels ba)
              rElems  = map (effectLabelText isEn . fst) (Item.vsEffectLabels ba)
              rErrs   = map (statusLabel isEn . fst) (Item.resistError ba)
              resAll  = nub (rLabels ++ rElems ++ rErrs)
          in [ (if isEn then "Stats: " else "性能: ") ++ intercalate "  " statParts | not (null statParts) ]
          ++ wepLines
          ++ [ (if isEn then "Resist: " else "耐性: ") ++ intercalate ", " resAll | not (null resAll) ]
      attrParts = catMaybes $ map (formatItemAttr isEn) (Item.attributes def)
      attrLine  = [ (if isEn then "Attr: " else "特性: ") ++ intercalate ", " attrParts | not (null attrParts) ]
      useLine   = case Item.usingEffect def of
        Nothing       -> []
        Just (ef, _)  -> [(if isEn then "Use: " else "使用効果: ") ++ formatItemEffect isEn spellDB ef]
      spLine    = case Item.spEffect def of
        Nothing       -> []
        Just (ef, _)  -> [(if isEn then "SP: " else "SP解放: ") ++ formatItemEffect isEn spellDB ef]
      infoTxt   = switchL' l (fst (Item.itemInformation def))
      infoLines = if null infoTxt then []
                  else "" : take 4 (wrapByWidth 54 infoTxt)
  in [line1, line2, line3] ++ eqLines ++ attrLine ++ useLine ++ spLine ++ infoLines

itemCategoryLabel :: Bool -> Item.Define -> String
itemCategoryLabel isEn def = case Item.equipType def of
  Just (Item.Weapon _ _)  -> if isEn then "Weapon"    else "武器"
  Just (Item.Shield _)    -> if isEn then "Shield"    else "盾"
  Just (Item.Helmet _)    -> if isEn then "Helmet"    else "兜"
  Just (Item.Armour _)    -> if isEn then "Armour"    else "鎧"
  Just (Item.Gauntlet _)  -> if isEn then "Gauntlet"  else "小手"
  Just (Item.Accessory _) -> if isEn then "Accessory" else "装飾品"
  Nothing                 -> if isEn then "Item"      else "道具"

weaponRangeLabel :: Bool -> Item.WeaponRange -> String
weaponRangeLabel isEn Item.ToSingle = if isEn then "Single" else "単体"
weaponRangeLabel isEn Item.ToGroup  = if isEn then "Group"  else "グループ"
weaponRangeLabel isEn Item.ToAll    = if isEn then "All"    else "全体"

formatUserType :: Bool -> Item.UserType -> String
formatUserType isEn Item.All        = if isEn then "ALL" else "全職業"
formatUserType _    (Item.Only [])  = "-"
formatUserType _    (Item.Only js)  = unwords (map jobAbbr js)
  where
    jobAbbr "Fighter" = "F"
    jobAbbr "Mage"    = "M"
    jobAbbr "Priest"  = "P"
    jobAbbr "Thief"   = "T"
    jobAbbr "Bishop"  = "B"
    jobAbbr "Samurai" = "S"
    jobAbbr "Lord"    = "L"
    jobAbbr "Ninja"   = "N"
    jobAbbr other     = take 1 other

formatItemAttr :: Bool -> Item.Attribute -> Maybe String
formatItemAttr isEn Item.CantDrop = Just (if isEn then "No Drop" else "破棄不可")
formatItemAttr isEn Item.Cursed   = Just (if isEn then "Cursed"  else "呪い")
formatItemAttr isEn (Item.Heal n _)
  | n > 0     = Just ((if isEn then "Regen +" else "自動回復 +") ++ show n)
  | n < 0     = Just ((if isEn then "HP Drain " else "HP減少 ") ++ show n)
  | otherwise = Nothing

formatItemEffect :: Bool -> Spell.DB -> Item.Effect -> String
formatItemEffect isEn spellDB (Item.EqSpell sid) =
  case Map.lookup sid spellDB of
    Just sdef -> Spell.name sdef
    Nothing   -> if isEn then "Spell" else "呪文"
formatItemEffect isEn _ (Item.Happens _) =
  if isEn then "Special effect" else "特殊効果"

-- ============================================================================
-- Enemy Compendium (Bestiary)
-- ============================================================================

data EnemyFilter = AllEnemies | DiscoveredEnemies
  deriving (Eq, Show)

nextEnemyFilter :: EnemyFilter -> EnemyFilter
nextEnemyFilter AllEnemies        = DiscoveredEnemies
nextEnemyFilter DiscoveredEnemies = AllEnemies

enemyFilterLabel :: Bool -> EnemyFilter -> String
enemyFilterLabel isEn AllEnemies        = if isEn then "All"        else "全て"
enemyFilterLabel isEn DiscoveredEnemies = if isEn then "Discovered" else "発見済"

enemyCompendiumView :: GameMachine -> GameMachine
enemyCompendiumView back = with [syncInventoryToItemCompendium] $ enemyListPage back AllEnemies 0

enemyListPage :: GameMachine -> EnemyFilter -> Int -> GameMachine
enemyListPage back flt page = GameAuto $ do
    w       <- world
    enemyDB <- asks enemies
    let isEn       = language (worldOption w) == ENG
        l          = language (worldOption w)
        ec         = enemyCompendium w
        allEnemies = sortOn fst (Map.toList enemyDB)
        totalCnt   = length allEnemies
        detCnt     = length [ () | (eid, _) <- allEnemies
                                 , Just (True, _, _) <- [Map.lookup eid ec] ]
        filtered   = case flt of
                       AllEnemies        -> allEnemies
                       DiscoveredEnemies -> filter (\(eid, _) -> Map.member eid ec) allEnemies
        mxPage     = max 0 ((length filtered - 1) `div` pageSize)
    if      page < 0      then run $ enemyListPage back flt mxPage
    else if page > mxPage then run $ enemyListPage back flt 0
    else do
      let slice = take pageSize (drop (page * pageSize) filtered)
          hdr   = if isEn
                  then "=== BESTIARY  " ++ show detCnt ++ "/" ++ show totalCnt
                       ++ " (" ++ show (pctOf detCnt totalCnt) ++ "%) ==="
                  else "=== エネミー図鑑  " ++ show detCnt ++ "/" ++ show totalCnt
                       ++ " (" ++ show (pctOf detCnt totalCnt) ++ "%) ==="
          renderRow (k, (eid, def)) =
            case Map.lookup eid ec of
              Nothing ->
                "   " ++ padId (enemyID eid) ++ " ???"
              Just (False, _, _) ->
                let nm  = switchL' l (Enemy.nameUndetermined def)
                    tag = if isEn then "[Undet]" else "[未確定]"
                in "^" ++ k ++ ") " ++ padId (enemyID eid) ++ " " ++ padRightW 33 nm ++ " " ++ padLeftW 9 tag
              Just (True, _, defCnt) ->
                let mark = if defCnt > 0 then "*" else " "
                    nm   = mark ++ switchL' l (Enemy.name def)
                    tag  = (if isEn then "K:" else "討伐:") ++ padLeftW 4 (show defCnt)
                in "^" ++ k ++ ") " ++ padId (enemyID eid) ++ " " ++ padRightW 33 nm ++ " " ++ padLeftW 9 tag
          body = if null slice
                 then [if isEn then "  (No enemies encountered yet)" else "  (まだ遭遇した敵はいません)"]
                 else map renderRow (zip rowKeys slice)
          sep  = "====================(" ++ show (page + 1) ++ "/" ++ show (mxPage + 1) ++ ")===================="
          ctrl = if isEn
                 then "^A-^J)Detail ^N)ext ^P)rev ^F)ilter:" ++ enemyFilterLabel True flt ++ " ^L)Back`[`E`S`C`]"
                 else "^A-^J)詳細 ^N)次頁 ^P)前頁 ^F)絞込:" ++ enemyFilterLabel False flt ++ " ^L)戻る`[`E`S`C`]"
          msg  = unlines ([hdr, ""] ++ body ++ ["", sep, ctrl])
          cmds = [ (Key (map toLower k), enemyDetail back flt page filtered (page * pageSize + idx))
                 | (idx, (k, (eid, _))) <- zip [0..] (zip rowKeys slice)
                 , Map.member eid ec
                 ]
      run $ selectEsc (message msg) $
        [ (Key "l", back)
        , (Key "n", enemyListPage back flt (page + 1))
        , (Key "p", enemyListPage back flt (page - 1))
        , (Key "f", enemyListPage back (nextEnemyFilter flt) 0)
        ] ++ cmds

enemyDetail :: GameMachine -> EnemyFilter -> Int -> [(EnemyID, Enemy.Define)] -> Int -> GameMachine
enemyDetail back flt page filtered idx = GameAuto $ do
    w       <- world
    spellDB <- asks Engine.GameAuto.spells
    itemDB  <- asks Engine.GameAuto.items
    let isEn        = language (worldOption w) == ENG
        l           = language (worldOption w)
        ec          = enemyCompendium w
        ic          = itemCompendium w
        (eid, def)  = filtered !! idx
        rec         = Map.lookup eid ec
        discIndices = [ i | (i, (k, _)) <- zip [0..] filtered, Map.member k ec ]
        nextIdx     = findNeighbor idx True  discIndices
        prevIdx     = findNeighbor idx False discIndices
        isDet       = maybe False (\(d, _, _) -> d) rec
        detailLines = case rec of
          Nothing -> [if isEn then "Not encountered." else "未遭遇。"]
          Just (False, encCnt, _) ->
            let unm = switchL' l (Enemy.nameUndetermined def)
            in if isEn
               then [ padId (enemyID eid) ++ " " ++ unm ++ "  [Undetermined]"
                    , "Encountered: " ++ show encCnt ++ "   Defeated: 0"
                    , ""
                    , "Identify this monster in battle to reveal stats."
                    ]
               else [ padId (enemyID eid) ++ " " ++ unm ++ "  [未確定]"
                    , "遭遇数: " ++ show encCnt ++ "   討伐数: 0"
                    , ""
                    , "戦闘で正体が確定すると基本性能が開示されます。"
                    ]
          Just (True, encCnt, 0) ->
            let nm    = switchL' l (Enemy.name def)
                races = intercalate ", " (map (enemyLabelText isEn) (Enemy.attrLabels def))
            in [ padId (enemyID eid) ++ " " ++ nm
               , "Lv: " ++ show (Enemy.lv def)
                 ++ "   HP: " ++ cleanFormula (show (Enemy.hpFormula def))
                 ++ "   AC: " ++ show (Enemy.ac def)
                 ++ "   EXP: " ++ show (Enemy.exp def)
               , (if isEn then "Type: " else "種族: ") ++ (if null races then "-" else races)
                 ++ (if isEn then "   Enc: " else "   遭遇: ") ++ show encCnt
                 ++ (if isEn then "   Defeated: 0" else "   討伐: 0")
               , ""
               , if isEn
                 then "Defeat at least 1 to reveal resistances, actions & drops."
                 else "1体以上討伐すると、耐性・行動・ドロップが開示されます。"
               ]
          Just (True, encCnt, defCnt) ->
            buildEnemyFullLines isEn l spellDB itemDB ic eid def encCnt defCnt
        ctrl = (if isEn then "^V)Art  ^N)Next  ^P)Prev  ^L)List `[`E`S`C`]"
                        else "^V)図版  ^N)次へ  ^P)前へ  ^L)一覧 `[`E`S`C`]")
        msg  = unlines (detailLines ++ ["", ctrl])
        navCmds = [ (Key "l", enemyListPage back flt (idx `div` pageSize))
                  , (Key "v", enemyArtView back flt page filtered idx isDet isDet)
                  ]
               ++ [ (Key "n", enemyDetail back flt (n `div` pageSize) filtered n) | Just n <- [nextIdx] ]
               ++ [ (Key "p", enemyDetail back flt (p `div` pageSize) filtered p) | Just p <- [prevIdx] ]
    run $ selectEsc (message msg) navCmds

enemyArtView :: GameMachine -> EnemyFilter -> Int -> [(EnemyID, Enemy.Define)] -> Int -> Bool -> Bool -> GameMachine
enemyArtView back flt page filtered idx canToggle showDet = GameAuto $ do
    w <- world
    let isEn       = language (worldOption w) == ENG
        l          = language (worldOption w)
        (eid, def) = filtered !! idx
        nm         = switchL' l (if showDet then Enemy.name def else Enemy.nameUndetermined def)
        picInf     = if showDet then Enemy.pic def else Enemy.picUndetermined def
        tag        = if showDet
                     then (if isEn then "[Identified]" else "[確定]")
                     else (if isEn then "[Undetermined]" else "[不確定]")
        toggleHint = if canToggle
                     then (if isEn then "  ^T)Toggle" else "  ^T)不確定/確定切替")
                     else ""
        hdr        = padId (enemyID eid) ++ " " ++ nm ++ " " ++ tag
                  ++ toggleHint ++ (if isEn then "  ^L)Back`[`E`S`C`]" else "  ^L)戻る`[`E`S`C`]")
        cmds       = [ (Key "l", enemyDetail back flt page filtered idx)
                     , (Key "v", enemyDetail back flt page filtered idx)
                     ] ++ [ (Key "t", enemyArtView back flt page filtered idx canToggle (not showDet)) | canToggle ]
    run $ selectEsc (withHideScene $ messagePic hdr (Just picInf)) cmds

buildEnemyFullLines :: Bool -> Language -> Spell.DB -> Item.DB
                    -> Map.Map ItemID (Bool, Int) -> EnemyID -> Enemy.Define -> Int -> Int -> [String]
buildEnemyFullLines isEn l spellDB itemDB ic eid def encCnt defCnt =
  let nm    = switchL' l (Enemy.name def)
      races = intercalate ", " (map (enemyLabelText isEn) (Enemy.attrLabels def))
      line1 = padId (enemyID eid) ++ " " ++ nm
      line2 = "Lv: " ++ show (Enemy.lv def)
           ++ "   HP: " ++ cleanFormula (show (Enemy.hpFormula def))
           ++ "   AC: " ++ show (Enemy.ac def)
           ++ "   EXP: " ++ show (Enemy.exp def)
      line3 = (if isEn then "Type: " else "種族: ") ++ (if null races then "-" else races)
           ++ (if isEn then "  Enc:" else "  遭遇:") ++ show encCnt
           ++ (if isEn then "  Kill:" else "  討伐:") ++ show defCnt
      extraFlags = catMaybes
        [ if Enemy.healPerTurn def > 0
            then Just ((if isEn then "Regen +" else "自動回復 +") ++ show (Enemy.healPerTurn def))
            else Nothing
        , if not (Enemy.enableRun def)
            then Just (if isEn then "No Flee" else "逃走不可")
            else Nothing
        ]
      extraLine = [ (if isEn then "Traits: " else "特徴: ") ++ intercalate ", " extraFlags | not (null extraFlags) ]
      -- Resistances
      rElems = map (effectLabelText isEn . fst) (Enemy.vsEffectLabels def)
      rErrs  = map (statusLabel isEn . fst) (Enemy.resistError def)
      resAll = nub (rElems ++ rErrs)
      resLines = if null resAll then []
                 else wrapByWidth 54 ((if isEn then "Resist: " else "耐性: ") ++ intercalate ", " resAll)
      -- Actions summary
      actSummary = summarizeActions isEn spellDB (Enemy.actions def)
      actLines   = if null actSummary then []
                   else wrapByWidth 54 ((if isEn then "Actions: " else "行動: ") ++ intercalate ", " actSummary)
      -- Drops (identified -> real name; unidentified/unseen -> ???)
      dropTexts = map (formatDrop isEn l itemDB ic) (Enemy.dropItem def)
      dropLines = if null dropTexts then []
                  else wrapByWidth 54 ((if isEn then "Drops: " else "ドロップ: ") ++ intercalate ", " dropTexts)
  in [line1, line2, line3] ++ extraLine ++ resLines ++ actLines ++ dropLines

summarizeActions :: Bool -> Spell.DB -> [Enemy.Action] -> [String]
summarizeActions isEn spellDB acts =
  let melee = [ (if isEn then "Atk " else "攻撃 ") ++ show n ++ "x(" ++ cleanFormula (show dmg) ++ ")"
                ++ let ses = nub [ statusLabel isEn se | (_, se, _) <- effs ]
                   in if null ses then "" else "[" ++ intercalate "/" ses ++ "]"
              | Enemy.Fight n dmg _ effs <- acts ]
      spNames = nub $ catMaybes
              [ case readMaybe (show f) of
                  Just sidInt -> Spell.name <$> Map.lookup (SpellID sidInt) spellDB
                  Nothing     -> Just (if isEn then "Spell" else "呪文")
              | Enemy.Spelling f <- acts ]
      spellPart = [ (if isEn then "Spells(" else "呪文(") ++ intercalate "/" (take 5 spNames)
                    ++ (if length spNames > 5 then "..." else "") ++ ")"
                  | not (null spNames) ]
      breaths = nub
              [ (if isEn then "Breath" else "ブレス")
                ++ (if null attrs then "" else "(" ++ intercalate "/" (map (effectLabelText isEn) attrs) ++ ")")
              | Enemy.Breath _ attrs <- acts ]
      backup  = [ if isEn then "Call Help" else "仲間呼び"
                | Enemy.CallBackup _ <- acts ]
  in nub (take 1 melee ++ spellPart ++ breaths ++ take 1 backup)

formatDrop :: Bool -> Language -> Item.DB -> Map.Map ItemID (Bool, Int) -> (Int, Formula) -> String
formatDrop isEn l itemDB ic (prob, f) =
  let nm = case readMaybe (show f) of
        Just iidInt ->
          let iid = ItemID iidInt
          in case Map.lookup iid ic of
               Just (True, _) -> maybe "???" (switchL' l . Item.name) (Map.lookup iid itemDB)
               _              -> "???"
        Nothing -> "???"
  in nm ++ "(" ++ show prob ++ "%)"

-- ============================================================================
-- Shared navigation & localization helpers
-- ============================================================================

findNeighbor :: Int -> Bool -> [Int] -> Maybe Int
findNeighbor cur isNext xs
  | length xs <= 1 = Nothing
  | isNext         = case filter (> cur) xs of
                       (y:_) -> Just y
                       []    -> Just (head xs)
  | otherwise      = case reverse (filter (< cur) xs) of
                       (y:_) -> Just y
                       []    -> Just (last xs)

enemyLabelText :: Bool -> EnemyLabel -> String
enemyLabelText isEn (EnemyLabel s) = case map toLower s of
  "undead"   -> if isEn then "Undead"   else "不死"
  "demon"    -> if isEn then "Demon"    else "悪魔"
  "dragon"   -> if isEn then "Dragon"   else "竜"
  "giant"    -> if isEn then "Giant"    else "巨人"
  "myth"     -> if isEn then "Mythical" else "神話"
  "beast"    -> if isEn then "Beast"    else "獣"
  "animal"   -> if isEn then "Animal"   else "動物"
  "humanoid" -> if isEn then "Humanoid" else "人型"
  "slime"    -> if isEn then "Slime"    else "スライム"
  "insect"   -> if isEn then "Insect"   else "虫"
  "mage"     -> if isEn then "Mage"     else "魔術師"
  "priest"   -> if isEn then "Priest"   else "僧侶"
  "fighter"  -> if isEn then "Fighter"  else "戦士"
  "thief"    -> if isEn then "Thief"    else "盗賊"
  "construct"-> if isEn then "Construct" else "機械"
  "boss"     -> if isEn then "Boss"     else "ボス"
  _          -> s

cleanFormula :: String -> String
cleanFormula = go
  where
    go [] = []
    go ('(':cs) =
      let (digits, rest) = span (\ch -> ch >= '0' && ch <= '9') cs
      in case rest of
           (')':rs) | not (null digits) -> digits ++ go rs
           _                            -> '(' : go cs
    go (c:cs) = c : go cs

effectLabelText :: Bool -> EffectLabel -> String
effectLabelText isEn (EffectLabel s) = case map toLower s of
  "fire"          -> if isEn then "Fire"    else "火炎"
  "ice"           -> if isEn then "Ice"     else "冷気"
  "frost"         -> if isEn then "Frost"   else "冷気"
  "poison"        -> if isEn then "Poison"  else "毒"
  "drain"         -> if isEn then "Drain"   else "ドレイン"
  "stone"         -> if isEn then "Stone"   else "石化"
  "death"         -> if isEn then "Death"   else "即死"
  "sleep"         -> if isEn then "Sleep"   else "睡眠"
  "fear"          -> if isEn then "Fear"    else "恐怖"
  "silent"        -> if isEn then "Silence" else "沈黙"
  "mage"          -> if isEn then "Mage"    else "魔呪文"
  "priest"        -> if isEn then "Priest"  else "僧呪文"
  "holy"          -> if isEn then "Holy"    else "聖"
  "no-air"        -> if isEn then "Suffocate" else "窒息"
  "purgation"     -> if isEn then "Purge"   else "浄化"
  "non-elemental" -> if isEn then "Non-Elem" else "無属性"
  "ac-attack"     -> if isEn then "AC Debuff" else "AC低下"
  _               -> s

statusLabel :: Bool -> StatusError -> String
statusLabel isEn Sleep       = if isEn then "Sleep"     else "睡眠"
statusLabel isEn Silence     = if isEn then "Silence"   else "沈黙"
statusLabel isEn Paralysis   = if isEn then "Paralysis" else "麻痺"
statusLabel isEn Stoned      = if isEn then "Stoned"    else "石化"
statusLabel isEn Dead        = if isEn then "Death"     else "即死"
statusLabel isEn Ash         = if isEn then "Ash"       else "灰化"
statusLabel isEn Lost        = if isEn then "Lost"      else "消失"
statusLabel isEn (Poison _)  = if isEn then "Poison"    else "毒"
statusLabel isEn (Fear _)    = if isEn then "Fear"      else "恐怖"
statusLabel isEn (Drain _)   = if isEn then "Drain"     else "ドレイン"
statusLabel isEn _           = if isEn then "Status"    else "状態異常"
