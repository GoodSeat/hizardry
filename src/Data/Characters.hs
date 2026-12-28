module Data.Characters
where

import PreludeL hiding (exp)
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Primitive
import Data.Formula (Formula)
import Data.String (IsString(..))
import qualified Data.Map as Map
import qualified Data.Spells as Spell
import qualified Data.Items as Item

data Character = Character {
      name         :: !String         -- ^ name of character.
    , race         :: !Race           -- ^ race
    , age          :: !Int            -- ^ age
    , days         :: !Int            -- ^ past days after last birth.
    , lv           :: !Int            -- ^ level.
    , exp          :: !Int            -- ^ experiment points.
    , gold         :: !Int            -- ^ gold.

    , job          :: !Job            -- ^ class of character.
    , alignment    :: !Alignment      -- ^ alignment of character.

    , hp           :: !Int            -- ^ HP
    , maxhp        :: !Int            -- ^ MaxHP
    , param        :: !Parameter      -- ^ parameters.
    , marks        :: !Int            -- ^ count of defeated enemies.
    , rips         :: !Int            -- ^ count of dead.
    , statusErrors :: ![StatusError]  -- ^ status errors.
    , paramDelta   :: ![(Term, ParamChange)] -- ^ temporary changed paramter.

    , items        :: ![ItemInf]      -- ^ items you have.
    , equips       :: ![ItemInf]      -- ^ items you equips.

    , spells       :: ![SpellID]      -- ^ learned spells.
    , mp           :: !([Int], [Int]) -- ^ MP
    , maxmp        :: !([Int], [Int]) -- ^ MaxMP
    , titles       :: ![String]       -- ^ earned arbitrary-string titles / epithets.
} deriving (Show, Eq, Read)

addTitle :: String -> Character -> Character
addTitle t c
  | null t || t `elem` titles c = c
  | otherwise                   = c { titles = titles c ++ [t] }

removeTitle :: String -> Character -> Character
removeTitle t c = c { titles = filter (/= t) (titles c) }

instance Object Character where
  nameOf          = fromString . name
  hpOf            = hp
  maxhpOf         = maxhp
  lvOf         c  = lv c - getDrainLv c
  statusErrorsOf  = statusErrors
  whenTimePast c  = c { paramDelta = onTimePast =<< paramDelta c }
    where
      onTimePast (TillPastTime n, p) = [(TillPastTime (n - 1), p) | n > 1]
      onTimePast p                   = [p]

  setHp v c = let nhp    = min (maxhpOf c) (max 0 v)
                  toDead = hp c /= 0 && nhp == 0
                  nrp    = if toDead then rips c + 1 else rips c
                  c'     = c { hp = nhp, rips = nrp }
              in if toDead then addStatusError Dead c' else c'
  setStatusErrors v c = let c' = c { statusErrors = nub v }
                            ss = statusErrorsOf c' in
     if      Lost `elem` ss && length ss > 1 then setStatusErrors [Lost] c'
     else if Ash  `elem` ss && length ss > 1 then setStatusErrors [Ash]  c'
     else if Dead `elem` ss && length ss > 1 then setStatusErrors [Dead] c'
     else                                         c'

  updateLvByDrain c = let nl = lvOf c in c { lv = nl, exp = totalExpToLv (job c) nl }

data Race = Race {
      raceID       :: !String
    , raceName     :: !(LanguageSet String)
    , initialParam :: !Parameter
    , maxParam     :: !Parameter
    , initialBonus :: !Formula
} deriving (Show, Eq, Read)


-- | data base of character.
type DB = Map.Map CharacterID Character


data Alignment = G | N | E deriving (Show, Eq, Read)

-- | define of character class.
data Job = Job {
      jobID                :: !String
    , jobName              :: !(LanguageSet String)
    , enableAlignments     :: ![Alignment]
    , enableBattleCommands :: ![BattleCommand]
    , inspectTrapAbility   :: !Formula -- ^ Probability of success of trap identification.
    , disarmTrapAbility    :: !Formula -- ^ Probability of success of disarming trap.
    , needParameter        :: !Parameter
    , baseWeaponAttr       :: !Item.WeaponAttr -- ^ use when no weapon equipd.
    , fightTryCount        :: !Formula
    , fightHitBonus        :: !Formula
    , baseAC               :: !Formula
    , identifyItemChance   :: !(Maybe Formula) -- chance for identify item. variable of "itemLv" means target item Level.
    , lvupExps             ::  [Int]   -- need exp to next Lv.
    , hpFormula            :: !Formula -- use determine HP when Lvup.
    , mpFormula            :: !([Formula], [Formula]) -- use determine MP when Lvup.(variable of "mlv" means target magic lv(1~7).)
    , learningSpells       :: ![(Formula, [SpellID])] -- count of learning magic on this lv.(variable of "mlv" means target magic lv(1~7).)
} deriving (Show, Eq, Read)


totalExpToLv :: Job
             -> Int -- ^ target lv.
             -> Int
totalExpToLv j lv = totalExpToLv' (lvupExps j) (max 0 (lv - 1))
  where
    totalExpToLv' [] _              = 0
    totalExpToLv' _  k | k <= 0     = 0
    totalExpToLv' [n] k             = n * k
    totalExpToLv' (n:ns) k          = n + totalExpToLv' ns (k - 1)


data ItemPos = ItemA
             | ItemB
             | ItemC
             | ItemD
             | ItemE
             | ItemF
             | ItemG
             | ItemH
             | ItemI
             | ItemJ
  deriving (Show, Eq, Ord, Enum)

itemInfAt :: Character -> ItemPos -> ItemInf
itemInfAt c pos = items c !! fromEnum pos

itemAt :: Character -> ItemPos -> ItemID
itemAt c pos = itemID $ items c !! fromEnum pos

hasMaxCountItem :: Character -> Bool
hasMaxCountItem c = length (items c) >= 10

itemPosByChar :: String -> Maybe ItemPos
itemPosByChar "a" = Just ItemA
itemPosByChar "b" = Just ItemB
itemPosByChar "c" = Just ItemC
itemPosByChar "d" = Just ItemD
itemPosByChar "e" = Just ItemE
itemPosByChar "f" = Just ItemF
itemPosByChar "g" = Just ItemG
itemPosByChar "h" = Just ItemH
itemPosByChar "i" = Just ItemI
itemPosByChar "j" = Just ItemJ
itemPosByChar "A" = Just ItemA
itemPosByChar "B" = Just ItemB
itemPosByChar "C" = Just ItemC
itemPosByChar "D" = Just ItemD
itemPosByChar "E" = Just ItemE
itemPosByChar "F" = Just ItemF
itemPosByChar "G" = Just ItemG
itemPosByChar "H" = Just ItemH
itemPosByChar "I" = Just ItemI
itemPosByChar "J" = Just ItemJ
itemPosByChar _   = Nothing

itemPosToText :: ItemPos -> String
itemPosToText ItemA = "A"
itemPosToText ItemB = "B"
itemPosToText ItemC = "C"
itemPosToText ItemD = "D"
itemPosToText ItemE = "E"
itemPosToText ItemF = "F"
itemPosToText ItemG = "G"
itemPosToText ItemH = "H"
itemPosToText ItemI = "I"
itemPosToText ItemJ = "J"

equipPoss :: Character -> [ItemPos]
equipPoss c = me 0 (items c) (equips c)
  where me pos (i@(ItemInf id identified):is) eqs
            | i `elem` eqs  = toEnum pos : me (pos + 1) is (filter (/=i) eqs)
            | otherwise     = me (pos + 1) is eqs
        me _ _ [] = []
        me _ [] _ = []

-- =================================================================================

data BattleCommand = Fight
                   | Spell
                   | Hide
                   | Ambush
                   | Run
                   | Dispell Formula -- ^ probability succeed.
                   | Parry
                   | UseItem
                   | EnableWhen BattleCommand Formula
    deriving (Show, Eq, Read)

-- =================================================================================

healHp :: Int -> Character -> Character
healHp p c = setHp (hp c + p) c

healMp :: Character -> Character
healMp c = c { mp = maxmp c }

useGold :: Int -> Character -> Character
useGold p c = c { gold = gold c - p }

getGold :: Int -> Character -> Character
getGold p = useGold (-p)

getExp :: Int -> Character -> Character
getExp p c = c { exp = exp c + p }

addDay :: Int -> Character -> Character
addDay d c = let d' = days c + d in if d' >= 365 then c { days = d' - 365, age = age c + 1 }
                                                 else c { days = d' }


canEquip :: Character -> Item.Define -> Bool
canEquip c idef = case Item.enableToEquip idef of Item.All     -> Item.itemType idef == Item.Equip
                                                  Item.Only js -> jobID (job c) `elem` js
canUse :: Character -> Item.Define -> Bool
canUse c idef = case Item.enableToUse idef of Item.All     -> True
                                              Item.Only js -> jobID (job c) `elem` js
canUse' :: Character -> Item.Define -> Bool
canUse' c idef = case Item.enableToUse idef of Item.All     -> isJust $ Item.usingEffect idef
                                               Item.Only js -> jobID (job c) `elem` js


toText :: Int -> Character -> String
toText w c = leftString w (name c) ++ show (alignment c) ++ "-" ++ take 3 (jobID $ job c)
        ++ rightTxt 10 (hp c) ++ "/" ++ rightTxt 5 (maxhp c)

-- =================================================================================

knowSpell :: SpellID -> Character -> Bool
knowSpell id c = id `elem` spells c

knowSpell' :: Spell.DB -> Spell.Define -> Character -> Bool
knowSpell' db def c = maybe False (`knowSpell` c) (Spell.defToID db def)

canSpell :: Spell.DB -> SpellID -> Character -> Bool
canSpell db id c = case Map.lookup id db of
  Nothing  -> False
  Just def ->
    let lv  = Spell.lv def
        typ = if Spell.kind def == Spell.M then fst else snd
        mps = typ (mp c)
    in knowSpell id c && lv >= 1 && lv <= length mps && (mps !! (lv - 1)) > 0

canSpell' :: Spell.DB -> Spell.Define -> Character -> Bool
canSpell' db def c = maybe False (\sid -> canSpell db sid c) (Spell.defToID db def)

costSpell :: Spell.DB -> SpellID -> Character -> Character
costSpell db id c = case Map.lookup id db of
  Nothing  -> c
  Just def ->
    let lv  = Spell.lv def
        isM = Spell.kind def == Spell.M
        cost _ []     = []
        cost 1 (n:ns) = max 0 (n - 1) : ns
        cost k (n:ns) = n : cost (k - 1) ns
        m' = if isM     then cost lv (fst $ mp c) else fst $ mp c
        p' = if not isM then cost lv (snd $ mp c) else snd $ mp c
    in c { mp = (m', p') }

costSpell' :: Spell.DB -> Spell.Define -> Character -> Character
costSpell' db def c = maybe c (\sid -> costSpell db sid c) (Spell.defToID db def)

