module Data.Spells
where

import PreludeL
import qualified Data.Map as Map
import Data.List
import Data.Maybe (fromMaybe)

import Data.Primitive
import Data.Formula


type Name = String

data Kind = M | P deriving (Show, Eq, Read, Ord)

data Define = Define {
      name        :: !Name          -- ^ name of spell.
    , kind        :: !Kind          -- ^ kind of spell.
    , lv          :: !Int           -- ^ level of spell.
    , attrLabels  :: ![EffectLabel] -- ^ attribute of spell.
    , target      :: !TargetType    -- ^ type of target.
    , effect      :: !Effect        -- ^ type of effect.
    , enableIn    :: ![CastPlace]   -- ^ place enable to cast.
    , information :: !(LanguageSet String) -- ^ information of spell.
} deriving (Show, Eq, Read)

data CastPlace = InCamp
               | InCastle
               | InBattle
    deriving (Show, Eq, Read)

data Effect = Damage         Formula                          -- ^ damage hp.
            | Cure           Formula [StatusError]            -- ^ heal hp, cure target status error.
            | Resurrection   Formula [(StatusError, Formula)] -- ^ post heal hp, [(target status error, probability)].
            | ChangeParam    AdParam Term (LanguageSet String)              -- ^ [optional]message when apply(exp:EnJp "'s AC decreased by 2." " のACが2下がった。").
            | AddStatusError [(StatusError, Formula, LanguageSet String)]   -- ^ (status error, probability, message when apply).
            | AddLight       Int Bool                         -- ^ time, super light or not.
            | CheckLocation  CheckLocationType
            | MoveLocation   CheckLocationType
            | IdentifyTrap   Formula                          -- ^ success probability
            | Event          GameEventID
    deriving (Show, Eq, Read)

data TargetType = OpponentSingle
                | OpponentGroup
                | OpponentAll
                | AllyOwn
                | AllySingle
                | AllyGroup
                | AllyAll
                | Party
    deriving (Show, Eq, Read)

type DB = Map.Map SpellID Define

data CheckLocationType = OnlyCoord | ViewMap deriving (Show, Eq, Read)


-- | find ID of spell from spell's name.
findID :: DB -> String -> Maybe SpellID
findID db n = fmap fst $ find ((== n).name.snd) $ Map.assocs db


defToID :: DB -> Define -> SpellID
defToID db def = fromMaybe undefined (findID db (name def))



applyChangeParam :: Term -> ParamChange -> [(Term, ParamChange)] -> [(Term, ParamChange)]
applyChangeParam t ad org
  | effectName ad == "" = (t, ad) : org
  | otherwise           = (t, ad) : filter ((/= effectName ad) . effectName . snd) org
