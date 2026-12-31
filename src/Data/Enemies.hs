{-# LANGUAGE FlexibleInstances #-}
module Data.Enemies
where

import PreludeL
import Data.List (nub)
import Data.String (IsString(..))
import qualified Data.Map as Map

import Data.Formula
import Data.Primitive
import qualified Data.Characters as Character
import qualified Data.Spells as Spell
import qualified Data.Items as Item

data Instance = Instance {
      id            :: !EnemyID -- ^ define id.
    , define        :: !Define  -- ^ define.
    , noID          :: !Int     -- ^ number for identify instance.
    , determined    :: !Bool
    , hp            :: !Int
    , maxhp         :: !Int
    , statusErrors  :: ![StatusError]
    , maybeDropItem :: !Bool
    , modParams     :: ![(Term, ParamChange)]
} deriving (Show, Read)

modParam :: Instance -> ParamChange
modParam ei = foldl addParamChange emptyParamChange $ snd <$> modParams ei

instance Eq Instance where
  e1 == e2 = (noID e1 == noID e2)

data Define = Define {
      name              :: !(LanguageSet String)
    , nameUndetermined  :: !(LanguageSet String)
    , pic               :: !PictureInf
    , picUndetermined   :: !PictureInf
    , lv                :: !Int
    , hpFormula         :: !Formula

    , param             :: !Parameter
    , ac                :: !Int

    , exp               :: !Int
    , friendlyProb      :: !Int
    , numOfOccurrences  :: !Formula
    , healPerTurn       :: !Int
    , moveFrontProb     :: !Int

    , resistError       :: ![(StatusError, Formula)] -- ^ resistant probablity
    , vsEffectLabels    :: ![(EffectLabel, Formula)] -- ^ damage or probablity ratio. using "value" variable.
    , attrLabels        :: ![EnemyLabel]

    , actions           :: ![Action]

    , dropItem          :: ![(Int, Formula)] -- ^ drop probablity, and it's item ID.
    , dropGold          :: !Formula

    , withBackProb      :: !Int
    , backEnemyID       :: !Formula

    , enableRun         :: !Bool
    , trapCandidate     :: ![Trap]

    , enemyBGM          :: !(Maybe String)

} deriving (Show, Eq, Read)

emptyDefine :: Define
emptyDefine = Define {
      name              = fromString "undefined"
    , nameUndetermined  = fromString "undefined"
    , pic               = Null
    , picUndetermined   = Null
    , lv                = 0
    , hpFormula         = read "1"

    , param             = Parameter 5 8 8 8 8 8
    , ac                = 10

    , Data.Enemies.exp  = 0
    , friendlyProb      = 0
    , numOfOccurrences  = read "1"
    , healPerTurn       = 0
    , moveFrontProb     = 0

    , resistError       = []
    , vsEffectLabels    = [] -- ^ damage or probablity ratio. using "value" variable.
    , attrLabels        = []

    , actions           = [Run]

    , dropItem          = [] -- ^ drop probablity, and it's item ID.
    , dropGold          = read "0"

    , withBackProb      = 0
    , backEnemyID       = read "0"

    , enableRun         = True
    , trapCandidate     = allTraps

    , enemyBGM          = Nothing
}

instance Object Instance where
  nameOf o          = (if determined o then name else nameUndetermined) $ define o
  hpOf              = hp
  maxhpOf           = maxhp
  lvOf         o    = lv (define o) - getDrainLv o
  statusErrorsOf    = statusErrors
  whenTimePast o    = o { modParams = onTimePast =<< modParams o }
    where
      onTimePast (TillPastTime n, p) = [(TillPastTime (n - 1), p) | n > 1]
      onTimePast p                   = [p]

  setHp           v e = let e' = e { hp = max 0 (min v (maxhp e)) } in
                        if hp e' == 0 then addStatusError Dead e' else e'
  setStatusErrors v e = let e' = e { statusErrors = nub v }
                            ss = statusErrorsOf e' in
     if      Lost `elem` ss && length ss > 1 then setStatusErrors [Lost] e'
     else if Ash  `elem` ss && length ss > 1 then setStatusErrors [Ash]  e'
     else if Dead `elem` ss && length ss > 1 then setStatusErrors [Dead] e'
     else                                         e'

  updateLvByDrain  = PreludeL.id -- MEMO:don't need to consider for enemy.

data Action = Fight Int     -- ^ count of attack.
                    Formula -- ^ damage per hit.
                    Formula -- ^ target number. 1~3 are front member, 4~6 are back member.
                    [(Formula, StatusError, [EffectLabel])] -- ^ additinal effect, and it's probablity.
            | Spelling Formula -- ^ spel id.
            | Breath Formula [EffectLabel] -- ^ damage.
            | CallBackup Formula -- ^ success probability. "num" means count of consist enemy group.
            | Run
    deriving (Show, Eq, Read)

data Trap = DropDirectly
          | NoTrap
          | PoisonNeedle
          | GasBomb
          | CrossbowBolt
          | ExplodingBox
          | Stunner
          | Teleporter
          | MageBlaster
          | PriestBlaster
          | Alarm
    deriving (Show, Eq, Enum, Read)

allTraps :: [Trap]
allTraps = [ DropDirectly
           , NoTrap
           , PoisonNeedle
           , GasBomb
           , CrossbowBolt
           , ExplodingBox
           , Stunner
           , Teleporter
           , MageBlaster
           , PriestBlaster
           , Alarm
           ]

-- | data base of enemies.
type DB = Map.Map EnemyID Define

