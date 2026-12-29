module Data.GameEvent
where

import PreludeL
import qualified Data.Map as Map
import Data.Maze
import Data.Primitive
import Data.Formula
import Data.PlayEvent (SEType, BGMType)
import qualified Data.Spells as Spell
import qualified Data.Characters as Character

data Define =
            -- moving
              ReturnCastle
            | MoveTo Coord
            | StairsToUpper Coord
            | StairsToLower Coord

            -- interactive
            | Message     (LanguageSet String) (Maybe PictureInf)
            | MessageTime (LanguageSet String) (Maybe PictureInf) Int
            | Select      (LanguageSet String) (Maybe PictureInf) [(String, Define)] -- ^ use "" when no match. use "\n" for empty input. "hoge\nfoo" matches "hoge" or "foo".
            | Ask         (LanguageSet String) (Maybe PictureInf) [(String, Define)] -- ^ use "" when no match. use "\n" for empty input. "hoge\nfoo" matches "hoge" or "foo".
            | SelectC     (LanguageSet String) (LanguageSet String) (Maybe PictureInf) [(String, Define)] -- ^ use "" when no match. use "\n" for empty input. "hoge\nfoo" matches "hoge" or "foo".
            | AskC        (LanguageSet String) (LanguageSet String) (Maybe PictureInf) [(String, Define)] -- ^ use "" when no match. use "\n" for empty input. "hoge\nfoo" matches "hoge" or "foo".

            | MessageT     Int (LanguageSet String) (Maybe PictureInf)
            | MessageTimeT Int (LanguageSet String) (Maybe PictureInf) Int
            | SelectT      Int (LanguageSet String) (Maybe PictureInf) [(String, Define)] -- ^ use "" when no match. use "\n" for empty input. "hoge\nfoo" matches "hoge" or "foo".
            | AskT         Int (LanguageSet String) (Maybe PictureInf) [(String, Define)] -- ^ use "" when no match. use "\n" for empty input. "hoge\nfoo" matches "hoge" or "foo".

            | FlashMessage     (LanguageSet String)
            | FlashMessageTime (LanguageSet String) Int

            | SelectItem (LanguageSet String) (Maybe PictureInf) [(Maybe Formula, Define)] -- item id (Nothing mean other items, must be last one)
            | SelectRandom Int (LanguageSet String) (Maybe PictureInf) [(LanguageSet String, Define)] -- ^ pick N unique random choices from pool

            -- happens
            | Switch [(Condition, Define)]
            | GetItem       TargetType Formula Bool [Define] -- item id, is wheter determined, if failed, go to second define.
            | LostItem      TargetType Formula [Define]      -- item id, if failed, go to second define.
            | StripItems    TargetType Bool                  -- ^ strip all items and equips; Bool = includeDead
            | GetGold       TargetType Formula
            | LostGold      TargetType Formula [Define]
            | SetGold       TargetType Formula               -- ^ set each target's gold to formula result (e.g. "gold / 10")
            | ChangeHP      TargetType Formula
            | ChangeMP      TargetType Spell.Kind [Int] Formula -- target kind, Lv, heal point
            | ChangeLevel   TargetType Formula               -- ^ adjust character level by delta, resetting exp to new level base
            | ChangeJob     TargetType String -- job id.
            | LearningSpell TargetType Formula
            | ForgetSpell   TargetType SpellID               -- ^ remove learned spell from target
            | GiveTitle     TargetType (LanguageSet String)  -- ^ bestow an arbitrary-string title/epithet
            | RemoveTitle   TargetType (LanguageSet String)  -- ^ remove a title/epithet
            | ChangeEventFlag Int Formula -- change index, post changed value
            | ChangeLeader  PartyPos -- temporary change leader in this event.

            | PlaySoundEffect SEType
            | PlayBGM         BGMType

            | StartBattle Formula Define Define -- enemy id, when win, when run
            | DismissEnemies Bool               -- ^ end current battle by removing all enemies (True = award exp/treasure, False = no rewards)

            -- others
            | AsSpell SpellID
            | ApplySpellEffect Spell.TargetType Spell.Effect -- ^ apply inline spell effect directly from event
            | LocateInMaze (LanguageSet String) (LanguageSet String) -- ^ no-missing-member message, selection prompt
            | AiTalk AiNpcProfile Define -- ^ AI-driven NPC conversation with classic fallback event
            | AiReact GameEventID (LanguageSet String) Define -- ^ Single-turn AI reaction reusing an AiTalk event's profile & memory (supports "{item}" inside SelectItem)
            | Reference GameEventID
            | End    -- ^ if there is another event, it start.
            | Escape -- ^ end event with ignore event on there.
            | Events [Define]

-- | Dynamic fact injected into an AI-NPC prompt whenever 'acrCondition' holds.
data AiContextRule = AiContextRule
  { acrCondition :: !Condition
  , acrFact      :: !(LanguageSet String)
  }

-- | Whitelisted game action an AI-NPC may trigger (always verified & executed by Haskell).
data AiActionSpec = AiActionSpec
  { aasId          :: !String
  , aasDescription :: !(LanguageSet String)
  , aasGuard       :: !(Maybe Condition)
  , aasEvent       :: !Define
  }

-- | Scenario-authored profile for an AI-driven NPC dialogue.
data AiNpcProfile = AiNpcProfile
  { anpId           :: !String
  , anpName         :: !(LanguageSet String)
  , anpPrompt       :: !(LanguageSet String)
  , anpPic          :: !(Maybe PictureInf)
  , anpPersona      :: !(LanguageSet String)
  , anpBackground   :: !(LanguageSet String)
  , anpForbidden    :: !(LanguageSet String)
  , anpContextRules :: ![AiContextRule]
  , anpActions      :: ![AiActionSpec]
  , anpReturnEvent  :: !(Maybe GameEventID)
  }

instance Semigroup Define where
    Events []  <> e2         = e2
    e1         <> Events []  = e1
    Events es1 <> Events es2 = Events $ es1 ++ es2
    Events es  <> e2         = Events $ es ++ [e2]
    e1         <> Events es2 = Events $ e1:es2
    e1         <> e2         = Events [e1, e2]

instance Monoid Define where
    mempty  = Events []
    mappend = (<>)

containsEvent :: (Define -> Bool) -> Define -> Bool
containsEvent f e@(Select _ _ ns)        = f e || f (Events $ snd <$> ns)
containsEvent f e@(Ask    _ _ ns)        = f e || f (Events $ snd <$> ns)
containsEvent f e@(SelectRandom _ _ _ ns)= f e || f (Events $ snd <$> ns)
containsEvent f e@(Switch ns)            = f e || f (Events $ snd <$> ns)
containsEvent f e@(AiTalk prof fb)       = f e || containsEvent f fb || any (containsEvent f . aasEvent) (anpActions prof)
containsEvent f e@(AiReact _ _ fb)       = f e || containsEvent f fb
containsEvent f e@(Events es)            = f e || any f es
containsEvent f e                        = f e


isInMazeOnly :: Define -> Bool
isInMazeOnly = containsEvent isInMazeOnly'
  where
    isInMazeOnly' ReturnCastle      = True
    isInMazeOnly' (MoveTo _)        = True
    isInMazeOnly' (StairsToUpper _) = True
    isInMazeOnly' (StairsToLower _) = True
    isInMazeOnly' _                 = False


type DB = Map.Map GameEventID Define

data Condition = PartyHasItem           ItemID Bool -- ^ itemID, must determined
               | PartyHasTitle          (LanguageSet String) -- ^ check if any party member holds the title
               | PartyExistAlignment    [Character.Alignment]
               | PartyNotExistAlignment [Character.Alignment]
               | PartyPositionIs        [Position]
               | LeaderKnowSpell        SpellID
               | AnyOneKnowSpell        SpellID
               | LeaderIsJobOf          [String]
               | AnyOneIsJobOf          [String]
               | FormulaCheckParty      Formula -- ^ probablity happens(0~100).
               | FormulaCheckLeader     Formula -- ^ probablity happens(0~100).
               | And [Condition]
               | Or  [Condition]
               | Otherwise

data TargetType  = Leader | All deriving (Show, Read, Eq)


