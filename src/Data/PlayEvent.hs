module Data.PlayEvent
where

import PreludeL
import Data.Char (isAlphaNum, isDigit, isSpace, toLower, toUpper)
import Data.List (nubBy, sortBy)
import Data.Ord (comparing)
import Data.Maybe (isJust)
import Data.Primitive
import Data.Characters

-- ==========================================================================

-- | Pure request emitted by the core automaton when an AI-NPC needs a reply.
data AiNpcRequest = AiNpcRequest
  { airNpcId         :: !String             -- ^ Stable NPC identifier (e.g. "bernard")
  , airNpcName       :: !String             -- ^ Localized display name
  , airPersona       :: !String             -- ^ Personality & speech style
  , airBackground    :: !String             -- ^ Lore & knowledge
  , airForbidden     :: !String             -- ^ Unknown topics / anti-spoiler rules
  , airWorldFacts    :: ![String]           -- ^ Dynamic facts from flags/items/titles
  , airMemorySummary :: !String             -- ^ Compact summary of prior conversations
  , airRecentTurns   :: ![(String, String)] -- ^ Recent (player, npc) turns
  , airActions       :: ![(String, String)] -- ^ Whitelisted (actionId, trigger description)
  , airLanguage      :: !String             -- ^ "JPN" | "ENG"
  , airPlayerText    :: !String             -- ^ Player's latest utterance
  , airPic           :: !(Maybe PictureInf) -- ^ Portrait shown while waiting
  } deriving (Show, Eq, Read)

-- | Structured response returned by an external runner (or replayed from logs).
data AiNpcResponse = AiNpcResponse
  { aipReply           :: !String         -- ^ NPC dialogue reply
  , aipAction          :: !(Maybe String) -- ^ Optional whitelisted action ID
  , aipMemoryNote      :: !String         -- ^ Short note to append to NPC memory
  , aipEndConversation :: !Bool           -- ^ Whether to exit the dialogue loop
  , aipFallback        :: !Bool           -- ^ True when AI is disabled or failed -> fallback
  } deriving (Show, Eq, Read)

emptyAiFallbackResponse :: AiNpcResponse
emptyAiFallbackResponse = AiNpcResponse "" Nothing "" False True

data Input = Key String
           | AnyKey
           | Clock
           | Abort
           | AiReply AiNpcResponse
    deriving (Show, Eq, Read)

data InputType = SingleKey
               | SequenceKey
               | WaitClock Int -- ^ time to wait(ms), negative wait time means enable to skip by key input
    deriving (Show, Eq)

data Event = None
           | Exit
           | SaveGame Int String     -- ^ slot id, tag
           | LoadGame Int            -- ^ slot id
           | RequestAiNpc AiNpcRequest -- ^ outer runner fetches AI reply and feeds AiReply
           | General    Display
           | ShowStatus CharacterID (Maybe [ItemPos]) Display  -- ^ target character ID, highlight items, display.
           | ShowMap    String (Int, Int) Int Bool   -- ^ message, translate, z index, display mark or not
           | Resume     (Event -> Event)
--  deriving (Show, Eq)

data MenuOption = MenuOption {
      optKey     :: !String -- ^ key sent back to GameAuto (e.g. "f", "p", "1", "l")
    , optLabel   :: !String -- ^ clean display label without CUI markup
    , optEnabled :: !Bool
    , optDefault :: !Bool
} deriving (Show, Eq)

data PromptMode = PromptNone
                | PromptMenu
                | PromptText
                | PromptConfirm
                | PromptWait
    deriving (Show, Eq)

data VisualEffectKind = NoVisualEffect
                      | FrameShake
                      | EnemyHit
                      | StairsUp
                      | StairsDown
    deriving (Show, Eq)

data VisualEffect = VisualEffect {
      veKind        :: !VisualEffectKind
    , veFrameOffset :: !(Int, Int)
    , veEnemyOffset :: !(Int, Int)
    , veSceneOffset :: !(Int, Int)
} deriving (Show, Eq)

noVisualEffect :: VisualEffect
noVisualEffect = VisualEffect NoVisualEffect (0, 0) (0, 0) (0, 0)

frameShakeEffect :: (Int, Int) -> VisualEffect
frameShakeEffect off = VisualEffect FrameShake off (0, 0) off

enemyHitEffect :: (Int, Int) -> VisualEffect
enemyHitEffect off = VisualEffect EnemyHit (0, 0) off (0, 0)

stairsEffect :: Bool -> Int -> VisualEffect
stairsEffect toUp dy = VisualEffect (if toUp then StairsUp else StairsDown) (0, 0) (0, 0) (0, dy)

data Display = Display {
      messageBox   :: !(Maybe String)
    , commandBox   :: !(Maybe String)
    , flashBox     :: !(Maybe String)
    , waitTime     :: !(Maybe Int)       -- ^ negative wait time means enable to skip by key input
    , picture      :: !(Maybe PictureInf)
    , needPhrase    :: !Bool
    , phrasePrefill :: !(Maybe String)    -- ^ optional pre-filled prefix when entering direct text input
    , typeSE        :: !SEType
    , typeBGM      :: !BGMType
    , visualEffect :: !VisualEffect
    , menuOptions  :: ![MenuOption]
    , promptMode   :: !PromptMode
    , hideScene    :: !Bool
} deriving (Show, Eq)

emptyDisplay :: Display
emptyDisplay = Display {
      messageBox   = Nothing
    , commandBox   = Nothing
    , flashBox     = Nothing
    , waitTime     = Nothing
    , picture       = Nothing
    , needPhrase    = False
    , phrasePrefill = Nothing
    , typeSE        = NoSE
    , typeBGM      = Ambient
    , visualEffect = noVisualEffect
    , menuOptions  = []
    , promptMode   = PromptNone
    , hideScene    = False
}

data SEType = NoSE
            | Walk
            | TurnLeftOrRight
            | HitWall
            | KickDoor
            | Spelled
            | FightHitToE
            | FightHitToP
            | SpellHitToE
            | SpellHitToP
            | EventSE String
  deriving (Show, Eq)

data BGMType = Ambient
             | TurnOff
             | Encounter
             | WinBattle
             | AllDead
             | LevelUp
             | EventBGM     String
             | EventBGMOnce String
  deriving (Show, Eq)

-- ==========================================================================

changeMessage :: String -> Event -> Event
changeMessage m (General d) = General $ d { messageBox = Just m }
changeMessage m (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { messageBox = Just m }
changeMessage m None = message m
changeMessage m (Resume c) = Resume (c . changeMessage m)
changeMessage _ e = e

changeWaitTime :: Int -> Event -> Event
changeWaitTime t (General d) = General $ d { waitTime = Just t }
changeWaitTime t (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { waitTime = Just t }
changeWaitTime t None = General $ emptyDisplay { waitTime = Just t }
changeWaitTime t (Resume c) = Resume (c . changeWaitTime t)
changeWaitTime _ e = e

changeFlash :: String -> Event -> Event
changeFlash f (General d) = General $ d { flashBox = adjustText f }
changeFlash f (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { flashBox = adjustText f }
changeFlash f None = flashMessageInf f
changeFlash f (Resume c) = Resume (c . changeFlash f)
changeFlash _ e = e

changeFlashTime :: String -> Int -> Event -> Event
changeFlashTime f t (General d) = General $ d { flashBox = adjustText f, waitTime = Just t }
changeFlashTime f t (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { flashBox = adjustText f, waitTime = Just t }
changeFlashTime f t None = flashMessage t f
changeFlashTime f t (Resume c) = Resume (c . changeFlashTime f t)
changeFlashTime _ _ e = e

changeCommand :: String -> Event -> Event
changeCommand f (General d) = General $ d { commandBox = Just f }
changeCommand f (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { commandBox = Just f }
changeCommand f None = battleCommand f
changeCommand f (Resume c) = Resume (c . changeCommand f)
changeCommand _ e = e

withPhrase :: Event -> Event
withPhrase (General d) = General $ d { needPhrase = True }
withPhrase (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { needPhrase = True }
withPhrase None = withPhrase $ General emptyDisplay
withPhrase (Resume c) = Resume (c . withPhrase)
withPhrase e = e

withPhrasePrefill :: Maybe String -> Event -> Event
withPhrasePrefill mp = mapEventDisplay (\d -> d { needPhrase = True, phrasePrefill = mp })

withMenuOptions :: [MenuOption] -> Event -> Event
withMenuOptions opts = mapEventDisplay (\d -> d { menuOptions = opts, promptMode = inferPromptMode d opts })

withVisualEffect :: VisualEffect -> Event -> Event
withVisualEffect ve = mapEventDisplay (\d -> d { visualEffect = ve })

eventVisualEffect :: Event -> VisualEffect
eventVisualEffect ev = maybe noVisualEffect visualEffect (eventDisplay ev)

setPromptMode :: PromptMode -> Event -> Event
setPromptMode pm = mapEventDisplay (\d -> d { promptMode = pm })

eventDisplay :: Event -> Maybe Display
eventDisplay (General d)        = Just d
eventDisplay (ShowStatus _ _ d) = Just d
eventDisplay _                  = Nothing

mapEventDisplay :: (Display -> Display) -> Event -> Event
mapEventDisplay f (General d)          = General (f d)
mapEventDisplay f (ShowStatus c h d)   = ShowStatus c h (f d)
mapEventDisplay f (Resume g)           = Resume (mapEventDisplay f . g)
mapEventDisplay _ e                    = e

inferPromptMode :: Display -> [MenuOption] -> PromptMode
inferPromptMode d opts
  | isJust (waitTime d) = PromptWait
  | needPhrase d        = PromptText
  | not (null opts)     = PromptMenu
  | otherwise           = PromptConfirm

-- | Automatically derive structured MenuOptions from display markup ("^K)Label")
--   and the active key transitions supplied to selectWhen.
attachMenuFromKeys :: [(String, Bool)] -> Event -> Event
attachMenuFromKeys keyPairs = mapEventDisplay $ \d ->
  let opts = if not (null (menuOptions d))
               then menuOptions d
               else
                 let srcTxt = unlines $ concat
                       [ maybe [] (:[]) (commandBox d)
                       , maybe [] (:[]) (messageBox d)
                       ]
                 in extractMenuOptionsFromText srcTxt keyPairs
  in d { menuOptions = opts, promptMode = inferPromptMode d opts }

data ParsedToken
  = TokKey !String !String !Bool
  | TokNumRange

-- | Parse "^K)Label", "(^Y/^N)", and "^1~^N)"/"^#)" menu items from CUI-marked
--   text in exact visual display order and align them with keyPairs.
extractMenuOptionsFromText :: String -> [(String, Bool)] -> [MenuOption]
extractMenuOptionsFromText txt keyPairs =
  let tokens = parseMarkedTokens txt
      cleanKeys = nubBy (\(a, _) (b, _) -> map toLower a == map toLower b)
                    [ (map toLower k, en)
                    | (k, en) <- keyPairs
                    , not (null k)
                    , k /= " "
                    , k /= "\ESC"
                    , k /= "\n"
                    , length k == 1
                    ]
      numKeys = sortBy (comparing fst)
                  [ (k, en) | (k, en) <- cleanKeys, all isDigit k ]
      emitNumKeys used =
        [ MenuOption k ("#" ++ k) en (k == "1")
        | (k, en) <- numKeys
        , k `notElem` used
        ]
      go _ [] = []
      go used (TokNumRange : ts) =
        let nOpts = emitNumKeys used
            used' = map optKey nOpts ++ used
        in nOpts ++ go used' ts
      go used (TokKey lk lbl isDef : ts)
        | lk `elem` used = go used ts
        | otherwise = case lookup lk cleanKeys of
            Just en -> MenuOption lk lbl en isDef : go (lk : used) ts
            Nothing -> go used ts
      ordered = go [] tokens
      usedKeys = map optKey ordered
      remainingNums = emitNumKeys usedKeys
  in ordered ++ remainingNums

parseMarkedTokens :: String -> [ParsedToken]
parseMarkedTokens [] = []
-- Skip range end "~^6)" or "~^Z)" so it is never mistaken for an option "^6)"/"^Z)"
parseMarkedTokens ('~':'^':k:')':rest)
  | isAlphaNum k = parseMarkedTokens rest
-- Match numeric range markers like "^1~^6)" or "^1~^4" so numeric targets keep visual order
parseMarkedTokens ('^':k1:'~':'^':k2:rest)
  | isDigit k1 && isDigit k2 =
      let rest' = case rest of (')':rs) -> rs; _ -> rest
      in TokNumRange : parseMarkedTokens rest'
  | isAlphaNum k1 && isAlphaNum k2 =
      let rest' = case rest of (')':rs) -> rs; _ -> rest
      in parseMarkedTokens rest'
-- Match "^#)" numeric selection marker
parseMarkedTokens ('^':'#':')':rest) =
  let (_, after) = takeLabel rest
  in TokNumRange : parseMarkedTokens after
-- Match shorthand binary/slash choice like "(^Y/^N)"
parseMarkedTokens ('^':k1:'/':'^':k2:rest)
  | isAlphaNum k1 && isAlphaNum k2 =
      let rest' = case rest of (')':rs) -> rs; _ -> rest
      in TokKey [toLower k1] [toUpper k1] False
         : TokKey [toLower k2] [toUpper k2] False
         : parseMarkedTokens rest'
-- Standard "^K)Label" or "^K`)Label" (e.g. spellbook list) menu token
parseMarkedTokens ('^':k:'`':')':rest)
  | isAlphaNum k || k == '?' || k == '/' || k == '-' =
      let (rawLbl, after) = takeLabel rest
          hasStar = "`*" `isInfixOf'` rawLbl
          lbl = cleanLabel rawLbl
      in if null lbl
           then parseMarkedTokens after
           else TokKey [toLower k] lbl hasStar : parseMarkedTokens after
  where
    isInfixOf' _ [] = False
    isInfixOf' pat xs@(_:xs') = take (length pat) xs == pat || isInfixOf' pat xs'
parseMarkedTokens ('^':k:')':rest)
  | isAlphaNum k || k == '?' || k == '/' || k == '-' =
      let (rawLbl, after) = takeLabel rest
          hasStar = "`*" `isInfixOf'` rawLbl
          lbl = cleanLabel rawLbl
      in if null lbl
           then parseMarkedTokens after
           else TokKey [toLower k] lbl hasStar : parseMarkedTokens after
  where
    isInfixOf' _ [] = False
    isInfixOf' pat xs@(_:xs') = take (length pat) xs == pat || isInfixOf' pat xs'
parseMarkedTokens (_:xs) = parseMarkedTokens xs

takeLabel :: String -> (String, String)
takeLabel = go []
  where
    go acc []               = (reverse acc, [])
    go acc ('\n':rs)        = (reverse acc, rs)
    go acc ('^':rs)         = (reverse acc, '^':rs)
    go acc (' ':' ':rs)     = (reverse acc, rs)
    go acc ('`':'[':rs)     = (reverse acc, rs) -- stop before `[`E`S`C`]
    go acc (c:rs)           = go (c:acc) rs

cleanLabel :: String -> String
cleanLabel s =
  let stripped = stripStars (filter (\c -> c /= '`' && c /= '^') s)
  in trimSpaces stripped
  where
    stripStars = reverse . dropWhile (\c -> c == '*' || isSpace c) . reverse
    trimSpaces = dropWhile isSpace . reverse . dropWhile isSpace . reverse

withNoPhrase :: Event -> Event
withNoPhrase (General d) = General $ d { needPhrase = False }
withNoPhrase (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { needPhrase = False }
withNoPhrase None = withNoPhrase $ General emptyDisplay
withNoPhrase (Resume c) = Resume (c . withNoPhrase)
withNoPhrase e = e

withPicture :: Maybe PictureInf -> Event -> Event
withPicture pic (General d) = General $ d { picture = pic }
withPicture pic (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { picture = pic }
withPicture pic None = withPicture pic $ General emptyDisplay
withPicture pic (Resume c) = Resume (c . withPicture pic)
withPicture pic e = e

withHideScene :: Event -> Event
withHideScene (General d) = General $ d { hideScene = True }
withHideScene (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { hideScene = True }
withHideScene None = withHideScene $ General emptyDisplay
withHideScene (Resume c) = Resume (c . withHideScene)
withHideScene e = e

withSE :: SEType -> Event -> Event
withSE se (General d) = General $ d { typeSE = se }
withSE se (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { typeSE = se }
withSE se None = onlySE se
withSE se (Resume f) = Resume (f . withSE se)
withSE _ e = e

withBGM :: BGMType -> Event -> Event
withBGM bgm (General d) = General $ d { typeBGM = bgm }
withBGM bgm (ShowStatus cid ipos d) = ShowStatus cid ipos $ d { typeBGM = bgm }
withBGM bgm None = onlyBGM bgm
withBGM bgm (Resume f) = Resume (f . withBGM bgm)
withBGM _ e = e

-- ==========================================================================

adjustText :: String -> Maybe String
adjustText = Just . ('\n':) . (++ "  ") . unlines . fmap ((++"  ") . ("  "++)) . lines

message s      = General $ emptyDisplay {
      messageBox = Just s
    }
messagePic s p = General $ emptyDisplay {
      messageBox = Just s
    , picture    = p
    }
ask s p = General $ emptyDisplay {
      messageBox = Just s
    , picture    = p
    , needPhrase = True
    }
messageTime t s p = General $ emptyDisplay {
      messageBox = Just s
    , waitTime   = Just t
    , picture    = p
    }
askFlashAndMessage s f p = General $ emptyDisplay {
      messageBox = Just s
    , flashBox   = adjustText f
    , picture    = p
    , needPhrase = True
    }
flashAndMessageTime t s f p = General $ emptyDisplay {
      messageBox = Just s
    , flashBox   = adjustText f
    , waitTime   = Just t
    , picture    = p
    }
wait t p = General $ emptyDisplay {
      waitTime   = Just t
    , picture    = p
    }
flashMessageInf s = General $ emptyDisplay {
      flashBox   = adjustText s
    }
flashMessage t s = General $ emptyDisplay {
      flashBox   = adjustText s
    , waitTime   = Just t
    }
flashMessage' t s = General $ emptyDisplay {
      flashBox   = Just s
    , waitTime   = Just t
    }
battleCommand s = General $ emptyDisplay {
      commandBox = Just s
    }
spellCommand s = General $ emptyDisplay {
      commandBox = Just s
    , needPhrase = True
    }

showStatus cid msg = ShowStatus cid Nothing $ emptyDisplay {
      messageBox = Just msg
}
showStatusFlash cid msg fmsg = ShowStatus cid Nothing $ emptyDisplay {
      messageBox = Just msg
    , flashBox   = adjustText fmsg
}
showStatusAlt cid msg alt = ShowStatus cid Nothing $ emptyDisplay {
      messageBox = Just msg
    , commandBox = Just alt
}
showStatusAlt' cid msg alt help = ShowStatus cid Nothing $ emptyDisplay {
      messageBox = Just msg
    , commandBox = Just alt
    , flashBox   = adjustText help
}
askInStatus cid msg = ShowStatus cid Nothing $ emptyDisplay {
      messageBox = Just msg
    , needPhrase = True
}
showStatusEquip cid his msg = ShowStatus cid (Just his) $ emptyDisplay {
      messageBox = Just msg
}

onlySE se = General $ emptyDisplay {
      typeSE     = se
    }
onlyBGM bgm = General $ emptyDisplay {
      typeBGM    = bgm
    }
