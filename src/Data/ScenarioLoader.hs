{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioLoader
  ( LoadedScenario(..)
  , loadScenarioFromPath
  , loadScenarioFromStore
  , validateScenarioData
  , resolveScenarioPic
  ) where

import PreludeL
import Control.Monad (forM)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:?), (.!=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Read (readMaybe)

import Control.CUI (Craphic, clip, diff, fromTextsA, translate, xor)

import Data.Formula (Formula, parse')
import Data.Primitive
import Data.Maze
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.GameEvent as GE
import qualified Data.Items as Item
import qualified Data.Spells as Spell
import Data.PlayEvent (BGMType(..), SEType(..))
import Data.World
import Data.Manifest
import Data.SaveData (SaveContext(..), decodeCharacterJson)
import Data.ScenarioPack
import Engine.GameAuto
import Engine.Utils (evFlag, switchL)

-- ==========================================================================
-- Public API
-- ==========================================================================

data LoadedScenario = LoadedScenario
  { loadedScenario      :: !Scenario
  , loadedInitWorld     :: !InitWorld
  , loadedAssetManifest :: !AssetManifest
  , loadedAudioManifest :: !AudioManifest
  , loadedPackStore     :: !PackStore
  , loadedPictureAAs    :: !(Map.Map PictureID Craphic)
  , loadedWarnings      :: ![String]
  }

-- | Resolve a PictureInf for CUI rendering:
--   checks scenario-local `pictures/<id>.txt` first, then falls back to engine built-in AA.
resolveScenarioPic :: Map.Map PictureID Craphic
                   -> (PictureInf -> Craphic)
                   -> Maybe PictureInf
                   -> Craphic
resolveScenarioPic _      _        Nothing   = mempty
resolveScenarioPic custom fallback (Just pi0) = go pi0
  where
    go Null              = mempty
    go p@(Single pid)    = fromMaybe (fallback p) (Map.lookup pid custom)
    go (Trans dx dy p)   = translate (dx, dy) (go p)
    go (Xor  p1 p2)      = xor  (go p1) (go p2)
    go (Clip p1 p2)      = clip (go p1) (go p2)
    go (Diff p1 p2)      = diff (go p1) (go p2)
    go (List [])         = mempty
    go (List (p:ps))     = go p <> go (List ps)

-- | Load convention-based ASCII art files `pictures/<id>.txt` from a PackStore.
loadConventionPictureAAs :: PackStore -> IO (Map.Map PictureID Craphic)
loadConventionPictureAAs store = do
  files <- packListFiles store "pictures/"
  entries <- forM files $ \f -> do
    let lf = map toLower f
    if ".txt" `isSuffixOf` lf
      then
        let base = takeWhile (/= '.') (drop (length ("pictures/" :: String)) f)
        in case readMaybe base :: Maybe Int of
          Nothing  -> return Nothing
          Just pid -> do
            res <- packReadFile store f
            return $ case res of
              Left  _  -> Nothing
              Right bs -> case TE.decodeUtf8' bs of
                Left  _  -> Nothing
                Right tx ->
                  let ls = map (filter (/= '\r')) (lines (T.unpack tx))
                      ls' = (if length ls < 40 then replicate (40 - length ls) "" else []) ++ ls
                  in Just (PictureID pid, fromTextsA ' ' 'w' ls')
      else return Nothing
  return $ Map.fromList [ kv | Just kv <- entries ]

loadScenarioFromPath :: GameMachine -> String -> FilePath -> IO (Either String LoadedScenario)
loadScenarioFromPath homeMachine packKey path = do
  stRes <- openScenarioStore packKey path
  case stRes of
    Left  err   -> return (Left err)
    Right store -> loadScenarioFromStore homeMachine store

loadScenarioFromStore :: GameMachine -> PackStore -> IO (Either String LoadedScenario)
loadScenarioFromStore homeMachine store = do
  eScenario <- readJsonRequired store "scenario.json"
  eRaces    <- readJsonRequired store "races.json"
  eJobs     <- readJsonRequired store "jobs.json"
  eSpells   <- readJsonRequired store "spells.json"
  eItems    <- readJsonRequired store "items.json"
  eEnemies  <- readJsonRequired store "enemies.json"
  eEvents   <- readJsonOptional store "events.json"
  eAssets   <- readJsonOptional store "assets.json"
  eAudio    <- readJsonOptional store "audio.json"
  mazeFiles <- filter (".json" `isSuffixOf`) <$> packListFiles store "mazes/"
  eMazes    <- sequence <$> mapM (readJsonRequired store) mazeFiles
  customAAs <- loadConventionPictureAAs store

  let parsed = do
        scMeta  <- eScenario >>= parseWith "scenario.json" parseScenarioMeta
        races   <- eRaces    >>= parseWith "races.json"    (Aeson.withArray "Races" (mapM parseRace . toList'))
        jobs    <- eJobs     >>= parseWith "jobs.json"     (Aeson.withArray "Jobs"  (mapM parseJob  . toList'))
        spellDB <- eSpells   >>= parseWith "spells.json"   parseSpellDB
        itemDB  <- eItems    >>= parseWith "items.json"    parseItemDB
        enemyDB <- eEnemies  >>= parseWith "enemies.json"  parseEnemyDB
        evData  <- case eEvents of
                     Right (Just v) -> parseWith "events.json" parseEventsFile v
                     Right Nothing  -> Right (Map.empty, Map.empty, Map.empty, Map.empty, Nothing)
                     Left  err      -> Left err
        mazeDefs <- eMazes   >>= mapM (parseWith "maze" parseMazeDef)
        assetM0  <- case eAssets of
                      Right (Just v) -> parseWith "assets.json" parseAssetManifest v
                      Right Nothing  -> Right emptyAssetManifest
                      Left  err      -> Left err
        audioM   <- case eAudio of
                      Right (Just v) -> parseWith "audio.json" parseAudioManifest v
                      Right Nothing  -> Right emptyAudioOverlay
                      Left  err      -> Left err

        let saveCtx = SaveContext
              { saveScenarioName    = smId scMeta
              , saveScenarioVersion = smVersion scMeta
              , saveRaces           = races
              , saveJobs            = jobs
              , saveValidItemIds    = Map.keysSet itemDB
              , saveValidSpellIds   = Map.keysSet spellDB
              }
        initChars <- parseInitCharacters saveCtx (smInitialChars scMeta)

        let (evDB, evMap, evMapDir, evInspect, mCastleRet) = evData
            sortedMazes = sortOn mdZ mazeDefs
            mazeMap     = Map.fromList [(mdZ m, m) | m <- sortedMazes]
            floorThemes = Map.fromList [(mdZ m, th) | m <- sortedMazes, Just th <- [mdTheme m]]
            assetM      = assetM0 { amFloorThemes = Map.union floorThemes (amFloorThemes assetM0) }
            rbMap       = Map.fromList
                            [ ((rbX rb, rbY rb, mdZ m), (rbProb rb, rbEnemies rb))
                            | m <- sortedMazes, rb <- mdRoomBattles m ]
            initS = InitScenario
              { initScenarioName        = smId scMeta
              , initScenarioVersion     = smVersion scMeta
              , initScenarioOption      = smOption scMeta
              , initEnteringMazeMessage = smEnterMsg scMeta
              , initRacies              = races
              , initJobs                = jobs
              , initMazes               = []
              , initEncountMap          = Map.empty
              , initRoomBattleMap       = rbMap
              , initRoomDefine          = []
              , initEventMap            = evMap
              , initEventMapDir         = evMapDir
              , initEventInspect        = evInspect
              , initCastleReturnEvent   = mCastleRet
              , initMazeEvents          = evDB
              , initEnemies             = enemyDB
              , initSpells              = spellDB
              , initItems               = itemDB
              , initScenarioFormulas    = smFormulas scMeta
              , initEncKey              = smEncKey scMeta
              }
            baseS = initScenario initS homeMachine
            finalS = baseS
              { mazes = \fz -> case Map.lookup fz mazeMap of
                  Nothing -> return Nothing
                  Just md -> do
                    fn <- switchL (mdName md)
                    activePatches <- filterM (\fp -> do
                      v <- evFlag (fpFlagIndex fp)
                      return (v >= fpMinValue fp)) (mdFlagPatches md)
                    let mz = applyFlagPatches activePatches (buildBaseMaze md)
                    return $ Just (fn, mdBounds md, mz)
              , encountMap = \(cx, cy, cz) -> do
                  md <- Map.lookup cz mazeMap
                  matchEncounter cx cy (mdEncounters md)
              }
            initW = InitWorld
              { initGuideOn         = True
              , initStatusOn        = True
              , initWorldOption     = defaultWorldOption
              , initParty           = smInitialParty scMeta
              , initPlace           = InCastle
              , initRoomBattled     = []
              , initPartyLight      = 0
              , initPartyLight'     = 0
              , initPartyParamDelta = []
              , initInTavernMember  = smInitialTavern scMeta
              , initInMazeMember    = []
              , initShopItems       = smShopItems scMeta
              , initAllCharacters   = initChars
              }
            warns = validateScenarioData finalS initW
        return LoadedScenario
          { loadedScenario      = finalS
          , loadedInitWorld     = initW
          , loadedAssetManifest = assetM
          , loadedAudioManifest = audioM
          , loadedPackStore     = store
          , loadedPictureAAs    = customAAs
          , loadedWarnings      = warns
          }
  return parsed
  where
    toList' = foldr (:) []
    filterM _ [] = return []
    filterM p (x:xs) = do
      b <- p x
      rs <- filterM p xs
      return (if b then x:rs else rs)

-- ==========================================================================
-- Validator (Checks Broken ID References for Scenario Authors & AI)
-- ==========================================================================

validateScenarioData :: Scenario -> InitWorld -> [String]
validateScenarioData s iw = concat
  [ [ "Enemy #" ++ show (enemyID eid) ++ " references unknown fixed backEnemyID #" ++ show bid
    | (eid, edef) <- Map.toList (enemies s)
    , Enemy.withBackProb edef > 0
    , Just bid <- [readMaybe (show (Enemy.backEnemyID edef)) :: Maybe Int]
    , bid > 0
    , not (Map.member (EnemyID bid) (enemies s))
    ]
  , [ "EventMap at " ++ show coord ++ " references missing GameEventID #" ++ show (mazeEventID gid)
    | (coord, gid) <- Map.toList (eventMap s)
    , not (Map.member gid (mazeEvents s))
    ]
  , [ "EventMapDir at " ++ show pos ++ " references missing GameEventID #" ++ show (mazeEventID gid)
    | (pos, gid) <- Map.toList (eventMapDir s)
    , not (Map.member gid (mazeEvents s))
    ]
  , [ "EventInspect at " ++ show pos ++ " references missing GameEventID #" ++ show (mazeEventID gid)
    | (pos, gid) <- Map.toList (eventInspect s)
    , not (Map.member gid (mazeEvents s))
    ]
  , [ "castleReturnEventId references missing GameEventID #" ++ show (mazeEventID gid)
    | Just gid <- [castleReturnEvent s]
    , not (Map.member gid (mazeEvents s))
    ]
  , [ "Initial tavern/party references missing CharacterID #" ++ show (characterId cid)
    | cid <- initParty iw ++ initInTavernMember iw
    , not (Map.member cid (initAllCharacters iw))
    ]
  , [ "Shop references missing ItemID #" ++ show (itemId iid)
    | iid <- Map.keys (initShopItems iw)
    , not (Map.member iid (Engine.GameAuto.items s))
    ]
  , [ "Job " ++ Chara.jobID j ++ " learningSpells references missing SpellID #" ++ show (spellId sid)
    | j <- jobs s
    , (_, sids) <- Chara.learningSpells j
    , sid <- sids
    , not (Map.member sid (Engine.GameAuto.spells s))
    ]
  ]

-- ==========================================================================
-- PackStore JSON Reading Helpers
-- ==========================================================================

readJsonRequired :: PackStore -> FilePath -> IO (Either String Aeson.Value)
readJsonRequired store rel = do
  res <- packReadFile store rel
  return $ case res of
    Left  err -> Left err
    Right bs  -> case Aeson.eitherDecodeStrict bs of
      Left  jerr -> Left ("JSON parse error in " ++ rel ++ ": " ++ jerr)
      Right val  -> Right val

readJsonOptional :: PackStore -> FilePath -> IO (Either String (Maybe Aeson.Value))
readJsonOptional store rel = do
  res <- packReadFile store rel
  return $ case res of
    Left  _  -> Right Nothing
    Right bs -> case Aeson.eitherDecodeStrict bs of
      Left  jerr -> Left ("JSON parse error in " ++ rel ++ ": " ++ jerr)
      Right val  -> Right (Just val)

parseWith :: String -> (Aeson.Value -> AesonT.Parser a) -> Aeson.Value -> Either String a
parseWith tag p v = case AesonT.parseEither p v of
  Left  err -> Left ("Schema error in " ++ tag ++ ": " ++ err)
  Right x   -> Right x

-- ==========================================================================
-- Scenario Meta (scenario.json)
-- ==========================================================================

data ScenarioMeta = ScenarioMeta
  { smId            :: !String
  , smVersion       :: ![Int]
  , smEnterMsg      :: !String
  , smEncKey        :: !String
  , smOption        :: !ScenarioOption
  , smFormulas      :: !ScenarioFormulas
  , smShopItems     :: !(Map.Map ItemID Int)
  , smInitialParty  :: ![CharacterID]
  , smInitialTavern :: ![CharacterID]
  , smInitialChars  :: ![Aeson.Value]
  }

parseScenarioMeta :: Aeson.Value -> AesonT.Parser ScenarioMeta
parseScenarioMeta = Aeson.withObject "ScenarioMeta" $ \o -> do
  sid    <- o .: "id"
  ver    <- o .:? "version"             .!= [0, 1, 0, 0]
  emsg   <- o .:? "enteringMazeMessage" .!= ("\n\n  *** " ++ sid ++ " ***\n\n\n")
  ekey   <- o .:? "encKey"              .!= ""
  caps   <- o .:? "capabilities" >>= maybe (pure defaultCapabilities) parseCapabilities
  opt    <- o .:? "options"      >>= maybe (pure (defaultScenarioOpt caps)) (parseScenarioOpt caps)
  forms  <- o .:? "formulas"     >>= maybe (pure defaultFormulas) parseFormulas
  shop   <- o .:? "shopItems"    >>= maybe (pure Map.empty) parseShopMap
  iParty <- map CharacterID <$> (o .:? "initialParty" .!= [])
  iTav   <- map CharacterID <$> (o .:? "initialTavernMembers" .!= [])
  iChars <- o .:? "initialCharacters" .!= []
  pure ScenarioMeta
    { smId = sid, smVersion = ver, smEnterMsg = emsg, smEncKey = ekey
    , smOption = opt, smFormulas = forms, smShopItems = shop
    , smInitialParty = iParty, smInitialTavern = iTav, smInitialChars = iChars
    }

defaultScenarioOpt :: ScenarioCapabilities -> ScenarioOption
defaultScenarioOpt caps = ScenarioOption
  { enableEffectDumapic   = [Spell.OnlyCoord, Spell.ViewMap]
  , enableMinimapType     = [Disable, Normal, AlwaysN]
  , enableItemCompendium  = True
  , enableEnemyCompendium = True
  , scenarioCapabilities  = caps
  }

parseCapabilities :: Aeson.Value -> AesonT.Parser ScenarioCapabilities
parseCapabilities = Aeson.withObject "Capabilities" $ \o -> do
  uis   <- o .:? "uiModes"      .!= ["cui"]
  defUi <- o .:? "defaultUI"    .!= "cui"
  ins   <- o .:? "inputModes"   .!= ["direct_key", "cursor_menu"]
  defIn <- o .:? "defaultInput" .!= "direct_key"
  uiMs  <- mapM parseUI uis
  dUi   <- parseUI defUi
  inMs  <- mapM parseIn ins
  dIn   <- parseIn defIn
  pure ScenarioCapabilities
    { supportedUIModes    = if null uiMs then [UICui] else uiMs
    , defaultUIMode       = dUi
    , supportedInputModes = if null inMs then [DirectKey] else inMs
    , defaultInputMode    = dIn
    }
  where
    parseUI "cui"     = pure UICui
    parseUI "UICui"   = pure UICui
    parseUI "gui2d"   = pure UIGui2D
    parseUI "UIGui2D" = pure UIGui2D
    parseUI "gui3d"   = pure UIGui3D
    parseUI "UIGui3D" = pure UIGui3D
    parseUI other     = fail ("Unknown UIMode: " ++ other)
    parseIn "direct_key"  = pure DirectKey
    parseIn "DirectKey"   = pure DirectKey
    parseIn "cursor_menu" = pure CursorMenu
    parseIn "CursorMenu"  = pure CursorMenu
    parseIn other         = fail ("Unknown InputMode: " ++ other)

parseScenarioOpt :: ScenarioCapabilities -> Aeson.Value -> AesonT.Parser ScenarioOption
parseScenarioOpt caps = Aeson.withObject "ScenarioOptions" $ \o -> do
  dums <- o .:? "dumapicModes"    .!= ["OnlyCoord", "ViewMap"]
  mms  <- o .:? "minimapModes"    .!= ["Disable", "Normal", "AlwaysN"]
  ic   <- o .:? "itemCompendium"  .!= True
  ec   <- o .:? "enemyCompendium" .!= True
  dumT <- mapM (\s -> maybe (fail ("Bad dumapicMode: " ++ s)) pure (readMaybe s)) dums
  mmT  <- mapM (\s -> maybe (fail ("Bad minimapMode: " ++ s)) pure (readMaybe s)) mms
  pure ScenarioOption
    { enableEffectDumapic   = dumT
    , enableMinimapType     = mmT
    , enableItemCompendium  = ic
    , enableEnemyCompendium = ec
    , scenarioCapabilities  = caps
    }

parseFormulas :: Aeson.Value -> AesonT.Parser ScenarioFormulas
parseFormulas = Aeson.withObject "Formulas" $ \o ->
  ScenarioFormulas
    <$> (o .:? "invokeTrapInspectProb" .!= invokeTrapInspectProb defaultFormulas)
    <*> (o .:? "invokeTrapDisarmProb"  .!= invokeTrapDisarmProb  defaultFormulas)
    <*> (o .:? "fleeSucceedProb"       .!= fleeSucceedProb       defaultFormulas)
    <*> (o .:? "changeAlignmentProb"   .!= changeAlignmentProb   defaultFormulas)

parseShopMap :: Aeson.Value -> AesonT.Parser (Map.Map ItemID Int)
parseShopMap = Aeson.withObject "ShopItems" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    iid <- maybe (fail ("Bad shop item id: " ++ Key.toString k)) (pure . ItemID) (readMaybe (Key.toString k))
    cnt <- Aeson.parseJSON v
    pure (iid, cnt)
  pure (Map.fromList pairs)

parseInitCharacters :: SaveContext -> [Aeson.Value] -> Either String Chara.DB
parseInitCharacters ctx vals = do
  pairs <- forM vals $ \v -> decodeCharacterJson ctx (Aeson.encode v)
  Right (Map.fromList pairs)

-- ==========================================================================
-- Common Primitive Parsers
-- ==========================================================================

parseLang :: Aeson.Value -> AesonT.Parser (LanguageSet String)
parseLang (Aeson.String t) = let s = T.unpack t in pure (EnJp s s)
parseLang v = Aeson.withObject "LanguageSet" (\o -> do
  mEn <- o .:? "en"
  mJp <- o .:? "jp"
  case (mEn, mJp) of
    (Just e, Just j)  -> pure (EnJp e j)
    (Just e, Nothing) -> pure (En e)
    (Nothing, Just j) -> pure (Jp j)
    _                 -> pure (EnJp "" "")) v

parseLangList :: Aeson.Value -> AesonT.Parser (LanguageSet [String])
parseLangList = Aeson.withObject "LanguageSetList" $ \o ->
  EnJp <$> (o .:? "en" .!= []) <*> (o .:? "jp" .!= [])

parseFormula :: String -> Formula
parseFormula = parse'

parseParam :: Aeson.Value -> AesonT.Parser Parameter
parseParam = Aeson.withObject "Parameter" $ \o ->
  Parameter
    <$> (o .:? "str" .!= 0) <*> (o .:? "iq"  .!= 0) <*> (o .:? "pie" .!= 0)
    <*> (o .:? "vit" .!= 0) <*> (o .:? "agi" .!= 0) <*> (o .:? "luk" .!= 0)

parseAdParam :: Aeson.Value -> AesonT.Parser AdParam
parseAdParam = Aeson.withObject "AdParam" $ \o ->
  AdParam
    <$> (parseFormula <$> (o .:? "str" .!= "0"))
    <*> (parseFormula <$> (o .:? "iq"  .!= "0"))
    <*> (parseFormula <$> (o .:? "pie" .!= "0"))
    <*> (parseFormula <$> (o .:? "vit" .!= "0"))
    <*> (parseFormula <$> (o .:? "agi" .!= "0"))
    <*> (parseFormula <$> (o .:? "luk" .!= "0"))
    <*> (parseFormula <$> (o .:? "ac"  .!= "0"))
    <*> (o .:? "name" .!= "")

parseTerm :: Aeson.Value -> AesonT.Parser Term
parseTerm (Aeson.String "OnlyInBattle") = pure OnlyInBattle
parseTerm (Aeson.String "OnlyInMaze")   = pure OnlyInMaze
parseTerm v = Aeson.withObject "Term" (\o -> do
  k <- o .: "kind"
  case (k :: String) of
    "OnlyInBattle" -> pure OnlyInBattle
    "OnlyInMaze"   -> pure OnlyInMaze
    "TillPastTime" -> TillPastTime <$> (o .:? "turns" .!= 1)
    _              -> fail ("Unknown Term: " ++ k)) v

parseStatusError :: Aeson.Value -> AesonT.Parser StatusError
parseStatusError (Aeson.String "Silence")   = pure Silence
parseStatusError (Aeson.String "Sleep")     = pure Sleep
parseStatusError (Aeson.String "Paralysis") = pure Paralysis
parseStatusError (Aeson.String "Stoned")    = pure Stoned
parseStatusError (Aeson.String "Dead")      = pure Dead
parseStatusError (Aeson.String "Ash")       = pure Ash
parseStatusError (Aeson.String "Lost")      = pure Lost
parseStatusError (Aeson.String "Hidden")    = pure Hidden
parseStatusError (Aeson.String "Found")     = pure Found
parseStatusError v = Aeson.withObject "StatusError" (\o -> do
  k <- o .: "kind"
  case (k :: String) of
    "Silence"   -> pure Silence
    "Sleep"     -> pure Sleep
    "Paralysis" -> pure Paralysis
    "Stoned"    -> pure Stoned
    "Dead"      -> pure Dead
    "Ash"       -> pure Ash
    "Lost"      -> pure Lost
    "Poison"    -> Poison <$> (o .:? "level" .!= 1)
    "Fear"      -> Fear   <$> (o .:? "turns" .!= 1)
    "Drain"     -> Drain  <$> (o .:? "level" .!= 1)
    "Command"   -> Command <$> (o .:? "arg" .!= "")
    other       -> fail ("Unknown StatusError: " ++ other)) v

parsePictureInf :: Aeson.Value -> AesonT.Parser PictureInf
parsePictureInf Aeson.Null = pure Null
parsePictureInf (Aeson.Number n) = pure (Single (PictureID (round n)))
parsePictureInf v = Aeson.withObject "PictureInf" (\o -> do
  k <- o .:? "kind" .!= ("Single" :: String)
  case k of
    "Null"   -> pure Null
    "Single" -> Single . PictureID <$> (o .: "id")
    "Trans"  -> Trans <$> (o .: "dx") <*> (o .: "dy") <*> (o .: "pic" >>= parsePictureInf)
    "Clip"   -> Clip  <$> (o .: "base" >>= parsePictureInf) <*> (o .: "mask" >>= parsePictureInf)
    "Xor"    -> Xor   <$> (o .: "a" >>= parsePictureInf) <*> (o .: "b" >>= parsePictureInf)
    "Diff"   -> Diff  <$> (o .: "a" >>= parsePictureInf) <*> (o .: "b" >>= parsePictureInf)
    "List"   -> List  <$> (o .: "layers" >>= mapM parsePictureInf)
    other    -> fail ("Unknown PictureInf kind: " ++ other)) v

parseEnemyLine :: String -> AesonT.Parser EnemyLine
parseEnemyLine "L1" = pure L1
parseEnemyLine "L2" = pure L2
parseEnemyLine "L3" = pure L3
parseEnemyLine "L4" = pure L4
parseEnemyLine s    = fail ("Unknown EnemyLine: " ++ s)

parseDirection :: String -> AesonT.Parser Direction
parseDirection "N" = pure N
parseDirection "E" = pure E
parseDirection "S" = pure S
parseDirection "W" = pure W
parseDirection s   = fail ("Unknown Direction: " ++ s)

parseFace :: String -> AesonT.Parser Face
parseFace "Wall"       = pure Wall
parseFace "Door"       = pure Door
parseFace "SecretDoor" = pure SecretDoor
parseFace "Passage"    = pure Passage
parseFace s            = fail ("Unknown Face: " ++ s)

parseNotice :: String -> AesonT.Parser Notice
parseNotice "Dark"  = pure Dark
parseNotice "Up"    = pure Up
parseNotice "Down"  = pure Down
parseNotice "Stone" = pure Stone
parseNotice s       = fail ("Unknown Notice: " ++ s)

parseCoord :: Aeson.Value -> AesonT.Parser Coord
parseCoord v = do
  xs <- Aeson.parseJSON v
  case xs of
    [cx, cy, cz] -> pure (cx, cy, cz)
    _            -> fail "Coord must be [x, y, z]"

parsePosition :: Aeson.Value -> AesonT.Parser Position
parsePosition = Aeson.withObject "Position" $ \o ->
  Position
    <$> (o .:? "direction" .!= "N" >>= parseDirection)
    <*> (o .:? "x" .!= 0)
    <*> (o .:? "y" .!= 0)
    <*> (o .:? "z" .!= 0)

-- ==========================================================================
-- Races & Jobs (races.json / jobs.json)
-- ==========================================================================

parseRace :: Aeson.Value -> AesonT.Parser Chara.Race
parseRace = Aeson.withObject "Race" $ \o ->
  Chara.Race
    <$> (o .: "id")
    <*> (o .: "name" >>= parseLang)
    <*> (o .: "initialParam" >>= parseParam)
    <*> (o .: "maxParam"     >>= parseParam)
    <*> (parseFormula <$> (o .:? "initialBonus" .!= "1d6"))

parseJob :: Aeson.Value -> AesonT.Parser Chara.Job
parseJob = Aeson.withObject "Job" $ \o -> do
  jid     <- o .: "id"
  jname   <- o .: "name" >>= parseLang
  alStrs  <- o .:? "alignments" .!= ["G", "N", "E"]
  aligns  <- mapM (\s -> maybe (fail ("Bad alignment: " ++ s)) pure (readMaybe s)) alStrs
  cmdRaw  <- o .:? "battleCommands" .!= []
  cmds    <- mapM parseBattleCommand cmdRaw
  insp    <- parseFormula <$> (o .:? "inspectTrapAbility" .!= "agi")
  disarm  <- parseFormula <$> (o .:? "disarmTrapAbility"  .!= "agi")
  needP   <- o .:? "needParam" >>= maybe (pure emptyParam) parseParam
  baseW   <- o .:? "baseWeapon" >>= maybe (pure defaultBaseWeapon) parseWeaponAttr
  ftc     <- parseFormula <$> (o .:? "fightTryCount" .!= "1")
  fhb     <- parseFormula <$> (o .:? "fightHitBonus" .!= "lv/5")
  bac     <- parseFormula <$> (o .:? "baseAC"        .!= "10")
  idCh    <- fmap parseFormula <$> (o .:? "identifyItemChance")
  exps    <- o .: "lvupExps"
  hpf     <- parseFormula <$> (o .: "hpFormula")
  mpM     <- map parseFormula <$> (o .:? "mpMage"   .!= [])
  mpP     <- map parseFormula <$> (o .:? "mpPriest" .!= [])
  learnR  <- o .:? "learningSpells" .!= []
  learns  <- mapM parseLearning learnR
  pure Chara.Job
    { Chara.jobID = jid, Chara.jobName = jname, Chara.enableAlignments = aligns
    , Chara.enableBattleCommands = cmds, Chara.inspectTrapAbility = insp
    , Chara.disarmTrapAbility = disarm, Chara.needParameter = needP
    , Chara.baseWeaponAttr = baseW, Chara.fightTryCount = ftc
    , Chara.fightHitBonus = fhb, Chara.baseAC = bac
    , Chara.identifyItemChance = idCh, Chara.lvupExps = exps
    , Chara.hpFormula = hpf, Chara.mpFormula = (mpM, mpP)
    , Chara.learningSpells = learns
    }
  where
    defaultBaseWeapon = Item.WeaponAttr [L1, L2] [] (parseFormula "1d2") [] [] [] (EnJp [] []) Item.ToSingle
    parseLearning = Aeson.withObject "LearningSpell" $ \lo ->
      (,) <$> (parseFormula <$> (lo .: "formula")) <*> (map SpellID <$> (lo .: "spells"))

parseBattleCommand :: Aeson.Value -> AesonT.Parser Chara.BattleCommand
parseBattleCommand (Aeson.String "Fight")   = pure Chara.Fight
parseBattleCommand (Aeson.String "Spell")   = pure Chara.Spell
parseBattleCommand (Aeson.String "Hide")    = pure Chara.Hide
parseBattleCommand (Aeson.String "Ambush")  = pure Chara.Ambush
parseBattleCommand (Aeson.String "Run")     = pure Chara.Run
parseBattleCommand (Aeson.String "Parry")   = pure Chara.Parry
parseBattleCommand (Aeson.String "UseItem") = pure Chara.UseItem
parseBattleCommand v = Aeson.withObject "BattleCommand" (\o -> do
  k <- o .: "kind"
  case (k :: String) of
    "Dispell"    -> Chara.Dispell . parseFormula <$> (o .: "formula")
    "EnableWhen" -> Chara.EnableWhen <$> (o .: "cmd" >>= parseBattleCommand) <*> (parseFormula <$> (o .: "when"))
    other        -> fail ("Unknown BattleCommand: " ++ other)) v

-- ==========================================================================
-- Spells (spells.json)
-- ==========================================================================

parseSpellDB :: Aeson.Value -> AesonT.Parser Spell.DB
parseSpellDB = Aeson.withArray "Spells" $ \arr -> do
  pairs <- forM (foldr (:) [] arr) $ Aeson.withObject "Spell" $ \o -> do
    sid   <- SpellID <$> (o .: "id")
    nm    <- o .: "name"
    kStr  <- o .: "kind"
    k     <- case (kStr :: String) of
               "M" -> pure Spell.M
               "P" -> pure Spell.P
               _   -> fail ("Unknown spell kind: " ++ kStr)
    slv   <- o .: "lv"
    attrs <- map EffectLabel <$> (o .:? "attrLabels" .!= [])
    tStr  <- o .: "target"
    tgt   <- maybe (fail ("Unknown spell target: " ++ tStr)) pure (readMaybe tStr)
    eff   <- o .: "effect" >>= parseSpellEffect
    enS   <- o .:? "enableIn" .!= ["InBattle"]
    enIn  <- mapM (\s -> maybe (fail ("Unknown CastPlace: " ++ s)) pure (readMaybe s)) enS
    info  <- o .:? "information" >>= maybe (pure (EnJp "" "")) parseLang
    pure (sid, Spell.Define nm k slv attrs tgt eff enIn info)
  pure (Map.fromList pairs)

parseSpellEffect :: Aeson.Value -> AesonT.Parser Spell.Effect
parseSpellEffect = Aeson.withObject "SpellEffect" $ \o -> do
  k <- o .: "kind"
  case (k :: String) of
    "Damage"        -> Spell.Damage . parseFormula <$> (o .: "formula")
    "Cure"          -> Spell.Cure <$> (parseFormula <$> (o .:? "formula" .!= "0"))
                                  <*> (o .:? "cureStatuses" .!= [] >>= mapM parseStatusError)
    "Resurrection"  -> Spell.Resurrection
                         <$> (parseFormula <$> (o .:? "formula" .!= "1"))
                         <*> (o .:? "targets" .!= [] >>= mapM (Aeson.withObject "ResT" $ \ro ->
                               (,) <$> (ro .: "status" >>= parseStatusError) <*> (parseFormula <$> (ro .: "prob"))))
    "ChangeParam"   -> Spell.ChangeParam
                         <$> (o .: "adParam" >>= parseAdParam)
                         <*> (o .: "term"    >>= parseTerm)
                         <*> (o .:? "message" >>= maybe (pure (EnJp "" "")) parseLang)
    "AddStatusError" -> Spell.AddStatusError
                          <$> (o .: "entries" >>= mapM (Aeson.withObject "AddSE" $ \so ->
                                (,,) <$> (so .: "status" >>= parseStatusError)
                                     <*> (parseFormula <$> (so .: "prob"))
                                     <*> (so .:? "message" >>= maybe (pure (EnJp "" "")) parseLang)))
    "AddLight"      -> Spell.AddLight <$> (o .: "time") <*> (o .:? "super" .!= False)
    "CheckLocation" -> do
      m <- o .:? "mode" .!= ("ViewMap" :: String)
      Spell.CheckLocation <$> maybe (fail ("Bad CheckLocationType: " ++ m)) pure (readMaybe m)
    "MoveLocation"  -> do
      m <- o .:? "mode" .!= ("ViewMap" :: String)
      Spell.MoveLocation <$> maybe (fail ("Bad CheckLocationType: " ++ m)) pure (readMaybe m)
    "IdentifyTrap"  -> Spell.IdentifyTrap . parseFormula <$> (o .: "formula")
    "Event"         -> Spell.Event . GameEventID <$> (o .: "eventId")
    other           -> fail ("Unknown Spell.Effect kind: " ++ other)

-- ==========================================================================
-- Items (items.json)
-- ==========================================================================

parseItemDB :: Aeson.Value -> AesonT.Parser Item.DB
parseItemDB = Aeson.withArray "Items" $ \arr -> do
  pairs <- forM (foldr (:) [] arr) $ Aeson.withObject "Item" $ \o -> do
    iid    <- ItemID <$> (o .: "id")
    nm     <- o .: "name" >>= parseLang
    unm    <- o .:? "nameUndetermined" >>= maybe (pure nm) parseLang
    itStr  <- o .:? "itemType" .!= ("Misc" :: String)
    itType <- case itStr of
                "Misc"  -> pure Item.Misc
                "Equip" -> pure Item.Equip
                _       -> fail ("Unknown itemType: " ++ itStr)
    useEff <- o .:? "usingEffect" >>= maybe (pure Nothing) (fmap Just . parseItemUseEffect)
    spEff  <- o .:? "spEffect"    >>= maybe (pure Nothing) (fmap Just . parseItemUseEffect)
    attrs  <- o .:? "attributes"  .!= [] >>= mapM parseItemAttr
    eqObj  <- o .:? "equip"       >>= maybe (pure Nothing) (fmap Just . parseEquipObject)
    val    <- o .:? "valueInShop" .!= 0
    enEq   <- o .:? "enableToEquip" >>= maybe (pure Item.All) parseUserType
    enUse  <- o .:? "enableToUse"   >>= maybe (pure Item.All) parseUserType
    ilv    <- o .:? "itemLv"      .!= 1
    infoT  <- o .:? "description" >>= maybe (pure (EnJp "" "")) parseLang
    infoP  <- o .:? "picture"     >>= maybe (pure Null) parsePictureInf
    pure (iid, Item.Define nm unm itType useEff spEff attrs eqObj val enEq enUse ilv (infoT, infoP))
  pure (Map.fromList pairs)

parseItemUseEffect :: Aeson.Value -> AesonT.Parser (Item.Effect, (Int, Item.WhenBroken))
parseItemUseEffect = Aeson.withObject "ItemUseEffect" $ \o -> do
  k   <- o .: "kind"
  eff <- case (k :: String) of
           "EqSpell" -> Item.EqSpell . SpellID <$> (o .: "spellId")
           "Happens" -> Item.Happens . GameEventID <$> (o .: "eventId")
           other     -> fail ("Unknown item effect kind: " ++ other)
  bp  <- o .:? "breakProb" .!= 0
  wb  <- o .:? "whenBroken" >>= maybe (pure Item.Lost) parseWhenBroken
  pure (eff, (bp, wb))
  where
    parseWhenBroken (Aeson.String "Lost") = pure Item.Lost
    parseWhenBroken v = Aeson.withObject "WhenBroken" (\wo ->
      Item.ChangeTo <$> (ItemInf <$> (ItemID <$> (wo .: "itemId")) <*> (wo .:? "identified" .!= True))) v

parseItemAttr :: Aeson.Value -> AesonT.Parser Item.Attribute
parseItemAttr (Aeson.String "CantDrop") = pure Item.CantDrop
parseItemAttr (Aeson.String "Cursed")   = pure Item.Cursed
parseItemAttr v = Aeson.withObject "ItemAttribute" (\o -> do
  k <- o .: "kind"
  case (k :: String) of
    "CantDrop" -> pure Item.CantDrop
    "Cursed"   -> pure Item.Cursed
    "Heal"     -> Item.Heal <$> (o .: "amount") <*> (o .:? "onlyWhenEquip" .!= True)
    other      -> fail ("Unknown Item.Attribute: " ++ other)) v

parseUserType :: Aeson.Value -> AesonT.Parser Item.UserType
parseUserType (Aeson.String "All") = pure Item.All
parseUserType v                    = Item.Only <$> Aeson.parseJSON v

parseEquipObject :: Aeson.Value -> AesonT.Parser Item.EquipObject
parseEquipObject = Aeson.withObject "EquipObject" $ \o -> do
  slot <- o .: "slot"
  base <- parseEquipBaseAttr (Aeson.Object o)
  case (slot :: String) of
    "Weapon"    -> Item.Weapon base <$> parseWeaponAttr (Aeson.Object o)
    "Shield"    -> pure (Item.Shield base)
    "Helmet"    -> pure (Item.Helmet base)
    "Armour"    -> pure (Item.Armour base)
    "Gauntlet"  -> pure (Item.Gauntlet base)
    "Accessory" -> pure (Item.Accessory base)
    other       -> fail ("Unknown equip slot: " ++ other)

parseEquipBaseAttr :: Aeson.Value -> AesonT.Parser Item.EquipBaseAttr
parseEquipBaseAttr = Aeson.withObject "EquipBaseAttr" $ \o ->
  Item.EquipBaseAttr
    <$> (parseFormula <$> (o .:? "ac" .!= "0"))
    <*> (parseFormula <$> (o .:? "st" .!= "0"))
    <*> (parseFormula <$> (o .:? "at" .!= "0"))
    <*> (map EnemyLabel <$> (o .:? "resistLabels" .!= []))
    <*> (o .:? "resistError"    .!= [] >>= mapM parseResistError)
    <*> (o .:? "vsEffectLabels" .!= [] >>= mapM parseVsEffect)

parseWeaponAttr :: Aeson.Value -> AesonT.Parser Item.WeaponAttr
parseWeaponAttr = Aeson.withObject "WeaponAttr" $ \o -> do
  tf   <- o .:? "targetF" .!= ["L1", "L2"] >>= mapM parseEnemyLine
  tb   <- o .:? "targetB" .!= []           >>= mapM parseEnemyLine
  dmg  <- parseFormula <$> (o .:? "damage" .!= "1d4")
  dbl  <- map EnemyLabel  <$> (o .:? "doubleLabels" .!= [])
  atr  <- map EffectLabel <$> (o .:? "attrLabels"   .!= [])
  ase  <- o .:? "addStatusErrors" .!= [] >>= mapM parseAddStatusError
  msgs <- o .:? "attackMessages" >>= maybe (pure (EnJp ["strikes"] ["攻撃した"])) parseLangList
  rngS <- o .:? "targetRange" .!= ("ToSingle" :: String)
  rng  <- maybe (fail ("Unknown targetRange: " ++ rngS)) pure (readMaybe rngS)
  pure (Item.WeaponAttr tf tb dmg dbl atr ase msgs rng)

parseResistError :: Aeson.Value -> AesonT.Parser (StatusError, Formula)
parseResistError = Aeson.withObject "ResistError" $ \o ->
  (,) <$> (o .: "status" >>= parseStatusError) <*> (parseFormula <$> (o .: "prob"))

parseVsEffect :: Aeson.Value -> AesonT.Parser (EffectLabel, Formula)
parseVsEffect = Aeson.withObject "VsEffect" $ \o ->
  (,) <$> (EffectLabel <$> (o .: "label")) <*> (parseFormula <$> (o .: "formula"))

parseAddStatusError :: Aeson.Value -> AesonT.Parser (Formula, StatusError, [EffectLabel])
parseAddStatusError = Aeson.withObject "AddStatusError" $ \o ->
  (,,) <$> (parseFormula <$> (o .: "prob"))
       <*> (o .: "status" >>= parseStatusError)
       <*> (map EffectLabel <$> (o .:? "labels" .!= []))

-- ==========================================================================
-- Enemies (enemies.json)
-- ==========================================================================

parseEnemyDB :: Aeson.Value -> AesonT.Parser Enemy.DB
parseEnemyDB = Aeson.withArray "Enemies" $ \arr -> do
  pairs <- forM (foldr (:) [] arr) $ Aeson.withObject "Enemy" $ \o -> do
    eid   <- EnemyID <$> (o .: "id")
    nm    <- o .: "name" >>= parseLang
    unm   <- o .:? "nameUndetermined" >>= maybe (pure nm) parseLang
    pic   <- o .:? "pic"              >>= maybe (pure Null) parsePictureInf
    upic  <- o .:? "picUndetermined"  >>= maybe (pure Null) parsePictureInf
    elv   <- o .:? "lv"               .!= 1
    hpf   <- parseFormula <$> (o .:? "hpFormula" .!= "1d4")
    epar  <- o .:? "param"            >>= maybe (pure (Enemy.param Enemy.emptyDefine)) parseParam
    eac   <- o .:? "ac"               .!= 10
    eexp  <- o .:? "exp"              .!= 10
    frp   <- o .:? "friendlyProb"     .!= 0
    occ   <- parseFormula <$> (o .:? "numOfOccurrences" .!= "1")
    hpt   <- o .:? "healPerTurn"      .!= 0
    mfp   <- o .:? "moveFrontProb"    .!= 0
    resE  <- o .:? "resistError"      .!= [] >>= mapM parseResistError
    vsE   <- o .:? "vsEffectLabels"   .!= [] >>= mapM parseVsEffect
    atrs  <- map EnemyLabel <$> (o .:? "attrLabels" .!= [])
    acts  <- o .:? "actions"          .!= [] >>= mapM parseEnemyAction
    drops <- o .:? "dropItem"         .!= [] >>= mapM (Aeson.withObject "Drop" $ \do' ->
               (,) <$> (do' .: "prob") <*> (parseFormula <$> (do' .: "itemId")))
    gold  <- parseFormula <$> (o .:? "dropGold" .!= "0")
    wbp   <- o .:? "withBackProb"     .!= 0
    bid   <- parseFormula <$> (o .:? "backEnemyID" .!= "0")
    enRun <- o .:? "enableRun"        .!= True
    bgm   <- o .:? "enemyBGM"
    pure (eid, Enemy.emptyDefine
      { Enemy.name = nm, Enemy.nameUndetermined = unm
      , Enemy.pic = pic, Enemy.picUndetermined = upic
      , Enemy.lv = elv, Enemy.hpFormula = hpf, Enemy.param = epar, Enemy.ac = eac
      , Enemy.exp = eexp, Enemy.friendlyProb = frp, Enemy.numOfOccurrences = occ
      , Enemy.healPerTurn = hpt, Enemy.moveFrontProb = mfp
      , Enemy.resistError = resE, Enemy.vsEffectLabels = vsE, Enemy.attrLabels = atrs
      , Enemy.actions = if null acts then [Enemy.Run] else acts
      , Enemy.dropItem = drops, Enemy.dropGold = gold
      , Enemy.withBackProb = wbp, Enemy.backEnemyID = bid
      , Enemy.enableRun = enRun, Enemy.enemyBGM = bgm
      })
  pure (Map.fromList pairs)

parseEnemyAction :: Aeson.Value -> AesonT.Parser Enemy.Action
parseEnemyAction (Aeson.String "Run") = pure Enemy.Run
parseEnemyAction v = Aeson.withObject "EnemyAction" (\o -> do
  k <- o .: "kind"
  case (k :: String) of
    "Fight"     -> Enemy.Fight
                     <$> (o .:? "count"  .!= 1)
                     <*> (parseFormula <$> (o .: "damage"))
                     <*> (parseFormula <$> (o .:? "target" .!= "1d3"))
                     <*> (o .:? "addStatusErrors" .!= [] >>= mapM parseAddStatusError)
    "Spelling"  -> Enemy.Spelling  . parseFormula <$> (o .: "spellId")
    "Breath"    -> Enemy.Breath    <$> (parseFormula <$> (o .: "damage"))
                                   <*> (map EffectLabel <$> (o .:? "labels" .!= []))
    "CallBakup" -> Enemy.CallBakup . parseFormula <$> (o .: "prob")
    "Run"       -> pure Enemy.Run
    other       -> fail ("Unknown Enemy.Action: " ++ other)) v

-- ==========================================================================
-- Events (events.json)
-- ==========================================================================

parseEventsFile :: Aeson.Value
                -> AesonT.Parser (GE.DB, Map.Map Coord GameEventID, Map.Map Position GameEventID, Map.Map Position GameEventID, Maybe GameEventID)
parseEventsFile = Aeson.withObject "EventsFile" $ \o -> do
  defsRaw <- o .:? "events"              .!= []
  emRaw   <- o .:? "eventMap"            .!= []
  emdRaw  <- o .:? "eventMapDir"         .!= []
  emiRaw  <- o .:? "eventInspect"        .!= []
  mCreRaw <- o .:? "castleReturnEventId"
  defs <- forM defsRaw $ Aeson.withObject "EventDefEntry" $ \eo ->
            (,) <$> (GameEventID <$> (eo .: "id")) <*> (eo .: "body" >>= parseGameEvent)
  em   <- forM emRaw $ Aeson.withObject "EventMapEntry" $ \eo ->
            (,) <$> (eo .: "coord" >>= parseCoord) <*> (GameEventID <$> (eo .: "eventId"))
  emd  <- forM emdRaw $ Aeson.withObject "EventMapDirEntry" $ \eo ->
            (,) <$> (eo .: "position" >>= parsePosition) <*> (GameEventID <$> (eo .: "eventId"))
  emi  <- forM emiRaw $ Aeson.withObject "EventInspectEntry" $ \eo ->
            (,) <$> (eo .: "position" >>= parsePosition) <*> (GameEventID <$> (eo .: "eventId"))
  pure (Map.fromList defs, Map.fromList em, Map.fromList emd, Map.fromList emi, GameEventID <$> mCreRaw)

parseTargetType :: String -> AesonT.Parser GE.TargetType
parseTargetType "Leader" = pure GE.Leader
parseTargetType "All"    = pure GE.All
parseTargetType s        = fail ("Unknown TargetType: " ++ s)

parseGameEvent :: Aeson.Value -> AesonT.Parser GE.Define
parseGameEvent = Aeson.withObject "GameEvent" $ \o -> do
  k <- o .: "kind"
  case (k :: String) of
    "ReturnCastle"    -> pure GE.ReturnCastle
    "MoveTo"          -> GE.MoveTo        <$> (o .: "coord" >>= parseCoord)
    "StairsToUpper"   -> GE.StairsToUpper <$> (o .: "coord" >>= parseCoord)
    "StairsToLower"   -> GE.StairsToLower <$> (o .: "coord" >>= parseCoord)
    "Message"         -> GE.Message <$> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf)
    "MessageTime"     -> GE.MessageTime <$> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "ms")
    "FlashMessage"    -> GE.FlashMessage <$> (o .: "text" >>= parseLang)
    "FlashMessageTime"-> GE.FlashMessageTime <$> (o .: "text" >>= parseLang) <*> (o .: "ms")
    "Select"          -> GE.Select <$> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseBranch)
    "Ask"             -> GE.Ask    <$> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseBranch)
    "SelectC"         -> GE.SelectC <$> (o .: "text" >>= parseLang) <*> (o .: "cmd" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseBranch)
    "AskC"            -> GE.AskC    <$> (o .: "text" >>= parseLang) <*> (o .: "cmd" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseBranch)
    "MessageT"        -> GE.MessageT     <$> (o .: "targetIndex") <*> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf)
    "MessageTimeT"    -> GE.MessageTimeT <$> (o .: "targetIndex") <*> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "ms")
    "SelectT"         -> GE.SelectT      <$> (o .: "targetIndex") <*> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseBranch)
    "AskT"            -> GE.AskT         <$> (o .: "targetIndex") <*> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseBranch)
    "SelectItem"      -> GE.SelectItem   <$> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "branches" >>= mapM parseItemBranch)
    "SelectRandom"    -> GE.SelectRandom <$> (o .: "count") <*> (o .: "text" >>= parseLang) <*> (o .:? "pic" >>= mapM parsePictureInf) <*> (o .: "choices" >>= mapM parseRandomChoice)
    "Switch"          -> GE.Switch <$> (o .: "cases" >>= mapM parseSwitchCase)
    "GetItem"         -> GE.GetItem <$> (o .:? "target" .!= "Leader" >>= parseTargetType)
                                    <*> (parseFormula <$> (o .: "itemId"))
                                    <*> (o .:? "identified" .!= True)
                                    <*> (o .:? "onResult" .!= [] >>= mapM parseGameEvent)
    "LostItem"        -> GE.LostItem <$> (o .:? "target" .!= "Leader" >>= parseTargetType)
                                     <*> (parseFormula <$> (o .: "itemId"))
                                     <*> (o .:? "onResult" .!= [] >>= mapM parseGameEvent)
    "StripItems"      -> GE.StripItems <$> (o .:? "target" .!= "All" >>= parseTargetType)
                                       <*> (o .:? "includeDead" .!= False)
    "GetGold"         -> GE.GetGold  <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (parseFormula <$> (o .: "amount"))
    "LostGold"        -> GE.LostGold <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (parseFormula <$> (o .: "amount")) <*> (o .:? "onResult" .!= [] >>= mapM parseGameEvent)
    "SetGold"         -> GE.SetGold  <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (parseFormula <$> (o .: "amount"))
    "ChangeHP"        -> GE.ChangeHP <$> (o .:? "target" .!= "All"    >>= parseTargetType) <*> (parseFormula <$> (o .: "amount"))
    "ChangeMP"        -> GE.ChangeMP <$> (o .:? "target" .!= "All"    >>= parseTargetType)
                                     <*> (o .: "spellKind" >>= parseSpellKind)
                                     <*> (o .: "levels")
                                     <*> (parseFormula <$> (o .: "amount"))
    "ChangeLevel"     -> GE.ChangeLevel <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (parseFormula <$> (o .: "delta"))
    "ChangeJob"       -> GE.ChangeJob   <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "jobId")
    "LearningSpell"   -> GE.LearningSpell <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (parseFormula <$> (o .: "spellId"))
    "ForgetSpell"     -> GE.ForgetSpell   <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (SpellID <$> (o .: "spellId"))
    "GiveTitle"       -> GE.GiveTitle     <$> (o .:? "target" .!= "All"    >>= parseTargetType) <*> (o .: "title" >>= parseLang)
    "RemoveTitle"     -> GE.RemoveTitle   <$> (o .:? "target" .!= "All"    >>= parseTargetType) <*> (o .: "title" >>= parseLang)
    "ChangeEventFlag" -> GE.ChangeEventFlag <$> (o .: "index") <*> (parseFormula <$> (o .: "value"))
    "ChangeLeader"    -> do
      ps <- o .: "pos"
      case (ps :: String) of
        "F1" -> pure (GE.ChangeLeader F1)
        "F2" -> pure (GE.ChangeLeader F2)
        "F3" -> pure (GE.ChangeLeader F3)
        "B4" -> pure (GE.ChangeLeader B4)
        "B5" -> pure (GE.ChangeLeader B5)
        "B6" -> pure (GE.ChangeLeader B6)
        _    -> fail ("Bad PartyPos: " ++ ps)
    "StartBattle"     -> GE.StartBattle <$> (parseFormula <$> (o .: "enemyId"))
                                        <*> (o .:? "onWin" >>= maybe (pure GE.End) parseGameEvent)
                                        <*> (o .:? "onRun" >>= maybe (pure GE.End) parseGameEvent)
    "DismissEnemies"  -> GE.DismissEnemies <$> (o .:? "withRewards" .!= False)
    "PlaySoundEffect" -> GE.PlaySoundEffect <$> (o .: "id" >>= parseSEType)
    "PlayBGM"         -> do
      lp  <- o .:? "loop" .!= True
      bid <- o .: "id"
      pure (GE.PlayBGM (parseBGMType lp bid))
    "AsSpell"         -> GE.AsSpell . SpellID <$> (o .: "spellId")
    "ApplySpellEffect" -> do
      tStr <- o .: "target"
      tgt  <- maybe (fail ("Bad Spell.TargetType: " ++ tStr)) pure (readMaybe tStr)
      eff  <- o .: "effect" >>= parseSpellEffect
      pure (GE.ApplySpellEffect tgt eff)
    "LocateInMaze"    -> GE.LocateInMaze <$> (o .: "noTargetMsg" >>= parseLang) <*> (o .: "promptMsg" >>= parseLang)
    "Reference"       -> GE.Reference . GameEventID <$> (o .: "eventId")
    "Events"          -> GE.Events <$> (o .: "steps" >>= mapM parseGameEvent)
    "End"             -> pure GE.End
    "Escape"          -> pure GE.Escape
    other             -> fail ("Unknown GameEvent kind: " ++ other)
  where
    parseBranch = Aeson.withObject "Branch" $ \bo ->
      (,) <$> (bo .: "match") <*> (bo .: "event" >>= parseGameEvent)
    parseItemBranch = Aeson.withObject "ItemBranch" $ \bo ->
      (,) <$> (fmap parseFormula <$> (bo .:? "itemId")) <*> (bo .: "event" >>= parseGameEvent)
    parseRandomChoice = Aeson.withObject "RandomChoice" $ \co ->
      (,) <$> (co .: "label" >>= parseLang) <*> (co .: "event" >>= parseGameEvent)
    parseSwitchCase = Aeson.withObject "SwitchCase" $ \co ->
      (,) <$> (co .: "when" >>= parseCondition) <*> (co .: "event" >>= parseGameEvent)
    parseSpellKind "M" = pure Spell.M
    parseSpellKind "P" = pure Spell.P
    parseSpellKind s   = fail ("Unknown Spell.Kind: " ++ s)
    parseSEType "NoSE"            = pure NoSE
    parseSEType "Walk"            = pure Walk
    parseSEType "TurnLeftOrRight" = pure TurnLeftOrRight
    parseSEType "HitWall"         = pure HitWall
    parseSEType "KickDoor"        = pure KickDoor
    parseSEType "Spelled"         = pure Spelled
    parseSEType "FightHitToP"     = pure FightHitToP
    parseSEType "FightHitToE"     = pure FightHitToE
    parseSEType "SpellHitToP"     = pure SpellHitToP
    parseSEType "SpellHitToE"     = pure SpellHitToE
    parseSEType s                 = pure (EventSE s)
    parseBGMType _  "Ambient"   = Ambient
    parseBGMType _  "TurnOff"   = TurnOff
    parseBGMType _  "Encounter" = Encounter
    parseBGMType _  "WinBattle" = WinBattle
    parseBGMType _  "LevelUp"   = LevelUp
    parseBGMType _  "AllDead"   = AllDead
    parseBGMType lp s           = if lp then EventBGM s else EventBGMOnce s

parseCondition :: Aeson.Value -> AesonT.Parser GE.Condition
parseCondition (Aeson.String "Otherwise") = pure GE.Otherwise
parseCondition v = Aeson.withObject "Condition" (\o -> do
  k <- o .: "kind"
  case (k :: String) of
    "Otherwise"              -> pure GE.Otherwise
    "PartyHasItem"           -> GE.PartyHasItem <$> (ItemID <$> (o .: "itemId")) <*> (o .:? "identified" .!= True)
    "PartyHasTitle"          -> GE.PartyHasTitle <$> (o .: "title" >>= parseLang)
    "PartyExistAlignment"    -> GE.PartyExistAlignment    <$> (o .: "alignments" >>= mapM parseAlign)
    "PartyNotExistAlignment" -> GE.PartyNotExistAlignment <$> (o .: "alignments" >>= mapM parseAlign)
    "PartyPositionIs"        -> GE.PartyPositionIs        <$> (o .: "positions"  >>= mapM parsePosition)
    "LeaderKnowSpell"        -> GE.LeaderKnowSpell . SpellID <$> (o .: "spellId")
    "AnyOneKnowSpell"        -> GE.AnyOneKnowSpell . SpellID <$> (o .: "spellId")
    "LeaderIsJobOf"          -> GE.LeaderIsJobOf <$> (o .: "jobs")
    "AnyOneIsJobOf"          -> GE.AnyOneIsJobOf <$> (o .: "jobs")
    "FormulaCheckParty"      -> GE.FormulaCheckParty  . parseFormula <$> (o .: "formula")
    "FormulaCheckLeader"     -> GE.FormulaCheckLeader . parseFormula <$> (o .: "formula")
    "And"                    -> GE.And <$> (o .: "conditions" >>= mapM parseCondition)
    "Or"                     -> GE.Or  <$> (o .: "conditions" >>= mapM parseCondition)
    other                    -> fail ("Unknown Condition kind: " ++ other)) v
  where
    parseAlign s = maybe (fail ("Bad Alignment: " ++ s)) pure (readMaybe s)

-- ==========================================================================
-- Mazes (Finite ASCII Maps, Infinite Procedural Generators & Flag Patches!)
-- ==========================================================================

data MazeGenerator
  = PeriodicPillars
      { ppPeriodX       :: !Int
      , ppPeriodY       :: !Int
      , ppPillarNotices :: ![Notice]
      , ppOverrides     :: !(Map.Map Coord2D Grid)
      }
  | PeriodicSolidPillars
      { pspPeriodX      :: !Int
      , pspPeriodY      :: !Int
      , pspExclude      :: !(Set.Set Coord2D)
      , pspNotices      :: !(Map.Map Coord2D [Notice])
      }

data FlagPatch = FlagPatch
  { fpFlagIndex  :: !Int
  , fpMinValue   :: !Int
  , fpX          :: !Int
  , fpY          :: !Int
  , fpSetFaces   :: ![(Direction, Face)]
  , fpSetNotices :: !(Maybe [Notice])
  }

data EncounterRule = EncounterRule
  { erMaxDist :: !(Maybe Int)
  , erMinX    :: !(Maybe Int)
  , erMaxX    :: !(Maybe Int)
  , erMinY    :: !(Maybe Int)
  , erMaxY    :: !(Maybe Int)
  , erProb    :: !Int
  , erEnemies :: ![EnemyID]
  }

data RoomBattleEntry = RoomBattleEntry
  { rbX       :: !Int
  , rbY       :: !Int
  , rbProb    :: !Int
  , rbEnemies :: ![EnemyID]
  }

data MazeDef = MazeDef
  { mdZ           :: !Int
  , mdName        :: !(LanguageSet String)
  , mdBounds      :: !(Maybe (Coord2D, Size2D))
  , mdLines       :: ![String]
  , mdGenerator   :: !(Maybe MazeGenerator)
  , mdFlagPatches :: ![FlagPatch]
  , mdEncounters  :: ![EncounterRule]
  , mdRoomBattles :: ![RoomBattleEntry]
  , mdTheme       :: !(Maybe String)
  }

parseMazeDef :: Aeson.Value -> AesonT.Parser MazeDef
parseMazeDef = Aeson.withObject "MazeDef" $ \o -> do
  fz      <- o .: "z"
  nm      <- o .: "name" >>= parseLang
  isInf   <- o .:? "infinite" .!= False
  bounds  <- if isInf then pure Nothing else do
    orig <- o .: "origin"
    sz   <- o .: "size"
    case (orig :: [Int], sz :: [Int]) of
      ([ox, oy], [sw, sh]) -> pure (Just ((ox, oy), (sw, sh)))
      _ -> fail "Finite maze requires origin: [x,y] and size: [w,h]"
  ls      <- o .:? "lines"       .!= []
  gen     <- o .:? "generator"   >>= mapM parseGenerator
  patches <- o .:? "flagPatches" .!= [] >>= mapM parseFlagPatch
  encs    <- o .:? "encounters"  .!= [] >>= mapM parseEncounterRule
  rbs     <- o .:? "roomBattles" .!= [] >>= mapM parseRoomBattle
  thm     <- o .:? "theme"
  pure (MazeDef fz nm bounds ls gen patches encs rbs thm)

parseGenerator :: Aeson.Value -> AesonT.Parser MazeGenerator
parseGenerator = Aeson.withObject "MazeGenerator" $ \o -> do
  typ <- o .: "type"
  case (typ :: String) of
    "periodic_pillars" -> do
      px   <- o .:? "periodX" .!= 5
      py   <- o .:? "periodY" .!= 5
      pns  <- o .:? "pillarNotices" .!= ["Up"] >>= mapM parseNotice
      ovRs <- o .:? "overrides" .!= []
      ovs  <- forM ovRs $ Aeson.withObject "Override" $ \oo -> do
        ox  <- oo .: "x"
        oy  <- oo .: "y"
        fN  <- oo .:? "N" .!= "Passage" >>= parseFace
        fE  <- oo .:? "E" .!= "Passage" >>= parseFace
        fS  <- oo .:? "S" .!= "Passage" >>= parseFace
        fW  <- oo .:? "W" .!= "Passage" >>= parseFace
        nts <- oo .:? "notices" .!= []  >>= mapM parseNotice
        pure ((ox, oy), Grid (fN, fE, fS, fW) nts)
      pure (PeriodicPillars (max 1 px) (max 1 py) pns (Map.fromList ovs))
    "periodic_solid_pillars" -> do
      px  <- o .:? "periodX" .!= 5
      py  <- o .:? "periodY" .!= 5
      exs <- o .:? "exclude" .!= [] >>= mapM parseCoord2D
      nts <- o .:? "landmarkNotices" .!= [] >>= mapM (Aeson.withObject "LandmarkNotice" $ \lo ->
               (,) <$> ((,) <$> (lo .: "x") <*> (lo .: "y"))
                   <*> (lo .: "notices" >>= mapM parseNotice))
      pure (PeriodicSolidPillars (max 1 px) (max 1 py) (Set.fromList exs) (Map.fromList nts))
    other -> fail ("Unknown maze generator type: " ++ other)
  where
    parseCoord2D v = do
      xs <- Aeson.parseJSON v
      case xs of
        [cx, cy] -> pure (cx, cy)
        _        -> fail "Coord2D must be [x, y]"

parseFlagPatch :: Aeson.Value -> AesonT.Parser FlagPatch
parseFlagPatch = Aeson.withObject "FlagPatch" $ \o -> do
  fi  <- o .: "flagIndex"
  mv  <- o .:? "minValue" .!= 1
  px  <- o .: "x"
  py  <- o .: "y"
  fsO <- o .:? "setFaces" .!= Aeson.Object KM.empty
  fs  <- Aeson.withObject "setFaces" (\km ->
           forM (KM.toList km) $ \(k, v) -> do
             d <- parseDirection (Key.toString k)
             f <- Aeson.parseJSON v >>= parseFace
             pure (d, f)) fsO
  nts <- o .:? "setNotices" >>= mapM (mapM parseNotice)
  pure (FlagPatch fi mv px py fs nts)

parseEncounterRule :: Aeson.Value -> AesonT.Parser EncounterRule
parseEncounterRule = Aeson.withObject "EncounterRule" $ \o ->
  EncounterRule
    <$> (o .:? "maxDist")
    <*> (o .:? "minX") <*> (o .:? "maxX")
    <*> (o .:? "minY") <*> (o .:? "maxY")
    <*> (o .:? "prob" .!= 5)
    <*> (map EnemyID <$> (o .: "enemies"))

parseRoomBattle :: Aeson.Value -> AesonT.Parser RoomBattleEntry
parseRoomBattle = Aeson.withObject "RoomBattle" $ \o ->
  RoomBattleEntry <$> (o .: "x") <*> (o .: "y") <*> (o .:? "prob" .!= 75) <*> (map EnemyID <$> (o .: "enemies"))

buildBaseMaze :: MazeDef -> Maze
buildBaseMaze md = case (mdBounds md, mdGenerator md) of
  (Just (orig, sz), _) -> fromText (mdLines md) orig sz
  (Nothing, Just (PeriodicPillars px py pns ovs)) -> \(cx, cy) ->
    case Map.lookup (cx, cy) ovs of
      Just g  -> g
      Nothing ->
        if cx `mod` px == 0 && cy `mod` py == 0
          then Grid (Passage, Passage, Passage, Passage) pns
          else Grid (Passage, Passage, Passage, Passage) []
  (Nothing, Just (PeriodicSolidPillars px py exs ntsMap)) -> \(cx, cy) ->
    let isPillar p@(ix, iy) = ix `mod` px == 0 && iy `mod` py == 0 && not (Set.member p exs)
    in if isPillar (cx, cy)
         then Grid (Wall, Wall, Wall, Wall) [Stone]
         else
           let faceTo c = if isPillar c then Wall else Passage
               fn = faceTo (cx, cy + 1)
               fe = faceTo (cx + 1, cy)
               fs = faceTo (cx, cy - 1)
               fw = faceTo (cx - 1, cy)
               ns = Map.findWithDefault [] (cx, cy) ntsMap
           in Grid (fn, fe, fs, fw) ns
  _ -> const (Grid (Passage, Passage, Passage, Passage) [])

applyFlagPatches :: [FlagPatch] -> Maze -> Maze
applyFlagPatches [] mz = mz
applyFlagPatches patches mz = \(cx, cy) ->
  let base = mz (cx, cy)
      matching = [ p | p <- patches, fpX p == cx && fpY p == cy ]
  in foldl applyOne base matching
  where
    applyOne (Grid (fn, fe, fs, fw) nts) fp =
      let fn' = fromMaybe fn (lookup N (fpSetFaces fp))
          fe' = fromMaybe fe (lookup E (fpSetFaces fp))
          fs' = fromMaybe fs (lookup S (fpSetFaces fp))
          fw' = fromMaybe fw (lookup W (fpSetFaces fp))
          nts' = fromMaybe nts (fpSetNotices fp)
      in Grid (fn', fe', fs', fw') nts'

matchEncounter :: Int -> Int -> [EncounterRule] -> Maybe (Int, [EnemyID])
matchEncounter _ _ [] = Nothing
matchEncounter cx cy (r:rs)
  | okDist && okMinX && okMaxX && okMinY && okMaxY = Just (erProb r, erEnemies r)
  | otherwise = matchEncounter cx cy rs
  where
    okDist = maybe True (\d -> abs cx + abs cy < d) (erMaxDist r)
    okMinX = maybe True (cx >=) (erMinX r)
    okMaxX = maybe True (cx <=) (erMaxX r)
    okMinY = maybe True (cy >=) (erMinY r)
    okMaxY = maybe True (cy <=) (erMaxY r)

-- ==========================================================================
-- Assets & Audio Manifests (assets.json / audio.json)
-- ==========================================================================

emptyAudioOverlay :: AudioManifest
emptyAudioOverlay = AudioManifest Map.empty Map.empty Map.empty Map.empty Map.empty

parseAssetManifest :: Aeson.Value -> AesonT.Parser AssetManifest
parseAssetManifest = Aeson.withObject "AssetManifest" $ \o -> do
  bgO  <- o .:? "backgrounds"   .!= Aeson.Object KM.empty
  thO  <- o .:? "dungeonThemes" .!= Aeson.Object KM.empty
  bgs  <- Aeson.withObject "backgrounds" (\km ->
            forM (KM.toList km) $ \(k, v) -> do
              aid <- parseBgAssetKey (Key.toString k)
              ent <- parseVisualEntry v
              pure (aid, ent)) bgO
  thms <- Aeson.withObject "dungeonThemes" (\km ->
            forM (KM.toList km) $ \(k, v) -> do
              dt <- parseDungeonTheme v
              pure (Key.toString k, dt)) thO
  pure AssetManifest
    { amVisuals       = Map.fromList bgs
    , amDungeonThemes = Map.fromList thms
    , amFloorThemes   = Map.empty
    }
  where
    parseBgAssetKey "castle"           = pure BgCastle
    parseBgAssetKey "tavern"           = pure BgTavern
    parseBgAssetKey "inn"              = pure BgInn
    parseBgAssetKey "trading_post"     = pure BgTradingPost
    parseBgAssetKey "temple"           = pure BgTemple
    parseBgAssetKey "edge_of_town"     = pure BgEdgeOfTown
    parseBgAssetKey "training_grounds" = pure BgTrainingGrounds
    parseBgAssetKey "annihilation"     = pure BgAnnihilation
    parseBgAssetKey other              = pure (CustomVisualAsset other)
    parseVisualEntry = Aeson.withObject "VisualEntry" $ \vo ->
      VisualAssetEntry <$> (vo .:? "cui") <*> (vo .:? "image") <*> (vo .:? "layers" .!= [])
    parseDungeonTheme = Aeson.withObject "DungeonTheme" $ \to ->
      DungeonTheme
        <$> (to .:? "wall"       .!= "")
        <*> (to .:? "floor"      .!= "")
        <*> (to .:? "ceiling"    .!= "")
        <*> (to .:? "door"       .!= "")
        <*> (to .:? "secretDoor" .!= "")
        <*> (to .:? "stairsUp"   .!= "")
        <*> (to .:? "stairsDown" .!= "")
        <*> (to .:? "fogColor"   .!= "#000000")
        <*> (to .:? "fogNear"    .!= 1.5)
        <*> (to .:? "fogFar"     .!= 6.0)

parseAudioManifest :: Aeson.Value -> AesonT.Parser AudioManifest
parseAudioManifest = Aeson.withObject "AudioManifest" $ \o -> do
  defs  <- o .:? "bgmDefaults"   .!= Aeson.Object KM.empty >>= parseBgmMap
  flrs  <- o .:? "bgmMazeFloors" .!= Aeson.Object KM.empty >>= parseIntBgmMap
  boss  <- o .:? "bgmBattleBoss" .!= Aeson.Object KM.empty >>= parseEnemyBgmMap
  evs   <- o .:? "bgmEvents"     .!= Aeson.Object KM.empty >>= parseBgmMap
  ses   <- o .:? "se"            .!= Aeson.Object KM.empty >>= parseSeMap
  pure (AudioManifest defs flrs boss evs ses)
  where
    parseBgmSpec (Aeson.String fp) = pure (BgmSpec (T.unpack fp) True 300)
    parseBgmSpec v = Aeson.withObject "BgmSpec" (\so ->
      BgmSpec <$> (so .: "file") <*> (so .:? "loop" .!= True) <*> (so .:? "fadeMs" .!= 300)) v
    parseBgmMap = Aeson.withObject "BgmMap" $ \km ->
      Map.fromList <$> forM (KM.toList km) (\(k, v) -> (,) (Key.toString k) <$> parseBgmSpec v)
    parseIntBgmMap = Aeson.withObject "IntBgmMap" $ \km ->
      Map.fromList <$> forM (KM.toList km) (\(k, v) -> do
        i <- maybe (fail ("Bad floor int key: " ++ Key.toString k)) pure (readMaybe (Key.toString k))
        sp <- parseBgmSpec v
        pure (i, sp))
    parseEnemyBgmMap = Aeson.withObject "EnemyBgmMap" $ \km ->
      Map.fromList <$> forM (KM.toList km) (\(k, v) -> do
        i <- maybe (fail ("Bad enemy int key: " ++ Key.toString k)) (pure . EnemyID) (readMaybe (Key.toString k))
        sp <- parseBgmSpec v
        pure (i, sp))
    parseSeMap = Aeson.withObject "SeMap" $ \km ->
      Map.fromList <$> forM (KM.toList km) (\(k, v) -> (,) (Key.toString k) <$> Aeson.parseJSON v)
