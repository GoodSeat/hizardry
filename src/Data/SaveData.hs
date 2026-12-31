{-# LANGUAGE OverloadedStrings #-}
module Data.SaveData
  ( currentSaveSchemaVersion
  , saveMagic
  , SaveContext(..)
  , saveWorldJson
  , loadWorldJson
  , saveWorldJsonWithKey
  , loadWorldJsonWithKey
  , encodeSaveBytes
  , decodeSaveBytes
  , encodeWorldJson
  , decodeWorldJson
  , encodeCharacterJson
  , decodeCharacterJson
  , migrateSaveValue
  ) where

import PreludeL
import Control.Applicative ((<|>))
import Control.Monad (forM, when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=), (.:), (.:?), (.!=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.List (find)
import qualified Data.Map as Map
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time (getCurrentTime, formatTime, defaultTimeLocale)
import Data.Word (Word64)
import System.Directory (renameFile, removeFile, doesFileExist)
import System.IO.Error (tryIOError)
import System.Random (mkStdGen, randomIO)
import Text.Read (readMaybe)

import Data.Primitive
import Data.Maze
import Data.ScenarioPack (decryptBlob, encryptBlob)
import qualified Data.Characters as Character
import qualified Data.Spells as Spell
import Data.World

-- ==========================================================================
-- Constants & Context
-- ==========================================================================

currentSaveSchemaVersion :: Int
currentSaveSchemaVersion = 1

-- | 8-byte magic header identifying an encrypted Hizardry save file.
saveMagic :: BS.ByteString
saveMagic = "HIZSAV1\n"

-- | Scenario master-data context used to serialize/resolve ID references
--   without embedding static Job/Race definitions inside save files.
data SaveContext = SaveContext
  { saveScenarioName    :: !String
  , saveScenarioVersion :: ![Int]
  , saveRaces           :: ![Character.Race]
  , saveJobs            :: ![Character.Job]
  , saveValidItemIds    :: !(Set.Set ItemID)  -- ^ Empty set skips item-ID filtering
  , saveValidSpellIds   :: !(Set.Set SpellID) -- ^ Empty set skips spell-ID filtering
  }

-- ==========================================================================
-- File I/O (Atomic JSON Save & Load)
-- ==========================================================================

-- | Save World as plain UTF-8 JSON with atomic temp-file replacement.
saveWorldJson :: SaveContext -> World -> FilePath -> IO (World, Seed)
saveWorldJson = saveWorldJsonWithKey ""

-- | Save World with optional encryption driven by @encKey@:
--   empty key saves plain UTF-8 JSON; non-empty key writes a MAC-verified @HIZSAV1@ blob.
saveWorldJsonWithKey :: String -> SaveContext -> World -> FilePath -> IO (World, Seed)
saveWorldJsonWithKey encKey ctx w path = do
  r    <- randomIO
  salt <- randomIO :: IO Word64
  now  <- getCurrentTime
  let ts      = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
      payload = encodeSaveBytes encKey salt (encodeWorldJson ctx r (Just ts) w)
      tmpPath = path ++ ".tmp"
  BS.writeFile tmpPath payload
  renameRes <- tryIOError (renameFile tmpPath path)
  case renameRes of
    Right () -> return ()
    Left  _  -> do
      -- Fallback for environments where renameFile doesn't overwrite existing file
      exists <- doesFileExist path
      when exists (removeFile path)
      renameFile tmpPath path
  return (w { randomGen = mkStdGen r }, r)

-- | Load World from plain UTF-8 JSON save format.
loadWorldJson :: SaveContext -> FilePath -> IO (Either String (World, Seed))
loadWorldJson = loadWorldJsonWithKey ""

-- | Load World from either an encrypted @HIZSAV1@ save (using @encKey@) or a
--   backward-compatible plain UTF-8 JSON save file.
--   Uses strict ByteString read so the file handle is closed immediately on Windows.
loadWorldJsonWithKey :: String -> SaveContext -> FilePath -> IO (Either String (World, Seed))
loadWorldJsonWithKey encKey ctx path = do
  rawRes <- tryIOError (BS.readFile path)
  case rawRes of
    Left  e   -> return $ Left ("Failed to read save file: " ++ show e)
    Right raw -> return (decodeSaveBytes encKey raw >>= decodeWorldJson ctx)

-- | Wrap JSON bytes in @HIZSAV1@ encryption when @encKey@ is non-empty, or emit plain UTF-8 JSON.
encodeSaveBytes :: String -> Word64 -> LBS.ByteString -> BS.ByteString
encodeSaveBytes encKey salt jsonLbs
  | null encKey = LBS.toStrict jsonLbs
  | otherwise   = encryptBlob saveMagic encKey salt (LBS.toStrict jsonLbs)

-- | Automatically detect and unwrap @HIZSAV1@ encrypted saves, while still accepting legacy plain JSON.
decodeSaveBytes :: String -> BS.ByteString -> Either String LBS.ByteString
decodeSaveBytes encKey raw
  | saveMagic `BS.isPrefixOf` raw =
      if null encKey
        then Left "Save file is encrypted (HIZSAV1), but scenario encKey is empty."
        else LBS.fromStrict <$> decryptBlob saveMagic encKey raw
  | otherwise = Right (LBS.fromStrict raw)

-- ==========================================================================
-- Pure Encode / Decode
-- ==========================================================================

encodeWorldJson :: SaveContext -> Seed -> Maybe String -> World -> LBS.ByteString
encodeWorldJson ctx seed mSavedAt w =
  Aeson.encode $ Aeson.object $
    [ "schemaVersion"   .= currentSaveSchemaVersion
    , "scenarioName"    .= saveScenarioName ctx
    , "scenarioVersion" .= saveScenarioVersion ctx
    ]
    ++ maybe [] (\ts -> ["savedAt" .= ts]) mSavedAt
    ++ [ "world" .= encodeWorldObj seed w ]

decodeWorldJson :: SaveContext -> LBS.ByteString -> Either String (World, Seed)
decodeWorldJson ctx raw = do
  val0 <- Aeson.eitherDecode raw
  val1 <- migrateSaveValue val0
  AesonT.parseEither (parseRoot ctx) val1

-- ==========================================================================
-- Schema Version Migration Pipeline
-- ==========================================================================

-- | Stepwise migration hook for JSON save files across schema versions.
migrateSaveValue :: Aeson.Value -> Either String Aeson.Value
migrateSaveValue val = do
  ver <- AesonT.parseEither (Aeson.withObject "SaveRoot" (\o -> o .:? "schemaVersion" .!= 1)) val
  if ver < 1 then
    Left ("Invalid save schemaVersion: " ++ show ver)
  else if ver > currentSaveSchemaVersion then
    Left ("Save file schemaVersion " ++ show ver
          ++ " is newer than supported version " ++ show currentSaveSchemaVersion)
  else
    stepMigrate ver val
  where
    stepMigrate v cur
      | v == currentSaveSchemaVersion = Right cur
      | otherwise = Left ("Missing migration step from schemaVersion " ++ show v)

-- ==========================================================================
-- World Serialization
-- ==========================================================================

encodeWorldObj :: Seed -> World -> Aeson.Value
encodeWorldObj seed w = Aeson.object
  [ "randomSeed"      .= seed
  , "guideOn"         .= guideOn w
  , "statusOn"        .= statusOn w
  , "debugMode"       .= debugMode w
  , "globalTime"      .= globalTime w
  , "worldOption"     .= encodeWorldOption (worldOption w)
  , "place"           .= encodePlace (place w)
  , "party"           .= map characterId (party w)
  , "inTavernMember"  .= map characterId (inTavernMember w)
  , "inMazeMember"    .= [ Aeson.object ["characterId" .= characterId cid, "position" .= encodePosition pos]
                         | (cid, pos) <- inMazeMember w ]
  , "partyLight"      .= partyLight w
  , "partyLightSuper" .= partyLight' w
  , "partyParamDelta" .= map encodeTimedParamChange (partyParamDelta w)
  , "roomBattled"     .= map encodeCoord (roomBattled w)
  , "visitHistory"    .= [ encodeCoord c | (c, True) <- Map.toList (visitHistory w) ]
  , "shopItems"       .= Aeson.Object (KM.fromList [ (Key.fromString (show (itemId iid)), Aeson.toJSON cnt)
                                                   | (iid, cnt) <- Map.toList (shopItems w) ])
  , "eventFlags"      .= encodeSparseEventFlags (eventFlags w)
  , "npcMemories"     .= encodeNpcMemories (npcMemories w)
  , "itemCompendium"  .= Aeson.Object (KM.fromList
                           [ (Key.fromString (show (itemId iid))
                             , Aeson.object ["identified" .= isId, "obtained" .= cnt])
                           | (iid, (isId, cnt)) <- Map.toList (itemCompendium w) ])
  , "enemyCompendium" .= Aeson.Object (KM.fromList
                           [ (Key.fromString (show (enemyID eid))
                             , Aeson.object ["determined" .= isDet, "encountered" .= enc, "defeated" .= def])
                           | (eid, (isDet, enc, def)) <- Map.toList (enemyCompendium w) ])
  , "characters"      .= [ encodeCharacterValue cid ch | (cid, ch) <- Map.toList (allCharacters w) ]
  ]

parseRoot :: SaveContext -> Aeson.Value -> AesonT.Parser (World, Seed)
parseRoot ctx = Aeson.withObject "SaveRoot" $ \root -> do
  wObj <- root .: "world"
  parseWorldObj ctx wObj

parseWorldObj :: SaveContext -> Aeson.Value -> AesonT.Parser (World, Seed)
parseWorldObj ctx = Aeson.withObject "World" $ \o -> do
  seed      <- o .:? "randomSeed"      .!= 0
  guide     <- o .:? "guideOn"         .!= True
  status    <- o .:? "statusOn"        .!= True
  dbg       <- o .:? "debugMode"       .!= False
  gTime     <- o .:? "globalTime"      .!= 0
  optVal    <- o .:? "worldOption"
  wOpt      <- maybe (pure defaultWorldOption) parseWorldOption optVal
  plVal     <- o .:? "place"
  pl        <- maybe (pure InCastle) parsePlace plVal
  pParty    <- map CharacterID <$> (o .:? "party" .!= [])
  pTavern   <- map CharacterID <$> (o .:? "inTavernMember" .!= [])
  pMazeRaw  <- o .:? "inMazeMember"    .!= ([] :: [Aeson.Value])
  pMaze     <- mapM parseInMazeMember pMazeRaw
  pLight    <- o .:? "partyLight"      .!= 0
  pLight'   <- o .:? "partyLightSuper" .!= 0
  pDeltaRaw <- o .:? "partyParamDelta" .!= ([] :: [Aeson.Value])
  pDelta    <- mapM parseTimedParamChange pDeltaRaw
  pRoomRaw  <- o .:? "roomBattled"     .!= ([] :: [Aeson.Value])
  pRoom     <- mapM parseCoord pRoomRaw
  -- Accept both "visitHistory" and legacy typo "visitHitory"
  mVisit1   <- o .:? "visitHistory"
  mVisit2   <- o .:? "visitHitory"
  let visitRaw = fromMaybe [] (mVisit1 <|> mVisit2)
  visitCoords <- mapM parseCoord visitRaw
  let visitMap = Map.fromList [(c, True) | c <- visitCoords]
  shopVal   <- o .:? "shopItems"
  shopMap   <- maybe (pure Map.empty) parseShopItems shopVal
  flagsVal  <- o .:? "eventFlags"
  flags     <- maybe (pure IntMap.empty) parseSparseEventFlags flagsVal
  memVal    <- o .:? "npcMemories"
  npcMemMap <- maybe (pure Map.empty) parseNpcMemories memVal
  icVal     <- o .:? "itemCompendium"
  icMap     <- maybe (pure Map.empty) parseItemCompendium icVal
  ecVal     <- o .:? "enemyCompendium"
  ecMap     <- maybe (pure Map.empty) parseEnemyCompendium ecVal
  charsRaw  <- o .:? "characters"      .!= ([] :: [Aeson.Value])
  charPairs <- mapM (parseCharacterPair ctx) charsRaw
  let charDB = Map.fromList charPairs
  pure (World
    { randomGen       = mkStdGen seed
    , guideOn         = guide
    , statusOn        = status
    , worldOption     = wOpt
    , party           = pParty
    , place           = pl
    , roomBattled     = pRoom
    , partyLight      = pLight
    , partyLight'     = pLight'
    , partyParamDelta = pDelta
    , visitHistory    = visitMap
    , inTavernMember  = pTavern
    , inMazeMember    = pMaze
    , shopItems       = shopMap
    , allCharacters   = charDB
    , globalTime      = gTime
    , itemCompendium  = icMap
    , enemyCompendium = ecMap
    , eventFlags      = flags
    , npcMemories     = npcMemMap
    , debugMode       = dbg
    , debugMessage    = []
    , backUpSlotInfo  = []
    }, seed)

-- ==========================================================================
-- Character Serialization (ID-referenced, reusable for Scenario Transfer!)
-- ==========================================================================

encodeNpcMemories :: Map.Map String NpcMemory -> Aeson.Value
encodeNpcMemories mp = Aeson.Object $ KM.fromList
  [ ( Key.fromString nid
    , Aeson.object
        [ "summary"     .= nmSummary mem
        , "recentTurns" .= [ Aeson.object ["player" .= p, "npc" .= n]
                           | (p, n) <- nmRecentTurns mem ]
        ]
    )
  | (nid, mem) <- Map.toAscList mp
  ]

parseNpcMemories :: Aeson.Value -> AesonT.Parser (Map.Map String NpcMemory)
parseNpcMemories = Aeson.withObject "NpcMemories" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    mem <- Aeson.withObject "NpcMemory" (\mo -> do
      sm  <- mo .:? "summary" .!= ""
      trs <- mo .:? "recentTurns" .!= ([] :: [Aeson.Value])
      ts  <- mapM (Aeson.withObject "Turn" (\to ->
               (,) <$> (to .:? "player" .!= "") <*> (to .:? "npc" .!= ""))) trs
      pure (NpcMemory sm ts)) v
    pure (Key.toString k, mem)
  pure (Map.fromList pairs)

-- | Standalone JSON encoding of a single Character (for character transfer/tests).
encodeCharacterJson :: CharacterID -> Character.Character -> LBS.ByteString
encodeCharacterJson cid ch = Aeson.encode (encodeCharacterValue cid ch)

-- | Standalone JSON decoding of a single Character against a SaveContext.
decodeCharacterJson :: SaveContext -> LBS.ByteString -> Either String (CharacterID, Character.Character)
decodeCharacterJson ctx raw = do
  val <- Aeson.eitherDecode raw
  AesonT.parseEither (parseCharacterPair ctx) val

encodeCharacterValue :: CharacterID -> Character.Character -> Aeson.Value
encodeCharacterValue cid ch =
  let eqIdxs = safeEquipIndices (Character.items ch) (Character.equips ch)
  in Aeson.object
    [ "id"           .= characterId cid
    , "name"         .= Character.name ch
    , "raceId"       .= Character.raceID (Character.race ch)
    , "jobId"        .= Character.jobID (Character.job ch)
    , "alignment"    .= show (Character.alignment ch)
    , "age"          .= Character.age ch
    , "days"         .= Character.days ch
    , "lv"           .= Character.lv ch
    , "exp"          .= Character.exp ch
    , "gold"         .= Character.gold ch
    , "hp"           .= Character.hp ch
    , "maxhp"        .= Character.maxhp ch
    , "marks"        .= Character.marks ch
    , "rips"         .= Character.rips ch
    , "param"        .= encodeParam (Character.param ch)
    , "paramDelta"   .= map encodeTimedParamChange (Character.paramDelta ch)
    , "statusErrors" .= map encodeStatusError (Character.statusErrors ch)
    , "items"        .= map encodeItemInf (Character.items ch)
    , "equipIndices" .= eqIdxs
    , "spells"       .= map spellId (Character.spells ch)
    , "mp"           .= encodeMpPair (Character.mp ch)
    , "maxmp"        .= encodeMpPair (Character.maxmp ch)
    , "titles"       .= Character.titles ch
    ]

safeEquipIndices :: [ItemInf] -> [ItemInf] -> [Int]
safeEquipIndices = go 0
  where
    go _ _      []  = []
    go _ []     _   = []
    go i (x:xs) eqs
      | x `elem` eqs = i : go (i + 1) xs (deleteOne x eqs)
      | otherwise    = go (i + 1) xs eqs
    deleteOne _ [] = []
    deleteOne a (b:bs) = if a == b then bs else b : deleteOne a bs

parseCharacterPair :: SaveContext -> Aeson.Value -> AesonT.Parser (CharacterID, Character.Character)
parseCharacterPair ctx = Aeson.withObject "Character" $ \o -> do
  cid     <- CharacterID <$> (o .: "id")
  nm      <- o .: "name"
  rId     <- o .: "raceId"
  jId     <- o .: "jobId"
  raceDef <- case find (\r -> Character.raceID r == rId) (saveRaces ctx) of
               Just r  -> pure r
               Nothing -> fail ("Unknown raceId in save data: " ++ rId)
  jobDef  <- case find (\j -> Character.jobID j == jId) (saveJobs ctx) of
               Just j  -> pure j
               Nothing -> fail ("Unknown jobId in save data: " ++ jId)
  alStr   <- o .:? "alignment" .!= "N"
  align   <- parseAlignment alStr
  cAge    <- o .:? "age"    .!= 18
  cDays   <- o .:? "days"   .!= 0
  cLv     <- o .:? "lv"     .!= 1
  cExp    <- o .:? "exp"    .!= 0
  cGold   <- o .:? "gold"   .!= 0
  cHp     <- o .:? "hp"     .!= 1
  cMaxHp  <- o .:? "maxhp"  .!= cHp
  cMarks  <- o .:? "marks"  .!= 0
  cRips   <- o .:? "rips"   .!= 0
  pVal    <- o .:? "param"
  cParam  <- maybe (pure emptyParam) parseParam pVal
  pdRaw   <- o .:? "paramDelta"   .!= ([] :: [Aeson.Value])
  cPDelta <- mapM parseTimedParamChange pdRaw
  seRaw   <- o .:? "statusErrors" .!= ([] :: [Aeson.Value])
  cSE     <- mapM parseStatusError seRaw
  itRaw   <- o .:? "items"        .!= ([] :: [Aeson.Value])
  cItems0 <- mapM parseItemInf itRaw
  eqIdxs  <- o .:? "equipIndices" .!= ([] :: [Int])
  let validItemsSet = saveValidItemIds ctx
      isItemValid inf = Set.null validItemsSet || Set.member (itemID inf) validItemsSet
      indexed = [ (idx, inf) | (idx, inf) <- zip [0..] cItems0, isItemValid inf ]
      cItems  = map snd indexed
      cEquips = [ inf | (idx, inf) <- indexed, idx `elem` eqIdxs ]
  spIds0  <- map SpellID <$> (o .:? "spells" .!= ([] :: [Int]))
  let validSpSet = saveValidSpellIds ctx
      cSpells = if Set.null validSpSet then spIds0 else filter (`Set.member` validSpSet) spIds0
  mpVal   <- o .:? "mp"
  cMp     <- maybe (pure (replicate 7 0, replicate 7 0)) parseMpPair mpVal
  mmpVal  <- o .:? "maxmp"
  cMaxMp  <- maybe (pure cMp) parseMpPair mmpVal
  cTitles <- o .:? "titles" .!= []
  pure (cid, Character.Character
    { Character.name         = nm
    , Character.race         = raceDef
    , Character.age          = cAge
    , Character.days         = cDays
    , Character.lv           = cLv
    , Character.exp          = cExp
    , Character.gold         = cGold
    , Character.job          = jobDef
    , Character.alignment    = align
    , Character.hp           = cHp
    , Character.maxhp        = cMaxHp
    , Character.param        = cParam
    , Character.marks        = cMarks
    , Character.rips         = cRips
    , Character.statusErrors = cSE
    , Character.paramDelta   = cPDelta
    , Character.items        = cItems
    , Character.equips       = cEquips
    , Character.spells       = cSpells
    , Character.mp           = cMp
    , Character.maxmp        = cMaxMp
    , Character.titles       = cTitles
    })

-- ==========================================================================
-- Sub-types Encode / Decode
-- ==========================================================================

encodeWorldOption :: WorldOption -> Aeson.Value
encodeWorldOption o = Aeson.object
  [ "effectDumapic"    .= show (effectDumapic o)
  , "minimapType"      .= show (minimapType o)
  , "hpHealType"       .= show (hpHealType o)
  , "ignoreAlignment"  .= ignoreAlignment o
  , "switchSE"         .= switchSE o
  , "switchBGM"        .= switchBGM o
  , "waitTimeInBattle" .= waitTimeInBattle o
  , "language"         .= show (language o)
  , "preferredUI"      .= show (preferredUI o)
  , "preferredInput"   .= show (preferredInput o)
  ]

parseWorldOption :: Aeson.Value -> AesonT.Parser WorldOption
parseWorldOption = Aeson.withObject "WorldOption" $ \o -> do
  let d = defaultWorldOption
  edStr  <- o .:? "effectDumapic"
  mmStr  <- o .:? "minimapType"
  hpStr  <- o .:? "hpHealType"
  ignAl  <- o .:? "ignoreAlignment"  .!= ignoreAlignment d
  swSE   <- o .:? "switchSE"         .!= switchSE d
  swBGM  <- o .:? "switchBGM"        .!= switchBGM d
  wt     <- o .:? "waitTimeInBattle" .!= waitTimeInBattle d
  lngStr <- o .:? "language"
  uiStr  <- o .:? "preferredUI"
  inStr  <- o .:? "preferredInput"
  pure WorldOption
    { effectDumapic    = fromMaybe (effectDumapic d)  (edStr >>= readMaybe)
    , minimapType      = fromMaybe (minimapType d)    (mmStr >>= readMaybe)
    , hpHealType       = fromMaybe (hpHealType d)     (hpStr >>= readMaybe)
    , ignoreAlignment  = ignAl
    , switchSE         = swSE
    , switchBGM        = swBGM
    , waitTimeInBattle = wt
    , language         = fromMaybe (language d)       (lngStr >>= readMaybe)
    , preferredUI      = fromMaybe (preferredUI d)    (uiStr >>= parseUIMode)
    , preferredInput   = fromMaybe (preferredInput d) (inStr >>= parseInputMode)
    }

parseUIMode :: String -> Maybe UIMode
parseUIMode "UICui"   = Just UICui
parseUIMode "cui"     = Just UICui
parseUIMode "UIGui2D" = Just UIGui2D
parseUIMode "gui2d"   = Just UIGui2D
parseUIMode "UIGui3D" = Just UIGui3D
parseUIMode "gui3d"   = Just UIGui3D
parseUIMode s         = readMaybe s

parseInputMode :: String -> Maybe InputMode
parseInputMode "DirectKey"   = Just DirectKey
parseInputMode "direct_key"  = Just DirectKey
parseInputMode "CursorMenu"  = Just CursorMenu
parseInputMode "cursor_menu" = Just CursorMenu
parseInputMode s             = readMaybe s

encodePosition :: Position -> Aeson.Value
encodePosition p = Aeson.object
  [ "direction" .= show (direction p)
  , "x"         .= x p
  , "y"         .= y p
  , "z"         .= z p
  ]

parsePosition :: Aeson.Value -> AesonT.Parser Position
parsePosition = Aeson.withObject "Position" $ \o -> do
  dStr <- o .:? "direction" .!= "N"
  dir  <- maybe (fail ("Invalid direction: " ++ dStr)) pure (readMaybe dStr)
  px   <- o .:? "x" .!= 0
  py   <- o .:? "y" .!= 0
  pz   <- o .:? "z" .!= 0
  pure (Position dir px py pz)

encodeCoord :: Coord -> Aeson.Value
encodeCoord (cx, cy, cz) = Aeson.toJSON [cx, cy, cz]

parseCoord :: Aeson.Value -> AesonT.Parser Coord
parseCoord v = do
  xs <- Aeson.parseJSON v
  case xs of
    [cx, cy, cz] -> pure (cx, cy, cz)
    _            -> fail "Coord must be a 3-element integer array [x, y, z]"

encodePlace :: Place -> Aeson.Value
encodePlace pl = case pl of
  InCastle                      -> Aeson.object ["kind" .= ("InCastle" :: String)]
  Tavern                        -> Aeson.object ["kind" .= ("Tavern" :: String)]
  Inn                           -> Aeson.object ["kind" .= ("Inn" :: String)]
  TradingPost                   -> Aeson.object ["kind" .= ("TradingPost" :: String)]
  Temple                        -> Aeson.object ["kind" .= ("Temple" :: String)]
  InEdgeOfTown                  -> Aeson.object ["kind" .= ("InEdgeOfTown" :: String)]
  TrainingGrounds               -> Aeson.object ["kind" .= ("TrainingGrounds" :: String)]
  EnteringMaze                  -> Aeson.object ["kind" .= ("EnteringMaze" :: String)]
  TotalAnnihilation             -> Aeson.object ["kind" .= ("TotalAnnihilation" :: String)]
  InMaze pos                    -> Aeson.object ["kind" .= ("InMaze" :: String), "position" .= encodePosition pos]
  InBattle pos _                -> Aeson.object ["kind" .= ("InMaze" :: String), "position" .= encodePosition pos]
  FindTreasureChest pos opened  -> Aeson.object ["kind" .= ("FindTreasureChest" :: String), "position" .= encodePosition pos, "opened" .= opened]
  Camping pos ttl               -> Aeson.object ["kind" .= ("Camping" :: String), "position" .= encodePosition pos, "title" .= ttl]

parsePlace :: Aeson.Value -> AesonT.Parser Place
parsePlace = Aeson.withObject "Place" $ \o -> do
  k <- o .:? "kind" .!= ("InCastle" :: String)
  case k of
    "InCastle"            -> pure InCastle
    "Tavern"              -> pure Tavern
    "Gilgamesh'sTavern"   -> pure Tavern
    "Inn"                 -> pure Inn
    "Adventure'sInn"      -> pure Inn
    "TradingPost"         -> pure TradingPost
    "Boltac'sTradingPost" -> pure TradingPost
    "Temple"              -> pure Temple
    "TempleOfCant"        -> pure Temple
    "InEdgeOfTown"        -> pure InEdgeOfTown
    "TrainingGrounds"     -> pure TrainingGrounds
    "EnteringMaze"        -> pure EnteringMaze
    "TotalAnnihilation"   -> pure TotalAnnihilation
    "InMaze"              -> InMaze <$> (o .: "position" >>= parsePosition)
    "InBattle"            -> InMaze <$> (o .: "position" >>= parsePosition)
    "FindTreasureChest"   -> FindTreasureChest <$> (o .: "position" >>= parsePosition) <*> (o .:? "opened" .!= False)
    "Camping"             -> Camping <$> (o .: "position" >>= parsePosition) <*> (o .:? "title" .!= "")
    _                     -> pure InCastle

parseInMazeMember :: Aeson.Value -> AesonT.Parser (CharacterID, Position)
parseInMazeMember = Aeson.withObject "InMazeMember" $ \o -> do
  cid <- CharacterID <$> (o .: "characterId")
  pos <- o .: "position" >>= parsePosition
  pure (cid, pos)

encodeParam :: Parameter -> Aeson.Value
encodeParam p = Aeson.object
  [ "str" .= strength p
  , "iq"  .= iq p
  , "pie" .= piety p
  , "vit" .= vitality p
  , "agi" .= agility p
  , "luk" .= luck p
  ]

parseParam :: Aeson.Value -> AesonT.Parser Parameter
parseParam = Aeson.withObject "Parameter" $ \o ->
  Parameter
    <$> (o .:? "str" .!= 0)
    <*> (o .:? "iq"  .!= 0)
    <*> (o .:? "pie" .!= 0)
    <*> (o .:? "vit" .!= 0)
    <*> (o .:? "agi" .!= 0)
    <*> (o .:? "luk" .!= 0)

encodeTimedParamChange :: (Term, ParamChange) -> Aeson.Value
encodeTimedParamChange (term, pc) = Aeson.object
  [ "term"       .= encodeTerm term
  , "deltaParam" .= encodeParam (deltaParam pc)
  , "deltaAC"    .= deltaAC pc
  , "effectName" .= effectName pc
  ]

parseTimedParamChange :: Aeson.Value -> AesonT.Parser (Term, ParamChange)
parseTimedParamChange = Aeson.withObject "TimedParamChange" $ \o -> do
  term <- o .: "term" >>= parseTerm
  dp   <- o .:? "deltaParam" >>= maybe (pure emptyParam) parseParam
  dac  <- o .:? "deltaAC"    .!= 0
  nm   <- o .:? "effectName" .!= ""
  pure (term, ParamChange dp dac nm)

encodeTerm :: Term -> Aeson.Value
encodeTerm OnlyInBattle     = Aeson.object ["kind" .= ("OnlyInBattle" :: String)]
encodeTerm OnlyInMaze       = Aeson.object ["kind" .= ("OnlyInMaze" :: String)]
encodeTerm (TillPastTime n) = Aeson.object ["kind" .= ("TillPastTime" :: String), "turns" .= n]

parseTerm :: Aeson.Value -> AesonT.Parser Term
parseTerm = Aeson.withObject "Term" $ \o -> do
  k <- o .: "kind"
  case (k :: String) of
    "OnlyInBattle" -> pure OnlyInBattle
    "OnlyInMaze"   -> pure OnlyInMaze
    "TillPastTime" -> TillPastTime <$> (o .:? "turns" .!= 1)
    _              -> pure OnlyInBattle

encodeStatusError :: StatusError -> Aeson.Value
encodeStatusError se = case se of
  Command s -> Aeson.object ["kind" .= ("Command" :: String), "arg" .= s]
  Silence   -> Aeson.object ["kind" .= ("Silence" :: String)]
  Poison n  -> Aeson.object ["kind" .= ("Poison" :: String), "level" .= n]
  Fear n    -> Aeson.object ["kind" .= ("Fear" :: String), "turns" .= n]
  Sleep     -> Aeson.object ["kind" .= ("Sleep" :: String)]
  Hidden    -> Aeson.object ["kind" .= ("Hidden" :: String)]
  Found     -> Aeson.object ["kind" .= ("Found" :: String)]
  Drain n   -> Aeson.object ["kind" .= ("Drain" :: String), "level" .= n]
  Paralysis -> Aeson.object ["kind" .= ("Paralysis" :: String)]
  Stoned    -> Aeson.object ["kind" .= ("Stoned" :: String)]
  Dead      -> Aeson.object ["kind" .= ("Dead" :: String)]
  Ash       -> Aeson.object ["kind" .= ("Ash" :: String)]
  Lost      -> Aeson.object ["kind" .= ("Lost" :: String)]

parseStatusError :: Aeson.Value -> AesonT.Parser StatusError
parseStatusError = Aeson.withObject "StatusError" $ \o -> do
  k <- o .: "kind"
  case (k :: String) of
    "Command"   -> Command <$> (o .:? "arg" .!= "")
    "Silence"   -> pure Silence
    "Poison"    -> Poison <$> (o .:? "level" .!= 1)
    "Fear"      -> Fear <$> (o .:? "turns" .!= 1)
    "Sleep"     -> pure Sleep
    "Hidden"    -> pure Hidden
    "Found"     -> pure Found
    "Drain"     -> Drain <$> (o .:? "level" .!= 1)
    "Paralysis" -> pure Paralysis
    "Stoned"    -> pure Stoned
    "Dead"      -> pure Dead
    "Ash"       -> pure Ash
    "Lost"      -> pure Lost
    other       -> fail ("Unknown StatusError kind: " ++ other)

encodeItemInf :: ItemInf -> Aeson.Value
encodeItemInf (ItemInf iid isId) = Aeson.object
  [ "itemId"     .= itemId iid
  , "identified" .= isId
  ]

parseItemInf :: Aeson.Value -> AesonT.Parser ItemInf
parseItemInf = Aeson.withObject "ItemInf" $ \o ->
  ItemInf <$> (ItemID <$> (o .: "itemId")) <*> (o .:? "identified" .!= True)

encodeMpPair :: ([Int], [Int]) -> Aeson.Value
encodeMpPair (m, p) = Aeson.object
  [ "mage"   .= normalize7 m
  , "priest" .= normalize7 p
  ]
  where
    normalize7 xs = take 7 (xs ++ repeat 0)

parseMpPair :: Aeson.Value -> AesonT.Parser ([Int], [Int])
parseMpPair = Aeson.withObject "MpPair" $ \o -> do
  m <- o .:? "mage"   .!= replicate 7 0
  p <- o .:? "priest" .!= replicate 7 0
  pure (take 7 (m ++ repeat 0), take 7 (p ++ repeat 0))

parseAlignment :: String -> AesonT.Parser Character.Alignment
parseAlignment "G" = pure Character.G
parseAlignment "N" = pure Character.N
parseAlignment "E" = pure Character.E
parseAlignment s   = fail ("Invalid alignment: " ++ s)

encodeSparseEventFlags :: IntMap.IntMap Int -> Aeson.Value
encodeSparseEventFlags fs =
  Aeson.Object $ KM.fromList
    [ (Key.fromString (show idx), Aeson.toJSON val)
    | (idx, val) <- IntMap.toAscList fs
    , val /= 0
    ]

parseSparseEventFlags :: Aeson.Value -> AesonT.Parser (IntMap.IntMap Int)
parseSparseEventFlags = Aeson.withObject "EventFlags" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    idx <- maybe (fail ("Non-integer eventFlag key: " ++ Key.toString k)) pure (readMaybe (Key.toString k))
    val <- Aeson.parseJSON v
    pure (idx :: Int, val :: Int)
  pure $ IntMap.fromList [ (idx, val) | (idx, val) <- pairs, val /= 0 ]

parseShopItems :: Aeson.Value -> AesonT.Parser (Map.Map ItemID Int)
parseShopItems = Aeson.withObject "ShopItems" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    iid <- maybe (fail ("Non-integer shop item key: " ++ Key.toString k)) (pure . ItemID) (readMaybe (Key.toString k))
    cnt <- Aeson.parseJSON v
    pure (iid, cnt)
  pure (Map.fromList pairs)

parseItemCompendium :: Aeson.Value -> AesonT.Parser (Map.Map ItemID (Bool, Int))
parseItemCompendium = Aeson.withObject "ItemCompendium" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    iid <- maybe (fail ("Non-integer itemCompendium key: " ++ Key.toString k)) (pure . ItemID) (readMaybe (Key.toString k))
    entry <- Aeson.withObject "ItemCompendiumEntry" (\e ->
      (,) <$> (e .:? "identified" .!= False) <*> (e .:? "obtained" .!= 0)) v
    pure (iid, entry)
  pure (Map.fromList pairs)

parseEnemyCompendium :: Aeson.Value -> AesonT.Parser (Map.Map EnemyID (Bool, Int, Int))
parseEnemyCompendium = Aeson.withObject "EnemyCompendium" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    eid <- maybe (fail ("Non-integer enemyCompendium key: " ++ Key.toString k)) (pure . EnemyID) (readMaybe (Key.toString k))
    entry <- Aeson.withObject "EnemyCompendiumEntry" (\e ->
      (,,) <$> (e .:? "determined" .!= False) <*> (e .:? "encountered" .!= 0) <*> (e .:? "defeated" .!= 0)) v
    pure (eid, entry)
  pure (Map.fromList pairs)
