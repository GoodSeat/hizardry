{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioLoader
  ( LoadedScenario(..)
  , MazeFloorSummary(..)
  , defaultScenarioPath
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
import Data.List (isPrefixOf, isSuffixOf, sortOn, stripPrefix)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Read (readMaybe)

import Control.CUI (Craphic, clip, diff, fromTextsA, translate, xor)

import Data.Formula (Formula, formulaConst, formulaVars, parse', parseStrict)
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
import Data.SpellAliases (defaultSpellAliasDir, loadSpellAliasesFromDir)
import Engine.GameAuto
import Engine.Utils (evFlag, switchL)

-- ==========================================================================
-- Public API
-- ==========================================================================

-- | Default scenario directory loaded when no @--scenario@ argument is given.
defaultScenarioPath :: FilePath
defaultScenarioPath = "scenarios/echoes_of_the_endless"

data MazeFloorSummary = MazeFloorSummary
  { mfsZ                :: !Int
  , mfsName             :: !String
  , mfsInfinite         :: !Bool
  , mfsDoorCount        :: !Int
  , mfsEnclosedRooms    :: !Int
  , mfsRoomBattleCount  :: !Int
  , mfsValidRoomBattles :: !Int
  , mfsRoomGroupCount   :: !Int
  , mfsUnreachableTiles :: !Int
  } deriving (Show, Eq)

data LoadedScenario = LoadedScenario
  { loadedScenario      :: !Scenario
  , loadedInitWorld     :: !InitWorld
  , loadedAssetManifest :: !AssetManifest
  , loadedAudioManifest :: !AudioManifest
  , loadedPackStore     :: !PackStore
  , loadedPictureAAs    :: !(Map.Map PictureID Craphic)
  , loadedWarnings      :: ![String]
  , loadedMazeSummaries :: ![MazeFloorSummary]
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
    Right store -> do
      res <- loadScenarioFromStore homeMachine store
      case res of
        Left  err -> return (Left err)
        Right ls  -> do
          let s0 = loadedScenario ls
          aliases <- loadSpellAliasesFromDir defaultSpellAliasDir (scenarioName s0) (Just path)
          return $ Right ls { loadedScenario = s0 { spellAliases = aliases } }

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
            roomDefs    = [ [ (rx, ry, mdZ m) | (rx, ry) <- grp ]
                          | m <- sortedMazes, grp <- mdRooms m, not (null grp) ]
            initS = InitScenario
              { initScenarioName        = smId scMeta
              , initScenarioVersion     = smVersion scMeta
              , initScenarioOption      = smOption scMeta
              , initEnteringMazeMessage = smEnterMsg scMeta
              , initRaces               = races
              , initJobs                = jobs
              , initMazes               = []
              , initEncountMap          = Map.empty
              , initRoomBattleMap       = rbMap
              , initRoomDefine          = roomDefs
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
            warns     = validateScenarioData finalS initW ++ validateMazeDefs finalS sortedMazes
            summaries = map (summarizeMazeDef finalS) sortedMazes
        return LoadedScenario
          { loadedScenario      = finalS
          , loadedInitWorld     = initW
          , loadedAssetManifest = assetM
          , loadedAudioManifest = audioM
          , loadedPackStore     = store
          , loadedPictureAAs    = customAAs
          , loadedWarnings      = warns
          , loadedMazeSummaries = summaries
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
-- Validator (Checks Formulas, Spell Constraints & ID References)
-- ==========================================================================

varsBaseChara :: Set.Set String
varsBaseChara = Set.fromList
  ["lv", "hp", "maxhp", "age", "exp", "gold", "marks", "rips", "pos"]

varsActor :: Set.Set String
varsActor = Set.fromList
  ["lv", "hp", "maxhp", "ac", "str", "iq", "pie", "vit", "agi", "luk"]

varsChara :: Set.Set String
varsChara = Set.union varsBaseChara $ Set.fromList
  ["ac", "str", "iq", "pie", "vit", "agi", "luk"]

varsSO :: Set.Set String
varsSO = Set.union varsChara (Set.map ("o." ++) varsChara)

varsPartyFixed :: Set.Set String
varsPartyFixed = Set.fromList
  ["partySize", "enemyCount", "floor", "partyLvSum", "enemyLvSum", "demoralized"]

isEvfVar :: String -> Bool
isEvfVar s = case stripPrefix "evf." s of
  Just rest -> case readMaybe rest :: Maybe Int of
    Just n  -> n >= 0 && n <= 99
    Nothing -> False
  Nothing -> False

isPartyVar :: String -> Bool
isPartyVar v = Set.member v varsPartyFixed || isEvfVar v

checkFormulaVars :: String -> (String -> Bool) -> Formula -> [String]
checkFormulaVars ctx isValid f =
  [ ctx ++ " references unknown variable '" ++ v ++ "' in formula: " ++ show f
  | v <- formulaVars f
  , not (isValid v)
  ]

isOpponentTarget :: Spell.TargetType -> Bool
isOpponentTarget Spell.OpponentSingle = True
isOpponentTarget Spell.OpponentGroup  = True
isOpponentTarget Spell.OpponentAll    = True
isOpponentTarget _                    = False

isAllyOrPartyTarget :: Spell.TargetType -> Bool
isAllyOrPartyTarget = not . isOpponentTarget

validateSpellEffectAndTarget :: String -> Spell.TargetType -> Spell.Effect -> [Spell.CastPlace] -> Map.Map GameEventID GE.Define -> [String]
validateSpellEffectAndTarget ctx tgt eff places evDB = concat
  [ case eff of
      Spell.Damage f ->
        [ ctx ++ " uses Damage effect with non-opponent target " ++ show tgt | not (isOpponentTarget tgt) ]
        ++ [ ctx ++ " enables Damage spell in InCamp (unsupported)" | Spell.InCamp `elem` places ]
        ++ checkFormulaVars (ctx ++ " Damage") (`Set.member` varsSO) f
      Spell.Cure f _ ->
        [ ctx ++ " uses Cure effect with opponent target " ++ show tgt | isOpponentTarget tgt ]
        ++ checkFormulaVars (ctx ++ " Cure") (`Set.member` varsSO) f
      Spell.Resurrection hpF resList ->
        [ ctx ++ " uses Resurrection effect with opponent target " ++ show tgt | isOpponentTarget tgt ]
        ++ checkFormulaVars (ctx ++ " Resurrection hp") (`Set.member` varsSO) hpF
        ++ concatMap (\(_, p) -> checkFormulaVars (ctx ++ " Resurrection prob") (`Set.member` varsSO) p) resList
      Spell.ChangeParam ad _ _ ->
        concatMap (\(nm, f) -> checkFormulaVars (ctx ++ " ChangeParam." ++ nm) (`Set.member` varsSO) f)
          [ ("str", adStrength ad), ("iq", adIq ad), ("pie", adPiety ad)
          , ("vit", adVitality ad), ("agi", adAgility ad), ("luk", adLuck ad), ("ac", adAC ad)
          ]
      Spell.AddStatusError entries ->
        [ ctx ++ " uses AddStatusError effect with non-opponent target " ++ show tgt | not (isOpponentTarget tgt) ]
        ++ concatMap (\(_, p, _) -> checkFormulaVars (ctx ++ " AddStatusError prob") (`Set.member` varsSO) p) entries
      Spell.IdentifyTrap f ->
        [ ctx ++ " enables IdentifyTrap spell in InCamp (unsupported)" | Spell.InCamp `elem` places ]
        ++ checkFormulaVars (ctx ++ " IdentifyTrap") (`Set.member` varsChara) f
      Spell.Event gid ->
        [ ctx ++ " references missing GameEventID #" ++ show (mazeEventID gid) | not (Map.member gid evDB) ]
      Spell.AddLight _ _    -> []
      Spell.CheckLocation _ -> []
      Spell.MoveLocation _  -> []
  ]

validateScenarioData :: Scenario -> InitWorld -> [String]
validateScenarioData s iw = concat
  [ -- 1. ScenarioFormulas variable validation (already parsed as Formula at load time)
    let sf = scenarioFormulas s
        innWarns =
          [ "ScenarioFormulas.innPlans is empty" | null (innPlans sf) ]
          ++ concat
               [ [ "InnPlan #" ++ show idx ++ " has empty key" | null (innPlanKey p) ]
                 ++ [ "InnPlan '" ++ innPlanKey p ++ "' has negative healPerWeek" | innPlanHealPerWeek p < 0 ]
                 ++ [ "InnPlan '" ++ innPlanKey p ++ "' has negative costPerWeek" | innPlanCostPerWeek p < 0 ]
                 ++ [ "InnPlan '" ++ innPlanKey p ++ "' has negative daysPerTick" | innPlanDaysPerTick p < 0 ]
               | (idx, p) <- zip ([1..] :: [Int]) (innPlans sf)
               ]
    in concat
         [ checkFormulaVars "ScenarioFormulas.invokeTrapInspectProb"   (`Set.member` varsChara) (invokeTrapInspectProb sf)
         , checkFormulaVars "ScenarioFormulas.invokeTrapDisarmProb"    (`Set.member` varsChara) (invokeTrapDisarmProb sf)
         , checkFormulaVars "ScenarioFormulas.fleeSucceedProb"         isPartyVar               (fleeSucceedProb sf)
         , checkFormulaVars "ScenarioFormulas.changeAlignmentProb"     (`Set.member` varsChara) (changeAlignmentProb sf)
         , checkFormulaVars "ScenarioFormulas.templeResurrectDeadProb" (`Set.member` varsChara) (templeResurrectDeadProb sf)
         , checkFormulaVars "ScenarioFormulas.templeResurrectAshProb"  (`Set.member` varsChara) (templeResurrectAshProb sf)
         , checkFormulaVars "ScenarioFormulas.templeFeeDead"           (`Set.member` varsChara) (templeFeeDead sf)
         , checkFormulaVars "ScenarioFormulas.templeFeeAsh"            (`Set.member` varsChara) (templeFeeAsh sf)
         , checkFormulaVars "ScenarioFormulas.templeFeeStoned"         (`Set.member` varsChara) (templeFeeStoned sf)
         , checkFormulaVars "ScenarioFormulas.templeFeeParalysis"      (`Set.member` varsChara) (templeFeeParalysis sf)
         , checkFormulaVars "ScenarioFormulas.partySurpriseProb"       isPartyVar               (partySurpriseProb sf)
         , checkFormulaVars "ScenarioFormulas.enemySurpriseProb"       isPartyVar               (enemySurpriseProb sf)
         , checkFormulaVars "ScenarioFormulas.hideSucceedProb"         (`Set.member` varsChara) (hideSucceedProb sf)
         , checkFormulaVars "ScenarioFormulas.initiativeFormula"       (`Set.member` varsActor) (initiativeFormula sf)
         , checkFormulaVars "ScenarioFormulas.strHitBonus"             (`Set.member` varsChara) (strHitBonus sf)
         , checkFormulaVars "ScenarioFormulas.strDamageBonus"          (`Set.member` varsChara) (strDamageBonus sf)
         , innWarns
         ]

  , -- 2. Races formula validation
    concat
      [ checkFormulaVars ("Race " ++ Chara.raceID r ++ " initialBonus") (const False) (Chara.initialBonus r)
      | r <- races s
      ]

  , -- 3. Jobs references and formula validation
    concat
      [ let ctx = "Job " ++ Chara.jobID j
            varsMlv    = Set.insert "mlv" varsChara
            varsItemLv = Set.insert "itemLv" varsSO
            checkCmd (Chara.Dispel f)         = checkFormulaVars (ctx ++ " Dispel") (`Set.member` varsSO) f
            checkCmd (Chara.EnableWhen c f)   = checkFormulaVars (ctx ++ " EnableWhen") (`Set.member` varsChara) f ++ checkCmd c
            checkCmd _                        = []
            bw = Chara.baseWeaponAttr j
        in concat
             [ [ ctx ++ " learningSpells references missing SpellID #" ++ show (spellId sid)
               | (_, sids) <- Chara.learningSpells j
               , sid <- sids
               , not (Map.member sid (Engine.GameAuto.spells s))
               ]
             , concatMap (\(f, _) -> checkFormulaVars (ctx ++ " learningSpells") (`Set.member` varsChara) f) (Chara.learningSpells j)
             , checkFormulaVars (ctx ++ " inspectTrapAbility") (`Set.member` varsChara) (Chara.inspectTrapAbility j)
             , checkFormulaVars (ctx ++ " disarmTrapAbility")  (`Set.member` varsChara) (Chara.disarmTrapAbility j)
             , checkFormulaVars (ctx ++ " hpFormula")          (`Set.member` varsChara) (Chara.hpFormula j)
             , checkFormulaVars (ctx ++ " baseAC")             (`Set.member` varsBaseChara) (Chara.baseAC j)
             , checkFormulaVars (ctx ++ " fightTryCount")      (`Set.member` varsSO) (Chara.fightTryCount j)
             , checkFormulaVars (ctx ++ " fightHitBonus")      (`Set.member` varsSO) (Chara.fightHitBonus j)
             , maybe [] (checkFormulaVars (ctx ++ " identifyItemChance") (`Set.member` varsItemLv)) (Chara.identifyItemChance j)
             , concatMap (checkFormulaVars (ctx ++ " mpFormula.mage")   (`Set.member` varsMlv)) (fst (Chara.mpFormula j))
             , concatMap (checkFormulaVars (ctx ++ " mpFormula.priest") (`Set.member` varsMlv)) (snd (Chara.mpFormula j))
             , checkFormulaVars (ctx ++ " baseWeapon.damage") (`Set.member` varsSO) (Item.damage bw)
             , concatMap (\(p, _, _) -> checkFormulaVars (ctx ++ " baseWeapon.addStatusErrors") (`Set.member` varsSO) p) (Item.addStatusErrors bw)
             , concatMap checkCmd (Chara.enableBattleCommands j)
             ]
      | j <- jobs s
      ]

  , -- 4. Spells level, effect x target, enableIn, Event ref, and formulas
    concat
      [ let ctx = "Spell #" ++ show (spellId sid) ++ " (" ++ Spell.name sp ++ ")"
        in [ ctx ++ " has invalid level " ++ show (Spell.lv sp) ++ " (must be 1..7)"
           | Spell.lv sp < 1 || Spell.lv sp > 7
           ]
           ++ validateSpellEffectAndTarget ctx (Spell.target sp) (Spell.effect sp) (Spell.enableIn sp) (mazeEvents s)
      | (sid, sp) <- Map.toList (Engine.GameAuto.spells s)
      ]

  , -- 5. Items references and formulas
    let jobIds = Set.fromList (map Chara.jobID (jobs s))
        varsSOVal = Set.insert "value" varsSO
        checkItemEff ctx Nothing = []
        checkItemEff ctx (Just (eff, (_, brk))) =
          (case eff of
             Item.EqSpell sid ->
               [ ctx ++ " references missing SpellID #" ++ show (spellId sid)
               | not (Map.member sid (Engine.GameAuto.spells s))
               ]
             Item.Happens gid ->
               [ ctx ++ " references missing GameEventID #" ++ show (mazeEventID gid)
               | not (Map.member gid (mazeEvents s))
               ])
          ++ case brk of
               Item.ChangeTo (ItemInf iid _) ->
                 [ ctx ++ " ChangeTo references missing ItemID #" ++ show (itemId iid)
                 | not (Map.member iid (Engine.GameAuto.items s))
                 ]
               Item.Lost -> []
        checkUserType ctx (Item.Only js) =
          [ ctx ++ " references unknown job '" ++ jid ++ "'" | jid <- js, not (Set.member jid jobIds) ]
        checkUserType _ Item.All = []
        checkBaseAttr ctx ba = concat
          [ checkFormulaVars (ctx ++ " ac") (`Set.member` varsBaseChara) (Item.ac ba)
          , checkFormulaVars (ctx ++ " st") (`Set.member` varsSO) (Item.st ba)
          , checkFormulaVars (ctx ++ " at") (`Set.member` varsSO) (Item.at ba)
          , concatMap (\(_, p) -> checkFormulaVars (ctx ++ " resistError") (`Set.member` varsSO) p) (Item.resistError ba)
          , concatMap (\(_, f) -> checkFormulaVars (ctx ++ " vsEffectLabels") (`Set.member` varsSOVal) f) (Item.vsEffectLabels ba)
          ]
        checkEquipObj ctx Nothing = []
        checkEquipObj ctx (Just eq) =
          checkBaseAttr ctx (Item.equipBaseAttr eq)
          ++ case eq of
               Item.Weapon _ wa ->
                 checkFormulaVars (ctx ++ " weapon.damage") (`Set.member` varsSO) (Item.damage wa)
                 ++ concatMap (\(p, _, _) -> checkFormulaVars (ctx ++ " weapon.addStatusErrors") (`Set.member` varsSO) p) (Item.addStatusErrors wa)
               _ -> []
    in concat
         [ let ctx = "Item #" ++ show (itemId iid)
           in checkItemEff (ctx ++ " usingEffect") (Item.usingEffect idef)
              ++ checkItemEff (ctx ++ " spEffect") (Item.spEffect idef)
              ++ checkUserType (ctx ++ " enableToEquip") (Item.enableToEquip idef)
              ++ checkUserType (ctx ++ " enableToUse")   (Item.enableToUse idef)
              ++ checkEquipObj (ctx ++ " equip") (Item.equipType idef)
         | (iid, idef) <- Map.toList (Engine.GameAuto.items s)
         ]

  , -- 6. Enemies references and formulas
    let varsSOVal = Set.insert "value" varsSO
        varsSONum = Set.insert "num" varsSO
        checkAction ctx (Enemy.Fight _ dmg tgt ses) = concat
          [ checkFormulaVars (ctx ++ " Fight.damage") (`Set.member` varsSO) dmg
          , checkFormulaVars (ctx ++ " Fight.target") (const False) tgt
          , concatMap (\(p, _, _) -> checkFormulaVars (ctx ++ " Fight.addStatusErrors") (`Set.member` varsSO) p) ses
          ]
        checkAction ctx (Enemy.Spelling f) =
          checkFormulaVars (ctx ++ " Spelling.spellId") (const False) f
          ++ [ ctx ++ " Spelling references missing SpellID #" ++ show sid
             | Just sid <- [formulaConst f]
             , not (Map.member (SpellID sid) (Engine.GameAuto.spells s))
             ]
        checkAction ctx (Enemy.Breath f _) =
          checkFormulaVars (ctx ++ " Breath.damage") (`Set.member` varsSO) f
        checkAction ctx (Enemy.CallBackup f) =
          checkFormulaVars (ctx ++ " CallBackup.prob") (`Set.member` varsSONum) f
        checkAction _ Enemy.Run = []
    in concat
         [ let ctx = "Enemy #" ++ show (enemyID eid)
           in concat
                [ [ ctx ++ " references unknown fixed backEnemyID #" ++ show bid
                  | Enemy.withBackProb edef > 0
                  , Just bid <- [formulaConst (Enemy.backEnemyID edef)]
                  , bid > 0
                  , not (Map.member (EnemyID bid) (enemies s))
                  ]
                , checkFormulaVars (ctx ++ " hpFormula")        (const False) (Enemy.hpFormula edef)
                , checkFormulaVars (ctx ++ " numOfOccurrences") (const False) (Enemy.numOfOccurrences edef)
                , checkFormulaVars (ctx ++ " dropGold")         (const False) (Enemy.dropGold edef)
                , checkFormulaVars (ctx ++ " backEnemyID")      (const False) (Enemy.backEnemyID edef)
                , concatMap (\(_, p) -> checkFormulaVars (ctx ++ " resistError") (`Set.member` varsSO) p) (Enemy.resistError edef)
                , concatMap (\(_, f) -> checkFormulaVars (ctx ++ " vsEffectLabels") (`Set.member` varsSOVal) f) (Enemy.vsEffectLabels edef)
                , concat
                    [ checkFormulaVars (ctx ++ " dropItem") (const False) f
                      ++ [ ctx ++ " dropItem references missing ItemID #" ++ show iid
                         | prob > 0
                         , Just iid <- [formulaConst f]
                         , not (Map.member (ItemID iid) (Engine.GameAuto.items s))
                         ]
                    | (prob, f) <- Enemy.dropItem edef
                    ]
                , concatMap (checkAction ctx) (Enemy.actions edef)
                ]
         | (eid, edef) <- Map.toList (enemies s)
         ]

  , -- 7. Event map hooks & recursive GameEvent validation
    [ "EventMap at " ++ show coord ++ " references missing GameEventID #" ++ show (mazeEventID gid)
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
  , let jobIds = Set.fromList (map Chara.jobID (jobs s))
        checkCond ctx (GE.PartyHasItem iid _) =
          [ ctx ++ " PartyHasItem references missing ItemID #" ++ show (itemId iid)
          | not (Map.member iid (Engine.GameAuto.items s))
          ]
        checkCond ctx (GE.LeaderKnowSpell sid) =
          [ ctx ++ " LeaderKnowSpell references missing SpellID #" ++ show (spellId sid)
          | not (Map.member sid (Engine.GameAuto.spells s))
          ]
        checkCond ctx (GE.AnyOneKnowSpell sid) =
          [ ctx ++ " AnyOneKnowSpell references missing SpellID #" ++ show (spellId sid)
          | not (Map.member sid (Engine.GameAuto.spells s))
          ]
        checkCond ctx (GE.LeaderIsJobOf js) =
          [ ctx ++ " LeaderIsJobOf references unknown job '" ++ jid ++ "'" | jid <- js, not (Set.member jid jobIds) ]
        checkCond ctx (GE.AnyOneIsJobOf js) =
          [ ctx ++ " AnyOneIsJobOf references unknown job '" ++ jid ++ "'" | jid <- js, not (Set.member jid jobIds) ]
        checkCond ctx (GE.FormulaCheckParty f)  = checkFormulaVars (ctx ++ " FormulaCheckParty")  isPartyVar f
        checkCond ctx (GE.FormulaCheckLeader f) = checkFormulaVars (ctx ++ " FormulaCheckLeader") (`Set.member` varsChara) f
        checkCond ctx (GE.And cs) = concatMap (checkCond ctx) cs
        checkCond ctx (GE.Or  cs) = concatMap (checkCond ctx) cs
        checkCond _   _           = []

        checkEv ctx ev = case ev of
          GE.Select _ _ bs          -> concatMap (checkEv ctx . snd) bs
          GE.Ask _ _ bs             -> concatMap (checkEv ctx . snd) bs
          GE.SelectC _ _ _ bs       -> concatMap (checkEv ctx . snd) bs
          GE.AskC _ _ _ bs          -> concatMap (checkEv ctx . snd) bs
          GE.SelectT _ _ _ bs       -> concatMap (checkEv ctx . snd) bs
          GE.AskT _ _ _ bs          -> concatMap (checkEv ctx . snd) bs
          GE.SelectRandom _ _ _ bs  -> concatMap (checkEv ctx . snd) bs
          GE.SelectItem _ _ bs      -> concatMap (\(mf, sub) ->
              maybe [] (\f -> checkFormulaVars (ctx ++ " SelectItem") (`Set.member` varsChara) f
                ++ [ ctx ++ " SelectItem references missing ItemID #" ++ show iid
                   | Just iid <- [formulaConst f], not (Map.member (ItemID iid) (Engine.GameAuto.items s))
                   ]) mf
              ++ checkEv ctx sub) bs
          GE.Switch cases           -> concatMap (\(c, sub) -> checkCond ctx c ++ checkEv ctx sub) cases
          GE.GetItem _ f _ subs     -> checkFormulaVars (ctx ++ " GetItem") (`Set.member` varsChara) f
            ++ [ ctx ++ " GetItem references missing ItemID #" ++ show iid
               | Just iid <- [formulaConst f], not (Map.member (ItemID iid) (Engine.GameAuto.items s))
               ]
            ++ concatMap (checkEv ctx) subs
          GE.LostItem _ f subs      -> checkFormulaVars (ctx ++ " LostItem") (`Set.member` varsChara) f
            ++ [ ctx ++ " LostItem references missing ItemID #" ++ show iid
               | Just iid <- [formulaConst f], not (Map.member (ItemID iid) (Engine.GameAuto.items s))
               ]
            ++ concatMap (checkEv ctx) subs
          GE.GetGold _ f            -> checkFormulaVars (ctx ++ " GetGold") (`Set.member` varsChara) f
          GE.LostGold _ f subs      -> checkFormulaVars (ctx ++ " LostGold") (`Set.member` varsChara) f ++ concatMap (checkEv ctx) subs
          GE.SetGold _ f            -> checkFormulaVars (ctx ++ " SetGold") (`Set.member` varsChara) f
          GE.ChangeHP _ f           -> checkFormulaVars (ctx ++ " ChangeHP") (`Set.member` varsChara) f
          GE.ChangeMP _ _ _ f       -> checkFormulaVars (ctx ++ " ChangeMP") (`Set.member` varsChara) f
          GE.ChangeLevel _ f        -> checkFormulaVars (ctx ++ " ChangeLevel") (`Set.member` varsChara) f
          GE.ChangeJob _ jid        -> [ ctx ++ " ChangeJob references unknown job '" ++ jid ++ "'" | not (Set.member jid jobIds) ]
          GE.LearningSpell _ f      -> checkFormulaVars (ctx ++ " LearningSpell") (`Set.member` varsChara) f
            ++ [ ctx ++ " LearningSpell references missing SpellID #" ++ show sid
               | Just sid <- [formulaConst f], not (Map.member (SpellID sid) (Engine.GameAuto.spells s))
               ]
          GE.ForgetSpell _ sid      ->
            [ ctx ++ " ForgetSpell references missing SpellID #" ++ show (spellId sid)
            | not (Map.member sid (Engine.GameAuto.spells s))
            ]
          GE.ChangeEventFlag idx f  ->
            [ ctx ++ " ChangeEventFlag has negative flag index " ++ show idx | idx < 0 ]
            ++ checkFormulaVars (ctx ++ " ChangeEventFlag") isPartyVar f
          GE.StartBattle f onW onR  -> checkFormulaVars (ctx ++ " StartBattle") isPartyVar f
            ++ [ ctx ++ " StartBattle references missing EnemyID #" ++ show eid
               | Just eid <- [formulaConst f], not (Map.member (EnemyID eid) (enemies s))
               ]
            ++ checkEv ctx onW ++ checkEv ctx onR
          GE.AsSpell sid            ->
            [ ctx ++ " AsSpell references missing SpellID #" ++ show (spellId sid)
            | not (Map.member sid (Engine.GameAuto.spells s))
            ]
          GE.ApplySpellEffect t eff -> validateSpellEffectAndTarget (ctx ++ " ApplySpellEffect") t eff [] (mazeEvents s)
          GE.Reference refGid       ->
            [ ctx ++ " Reference points to missing GameEventID #" ++ show (mazeEventID refGid)
            | not (Map.member refGid (mazeEvents s))
            ]
          GE.AiTalk prof fb         ->
            [ ctx ++ " AiTalk returnEventId points to missing GameEventID #" ++ show (mazeEventID refGid)
            | Just refGid <- [GE.anpReturnEvent prof]
            , not (Map.member refGid (mazeEvents s))
            ]
            ++ concatMap (checkCond (ctx ++ " AiTalk.contextRule") . GE.acrCondition) (GE.anpContextRules prof)
            ++ concatMap (\sp ->
                 maybe [] (checkCond (ctx ++ " AiTalk.action." ++ GE.aasId sp)) (GE.aasGuard sp)
                 ++ checkEv (ctx ++ " AiTalk.action." ++ GE.aasId sp) (GE.aasEvent sp)
               ) (GE.anpActions prof)
            ++ checkEv (ctx ++ " AiTalk.fallback") fb
          GE.AiReact profEvId _ fb  ->
            (case Map.lookup profEvId (mazeEvents s) of
              Just (GE.AiTalk _ _) -> []
              Just _               -> [ ctx ++ " AiReact profileEventId #" ++ show (mazeEventID profEvId) ++ " is not an AiTalk event" ]
              Nothing              -> [ ctx ++ " AiReact profileEventId points to missing GameEventID #" ++ show (mazeEventID profEvId) ]
            )
            ++ checkEv (ctx ++ " AiReact.fallback") fb
          GE.Events subs            -> concatMap (checkEv ctx) subs
          _                         -> []
    in concat
         [ checkEv ("GameEvent #" ++ show (mazeEventID gid)) edef
         | (gid, edef) <- Map.toList (mazeEvents s)
         ]

  , -- 8. InitWorld references
    [ "Initial tavern/party/maze references missing CharacterID #" ++ show (characterId cid)
    | cid <- initParty iw ++ initInTavernMember iw ++ map fst (initInMazeMember iw)
    , not (Map.member cid (initAllCharacters iw))
    ]
  , [ "Shop references missing ItemID #" ++ show (itemId iid)
    | iid <- Map.keys (initShopItems iw)
    , not (Map.member iid (Engine.GameAuto.items s))
    ]
  , concat
      [ [ "Initial Character #" ++ show (characterId cid) ++ " owns missing ItemID #" ++ show (itemId (itemID inf))
        | inf <- Chara.items ch
        , not (Map.member (itemID inf) (Engine.GameAuto.items s))
        ]
        ++ [ "Initial Character #" ++ show (characterId cid) ++ " knows missing SpellID #" ++ show (spellId sid)
           | sid <- Chara.spells ch
           , not (Map.member sid (Engine.GameAuto.spells s))
           ]
      | (cid, ch) <- Map.toList (initAllCharacters iw)
      ]
  ]

inFiniteBounds :: Maybe (Coord2D, Size2D) -> (Int, Int) -> Bool
inFiniteBounds Nothing _ = True
inFiniteBounds (Just ((ox, oy), (sw, sh))) (cx, cy) =
  cx >= ox && cx < ox + sw && cy >= oy && cy < oy + sh

-- | Exact check for whether a roomBattle at @(cx, cy)@ can ever trigger in
--   'Engine.InMaze': at least one cardinal neighbor must be able to step into
--   @(cx, cy)@ (@oppFace /= Wall@) while leaving a non-'Passage' face behind
--   (@hereFace /= Passage@, i.e., Door, SecretDoor, or one-way Wall).
--   Checks both the base maze and the maze with all 'mdFlagPatches' applied.
hasRoomBattleEntryFace :: MazeDef -> (Int, Int) -> Bool
hasRoomBattleEntryFace md (cx, cy) =
  let baseMz    = buildBaseMaze md
      patchedMz = applyFlagPatches (mdFlagPatches md) baseMz
      dirs      = [(N, S, 0, 1), (E, W, 1, 0), (S, N, 0, -1), (W, E, -1, 0)]
      canEnter mz (dir, oppDir, dx, dy) =
        let hereFace     = faceOf (mz (cx, cy)) dir
            neighborFace = faceOf (mz (cx + dx, cy + dy)) oppDir
        in neighborFace /= Wall && hereFace /= Passage
  in any (\mz -> any (canEnter mz) dirs) [baseMz, patchedMz]

-- | Collect all 2D coordinates on floor @fz@ targeted by teleport/stairs events.
collectEventEntryCoords :: Scenario -> Int -> [Coord2D]
collectEventEntryCoords s fz = concatMap (go . snd) (Map.toList (mazeEvents s))
  where
    takeIfZ (cx, cy, cz) = [(cx, cy) | cz == fz]
    go ev = case ev of
      GE.MoveTo c               -> takeIfZ c
      GE.StairsToUpper c        -> takeIfZ c
      GE.StairsToLower c        -> takeIfZ c
      GE.Select _ _ bs          -> concatMap (go . snd) bs
      GE.Ask _ _ bs             -> concatMap (go . snd) bs
      GE.SelectC _ _ _ bs       -> concatMap (go . snd) bs
      GE.AskC _ _ _ bs          -> concatMap (go . snd) bs
      GE.SelectT _ _ _ bs       -> concatMap (go . snd) bs
      GE.AskT _ _ _ bs          -> concatMap (go . snd) bs
      GE.SelectRandom _ _ _ bs  -> concatMap (go . snd) bs
      GE.SelectItem _ _ bs      -> concatMap (go . snd) bs
      GE.Switch cs              -> concatMap (go . snd) cs
      GE.GetItem _ _ _ subs     -> concatMap go subs
      GE.LostItem _ _ subs      -> concatMap go subs
      GE.LostGold _ _ subs      -> concatMap go subs
      GE.StartBattle _ onW onR  -> go onW ++ go onR
      GE.Events subs            -> concatMap go subs
      _                         -> []

-- | Compute reachable walkable tiles on a finite floor (with all flagPatches
--   applied) via BFS from Up stairs and event entry coordinates.
computeFloorReachable :: Scenario -> MazeDef -> ((Coord2D, Size2D) -> (Set.Set Coord2D, [Coord2D], Set.Set Coord2D))
computeFloorReachable s md ((ox, oy), (sw, sh)) =
  let mz = applyFlagPatches (mdFlagPatches md) (buildBaseMaze md)
      bounds = Just ((ox, oy), (sw, sh))
      allCoords = [ (cx, cy) | cy <- [oy .. oy + sh - 1], cx <- [ox .. ox + sw - 1] ]
      isWalkable c =
        let Grid _ nts = mz c
        in not (Stone `elem` nts)
      walkables = filter isWalkable allCoords
      upCoords =
        [ c
        | c <- walkables
        , let Grid _ nts = mz c
        , Up `elem` nts
        ]
      evEntries =
        [ c
        | c <- collectEventEntryCoords s (mdZ md)
        , inFiniteBounds bounds c
        , isWalkable c
        ]
      seeds = Set.toList (Set.fromList (upCoords ++ evEntries))
      dirs = [(N, 0, 1), (E, 1, 0), (S, 0, -1), (W, -1, 0)]
      bfs vis [] = vis
      bfs vis (cur@(cx, cy):q) =
        let step (vAcc, qAcc) (dir, dx, dy) =
              let f   = faceOf (mz cur) dir
                  nxt = (cx + dx, cy + dy)
              in if f /= Wall
                    && inFiniteBounds bounds nxt
                    && isWalkable nxt
                    && not (Set.member nxt vAcc)
                   then (Set.insert nxt vAcc, nxt : qAcc)
                   else (vAcc, qAcc)
            (vis', q') = foldl step (vis, q) dirs
        in bfs vis' q'
      reached = bfs (Set.fromList seeds) seeds
  in (reached, seeds, Set.fromList walkables)

summarizeMazeDef :: Scenario -> MazeDef -> MazeFloorSummary
summarizeMazeDef s md =
  let title = case mdName md of
                EnJp _ jp -> jp
                Jp jp     -> jp
                En en     -> en
      rbs      = mdRoomBattles md
      validRbs = length (filter (\rb -> inFiniteBounds (mdBounds md) (rbX rb, rbY rb)
                                     && hasRoomBattleEntryFace md (rbX rb, rbY rb)) rbs)
      (isInf, doors, encRooms, unreachCnt) = case mdBounds md of
        Nothing -> (True, 0, 0, 0)
        Just bnd@((ox, oy), (sw, sh)) ->
          let mz = applyFlagPatches (mdFlagPatches md) (buildBaseMaze md)
              allCoords = [ (cx, cy) | cy <- [oy .. oy + sh - 1], cx <- [ox .. ox + sw - 1] ]
              isDoorFace f = f == Door || f == SecretDoor
              doorCnt = sum
                [ (if isDoorFace (faceOf (mz c) N) then 1 else 0)
                + (if isDoorFace (faceOf (mz c) E) then 1 else 0)
                | c <- allCoords
                ]
              isWalkable c =
                let Grid _ nts = mz c
                in not (Stone `elem` nts)
              dirs = [(N, 0, 1), (E, 1, 0), (S, 0, -1), (W, -1, 0)]
              -- Passage-only connected components (<= 25 tiles) with >= 1 door/secretDoor face
              countRooms _ [] acc = acc
              countRooms vis (c:cs) acc
                | Set.member c vis || not (isWalkable c) = countRooms vis cs acc
                | otherwise =
                    let (vis', sz, hasDoor) = bfs (Set.insert c vis) [c] 0 False
                        acc' = if sz <= 25 && hasDoor then acc + 1 else acc
                    in countRooms vis' cs acc'
              bfs vis [] sz hasD = (vis, sz, hasD)
              bfs vis (cur@(cx, cy):q) sz hasD =
                let step (vAcc, qAcc, dAcc) (dir, dx, dy) =
                      let f = faceOf (mz cur) dir
                          nxt = (cx + dx, cy + dy)
                      in if f == Passage
                           then if inFiniteBounds (mdBounds md) nxt
                                   && not (Set.member nxt vAcc)
                                   && isWalkable nxt
                                  then (Set.insert nxt vAcc, nxt : qAcc, dAcc)
                                  else (vAcc, qAcc, dAcc)
                           else if isDoorFace f
                                  then (vAcc, qAcc, True)
                                  else (vAcc, qAcc, dAcc)
                    (vis', q', hasD') = foldl step (vis, q, hasD) dirs
                in bfs vis' q' (sz + 1) hasD'
              (reached, _, walkableSet) = computeFloorReachable s md bnd
              unreach = Set.size (Set.difference walkableSet reached)
          in (False, doorCnt, countRooms Set.empty allCoords 0, unreach)
  in MazeFloorSummary
       { mfsZ                = mdZ md
       , mfsName             = title
       , mfsInfinite         = isInf
       , mfsDoorCount        = doors
       , mfsEnclosedRooms    = encRooms
       , mfsRoomBattleCount  = length rbs
       , mfsValidRoomBattles = validRbs
       , mfsRoomGroupCount   = length (mdRooms md)
       , mfsUnreachableTiles = unreachCnt
       }

validateMazeDefs :: Scenario -> [MazeDef] -> [String]
validateMazeDefs s mds = concat
  [ let ctx = "Maze z=" ++ show (mdZ md)
        finiteChecks = case mdBounds md of
          Nothing -> []
          Just bnd@((ox, oy), (sw, sh)) ->
            let expectedRows = 2 * sh + 1
                expectedCols = 3 * sw + 1
                badRowLens =
                  [ (idx, length ln)
                  | (idx, ln) <- zip ([0..] :: [Int]) (mdLines md)
                  , length ln /= expectedCols
                  ]
                dimWarns =
                  [ ctx ++ " has " ++ show (length (mdLines md)) ++ " lines, expected " ++ show expectedRows ++ " (2*h+1)"
                  | length (mdLines md) /= expectedRows
                  ]
                  ++ [ ctx ++ " line #" ++ show idx ++ " has length " ++ show lnLen ++ ", expected " ++ show expectedCols ++ " (3*w+1)"
                     | (idx, lnLen) <- take 3 badRowLens
                     ]
                mz = applyFlagPatches (mdFlagPatches md) (buildBaseMaze md)
                isStoneTile c = let Grid _ nts = mz c in Stone `elem` nts
                (reached, seeds, walkableSet) = computeFloorReachable s md bnd
                unreachList = Set.toList (Set.difference walkableSet reached)
                downCoords =
                  [ c
                  | c <- Set.toList walkableSet
                  , let Grid _ nts = mz c
                  , Down `elem` nts
                  ]
                floorEvCoords =
                  Set.toList $ Set.fromList $
                    [ (cx, cy) | ((cx, cy, cz), _) <- Map.toList (eventMap s), cz == mdZ md ]
                    ++ [ (x p, y p) | (p, _) <- Map.toList (eventMapDir s), z p == mdZ md ]
                    ++ [ (x p, y p) | (p, _) <- Map.toList (eventInspect s), z p == mdZ md ]
                reachWarns
                  | Set.null walkableSet = []
                  | null seeds =
                      [ ctx ++ " has no Up stairs ('~') or event entry points (MoveTo/StairsToLower/StairsToUpper)" ]
                  | otherwise = concat
                      [ [ ctx ++ " Down stairs at (" ++ show cx ++ "," ++ show cy ++ ") is unreachable from floor entry points"
                        | (cx, cy) <- downCoords
                        , not (Set.member (cx, cy) reached)
                        ]
                      , [ ctx ++ " event at (" ++ show cx ++ "," ++ show cy ++ ") is placed on a Stone tile"
                        | (cx, cy) <- floorEvCoords
                        , inFiniteBounds (Just bnd) (cx, cy)
                        , isStoneTile (cx, cy)
                        ]
                      , [ ctx ++ " event at (" ++ show cx ++ "," ++ show cy ++ ") is unreachable from floor entry points"
                        | (cx, cy) <- floorEvCoords
                        , inFiniteBounds (Just bnd) (cx, cy)
                        , not (isStoneTile (cx, cy))
                        , not (Set.member (cx, cy) reached)
                        ]
                      , [ ctx ++ " roomBattle at (" ++ show (rbX rb) ++ "," ++ show (rbY rb) ++ ") is placed on a Stone tile"
                        | rb <- mdRoomBattles md
                        , inFiniteBounds (Just bnd) (rbX rb, rbY rb)
                        , isStoneTile (rbX rb, rbY rb)
                        ]
                      , [ ctx ++ " roomBattle at (" ++ show (rbX rb) ++ "," ++ show (rbY rb) ++ ") is unreachable from floor entry points"
                        | rb <- mdRoomBattles md
                        , inFiniteBounds (Just bnd) (rbX rb, rbY rb)
                        , not (isStoneTile (rbX rb, rbY rb))
                        , not (Set.member (rbX rb, rbY rb) reached)
                        ]
                      , [ ctx ++ " has " ++ show (length unreachList) ++ " unreachable walkable tile(s) (e.g. "
                              ++ show (take 5 unreachList) ++ ")"
                        | not (null unreachList)
                        ]
                      ]
                stoneRoomWarns =
                  [ ctx ++ " rooms entry #" ++ show idx ++ " coordinate (" ++ show rx ++ "," ++ show ry ++ ") is placed on a Stone tile"
                  | (idx, grp) <- zip ([1..] :: [Int]) (mdRooms md)
                  , (rx, ry) <- grp
                  , inFiniteBounds (Just bnd) (rx, ry)
                  , isStoneTile (rx, ry)
                  ]
                fpBoundWarns =
                  [ ctx ++ " flagPatch at (" ++ show (fpX fp) ++ "," ++ show (fpY fp) ++ ") is out of maze bounds"
                  | fp <- mdFlagPatches md
                  , not (inFiniteBounds (Just bnd) (fpX fp, fpY fp))
                  ]
            in dimWarns ++ reachWarns ++ stoneRoomWarns ++ fpBoundWarns
    in concat
         [ [ ctx ++ " encounter references missing EnemyID #" ++ show (enemyID eid)
           | er <- mdEncounters md
           , eid <- erEnemies er
           , not (Map.member eid (enemies s))
           ]
         , [ ctx ++ " encounter has prob > 0 but empty enemies list"
           | er <- mdEncounters md
           , erProb er > 0 && null (erEnemies er)
           ]
         , [ ctx ++ " roomBattle at (" ++ show (rbX rb) ++ "," ++ show (rbY rb) ++ ") references missing EnemyID #" ++ show (enemyID eid)
           | rb <- mdRoomBattles md
           , eid <- rbEnemies rb
           , not (Map.member eid (enemies s))
           ]
         , [ ctx ++ " roomBattle at (" ++ show (rbX rb) ++ "," ++ show (rbY rb) ++ ") has prob > 0 but empty enemies list"
           | rb <- mdRoomBattles md
           , rbProb rb > 0 && null (rbEnemies rb)
           ]
         , [ ctx ++ " roomBattle at (" ++ show (rbX rb) ++ "," ++ show (rbY rb) ++ ") is out of maze bounds"
           | rb <- mdRoomBattles md
           , not (inFiniteBounds (mdBounds md) (rbX rb, rbY rb))
           ]
         , [ ctx ++ " roomBattle at (" ++ show (rbX rb) ++ "," ++ show (rbY rb)
                 ++ ") is not adjacent to any enterable Door/SecretDoor/OneWay face (it will NEVER trigger; place roomBattles on the tile immediately inside a door)"
           | rb <- mdRoomBattles md
           , inFiniteBounds (mdBounds md) (rbX rb, rbY rb)
           , not (hasRoomBattleEntryFace md (rbX rb, rbY rb))
           ]
         , [ ctx ++ " rooms entry #" ++ show idx ++ " is empty"
           | (idx, grp) <- zip ([1..] :: [Int]) (mdRooms md)
           , null grp
           ]
         , [ ctx ++ " rooms entry #" ++ show idx ++ " coordinate (" ++ show rx ++ "," ++ show ry ++ ") is out of maze bounds"
           | (idx, grp) <- zip ([1..] :: [Int]) (mdRooms md)
           , (rx, ry) <- grp
           , not (inFiniteBounds (mdBounds md) (rx, ry))
           ]
         , [ ctx ++ " flagPatch has negative flagIndex " ++ show (fpFlagIndex fp)
           | fp <- mdFlagPatches md
           , fpFlagIndex fp < 0
           ]
         , finiteChecks
         ]
  | md <- mds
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
  tn     <- o .:? "townNames"    >>= maybe (pure defaultTownNames) parseTownNames
  sp     <- o .:? "pictures"     >>= maybe (pure defaultScenarioPictures) parseScenarioPictures
  opt    <- o .:? "options"      >>= maybe (pure (defaultScenarioOpt caps tn sp)) (parseScenarioOpt caps tn sp)
  forms0 <- o .:? "formulas"     >>= maybe (pure defaultFormulas) parseFormulas
  mInn   <- o .:? "innPlans"     >>= mapM (Aeson.withArray "InnPlans" (mapM parseInnPlan . foldr (:) []))
  let forms = case mInn of
        Just ps -> forms0 { innPlans = ps }
        Nothing -> forms0
  shop   <- o .:? "shopItems"    >>= maybe (pure Map.empty) parseShopMap
  iParty <- map CharacterID <$> (o .:? "initialParty" .!= [])
  iTav   <- map CharacterID <$> (o .:? "initialTavernMembers" .!= [])
  iChars <- o .:? "initialCharacters" .!= []
  pure ScenarioMeta
    { smId = sid, smVersion = ver, smEnterMsg = emsg, smEncKey = ekey
    , smOption = opt, smFormulas = forms, smShopItems = shop
    , smInitialParty = iParty, smInitialTavern = iTav, smInitialChars = iChars
    }

defaultScenarioOpt :: ScenarioCapabilities -> TownNames -> ScenarioPictures -> ScenarioOption
defaultScenarioOpt caps tn sp = ScenarioOption
  { enableEffectDumapic   = [Spell.OnlyCoord, Spell.ViewMap]
  , enableMinimapType     = [Disable, Normal, AlwaysN]
  , enableItemCompendium  = True
  , enableEnemyCompendium = True
  , scenarioCapabilities  = caps
  , scenarioTownNames     = tn
  , scenarioPictures      = sp
  }

parseScenarioPictures :: Aeson.Value -> AesonT.Parser ScenarioPictures
parseScenarioPictures = Aeson.withObject "ScenarioPictures" $ \o -> do
  let d = defaultScenarioPictures
      optPid k (PictureID defN) = PictureID <$> (o .:? k .!= defN)
  ScenarioPictures
    <$> optPid "castle"              (picCastle d)
    <*> optPid "tavern"              (picTavern d)
    <*> optPid "inn"                 (picInn d)
    <*> optPid "tradingPost"         (picTradingPost d)
    <*> optPid "temple"              (picTemple d)
    <*> optPid "edgeOfTown"          (picEdgeOfTown d)
    <*> optPid "trainingGrounds"     (picTrainingGrounds d)
    <*> optPid "annihilation"        (picAnnihilation d)
    <*> optPid "treasureChestClosed" (picTreasureChestClosed d)
    <*> optPid "treasureChestOpened" (picTreasureChestOpened d)

parseTownNames :: Aeson.Value -> AesonT.Parser TownNames
parseTownNames = Aeson.withObject "TownNames" $ \o -> do
  let d = defaultTownNames
      optLang k def = o .:? k >>= maybe (pure def) parseLang
  TownNames
    <$> optLang "castle"          (townCastle d)
    <*> optLang "tavern"          (townTavern d)
    <*> optLang "inn"             (townInn d)
    <*> optLang "tradingPost"     (townTradingPost d)
    <*> optLang "temple"          (townTemple d)
    <*> optLang "edgeOfTown"      (townEdgeOfTown d)
    <*> optLang "trainingGrounds" (townTrainingGrounds d)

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

parseScenarioOpt :: ScenarioCapabilities -> TownNames -> ScenarioPictures -> Aeson.Value -> AesonT.Parser ScenarioOption
parseScenarioOpt caps tn sp = Aeson.withObject "ScenarioOptions" $ \o -> do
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
    , scenarioTownNames     = tn
    , scenarioPictures      = sp
    }

parseInnPlan :: Aeson.Value -> AesonT.Parser InnPlan
parseInnPlan = Aeson.withObject "InnPlan" $ \o ->
  InnPlan
    <$> (o .: "key")
    <*> (o .: "name" >>= parseLang)
    <*> (o .:? "healPerWeek" .!= 0)
    <*> (o .:? "costPerWeek" .!= 0)
    <*> (o .:? "daysPerTick" .!= 7)

parseFormulas :: Aeson.Value -> AesonT.Parser ScenarioFormulas
parseFormulas = Aeson.withObject "Formulas" $ \o ->
  ScenarioFormulas
    <$> (o .:? "invokeTrapInspectProb"   >>= maybe (pure (invokeTrapInspectProb   defaultFormulas)) parseFormulaP)
    <*> (o .:? "invokeTrapDisarmProb"    >>= maybe (pure (invokeTrapDisarmProb    defaultFormulas)) parseFormulaP)
    <*> (o .:? "fleeSucceedProb"         >>= maybe (pure (fleeSucceedProb         defaultFormulas)) parseFormulaP)
    <*> (o .:? "changeAlignmentProb"     >>= maybe (pure (changeAlignmentProb     defaultFormulas)) parseFormulaP)
    <*> (o .:? "templeResurrectDeadProb" >>= maybe (pure (templeResurrectDeadProb defaultFormulas)) parseFormulaP)
    <*> (o .:? "templeResurrectAshProb"  >>= maybe (pure (templeResurrectAshProb  defaultFormulas)) parseFormulaP)
    <*> (o .:? "templeFeeDead"           >>= maybe (pure (templeFeeDead           defaultFormulas)) parseFormulaP)
    <*> (o .:? "templeFeeAsh"            >>= maybe (pure (templeFeeAsh            defaultFormulas)) parseFormulaP)
    <*> (o .:? "templeFeeStoned"         >>= maybe (pure (templeFeeStoned         defaultFormulas)) parseFormulaP)
    <*> (o .:? "templeFeeParalysis"      >>= maybe (pure (templeFeeParalysis      defaultFormulas)) parseFormulaP)
    <*> (o .:? "partySurpriseProb"       >>= maybe (pure (partySurpriseProb       defaultFormulas)) parseFormulaP)
    <*> (o .:? "enemySurpriseProb"       >>= maybe (pure (enemySurpriseProb       defaultFormulas)) parseFormulaP)
    <*> (o .:? "hideSucceedProb"         >>= maybe (pure (hideSucceedProb         defaultFormulas)) parseFormulaP)
    <*> (o .:? "initiativeFormula"       >>= maybe (pure (initiativeFormula       defaultFormulas)) parseFormulaP)
    <*> (o .:? "strHitBonus"             >>= maybe (pure (strHitBonus             defaultFormulas)) parseFormulaP)
    <*> (o .:? "strDamageBonus"          >>= maybe (pure (strDamageBonus          defaultFormulas)) parseFormulaP)
    <*> (o .:? "innPlans" >>= maybe (pure (innPlans defaultFormulas)) (Aeson.withArray "InnPlans" (mapM parseInnPlan . foldr (:) [])))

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

parseFormulaP :: String -> AesonT.Parser Formula
parseFormulaP s = case parseStrict s of
  Right f  -> pure f
  Left err -> fail ("Invalid formula \"" ++ s ++ "\": " ++ show err)

parseParam :: Aeson.Value -> AesonT.Parser Parameter
parseParam = Aeson.withObject "Parameter" $ \o ->
  Parameter
    <$> (o .:? "str" .!= 0) <*> (o .:? "iq"  .!= 0) <*> (o .:? "pie" .!= 0)
    <*> (o .:? "vit" .!= 0) <*> (o .:? "agi" .!= 0) <*> (o .:? "luk" .!= 0)

parseAdParam :: Aeson.Value -> AesonT.Parser AdParam
parseAdParam = Aeson.withObject "AdParam" $ \o ->
  AdParam
    <$> (o .:? "str" .!= "0" >>= parseFormulaP)
    <*> (o .:? "iq"  .!= "0" >>= parseFormulaP)
    <*> (o .:? "pie" .!= "0" >>= parseFormulaP)
    <*> (o .:? "vit" .!= "0" >>= parseFormulaP)
    <*> (o .:? "agi" .!= "0" >>= parseFormulaP)
    <*> (o .:? "luk" .!= "0" >>= parseFormulaP)
    <*> (o .:? "ac"  .!= "0" >>= parseFormulaP)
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
    <*> (o .:? "initialBonus" .!= "1d6" >>= parseFormulaP)

parseJob :: Aeson.Value -> AesonT.Parser Chara.Job
parseJob = Aeson.withObject "Job" $ \o -> do
  jid     <- o .: "id"
  jname   <- o .: "name" >>= parseLang
  alStrs  <- o .:? "alignments" .!= ["G", "N", "E"]
  aligns  <- mapM (\s -> maybe (fail ("Bad alignment: " ++ s)) pure (readMaybe s)) alStrs
  cmdRaw  <- o .:? "battleCommands" .!= []
  cmds    <- mapM parseBattleCommand cmdRaw
  insp    <- o .:? "inspectTrapAbility" .!= "agi" >>= parseFormulaP
  disarm  <- o .:? "disarmTrapAbility"  .!= "agi" >>= parseFormulaP
  needP   <- o .:? "needParam" >>= maybe (pure emptyParam) parseParam
  baseW   <- o .:? "baseWeapon" >>= maybe (pure defaultBaseWeapon) parseWeaponAttr
  ftc     <- o .:? "fightTryCount" .!= "1"    >>= parseFormulaP
  fhb     <- o .:? "fightHitBonus" .!= "lv/5" >>= parseFormulaP
  bac     <- o .:? "baseAC"        .!= "10"   >>= parseFormulaP
  idCh    <- o .:? "identifyItemChance" >>= mapM parseFormulaP
  exps    <- o .: "lvupExps"
  hpf     <- o .: "hpFormula" >>= parseFormulaP
  mpM     <- o .:? "mpMage"   .!= [] >>= mapM parseFormulaP
  mpP     <- o .:? "mpPriest" .!= [] >>= mapM parseFormulaP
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
    defaultBaseWeapon = Item.WeaponAttr [L1, L2] [] (parse' "1d2") [] [] [] (EnJp [] []) Item.ToSingle
    parseLearning = Aeson.withObject "LearningSpell" $ \lo ->
      (,) <$> (lo .: "formula" >>= parseFormulaP) <*> (map SpellID <$> (lo .: "spells"))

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
    "Dispel"     -> Chara.Dispel <$> (o .: "formula" >>= parseFormulaP)
    "Dispell"    -> Chara.Dispel <$> (o .: "formula" >>= parseFormulaP)
    "EnableWhen" -> Chara.EnableWhen <$> (o .: "cmd" >>= parseBattleCommand) <*> (o .: "when" >>= parseFormulaP)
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
    "Damage"        -> Spell.Damage <$> (o .: "formula" >>= parseFormulaP)
    "Cure"          -> Spell.Cure <$> (o .:? "formula" .!= "0" >>= parseFormulaP)
                                  <*> (o .:? "cureStatuses" .!= [] >>= mapM parseStatusError)
    "Resurrection"  -> Spell.Resurrection
                         <$> (o .:? "formula" .!= "1" >>= parseFormulaP)
                         <*> (o .:? "targets" .!= [] >>= mapM (Aeson.withObject "ResT" $ \ro ->
                               (,) <$> (ro .: "status" >>= parseStatusError) <*> (ro .: "prob" >>= parseFormulaP)))
    "ChangeParam"   -> Spell.ChangeParam
                         <$> (o .: "adParam" >>= parseAdParam)
                         <*> (o .: "term"    >>= parseTerm)
                         <*> (o .:? "message" >>= maybe (pure (EnJp "" "")) parseLang)
    "AddStatusError" -> Spell.AddStatusError
                          <$> (o .: "entries" >>= mapM (Aeson.withObject "AddSE" $ \so ->
                                (,,) <$> (so .: "status" >>= parseStatusError)
                                     <*> (so .: "prob" >>= parseFormulaP)
                                     <*> (so .:? "message" >>= maybe (pure (EnJp "" "")) parseLang)))
    "AddLight"      -> Spell.AddLight <$> (o .: "time") <*> (o .:? "super" .!= False)
    "CheckLocation" -> do
      m <- o .:? "mode" .!= ("ViewMap" :: String)
      Spell.CheckLocation <$> maybe (fail ("Bad CheckLocationType: " ++ m)) pure (readMaybe m)
    "MoveLocation"  -> do
      m <- o .:? "mode" .!= ("ViewMap" :: String)
      Spell.MoveLocation <$> maybe (fail ("Bad CheckLocationType: " ++ m)) pure (readMaybe m)
    "IdentifyTrap"  -> Spell.IdentifyTrap <$> (o .: "formula" >>= parseFormulaP)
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
    <$> (o .:? "ac" .!= "0" >>= parseFormulaP)
    <*> (o .:? "st" .!= "0" >>= parseFormulaP)
    <*> (o .:? "at" .!= "0" >>= parseFormulaP)
    <*> (map EnemyLabel <$> (o .:? "resistLabels" .!= []))
    <*> (o .:? "resistError"    .!= [] >>= mapM parseResistError)
    <*> (o .:? "vsEffectLabels" .!= [] >>= mapM parseVsEffect)

parseWeaponAttr :: Aeson.Value -> AesonT.Parser Item.WeaponAttr
parseWeaponAttr = Aeson.withObject "WeaponAttr" $ \o -> do
  tf   <- o .:? "targetF" .!= ["L1", "L2"] >>= mapM parseEnemyLine
  tb   <- o .:? "targetB" .!= []           >>= mapM parseEnemyLine
  dmg  <- o .:? "damage" .!= "1d4" >>= parseFormulaP
  dbl  <- map EnemyLabel  <$> (o .:? "doubleLabels" .!= [])
  atr  <- map EffectLabel <$> (o .:? "attrLabels"   .!= [])
  ase  <- o .:? "addStatusErrors" .!= [] >>= mapM parseAddStatusError
  msgs <- o .:? "attackMessages" >>= maybe (pure (EnJp ["strikes"] ["攻撃した"])) parseLangList
  rngS <- o .:? "targetRange" .!= ("ToSingle" :: String)
  rng  <- maybe (fail ("Unknown targetRange: " ++ rngS)) pure (readMaybe rngS)
  pure (Item.WeaponAttr tf tb dmg dbl atr ase msgs rng)

parseResistError :: Aeson.Value -> AesonT.Parser (StatusError, Formula)
parseResistError = Aeson.withObject "ResistError" $ \o ->
  (,) <$> (o .: "status" >>= parseStatusError) <*> (o .: "prob" >>= parseFormulaP)

parseVsEffect :: Aeson.Value -> AesonT.Parser (EffectLabel, Formula)
parseVsEffect = Aeson.withObject "VsEffect" $ \o ->
  (,) <$> (EffectLabel <$> (o .: "label")) <*> (o .: "formula" >>= parseFormulaP)

parseAddStatusError :: Aeson.Value -> AesonT.Parser (Formula, StatusError, [EffectLabel])
parseAddStatusError = Aeson.withObject "AddStatusError" $ \o ->
  (,,) <$> (o .: "prob" >>= parseFormulaP)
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
    hpf   <- o .:? "hpFormula" .!= "1d4" >>= parseFormulaP
    epar  <- o .:? "param"            >>= maybe (pure (Enemy.param Enemy.emptyDefine)) parseParam
    eac   <- o .:? "ac"               .!= 10
    eexp  <- o .:? "exp"              .!= 10
    frp   <- o .:? "friendlyProb"     .!= 0
    occ   <- o .:? "numOfOccurrences" .!= "1" >>= parseFormulaP
    hpt   <- o .:? "healPerTurn"      .!= 0
    mfp   <- o .:? "moveFrontProb"    .!= 0
    resE  <- o .:? "resistError"      .!= [] >>= mapM parseResistError
    vsE   <- o .:? "vsEffectLabels"   .!= [] >>= mapM parseVsEffect
    atrs  <- map EnemyLabel <$> (o .:? "attrLabels" .!= [])
    acts  <- o .:? "actions"          .!= [] >>= mapM parseEnemyAction
    drops <- o .:? "dropItem"         .!= [] >>= mapM (Aeson.withObject "Drop" $ \do' ->
               (,) <$> (do' .: "prob") <*> (do' .: "itemId" >>= parseFormulaP))
    gold  <- o .:? "dropGold" .!= "0" >>= parseFormulaP
    wbp   <- o .:? "withBackProb"     .!= 0
    bid   <- o .:? "backEnemyID" .!= "0" >>= parseFormulaP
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
                     <*> (o .: "damage" >>= parseFormulaP)
                     <*> (o .:? "target" .!= "1d3" >>= parseFormulaP)
                     <*> (o .:? "addStatusErrors" .!= [] >>= mapM parseAddStatusError)
    "Spelling"  -> Enemy.Spelling  <$> (o .: "spellId" >>= parseFormulaP)
    "Breath"    -> Enemy.Breath    <$> (o .: "damage"  >>= parseFormulaP)
                                   <*> (map EffectLabel <$> (o .:? "labels" .!= []))
    "CallBackup" -> Enemy.CallBackup <$> (o .: "prob"    >>= parseFormulaP)
    "CallBakup"  -> Enemy.CallBackup <$> (o .: "prob"    >>= parseFormulaP)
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
                                    <*> (o .: "itemId" >>= parseFormulaP)
                                    <*> (o .:? "identified" .!= True)
                                    <*> (o .:? "onResult" .!= [] >>= mapM parseGameEvent)
    "LostItem"        -> GE.LostItem <$> (o .:? "target" .!= "Leader" >>= parseTargetType)
                                     <*> (o .: "itemId" >>= parseFormulaP)
                                     <*> (o .:? "onResult" .!= [] >>= mapM parseGameEvent)
    "StripItems"      -> GE.StripItems <$> (o .:? "target" .!= "All" >>= parseTargetType)
                                       <*> (o .:? "includeDead" .!= False)
    "GetGold"         -> GE.GetGold  <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "amount" >>= parseFormulaP)
    "LostGold"        -> GE.LostGold <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "amount" >>= parseFormulaP) <*> (o .:? "onResult" .!= [] >>= mapM parseGameEvent)
    "SetGold"         -> GE.SetGold  <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "amount" >>= parseFormulaP)
    "ChangeHP"        -> GE.ChangeHP <$> (o .:? "target" .!= "All"    >>= parseTargetType) <*> (o .: "amount" >>= parseFormulaP)
    "ChangeMP"        -> GE.ChangeMP <$> (o .:? "target" .!= "All"    >>= parseTargetType)
                                     <*> (o .: "spellKind" >>= parseSpellKind)
                                     <*> (o .: "levels")
                                     <*> (o .: "amount" >>= parseFormulaP)
    "ChangeLevel"     -> GE.ChangeLevel <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "delta" >>= parseFormulaP)
    "ChangeJob"       -> GE.ChangeJob   <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "jobId")
    "LearningSpell"   -> GE.LearningSpell <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (o .: "spellId" >>= parseFormulaP)
    "ForgetSpell"     -> GE.ForgetSpell   <$> (o .:? "target" .!= "Leader" >>= parseTargetType) <*> (SpellID <$> (o .: "spellId"))
    "GiveTitle"       -> GE.GiveTitle     <$> (o .:? "target" .!= "All"    >>= parseTargetType) <*> (o .: "title" >>= parseLang)
    "RemoveTitle"     -> GE.RemoveTitle   <$> (o .:? "target" .!= "All"    >>= parseTargetType) <*> (o .: "title" >>= parseLang)
    "ChangeEventFlag" -> GE.ChangeEventFlag <$> (o .: "index") <*> (o .: "value" >>= parseFormulaP)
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
    "StartBattle"     -> GE.StartBattle <$> (o .: "enemyId" >>= parseFormulaP)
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
    "AiTalk"          -> GE.AiTalk <$> (o .: "profile" >>= parseAiNpcProfile) <*> (o .: "fallback" >>= parseGameEvent)
    "AiReact"         -> GE.AiReact <$> (GameEventID <$> (o .: "profileEventId"))
                                    <*> (o .: "situation" >>= parseLang)
                                    <*> (o .: "fallback" >>= parseGameEvent)
    "Reference"       -> GE.Reference . GameEventID <$> (o .: "eventId")
    "Events"          -> GE.Events <$> (o .: "steps" >>= mapM parseGameEvent)
    "End"             -> pure GE.End
    "Escape"          -> pure GE.Escape
    other             -> fail ("Unknown GameEvent kind: " ++ other)
  where
    parseBranch = Aeson.withObject "Branch" $ \bo ->
      (,) <$> (bo .: "match") <*> (bo .: "event" >>= parseGameEvent)
    parseItemBranch = Aeson.withObject "ItemBranch" $ \bo ->
      (,) <$> (bo .:? "itemId" >>= mapM parseFormulaP) <*> (bo .: "event" >>= parseGameEvent)
    parseRandomChoice = Aeson.withObject "RandomChoice" $ \co ->
      (,) <$> (co .: "label" >>= parseLang) <*> (co .: "event" >>= parseGameEvent)
    parseSwitchCase = Aeson.withObject "SwitchCase" $ \co ->
      (,) <$> (co .: "when" >>= parseCondition) <*> (co .: "event" >>= parseGameEvent)
    parseAiContextRule = Aeson.withObject "AiContextRule" $ \ro ->
      GE.AiContextRule <$> (ro .: "when" >>= parseCondition) <*> (ro .: "fact" >>= parseLang)
    parseAiActionSpec = Aeson.withObject "AiActionSpec" $ \ao ->
      GE.AiActionSpec
        <$> (ao .: "id")
        <*> (ao .: "description" >>= parseLang)
        <*> (ao .:? "guard" >>= mapM parseCondition)
        <*> (ao .: "event" >>= parseGameEvent)
    parseAiNpcProfile = Aeson.withObject "AiNpcProfile" $ \po ->
      GE.AiNpcProfile
        <$> (po .: "id")
        <*> (po .: "name" >>= parseLang)
        <*> (po .:? "prompt" >>= maybe (pure (EnJp "Speak to them:" "話しかける：")) parseLang)
        <*> (po .:? "pic" >>= mapM parsePictureInf)
        <*> (po .: "persona" >>= parseLang)
        <*> (po .:? "background" >>= maybe (pure (EnJp "" "")) parseLang)
        <*> (po .:? "forbidden"  >>= maybe (pure (EnJp "" "")) parseLang)
        <*> (po .:? "contextRules" .!= [] >>= mapM parseAiContextRule)
        <*> (po .:? "actions"      .!= [] >>= mapM parseAiActionSpec)
        <*> (fmap GameEventID <$> (po .:? "returnEventId"))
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
    "FormulaCheckParty"      -> GE.FormulaCheckParty  <$> (o .: "formula" >>= parseFormulaP)
    "FormulaCheckLeader"     -> GE.FormulaCheckLeader <$> (o .: "formula" >>= parseFormulaP)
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
  , mdRooms       :: ![[Coord2D]]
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
  rms     <- o .:? "rooms"       .!= [] >>= mapM parseRoomGroup
  thm     <- o .:? "theme"
  pure (MazeDef fz nm bounds ls gen patches encs rbs rms thm)

parseCoord2D :: Aeson.Value -> AesonT.Parser Coord2D
parseCoord2D v = do
  xs <- Aeson.parseJSON v
  case xs of
    [cx, cy] -> pure (cx, cy)
    _        -> fail "Coord2D must be [x, y]"

parseRoomGroup :: Aeson.Value -> AesonT.Parser [Coord2D]
parseRoomGroup v@(Aeson.Array _) =
  Aeson.withArray "RoomCoords" (mapM parseCoord2D . foldr (:) []) v
parseRoomGroup v@(Aeson.Object _) =
  Aeson.withObject "RoomRect" (\o -> do
    rx <- o .: "x"
    ry <- o .: "y"
    rw <- o .: "w"
    rh <- o .: "h"
    if rw <= 0 || rh <= 0
      then fail "Room rectangle requires positive w and h"
      else pure [ (rx + dx, ry + dy) | dy <- [0 .. rh - 1], dx <- [0 .. rw - 1] ]) v
parseRoomGroup _ = fail "Each entry in 'rooms' must be a list of [x,y] coords or {x,y,w,h}"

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
