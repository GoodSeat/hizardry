{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioExporter
  ( ExportMazeSpec(..)
  , ExportFlagPatch(..)
  , ExportEncounterRule(..)
  , ExportMazeKind(..)
  , exportScenarioToDirectory
  , encodePrettyJson
  , mazeToAsciiLines
  ) where

import PreludeL
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.List (intersperse, sortOn)
import qualified Data.Map as Map
import Data.Maybe (catMaybes)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)

import Data.Formula (Formula)
import Data.Manifest
import Data.Maze
import Data.PlayEvent (BGMType(..), SEType(..))
import Data.Primitive
import Data.SaveData (encodeCharacterJson)
import Data.World
import Engine.GameAuto
import qualified Data.Characters as Chara
import qualified Data.Enemies as Enemy
import qualified Data.GameEvent as GE
import qualified Data.Items as Item
import qualified Data.Spells as Spell

-- ==========================================================================
-- Export Specs
-- ==========================================================================

data ExportFlagPatch = ExportFlagPatch
  { efpFlagIndex :: !Int
  , efpMinValue  :: !Int
  , efpX         :: !Int
  , efpY         :: !Int
  , efpSetFaces  :: ![(Direction, Face)]
  }

data ExportEncounterRule = ExportEncounterRule
  { eerMaxDist :: !(Maybe Int)
  , eerMinX    :: !(Maybe Int)
  , eerMaxX    :: !(Maybe Int)
  , eerMinY    :: !(Maybe Int)
  , eerMaxY    :: !(Maybe Int)
  , eerProb    :: !Int
  , eerEnemies :: ![EnemyID]
  }

data ExportMazeKind
  = ExportFiniteMaze Coord2D Size2D Maze
  | ExportSolidPillars Int Int [Coord2D] [(Coord2D, [Notice])]

data ExportMazeSpec = ExportMazeSpec
  { emsFileName    :: !String
  , emsZ           :: !Int
  , emsName        :: !(LanguageSet String)
  , emsTheme       :: !(Maybe String)
  , emsKind        :: !ExportMazeKind
  , emsFlagPatches :: ![ExportFlagPatch]
  , emsEncounters  :: ![ExportEncounterRule]
  , emsRoomBattles :: ![(Coord2D, (Int, [EnemyID]))]
  }

-- ==========================================================================
-- Export Entry Point
-- ==========================================================================

exportScenarioToDirectory
  :: FilePath
  -> InitScenario
  -> InitWorld
  -> [ExportMazeSpec]
  -> AssetManifest
  -> AudioManifest
  -> IO ()
exportScenarioToDirectory outDir is iw mazeSpecs assetM audioM = do
  createDirectoryIfMissing True outDir
  createDirectoryIfMissing True (outDir ++ "/mazes")

  writeJson (outDir ++ "/scenario.json") (encodeScenarioMeta is iw)
  writeJson (outDir ++ "/races.json")    (Aeson.toJSON (map encodeRace (initRaces is)))
  writeJson (outDir ++ "/jobs.json")     (Aeson.toJSON (map encodeJob  (initJobs is)))
  writeJson (outDir ++ "/spells.json")   (Aeson.toJSON [encodeSpell sid d | (sid, d) <- Map.toAscList (initSpells is)])
  writeJson (outDir ++ "/items.json")    (Aeson.toJSON [encodeItem iid d | (iid, d) <- Map.toAscList (initItems is)])
  writeJson (outDir ++ "/enemies.json")  (Aeson.toJSON [encodeEnemy eid d | (eid, d) <- Map.toAscList (initEnemies is)])
  writeJson (outDir ++ "/events.json")   (encodeEventsFile is)
  writeJson (outDir ++ "/assets.json")   (encodeAssetManifest assetM)
  writeJson (outDir ++ "/audio.json")    (encodeAudioManifest audioM)

  forM_ mazeSpecs $ \ms ->
    writeJson (outDir ++ "/mazes/" ++ emsFileName ms) (encodeMazeSpec ms)

writeJson :: FilePath -> Aeson.Value -> IO ()
writeJson path val = LBS.writeFile path (encodePrettyJson val <> "\n")

-- | Pretty-print an Aeson 'Aeson.Value' with 2-space indentation, sorted object
--   keys, UTF-8 text preserved verbatim, and short primitive-only arrays kept
--   compact on a single line for readability.
encodePrettyJson :: Aeson.Value -> LBS.ByteString
encodePrettyJson = BSB.toLazyByteString . go 0
  where
    indent n = BSB.string7 (replicate (n * 2) ' ')

    isScalar (Aeson.Number _) = True
    isScalar (Aeson.Bool _)   = True
    isScalar Aeson.Null       = True
    isScalar _                = False

    isShortIdent (Aeson.String t) =
      T.length t <= 20 && not (T.any (\c -> c == '\n' || c == '\r' || c == ' ') t)
    isShortIdent _ = False

    isInlineArray elems
      | null elems = True
      | all isScalar elems = length elems <= 16
      | all isShortIdent elems =
          length elems <= 6 && sum (map (\v -> case v of Aeson.String t -> T.length t + 4; _ -> 4) elems) <= 72
      | otherwise = False

    go _ (Aeson.Object km)
      | KM.null km = BSB.string7 "{}"
    go lvl (Aeson.Object km) =
      let kvs = sortOn (Key.toText . fst) (KM.toList km)
          renderPair (k, v) =
            indent (lvl + 1)
              <> BSB.lazyByteString (Aeson.encode (Key.toText k))
              <> BSB.string7 ": "
              <> go (lvl + 1) v
      in BSB.string7 "{\n"
           <> mconcat (intersperse (BSB.string7 ",\n") (map renderPair kvs))
           <> BSB.char7 '\n'
           <> indent lvl
           <> BSB.char7 '}'

    go _ (Aeson.Array arr)
      | null elems = BSB.string7 "[]"
      | isInlineArray elems =
          BSB.char7 '['
            <> mconcat (intersperse (BSB.string7 ", ") (map (BSB.lazyByteString . Aeson.encode) elems))
            <> BSB.char7 ']'
      where
        elems = toList arr
    go lvl (Aeson.Array arr) =
      let elems = toList arr
          renderElem v = indent (lvl + 1) <> go (lvl + 1) v
      in BSB.string7 "[\n"
           <> mconcat (intersperse (BSB.string7 ",\n") (map renderElem elems))
           <> BSB.char7 '\n'
           <> indent lvl
           <> BSB.char7 ']'

    go _ v = BSB.lazyByteString (Aeson.encode v)

-- ==========================================================================
-- Helpers
-- ==========================================================================

encodeLang :: LanguageSet String -> Aeson.Value
encodeLang (En e)      = Aeson.object ["en" .= e]
encodeLang (Jp j)      = Aeson.object ["jp" .= j]
encodeLang (EnJp e j)  = Aeson.object ["en" .= e, "jp" .= j]

encodeLangList :: LanguageSet [String] -> Aeson.Value
encodeLangList (En e)     = Aeson.object ["en" .= e, "jp" .= e]
encodeLangList (Jp j)     = Aeson.object ["en" .= j, "jp" .= j]
encodeLangList (EnJp e j) = Aeson.object ["en" .= e, "jp" .= j]

encodeFormula :: Formula -> Aeson.Value
encodeFormula = Aeson.toJSON . show

encodeParam :: Parameter -> Aeson.Value
encodeParam p = Aeson.object
  [ "str" .= strength p, "iq"  .= iq p,  "pie" .= piety p
  , "vit" .= vitality p, "agi" .= agility p, "luk" .= luck p
  ]

encodeAdParam :: AdParam -> Aeson.Value
encodeAdParam ap = Aeson.object
  [ "str"  .= encodeFormula (adStrength ap)
  , "iq"   .= encodeFormula (adIq ap)
  , "pie"  .= encodeFormula (adPiety ap)
  , "vit"  .= encodeFormula (adVitality ap)
  , "agi"  .= encodeFormula (adAgility ap)
  , "luk"  .= encodeFormula (adLuck ap)
  , "ac"   .= encodeFormula (adAC ap)
  , "name" .= adName ap
  ]

encodeTerm :: Term -> Aeson.Value
encodeTerm OnlyInBattle     = Aeson.String "OnlyInBattle"
encodeTerm OnlyInMaze       = Aeson.String "OnlyInMaze"
encodeTerm (TillPastTime n) = Aeson.object ["kind" .= ("TillPastTime" :: String), "turns" .= n]

encodeStatusError :: StatusError -> Aeson.Value
encodeStatusError Silence     = Aeson.String "Silence"
encodeStatusError Sleep       = Aeson.String "Sleep"
encodeStatusError Paralysis   = Aeson.String "Paralysis"
encodeStatusError Stoned      = Aeson.String "Stoned"
encodeStatusError Dead        = Aeson.String "Dead"
encodeStatusError Ash         = Aeson.String "Ash"
encodeStatusError Lost        = Aeson.String "Lost"
encodeStatusError Hidden      = Aeson.String "Hidden"
encodeStatusError Found       = Aeson.String "Found"
encodeStatusError (Poison n)  = Aeson.object ["kind" .= ("Poison" :: String),  "level" .= n]
encodeStatusError (Fear n)    = Aeson.object ["kind" .= ("Fear" :: String),    "turns" .= n]
encodeStatusError (Drain n)   = Aeson.object ["kind" .= ("Drain" :: String),   "level" .= n]
encodeStatusError (Command s) = Aeson.object ["kind" .= ("Command" :: String), "arg"   .= s]

encodePictureInf :: PictureInf -> Aeson.Value
encodePictureInf Null                  = Aeson.Null
encodePictureInf (Single (PictureID n))= Aeson.toJSON n
encodePictureInf (Trans dx dy p)       = Aeson.object ["kind" .= ("Trans" :: String), "dx" .= dx, "dy" .= dy, "pic" .= encodePictureInf p]
encodePictureInf (Clip a b)            = Aeson.object ["kind" .= ("Clip" :: String),  "base" .= encodePictureInf a, "mask" .= encodePictureInf b]
encodePictureInf (Xor a b)             = Aeson.object ["kind" .= ("Xor" :: String),   "a" .= encodePictureInf a, "b" .= encodePictureInf b]
encodePictureInf (Diff a b)            = Aeson.object ["kind" .= ("Diff" :: String),  "a" .= encodePictureInf a, "b" .= encodePictureInf b]
encodePictureInf (List ps)             = Aeson.object ["kind" .= ("List" :: String),  "layers" .= map encodePictureInf ps]

encodeCoord :: Coord -> Aeson.Value
encodeCoord (cx, cy, cz) = Aeson.toJSON [cx, cy, cz]

encodePosition :: Position -> Aeson.Value
encodePosition p = Aeson.object
  [ "direction" .= show (direction p), "x" .= x p, "y" .= y p, "z" .= z p ]

-- ==========================================================================
-- Scenario Meta
-- ==========================================================================

encodeScenarioMeta :: InitScenario -> InitWorld -> Aeson.Value
encodeScenarioMeta is iw =
  let opt  = initScenarioOption is
      caps = scenarioCapabilities opt
      tn   = scenarioTownNames opt
      sp   = scenarioPictures opt
      fms  = initScenarioFormulas is
      uiTag UICui   = "cui" :: String
      uiTag UIGui2D = "gui2d"
      uiTag UIGui3D = "gui3d"
      inTag DirectKey  = "direct_key" :: String
      inTag CursorMenu = "cursor_menu"
      shopObj = Aeson.object
        [ Key.fromString (show (itemId iid)) .= cnt
        | (iid, cnt) <- Map.toAscList (initShopItems iw)
        ]
      charsArr = catMaybes
        [ Aeson.decode (encodeCharacterJson cid c) :: Maybe Aeson.Value
        | (cid, c) <- Map.toAscList (initAllCharacters iw)
        ]
  in Aeson.object
    [ "id"                  .= initScenarioName is
    , "version"             .= initScenarioVersion is
    , "enteringMazeMessage" .= initEnteringMazeMessage is
    , "encKey"              .= initEncKey is
    , "capabilities"        .= Aeson.object
        [ "uiModes"      .= map uiTag (supportedUIModes caps)
        , "defaultUI"    .= uiTag (defaultUIMode caps)
        , "inputModes"   .= map inTag (supportedInputModes caps)
        , "defaultInput" .= inTag (defaultInputMode caps)
        ]
    , "options"             .= Aeson.object
        [ "dumapicModes"    .= map show (enableEffectDumapic opt)
        , "minimapModes"    .= map show (enableMinimapType opt)
        , "itemCompendium"  .= enableItemCompendium opt
        , "enemyCompendium" .= enableEnemyCompendium opt
        ]
    , "townNames"           .= Aeson.object
        [ "castle"          .= encodeLang (townCastle tn)
        , "tavern"          .= encodeLang (townTavern tn)
        , "inn"             .= encodeLang (townInn tn)
        , "tradingPost"     .= encodeLang (townTradingPost tn)
        , "temple"          .= encodeLang (townTemple tn)
        , "edgeOfTown"      .= encodeLang (townEdgeOfTown tn)
        , "trainingGrounds" .= encodeLang (townTrainingGrounds tn)
        ]
    , "pictures"            .= Aeson.object
        [ "castle"              .= pictureID (picCastle sp)
        , "tavern"              .= pictureID (picTavern sp)
        , "inn"                 .= pictureID (picInn sp)
        , "tradingPost"         .= pictureID (picTradingPost sp)
        , "temple"              .= pictureID (picTemple sp)
        , "edgeOfTown"          .= pictureID (picEdgeOfTown sp)
        , "trainingGrounds"     .= pictureID (picTrainingGrounds sp)
        , "annihilation"        .= pictureID (picAnnihilation sp)
        , "treasureChestClosed" .= pictureID (picTreasureChestClosed sp)
        , "treasureChestOpened" .= pictureID (picTreasureChestOpened sp)
        ]
    , "formulas"            .= Aeson.object
        [ "invokeTrapInspectProb"   .= show (invokeTrapInspectProb fms)
        , "invokeTrapDisarmProb"    .= show (invokeTrapDisarmProb fms)
        , "fleeSucceedProb"         .= show (fleeSucceedProb fms)
        , "changeAlignmentProb"     .= show (changeAlignmentProb fms)
        , "templeResurrectDeadProb" .= show (templeResurrectDeadProb fms)
        , "templeResurrectAshProb"  .= show (templeResurrectAshProb fms)
        , "templeFeeDead"           .= show (templeFeeDead fms)
        , "templeFeeAsh"            .= show (templeFeeAsh fms)
        , "templeFeeStoned"         .= show (templeFeeStoned fms)
        , "templeFeeParalysis"      .= show (templeFeeParalysis fms)
        , "partySurpriseProb"       .= show (partySurpriseProb fms)
        , "enemySurpriseProb"       .= show (enemySurpriseProb fms)
        , "hideSucceedProb"         .= show (hideSucceedProb fms)
        , "initiativeFormula"       .= show (initiativeFormula fms)
        , "strHitBonus"             .= show (strHitBonus fms)
        , "strDamageBonus"          .= show (strDamageBonus fms)
        ]
    , "innPlans"            .=
        [ Aeson.object
            [ "key"         .= innPlanKey p
            , "name"        .= encodeLang (innPlanName p)
            , "healPerWeek" .= innPlanHealPerWeek p
            , "costPerWeek" .= innPlanCostPerWeek p
            , "daysPerTick" .= innPlanDaysPerTick p
            ]
        | p <- innPlans fms
        ]
    , "shopItems"            .= shopObj
    , "initialParty"         .= map characterId (initParty iw)
    , "initialTavernMembers" .= map characterId (initInTavernMember iw)
    , "initialCharacters"    .= charsArr
    ]

-- ==========================================================================
-- Races & Jobs
-- ==========================================================================

encodeRace :: Chara.Race -> Aeson.Value
encodeRace r = Aeson.object
  [ "id"           .= Chara.raceID r
  , "name"         .= encodeLang (Chara.raceName r)
  , "initialParam" .= encodeParam (Chara.initialParam r)
  , "maxParam"     .= encodeParam (Chara.maxParam r)
  , "initialBonus" .= encodeFormula (Chara.initialBonus r)
  ]

encodeBattleCmd :: Chara.BattleCommand -> Aeson.Value
encodeBattleCmd Chara.Fight   = Aeson.String "Fight"
encodeBattleCmd Chara.Spell   = Aeson.String "Spell"
encodeBattleCmd Chara.Hide    = Aeson.String "Hide"
encodeBattleCmd Chara.Ambush  = Aeson.String "Ambush"
encodeBattleCmd Chara.Run     = Aeson.String "Run"
encodeBattleCmd Chara.Parry   = Aeson.String "Parry"
encodeBattleCmd Chara.UseItem = Aeson.String "UseItem"
encodeBattleCmd (Chara.Dispel f)  = Aeson.object ["kind" .= ("Dispel" :: String), "formula" .= encodeFormula f]
encodeBattleCmd (Chara.EnableWhen c f) = Aeson.object ["kind" .= ("EnableWhen" :: String), "cmd" .= encodeBattleCmd c, "when" .= encodeFormula f]

encodeJob :: Chara.Job -> Aeson.Value
encodeJob j = Aeson.object $
  [ "id"                 .= Chara.jobID j
  , "name"               .= encodeLang (Chara.jobName j)
  , "alignments"         .= map show (Chara.enableAlignments j)
  , "battleCommands"     .= map encodeBattleCmd (Chara.enableBattleCommands j)
  , "inspectTrapAbility" .= encodeFormula (Chara.inspectTrapAbility j)
  , "disarmTrapAbility"  .= encodeFormula (Chara.disarmTrapAbility j)
  , "needParam"          .= encodeParam (Chara.needParameter j)
  , "baseWeapon"         .= encodeWeaponAttr (Chara.baseWeaponAttr j)
  , "fightTryCount"      .= encodeFormula (Chara.fightTryCount j)
  , "fightHitBonus"      .= encodeFormula (Chara.fightHitBonus j)
  , "baseAC"             .= encodeFormula (Chara.baseAC j)
  , "lvupExps"           .= Chara.lvupExps j
  , "hpFormula"          .= encodeFormula (Chara.hpFormula j)
  , "mpMage"             .= map encodeFormula (fst (Chara.mpFormula j))
  , "mpPriest"           .= map encodeFormula (snd (Chara.mpFormula j))
  , "learningSpells"     .= [ Aeson.object ["formula" .= encodeFormula f, "spells" .= map spellId sids]
                            | (f, sids) <- Chara.learningSpells j ]
  ] ++ maybe [] (\f -> ["identifyItemChance" .= encodeFormula f]) (Chara.identifyItemChance j)

-- ==========================================================================
-- Spells
-- ==========================================================================

encodeSpellEffect :: Spell.Effect -> Aeson.Value
encodeSpellEffect (Spell.Damage f) =
  Aeson.object ["kind" .= ("Damage" :: String), "formula" .= encodeFormula f]
encodeSpellEffect (Spell.Cure f sts) =
  Aeson.object ["kind" .= ("Cure" :: String), "formula" .= encodeFormula f, "cureStatuses" .= map encodeStatusError sts]
encodeSpellEffect (Spell.Resurrection f tgts) =
  Aeson.object
    [ "kind" .= ("Resurrection" :: String)
    , "formula" .= encodeFormula f
    , "targets" .= [ Aeson.object ["status" .= encodeStatusError st, "prob" .= encodeFormula p] | (st, p) <- tgts ]
    ]
encodeSpellEffect (Spell.ChangeParam ap tm msg) =
  Aeson.object ["kind" .= ("ChangeParam" :: String), "adParam" .= encodeAdParam ap, "term" .= encodeTerm tm, "message" .= encodeLang msg]
encodeSpellEffect (Spell.AddStatusError es) =
  Aeson.object
    [ "kind" .= ("AddStatusError" :: String)
    , "entries" .= [ Aeson.object ["status" .= encodeStatusError st, "prob" .= encodeFormula p, "message" .= encodeLang m] | (st, p, m) <- es ]
    ]
encodeSpellEffect (Spell.AddLight t sup) =
  Aeson.object ["kind" .= ("AddLight" :: String), "time" .= t, "super" .= sup]
encodeSpellEffect (Spell.CheckLocation m) =
  Aeson.object ["kind" .= ("CheckLocation" :: String), "mode" .= show m]
encodeSpellEffect (Spell.MoveLocation m) =
  Aeson.object ["kind" .= ("MoveLocation" :: String), "mode" .= show m]
encodeSpellEffect (Spell.IdentifyTrap f) =
  Aeson.object ["kind" .= ("IdentifyTrap" :: String), "formula" .= encodeFormula f]
encodeSpellEffect (Spell.Event eid) =
  Aeson.object ["kind" .= ("Event" :: String), "eventId" .= mazeEventID eid]

encodeSpell :: SpellID -> Spell.Define -> Aeson.Value
encodeSpell sid d = Aeson.object
  [ "id"          .= spellId sid
  , "name"        .= Spell.name d
  , "kind"        .= show (Spell.kind d)
  , "lv"          .= Spell.lv d
  , "attrLabels"  .= map (\(EffectLabel s) -> s) (Spell.attrLabels d)
  , "target"      .= show (Spell.target d)
  , "effect"      .= encodeSpellEffect (Spell.effect d)
  , "enableIn"    .= map show (Spell.enableIn d)
  , "information" .= encodeLang (Spell.information d)
  ]

-- ==========================================================================
-- Items
-- ==========================================================================

encodeResistError :: (StatusError, Formula) -> Aeson.Value
encodeResistError (st, p) = Aeson.object ["status" .= encodeStatusError st, "prob" .= encodeFormula p]

encodeVsEffect :: (EffectLabel, Formula) -> Aeson.Value
encodeVsEffect (EffectLabel l, f) = Aeson.object ["label" .= l, "formula" .= encodeFormula f]

encodeAddStatusError :: (Formula, StatusError, [EffectLabel]) -> Aeson.Value
encodeAddStatusError (p, st, ls) = Aeson.object
  [ "prob"   .= encodeFormula p
  , "status" .= encodeStatusError st
  , "labels" .= map (\(EffectLabel s) -> s) ls
  ]

encodeWeaponAttr :: Item.WeaponAttr -> Aeson.Value
encodeWeaponAttr w = Aeson.object
  [ "targetF"         .= map show (Item.targetF w)
  , "targetB"         .= map show (Item.targetB w)
  , "damage"          .= encodeFormula (Item.damage w)
  , "doubleLabels"    .= map (\(EnemyLabel s) -> s) (Item.doubleLabels w)
  , "attrLabels"      .= map (\(EffectLabel s) -> s) (Item.attrLabels w)
  , "addStatusErrors" .= map encodeAddStatusError (Item.addStatusErrors w)
  , "attackMessages"  .= encodeLangList (Item.attackMessages w)
  , "targetRange"     .= show (Item.targetRange w)
  ]

encodeEquipBasePairs :: Item.EquipBaseAttr -> [(Aeson.Key, Aeson.Value)]
encodeEquipBasePairs b =
  [ "ac"             .= encodeFormula (Item.ac b)
  , "st"             .= encodeFormula (Item.st b)
  , "at"             .= encodeFormula (Item.at b)
  , "resistLabels"   .= map (\(EnemyLabel s) -> s) (Item.resistLabels b)
  , "resistError"    .= map encodeResistError (Item.resistError b)
  , "vsEffectLabels" .= map encodeVsEffect (Item.vsEffectLabels b)
  ]

encodeEquipObject :: Item.EquipObject -> Aeson.Value
encodeEquipObject (Item.Weapon b w) = Aeson.object $
  [ "slot"            .= ("Weapon" :: String)
  , "targetF"         .= map show (Item.targetF w)
  , "targetB"         .= map show (Item.targetB w)
  , "damage"          .= encodeFormula (Item.damage w)
  , "doubleLabels"    .= map (\(EnemyLabel s) -> s) (Item.doubleLabels w)
  , "attrLabels"      .= map (\(EffectLabel s) -> s) (Item.attrLabels w)
  , "addStatusErrors" .= map encodeAddStatusError (Item.addStatusErrors w)
  , "attackMessages"  .= encodeLangList (Item.attackMessages w)
  , "targetRange"     .= show (Item.targetRange w)
  ] ++ encodeEquipBasePairs b
encodeEquipObject (Item.Shield b)    = Aeson.object (("slot" .= ("Shield" :: String))    : encodeEquipBasePairs b)
encodeEquipObject (Item.Helmet b)    = Aeson.object (("slot" .= ("Helmet" :: String))    : encodeEquipBasePairs b)
encodeEquipObject (Item.Armour b)    = Aeson.object (("slot" .= ("Armour" :: String))    : encodeEquipBasePairs b)
encodeEquipObject (Item.Gauntlet b)  = Aeson.object (("slot" .= ("Gauntlet" :: String))  : encodeEquipBasePairs b)
encodeEquipObject (Item.Accessory b) = Aeson.object (("slot" .= ("Accessory" :: String)) : encodeEquipBasePairs b)

encodeItemUseEffect :: (Item.Effect, (Int, Item.WhenBroken)) -> Aeson.Value
encodeItemUseEffect (eff, (bp, wb)) = Aeson.object $
  (case eff of
     Item.EqSpell sid -> ["kind" .= ("EqSpell" :: String), "spellId" .= spellId sid]
     Item.Happens eid -> ["kind" .= ("Happens" :: String), "eventId" .= mazeEventID eid])
  ++ [ "breakProb"  .= bp
     , "whenBroken" .= case wb of
         Item.Lost -> Aeson.String "Lost"
         Item.ChangeTo (ItemInf iid det) -> Aeson.object ["itemId" .= itemId iid, "identified" .= det]
     ]

encodeItemAttr :: Item.Attribute -> Aeson.Value
encodeItemAttr Item.CantDrop     = Aeson.String "CantDrop"
encodeItemAttr Item.Cursed       = Aeson.String "Cursed"
encodeItemAttr (Item.Heal n eqO) = Aeson.object ["kind" .= ("Heal" :: String), "amount" .= n, "onlyWhenEquip" .= eqO]

encodeUserType :: Item.UserType -> Aeson.Value
encodeUserType Item.All       = Aeson.String "All"
encodeUserType (Item.Only js) = Aeson.toJSON js

encodeItem :: ItemID -> Item.Define -> Aeson.Value
encodeItem iid d = Aeson.object $
  [ "id"               .= itemId iid
  , "name"             .= encodeLang (Item.name d)
  , "nameUndetermined" .= encodeLang (Item.nameUndetermined d)
  , "itemType"         .= show (Item.itemType d)
  , "attributes"       .= map encodeItemAttr (Item.attributes d)
  , "valueInShop"      .= Item.valueInShop d
  , "enableToEquip"    .= encodeUserType (Item.enableToEquip d)
  , "enableToUse"      .= encodeUserType (Item.enableToUse d)
  , "itemLv"           .= Item.itemLv d
  , "description"      .= encodeLang (fst (Item.itemInformation d))
  , "picture"          .= encodePictureInf (snd (Item.itemInformation d))
  ]
  ++ maybe [] (\e -> ["usingEffect" .= encodeItemUseEffect e]) (Item.usingEffect d)
  ++ maybe [] (\e -> ["spEffect"    .= encodeItemUseEffect e]) (Item.spEffect d)
  ++ maybe [] (\e -> ["equip"       .= encodeEquipObject e])   (Item.equipType d)

-- ==========================================================================
-- Enemies
-- ==========================================================================

encodeEnemyAction :: Enemy.Action -> Aeson.Value
encodeEnemyAction Enemy.Run = Aeson.String "Run"
encodeEnemyAction (Enemy.Fight c dmg tgt ase) = Aeson.object
  [ "kind"            .= ("Fight" :: String)
  , "count"           .= c
  , "damage"          .= encodeFormula dmg
  , "target"          .= encodeFormula tgt
  , "addStatusErrors" .= map encodeAddStatusError ase
  ]
encodeEnemyAction (Enemy.Spelling f) =
  Aeson.object ["kind" .= ("Spelling" :: String), "spellId" .= encodeFormula f]
encodeEnemyAction (Enemy.Breath dmg ls) =
  Aeson.object ["kind" .= ("Breath" :: String), "damage" .= encodeFormula dmg, "labels" .= map (\(EffectLabel s) -> s) ls]
encodeEnemyAction (Enemy.CallBackup f) =
  Aeson.object ["kind" .= ("CallBackup" :: String), "prob" .= encodeFormula f]

encodeEnemy :: EnemyID -> Enemy.Define -> Aeson.Value
encodeEnemy eid d = Aeson.object $
  [ "id"               .= enemyID eid
  , "name"             .= encodeLang (Enemy.name d)
  , "nameUndetermined" .= encodeLang (Enemy.nameUndetermined d)
  , "pic"              .= encodePictureInf (Enemy.pic d)
  , "picUndetermined"  .= encodePictureInf (Enemy.picUndetermined d)
  , "lv"               .= Enemy.lv d
  , "hpFormula"        .= encodeFormula (Enemy.hpFormula d)
  , "param"            .= encodeParam (Enemy.param d)
  , "ac"               .= Enemy.ac d
  , "exp"              .= Enemy.exp d
  , "friendlyProb"     .= Enemy.friendlyProb d
  , "numOfOccurrences" .= encodeFormula (Enemy.numOfOccurrences d)
  , "healPerTurn"      .= Enemy.healPerTurn d
  , "moveFrontProb"    .= Enemy.moveFrontProb d
  , "resistError"      .= map encodeResistError (Enemy.resistError d)
  , "vsEffectLabels"   .= map encodeVsEffect (Enemy.vsEffectLabels d)
  , "attrLabels"       .= map (\(EnemyLabel s) -> s) (Enemy.attrLabels d)
  , "actions"          .= map encodeEnemyAction (Enemy.actions d)
  , "dropItem"         .= [ Aeson.object ["prob" .= p, "itemId" .= encodeFormula f] | (p, f) <- Enemy.dropItem d ]
  , "dropGold"         .= encodeFormula (Enemy.dropGold d)
  , "withBackProb"     .= Enemy.withBackProb d
  , "backEnemyID"      .= encodeFormula (Enemy.backEnemyID d)
  , "enableRun"        .= Enemy.enableRun d
  ] ++ maybe [] (\b -> ["enemyBGM" .= b]) (Enemy.enemyBGM d)

-- ==========================================================================
-- Events
-- ==========================================================================

encodeCondition :: GE.Condition -> Aeson.Value
encodeCondition GE.Otherwise = Aeson.String "Otherwise"
encodeCondition (GE.PartyHasItem iid det) = Aeson.object ["kind" .= ("PartyHasItem" :: String), "itemId" .= itemId iid, "identified" .= det]
encodeCondition (GE.PartyExistAlignment as) = Aeson.object ["kind" .= ("PartyExistAlignment" :: String), "alignments" .= map show as]
encodeCondition (GE.PartyNotExistAlignment as) = Aeson.object ["kind" .= ("PartyNotExistAlignment" :: String), "alignments" .= map show as]
encodeCondition (GE.PartyPositionIs ps) = Aeson.object ["kind" .= ("PartyPositionIs" :: String), "positions" .= map encodePosition ps]
encodeCondition (GE.LeaderKnowSpell sid) = Aeson.object ["kind" .= ("LeaderKnowSpell" :: String), "spellId" .= spellId sid]
encodeCondition (GE.PartyHasTitle ls) = Aeson.object ["kind" .= ("PartyHasTitle" :: String), "title" .= encodeLang ls]
encodeCondition (GE.AnyOneKnowSpell sid) = Aeson.object ["kind" .= ("AnyOneKnowSpell" :: String), "spellId" .= spellId sid]
encodeCondition (GE.LeaderIsJobOf js) = Aeson.object ["kind" .= ("LeaderIsJobOf" :: String), "jobs" .= js]
encodeCondition (GE.AnyOneIsJobOf js) = Aeson.object ["kind" .= ("AnyOneIsJobOf" :: String), "jobs" .= js]
encodeCondition (GE.FormulaCheckParty f) = Aeson.object ["kind" .= ("FormulaCheckParty" :: String), "formula" .= encodeFormula f]
encodeCondition (GE.FormulaCheckLeader f) = Aeson.object ["kind" .= ("FormulaCheckLeader" :: String), "formula" .= encodeFormula f]
encodeCondition (GE.And cs) = Aeson.object ["kind" .= ("And" :: String), "conditions" .= map encodeCondition cs]
encodeCondition (GE.Or  cs) = Aeson.object ["kind" .= ("Or" :: String),  "conditions" .= map encodeCondition cs]

encodeGameEvent :: GE.Define -> Aeson.Value
encodeGameEvent GE.ReturnCastle       = Aeson.object ["kind" .= ("ReturnCastle" :: String)]
encodeGameEvent (GE.MoveTo c)         = Aeson.object ["kind" .= ("MoveTo" :: String), "coord" .= encodeCoord c]
encodeGameEvent (GE.StairsToUpper c)  = Aeson.object ["kind" .= ("StairsToUpper" :: String), "coord" .= encodeCoord c]
encodeGameEvent (GE.StairsToLower c)  = Aeson.object ["kind" .= ("StairsToLower" :: String), "coord" .= encodeCoord c]
encodeGameEvent (GE.Message t mp)     = Aeson.object $ ["kind" .= ("Message" :: String), "text" .= encodeLang t] ++ picPair mp
encodeGameEvent (GE.MessageTime t mp ms) = Aeson.object $ ["kind" .= ("MessageTime" :: String), "text" .= encodeLang t, "ms" .= ms] ++ picPair mp
encodeGameEvent (GE.FlashMessage t)   = Aeson.object ["kind" .= ("FlashMessage" :: String), "text" .= encodeLang t]
encodeGameEvent (GE.FlashMessageTime t ms) = Aeson.object ["kind" .= ("FlashMessageTime" :: String), "text" .= encodeLang t, "ms" .= ms]
encodeGameEvent (GE.Select t mp bs)   = Aeson.object $ ["kind" .= ("Select" :: String), "text" .= encodeLang t, "branches" .= map encodeBranch bs] ++ picPair mp
encodeGameEvent (GE.Ask t mp bs)      = Aeson.object $ ["kind" .= ("Ask" :: String), "text" .= encodeLang t, "branches" .= map encodeBranch bs] ++ picPair mp
encodeGameEvent (GE.SelectC t c mp bs)= Aeson.object $ ["kind" .= ("SelectC" :: String), "text" .= encodeLang t, "cmd" .= encodeLang c, "branches" .= map encodeBranch bs] ++ picPair mp
encodeGameEvent (GE.AskC t c mp bs)   = Aeson.object $ ["kind" .= ("AskC" :: String), "text" .= encodeLang t, "cmd" .= encodeLang c, "branches" .= map encodeBranch bs] ++ picPair mp
encodeGameEvent (GE.MessageT i t mp)  = Aeson.object $ ["kind" .= ("MessageT" :: String), "targetIndex" .= i, "text" .= encodeLang t] ++ picPair mp
encodeGameEvent (GE.MessageTimeT i t mp ms) = Aeson.object $ ["kind" .= ("MessageTimeT" :: String), "targetIndex" .= i, "text" .= encodeLang t, "ms" .= ms] ++ picPair mp
encodeGameEvent (GE.SelectT i t mp bs)= Aeson.object $ ["kind" .= ("SelectT" :: String), "targetIndex" .= i, "text" .= encodeLang t, "branches" .= map encodeBranch bs] ++ picPair mp
encodeGameEvent (GE.AskT i t mp bs)   = Aeson.object $ ["kind" .= ("AskT" :: String), "targetIndex" .= i, "text" .= encodeLang t, "branches" .= map encodeBranch bs] ++ picPair mp
encodeGameEvent (GE.SelectItem t mp bs) = Aeson.object $
  [ "kind"     .= ("SelectItem" :: String)
  , "text"     .= encodeLang t
  , "branches" .= [ Aeson.object (maybe [] (\f -> ["itemId" .= encodeFormula f]) mf ++ ["event" .= encodeGameEvent ev]) | (mf, ev) <- bs ]
  ] ++ picPair mp
encodeGameEvent (GE.SelectRandom n t mp cs) = Aeson.object $
  [ "kind"    .= ("SelectRandom" :: String)
  , "count"   .= n
  , "text"    .= encodeLang t
  , "choices" .= [ Aeson.object ["label" .= encodeLang l, "event" .= encodeGameEvent ev] | (l, ev) <- cs ]
  ] ++ picPair mp
encodeGameEvent (GE.Switch cs) = Aeson.object
  [ "kind"  .= ("Switch" :: String)
  , "cases" .= [ Aeson.object ["when" .= encodeCondition c, "event" .= encodeGameEvent ev] | (c, ev) <- cs ]
  ]
encodeGameEvent (GE.GetItem tt f det res) = Aeson.object
  [ "kind" .= ("GetItem" :: String), "target" .= show tt, "itemId" .= encodeFormula f, "identified" .= det, "onResult" .= map encodeGameEvent res ]
encodeGameEvent (GE.LostItem tt f res) = Aeson.object
  [ "kind" .= ("LostItem" :: String), "target" .= show tt, "itemId" .= encodeFormula f, "onResult" .= map encodeGameEvent res ]
encodeGameEvent (GE.StripItems tt incD) = Aeson.object
  [ "kind" .= ("StripItems" :: String), "target" .= show tt, "includeDead" .= incD ]
encodeGameEvent (GE.GetGold tt f) = Aeson.object
  [ "kind" .= ("GetGold" :: String), "target" .= show tt, "amount" .= encodeFormula f ]
encodeGameEvent (GE.LostGold tt f res) = Aeson.object
  [ "kind" .= ("LostGold" :: String), "target" .= show tt, "amount" .= encodeFormula f, "onResult" .= map encodeGameEvent res ]
encodeGameEvent (GE.SetGold tt f) = Aeson.object
  [ "kind" .= ("SetGold" :: String), "target" .= show tt, "amount" .= encodeFormula f ]
encodeGameEvent (GE.ChangeHP tt f) = Aeson.object
  [ "kind" .= ("ChangeHP" :: String), "target" .= show tt, "amount" .= encodeFormula f ]
encodeGameEvent (GE.ChangeMP tt k lvs f) = Aeson.object
  [ "kind" .= ("ChangeMP" :: String), "target" .= show tt, "spellKind" .= show k, "levels" .= lvs, "amount" .= encodeFormula f ]
encodeGameEvent (GE.ChangeLevel tt f) = Aeson.object
  [ "kind" .= ("ChangeLevel" :: String), "target" .= show tt, "delta" .= encodeFormula f ]
encodeGameEvent (GE.ChangeJob tt jid) = Aeson.object
  [ "kind" .= ("ChangeJob" :: String), "target" .= show tt, "jobId" .= jid ]
encodeGameEvent (GE.LearningSpell tt f) = Aeson.object
  [ "kind" .= ("LearningSpell" :: String), "target" .= show tt, "spellId" .= encodeFormula f ]
encodeGameEvent (GE.ForgetSpell tt sid) = Aeson.object
  [ "kind" .= ("ForgetSpell" :: String), "target" .= show tt, "spellId" .= spellId sid ]
encodeGameEvent (GE.GiveTitle tt ls) = Aeson.object
  [ "kind" .= ("GiveTitle" :: String), "target" .= show tt, "title" .= encodeLang ls ]
encodeGameEvent (GE.RemoveTitle tt ls) = Aeson.object
  [ "kind" .= ("RemoveTitle" :: String), "target" .= show tt, "title" .= encodeLang ls ]
encodeGameEvent (GE.ChangeEventFlag idx f) = Aeson.object
  [ "kind" .= ("ChangeEventFlag" :: String), "index" .= idx, "value" .= encodeFormula f ]
encodeGameEvent (GE.ChangeLeader p) = Aeson.object
  [ "kind" .= ("ChangeLeader" :: String), "pos" .= show p ]
encodeGameEvent (GE.PlaySoundEffect se) = Aeson.object
  [ "kind" .= ("PlaySoundEffect" :: String)
  , "id"   .= case se of EventSE s -> s; other -> show other
  ]
encodeGameEvent (GE.PlayBGM b) = case b of
  EventBGM s     -> Aeson.object ["kind" .= ("PlayBGM" :: String), "id" .= s, "loop" .= True]
  EventBGMOnce s -> Aeson.object ["kind" .= ("PlayBGM" :: String), "id" .= s, "loop" .= False]
  other          -> Aeson.object ["kind" .= ("PlayBGM" :: String), "id" .= show other, "loop" .= True]
encodeGameEvent (GE.StartBattle f w r) = Aeson.object
  [ "kind" .= ("StartBattle" :: String), "enemyId" .= encodeFormula f, "onWin" .= encodeGameEvent w, "onRun" .= encodeGameEvent r ]
encodeGameEvent (GE.DismissEnemies rw) = Aeson.object
  [ "kind" .= ("DismissEnemies" :: String), "withRewards" .= rw ]
encodeGameEvent (GE.AsSpell sid) = Aeson.object
  [ "kind" .= ("AsSpell" :: String), "spellId" .= spellId sid ]
encodeGameEvent (GE.ApplySpellEffect tgt eff) = Aeson.object
  [ "kind" .= ("ApplySpellEffect" :: String), "target" .= show tgt, "effect" .= encodeSpellEffect eff ]
encodeGameEvent (GE.LocateInMaze nt pr) = Aeson.object
  [ "kind" .= ("LocateInMaze" :: String), "noTargetMsg" .= encodeLang nt, "promptMsg" .= encodeLang pr ]
encodeGameEvent (GE.AiTalk prof fb) = Aeson.object
  [ "kind"     .= ("AiTalk" :: String)
  , "profile"  .= Aeson.object
      ([ "id"           .= GE.anpId prof
       , "name"         .= encodeLang (GE.anpName prof)
       , "prompt"       .= encodeLang (GE.anpPrompt prof)
       , "persona"      .= encodeLang (GE.anpPersona prof)
       , "background"   .= encodeLang (GE.anpBackground prof)
       , "forbidden"    .= encodeLang (GE.anpForbidden prof)
       , "contextRules" .= [ Aeson.object ["when" .= encodeCondition (GE.acrCondition r), "fact" .= encodeLang (GE.acrFact r)]
                           | r <- GE.anpContextRules prof ]
       , "actions"      .= [ Aeson.object
                               ([ "id" .= GE.aasId sp
                                , "description" .= encodeLang (GE.aasDescription sp)
                                , "event" .= encodeGameEvent (GE.aasEvent sp)
                                ] ++ maybe [] (\c -> ["guard" .= encodeCondition c]) (GE.aasGuard sp))
                           | sp <- GE.anpActions prof ]
       ]
       ++ picPair (GE.anpPic prof)
       ++ maybe [] (\gid -> ["returnEventId" .= mazeEventID gid]) (GE.anpReturnEvent prof))
  , "fallback" .= encodeGameEvent fb
  ]
encodeGameEvent (GE.AiReact pid sit fb) = Aeson.object
  [ "kind"           .= ("AiReact" :: String)
  , "profileEventId" .= mazeEventID pid
  , "situation"      .= encodeLang sit
  , "fallback"       .= encodeGameEvent fb
  ]
encodeGameEvent (GE.Reference eid) = Aeson.object
  [ "kind" .= ("Reference" :: String), "eventId" .= mazeEventID eid ]
encodeGameEvent GE.End    = Aeson.object ["kind" .= ("End" :: String)]
encodeGameEvent GE.Escape = Aeson.object ["kind" .= ("Escape" :: String)]
encodeGameEvent (GE.Events es) = Aeson.object
  [ "kind" .= ("Events" :: String), "steps" .= map encodeGameEvent es ]

picPair :: Maybe PictureInf -> [(Aeson.Key, Aeson.Value)]
picPair Nothing  = []
picPair (Just p) = ["pic" .= encodePictureInf p]

encodeBranch :: (String, GE.Define) -> Aeson.Value
encodeBranch (m, ev) = Aeson.object ["match" .= m, "event" .= encodeGameEvent ev]

encodeEventsFile :: InitScenario -> Aeson.Value
encodeEventsFile is = Aeson.object $
  [ "events" .= [ Aeson.object ["id" .= mazeEventID eid, "body" .= encodeGameEvent def]
                | (eid, def) <- Map.toAscList (initMazeEvents is) ]
  , "eventMap" .= [ Aeson.object ["coord" .= encodeCoord c, "eventId" .= mazeEventID eid]
                  | (c, eid) <- Map.toAscList (initEventMap is) ]
  , "eventMapDir" .= [ Aeson.object ["position" .= encodePosition p, "eventId" .= mazeEventID eid]
                     | (p, eid) <- Map.toAscList (initEventMapDir is) ]
  , "eventInspect" .= [ Aeson.object ["position" .= encodePosition p, "eventId" .= mazeEventID eid]
                      | (p, eid) <- Map.toAscList (initEventInspect is) ]
  ] ++ maybe [] (\eid -> ["castleReturnEventId" .= mazeEventID eid]) (initCastleReturnEvent is)

-- ==========================================================================
-- Mazes (Lossless Finite Maze -> fromText ASCII + Infinite Generators)
-- ==========================================================================

-- | Convert a finite Maze function back into exact Data.Maze.fromText ASCII lines.
mazeToAsciiLines :: Coord2D -> Size2D -> Maze -> [String]
mazeToAsciiLines (x0, y0) (w, h) mz =
  concat [ [topBorderRow gy, cellRow gy] | gy <- [y0 + h - 1, y0 + h - 2 .. y0] ]
  ++ [bottomBorderRow y0]
  where
    topBorderRow gy =
      "+" ++ concat [ topEdge (gx, gy) ++ "+" | gx <- [x0 .. x0 + w - 1] ]
    bottomBorderRow gy =
      "+" ++ concat [ bottomEdge (gx, gy) ++ "+" | gx <- [x0 .. x0 + w - 1] ]
    cellRow gy =
      concat [ leftEdge (gx, gy) : cellInterior (gx, gy) | gx <- [x0 .. x0 + w - 1] ]
      ++ [rightBoundary (x0 + w - 1, gy)]

    -- Horizontal wall on North face of (gx, gy) (and South face of (gx, gy+1))
    topEdge (gx, gy) =
      let fN = faceOf (mz (gx, gy)) N
          fS = if gy == y0 + h - 1 then fN else faceOf (mz (gx, gy + 1)) S
      in encodeHoriz fN fS

    bottomEdge (gx, gy) =
      let fS = faceOf (mz (gx, gy)) S
      in encodeHoriz fS fS

    encodeHoriz SecretDoor _ = "ss"
    encodeHoriz _ SecretDoor = "ss"
    encodeHoriz Wall Wall    = "--"
    encodeHoriz Door Door    = "++"
    encodeHoriz Passage Wall = "^^"
    encodeHoriz Door Wall    = "^-"
    encodeHoriz Wall Passage = "vv"
    encodeHoriz Wall Door    = "v-"
    encodeHoriz _ _          = "  "

    -- Vertical wall on West face of (gx, gy) (and East face of (gx-1, gy))
    leftEdge (gx, gy) =
      let fW = faceOf (mz (gx, gy)) W
          fE = if gx == x0 then fW else faceOf (mz (gx - 1, gy)) E
      in encodeVert fE fW

    rightBoundary (gx, gy) =
      let fE = faceOf (mz (gx, gy)) E
      in encodeVert fE fE

    encodeVert SecretDoor _ = 'S'
    encodeVert _ SecretDoor = 'S'
    encodeVert Wall Wall    = '|'
    encodeVert Door Door    = '='
    encodeVert Passage Wall = '>'
    encodeVert Door Wall    = 'D'
    encodeVert Wall Passage = '<'
    encodeVert Wall Door    = 'K'
    encodeVert _ _          = ' '

    cellInterior c =
      let Grid _ nts = mz c
      in if Stone `elem` nts then "[]"
         else if Dark `elem` nts then "##"
         else if Up `elem` nts && Down `elem` nts then "~_"
         else if Up `elem` nts then "~ "
         else if Down `elem` nts then " _"
         else "  "

encodeMazeSpec :: ExportMazeSpec -> Aeson.Value
encodeMazeSpec ms = Aeson.object $
  [ "z"           .= emsZ ms
  , "name"        .= encodeLang (emsName ms)
  , "flagPatches" .= map encodeFlagPatch (emsFlagPatches ms)
  , "encounters"  .= map encodeEncRule (emsEncounters ms)
  , "roomBattles" .= [ Aeson.object ["x" .= rx, "y" .= ry, "prob" .= pr, "enemies" .= map enemyID es]
                     | ((rx, ry), (pr, es)) <- emsRoomBattles ms ]
  ]
  ++ maybe [] (\t -> ["theme" .= t]) (emsTheme ms)
  ++ case emsKind ms of
       ExportFiniteMaze (ox, oy) (mw, mh) mz ->
         [ "origin" .= [ox, oy]
         , "size"   .= [mw, mh]
         , "lines"  .= mazeToAsciiLines (ox, oy) (mw, mh) mz
         ]
       ExportSolidPillars px py exs lms ->
         [ "infinite"  .= True
         , "generator" .= Aeson.object
             [ "type"            .= ("periodic_solid_pillars" :: String)
             , "periodX"         .= px
             , "periodY"         .= py
             , "exclude"         .= [ [ex, ey] | (ex, ey) <- exs ]
             , "landmarkNotices" .= [ Aeson.object ["x" .= lx, "y" .= ly, "notices" .= map show ns] | ((lx, ly), ns) <- lms ]
             ]
         ]
  where
    encodeFlagPatch fp = Aeson.object
      [ "flagIndex" .= efpFlagIndex fp
      , "minValue"  .= efpMinValue fp
      , "x"         .= efpX fp
      , "y"         .= efpY fp
      , "setFaces"  .= Aeson.object [ Key.fromString (show d) .= show f | (d, f) <- efpSetFaces fp ]
      ]
    encodeEncRule r = Aeson.object $
      catMaybes
        [ ("maxDist" .=) <$> eerMaxDist r
        , ("minX"    .=) <$> eerMinX r
        , ("maxX"    .=) <$> eerMaxX r
        , ("minY"    .=) <$> eerMinY r
        , ("maxY"    .=) <$> eerMaxY r
        ] ++ [ "prob" .= eerProb r, "enemies" .= map enemyID (eerEnemies r) ]

-- ==========================================================================
-- Asset & Audio Manifests
-- ==========================================================================

encodeAssetManifest :: AssetManifest -> Aeson.Value
encodeAssetManifest am = Aeson.object
  [ "backgrounds"   .= Aeson.object
      [ Key.fromString (bgKey aid) .= encodeVisualEntry ent
      | (aid, ent) <- Map.toAscList (amVisuals am)
      ]
  , "dungeonThemes" .= Aeson.object
      [ Key.fromString k .= Aeson.object
          [ "wall"       .= dtWall dt
          , "floor"      .= dtFloor dt
          , "ceiling"    .= dtCeiling dt
          , "door"       .= dtDoor dt
          , "secretDoor" .= dtSecretDoor dt
          , "stairsUp"   .= dtStairsUp dt
          , "stairsDown" .= dtStairsDown dt
          , "fogColor"   .= dtFogColor dt
          , "fogNear"    .= dtFogNear dt
          , "fogFar"     .= dtFogFar dt
          ]
      | (k, dt) <- Map.toAscList (amDungeonThemes am)
      ]
  ]
  where
    bgKey BgCastle              = "castle"
    bgKey BgTavern              = "tavern"
    bgKey BgInn                 = "inn"
    bgKey BgTradingPost         = "trading_post"
    bgKey BgTemple              = "temple"
    bgKey BgEdgeOfTown          = "edge_of_town"
    bgKey BgTrainingGrounds     = "training_grounds"
    bgKey BgAnnihilation        = "annihilation"
    bgKey (CustomVisualAsset s) = s
    bgKey other                 = show other
    encodeVisualEntry ent = Aeson.object $
      catMaybes
        [ ("cui"   .=) <$> vaCuiPath ent
        , ("image" .=) <$> vaImagePath ent
        ] ++ if null (vaLayers ent) then [] else ["layers" .= vaLayers ent]

encodeAudioManifest :: AudioManifest -> Aeson.Value
encodeAudioManifest aud = Aeson.object
  [ "bgmDefaults"   .= Aeson.object [ Key.fromString k .= encodeBgm sp | (k, sp) <- Map.toAscList (audBgmDefaults aud) ]
  , "bgmMazeFloors" .= Aeson.object [ Key.fromString (show k) .= encodeBgm sp | (k, sp) <- Map.toAscList (audBgmMazeFloors aud) ]
  , "bgmBattleBoss" .= Aeson.object [ Key.fromString (show (enemyID k)) .= encodeBgm sp | (k, sp) <- Map.toAscList (audBgmBattleBoss aud) ]
  , "bgmEvents"     .= Aeson.object [ Key.fromString k .= encodeBgm sp | (k, sp) <- Map.toAscList (audBgmEvents aud) ]
  , "se"            .= Aeson.object [ Key.fromString k .= fp | (k, fp) <- Map.toAscList (audSeMap aud) ]
  ]
  where
    encodeBgm sp = Aeson.object ["file" .= bgmFile sp, "loop" .= bgmLoop sp, "fadeMs" .= bgmFadeMs sp]
