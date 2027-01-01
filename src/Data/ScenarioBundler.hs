{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioBundler
  ( PackOptions(..)
  , defaultPackOptions
  , PackReport(..)
  , packScenarioToHizpack
  , collectScenarioPictureIds
  ) where

import PreludeL
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (doesDirectoryExist)

import Data.Manifest
  ( AssetManifest(..)
  , AudioManifest(..)
  , BgmSpec(..)
  , DungeonTheme(..)
  , VisualAssetEntry(..)
  , defaultAudioManifest
  )
import Data.Primitive (PictureID(..), PictureInf(..))
import Data.PlayEvent (BGMType(..), SEType(..))
import qualified Data.Enemies as Enemy
import qualified Data.GameEvent as Ev
import qualified Data.Items as Item
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath)
import Data.ScenarioPack
  ( collectRelativeFiles
  , defaultPackKey
  , isPackableFile
  , normalizeRelPath
  , packFileMapToHizpack
  )
import Engine.GameAuto (Scenario(..), ScenarioOption(..), ScenarioPictures(..))
import Engine.InCastle (inCastle)

-- ==========================================================================
-- Smart Self-Contained .hizpack Bundler
-- ==========================================================================

data PackOptions = PackOptions
  { poIncludeUnusedScenario :: !Bool      -- ^ Include unreferenced files under scenarios/<name>/
  , poIncludeUnusedRtp      :: !Bool      -- ^ Include unreferenced files under res/
  , poRtpRoot               :: !FilePath  -- ^ Shared RTP root directory (default "res")
  } deriving (Show, Eq)

defaultPackOptions :: PackOptions
defaultPackOptions = PackOptions
  { poIncludeUnusedScenario = False
  , poIncludeUnusedRtp      = False
  , poRtpRoot               = "res"
  }

data PackReport = PackReport
  { prTotalFiles        :: !Int
  , prScenarioFiles     :: !Int
  , prRtpSupplemented   :: !Int
  , prSkippedScenario   :: ![FilePath]
  , prMissingPictureIds :: ![Int]
  , prMissingAssetPaths :: ![FilePath]
  , prOutputSizeBytes   :: !Int
  } deriving (Show, Eq)

imageExts :: [String]
imageExts = [".png", ".webp", ".jpg", ".jpeg", ".svg"]

audioExts :: [String]
audioExts = [".ogg", ".mp3", ".wav"]

textureSlots :: [String]
textureSlots = ["wall", "floor", "ceiling", "door", "secret_door", "stairs_up", "stairs_down"]

defaultBgmKeys :: [String]
defaultBgmKeys =
  [ "title", "castle", "tavern", "inn", "shop", "temple"
  , "edge_of_town", "training", "maze", "battle", "camp"
  , "encounter", "win_battle", "level_up", "annihilation"
  ]

defaultSeKeys :: [String]
defaultSeKeys =
  [ "walk", "turn", "hit_wall", "kick_door", "spelled"
  , "fight_hit_p", "fight_hit_e", "spell_hit_p", "spell_hit_e"
  ]

-- ==========================================================================
-- Static Reference Extraction (100% Declarative Coverage)
-- ==========================================================================

-- | Collect every PictureID referenced anywhere in a loaded Scenario:
--   scenarioPictures (10 slots), enemies (determined + undetermined),
--   items (compendium/event art), and all event nodes recursively.
collectScenarioPictureIds :: Scenario -> [Int]
collectScenarioPictureIds s = sort . Set.toList $ Set.fromList $ concat
  [ scenarioPictureIds (scenarioPictures (scenarioOption s))
  , concatMap enemyPicIds (Map.elems (enemies s))
  , concatMap itemPicIds (Map.elems (Engine.GameAuto.items s))
  , concatMap eventPicIds (Map.elems (mazeEvents s))
  ]
  where
    scenarioPictureIds sp = map pictureID
      [ picCastle sp
      , picTavern sp
      , picInn sp
      , picTradingPost sp
      , picTemple sp
      , picEdgeOfTown sp
      , picTrainingGrounds sp
      , picAnnihilation sp
      , picTreasureChestClosed sp
      , picTreasureChestOpened sp
      ]
    enemyPicIds e =
      pictureInfIds (Enemy.pic e) ++ pictureInfIds (Enemy.picUndetermined e)
    itemPicIds it =
      pictureInfIds (snd (Item.itemInformation it))

pictureInfIds :: PictureInf -> [Int]
pictureInfIds Null            = []
pictureInfIds (Single (PictureID n)) = [n]
pictureInfIds (Trans _ _ p)   = pictureInfIds p
pictureInfIds (Xor  p1 p2)    = pictureInfIds p1 ++ pictureInfIds p2
pictureInfIds (Clip p1 p2)    = pictureInfIds p1 ++ pictureInfIds p2
pictureInfIds (Diff p1 p2)    = pictureInfIds p1 ++ pictureInfIds p2
pictureInfIds (List ps)       = concatMap pictureInfIds ps

eventPicIds :: Ev.Define -> [Int]
eventPicIds ev = case ev of
  Ev.Message _ mp            -> maybe [] pictureInfIds mp
  Ev.MessageTime _ mp _      -> maybe [] pictureInfIds mp
  Ev.MessageT _ _ mp         -> maybe [] pictureInfIds mp
  Ev.MessageTimeT _ _ mp _   -> maybe [] pictureInfIds mp
  Ev.Select _ mp brs         -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.Ask _ mp brs            -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.SelectC _ _ mp brs      -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.AskC _ _ mp brs         -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.SelectT _ _ mp brs      -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.AskT _ _ mp brs         -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.SelectItem _ mp brs     -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.SelectRandom _ _ mp brs -> maybe [] pictureInfIds mp ++ concatMap (eventPicIds . snd) brs
  Ev.Switch brs              -> concatMap (eventPicIds . snd) brs
  Ev.GetItem _ _ _ fs        -> concatMap eventPicIds fs
  Ev.LostItem _ _ fs         -> concatMap eventPicIds fs
  Ev.LostGold _ _ fs         -> concatMap eventPicIds fs
  Ev.StartBattle _ wEv rEv   -> eventPicIds wEv ++ eventPicIds rEv
  Ev.AiTalk prof fb          -> maybe [] pictureInfIds (Ev.anpPic prof)
                             ++ eventPicIds fb
                             ++ concatMap (eventPicIds . Ev.aasEvent) (Ev.anpActions prof)
  Ev.AiReact _ _ fb          -> eventPicIds fb
  Ev.Events es               -> concatMap eventPicIds es
  _                          -> []

collectEventAudioKeys :: Scenario -> ([String], [String])
collectEventAudioKeys s =
  let pairs = map go (Map.elems (mazeEvents s))
  in (nub (concatMap fst pairs), nub (concatMap snd pairs))
  where
    merge xs = (concatMap fst xs, concatMap snd xs)
    go ev = case ev of
      Ev.PlayBGM (EventBGM k)     -> ([k], [])
      Ev.PlayBGM (EventBGMOnce k) -> ([k], [])
      Ev.PlaySoundEffect (EventSE k) -> ([], [k])
      Ev.Select _ _ brs           -> merge (map (go . snd) brs)
      Ev.Ask _ _ brs              -> merge (map (go . snd) brs)
      Ev.SelectC _ _ _ brs        -> merge (map (go . snd) brs)
      Ev.AskC _ _ _ brs           -> merge (map (go . snd) brs)
      Ev.SelectT _ _ _ brs        -> merge (map (go . snd) brs)
      Ev.AskT _ _ _ brs           -> merge (map (go . snd) brs)
      Ev.SelectItem _ _ brs       -> merge (map (go . snd) brs)
      Ev.SelectRandom _ _ _ brs   -> merge (map (go . snd) brs)
      Ev.Switch brs               -> merge (map (go . snd) brs)
      Ev.GetItem _ _ _ fs         -> merge (map go fs)
      Ev.LostItem _ _ fs          -> merge (map go fs)
      Ev.LostGold _ _ fs          -> merge (map go fs)
      Ev.StartBattle _ wEv rEv    -> merge [go wEv, go rEv]
      Ev.AiTalk prof fb           -> merge (go fb : map (go . Ev.aasEvent) (Ev.anpActions prof))
      Ev.AiReact _ _ fb           -> go fb
      Ev.Events es                -> merge (map go es)
      _                           -> ([], [])

-- ==========================================================================
-- Bundler Entry Point
-- ==========================================================================

-- | Package a plain scenario directory into a self-contained encrypted .hizpack.
--   By default, bundles all core JSON data plus ONLY assets actually referenced
--   by the scenario, automatically supplementing missing files from shared RTP (@res/@).
packScenarioToHizpack
  :: String      -- ^ encryption key
  -> FilePath    -- ^ source scenario directory (e.g. "scenarios/my_dungeon")
  -> FilePath    -- ^ destination .hizpack file path
  -> PackOptions
  -> IO (Either String PackReport)
packScenarioToHizpack key srcDir dstPath opts = do
  isDir <- doesDirectoryExist srcDir
  if not isDir
    then return $ Left ("Source directory not found: " ++ srcDir)
    else do
      eLoaded <- loadScenarioFromPath inCastle defaultPackKey srcDir
      case eLoaded of
        Left err -> return $ Left ("Scenario load failed before pack: " ++ err)
        Right ls -> do
          let sc     = loadedScenario ls
              am     = loadedAssetManifest ls
              audM   = loadedAudioManifest ls
              rtpDir = normalizeRelPath (poRtpRoot opts)

          -- Index existing packable files in srcDir and rtpDir
          scAllRaw  <- collectRelativeFiles srcDir ""
          let scAll = sort [ normalizeRelPath r | r <- scAllRaw, isPackableFile r ]
              scLowerMap = Map.fromList [(map toLower r, r) | r <- scAll]

          rtpExists <- doesDirectoryExist rtpDir
          rtpAllRaw <- if rtpExists then collectRelativeFiles rtpDir "" else return []
          let rtpAll = sort [ normalizeRelPath r | r <- rtpAllRaw, isPackableFile r ]
              rtpLowerMap = Map.fromList [(map toLower r, r) | r <- rtpAll]

          -- Map of archiveKey -> (diskSourcePath, isFromScenario)
          let addEntry :: Map.Map FilePath (FilePath, Bool)
                       -> FilePath -> FilePath -> Bool
                       -> Map.Map FilePath (FilePath, Bool)
              addEntry m k src fromSc =
                let nk = normalizeRelPath k
                in if Map.member nk m then m else Map.insert nk (src, fromSc) m

              lookupSc rel  = Map.lookup (map toLower (normalizeRelPath rel)) scLowerMap
              lookupRtp rel = Map.lookup (map toLower (normalizeRelPath rel)) rtpLowerMap

              -- 1. Core data files (all .json/.map/.md files outside asset folders)
              isCoreData r =
                let lr = map toLower r
                in not ("pictures/" `isPrefixOf` lr)
                   && not ("textures/" `isPrefixOf` lr)
                   && not ("audio/" `isPrefixOf` lr)
                   && not ("res/" `isPrefixOf` lr)
              m0 = foldl (\m r -> addEntry m r (srcDir ++ "/" ++ r) True)
                         Map.empty
                         (filter isCoreData scAll)

              -- 2. Referenced PictureIDs (image + AA .txt resolved independently)
              picIds = collectScenarioPictureIds sc
              resolveOnePic (mAcc, missAcc) pid =
                let idStr   = show pid
                    imgSc   = firstMatch lookupSc  [ "pictures/" ++ idStr ++ ext | ext <- imageExts ]
                    imgRtp  = firstMatch lookupRtp [ "pictures/" ++ idStr ++ ext | ext <- imageExts ]
                    aaSc    = lookupSc  ("pictures/" ++ idStr ++ ".txt")
                    aaRtp   = lookupRtp ("pictures/" ++ idStr ++ ".txt")
                    m1 = case imgSc of
                           Just r  -> addEntry mAcc r (srcDir ++ "/" ++ r) True
                           Nothing -> case imgRtp of
                             Just r  -> addEntry mAcc r (rtpDir ++ "/" ++ r) False
                             Nothing -> mAcc
                    m2 = case aaSc of
                           Just r  -> addEntry m1 r (srcDir ++ "/" ++ r) True
                           Nothing -> case aaRtp of
                             Just r  -> addEntry m1 r (rtpDir ++ "/" ++ r) False
                             Nothing -> m1
                    hasAny = isJust' imgSc || isJust' imgRtp || isJust' aaSc || isJust' aaRtp
                in (m2, if hasAny then missAcc else pid : missAcc)
              (m1, missingPidsRev) = foldl resolveOnePic (m0, []) picIds

              -- 3. Dungeon themes (mazes/*.json themes + assets.json themes + "default")
              usedThemes = sort . Set.toList $ Set.unions
                [ Set.singleton "default"
                , Set.fromList (Map.elems (amFloorThemes am))
                , Set.fromList (Map.keys (amDungeonThemes am))
                ]
              resolveThemeSlot mAcc (th, sl) =
                let cands = [ "textures/" ++ th ++ "/" ++ sl ++ ext | ext <- imageExts ]
                in case firstMatch lookupSc cands of
                     Just r  -> addEntry mAcc r (srcDir ++ "/" ++ r) True
                     Nothing -> case firstMatch lookupRtp cands of
                       Just r  -> addEntry mAcc r (rtpDir ++ "/" ++ r) False
                       Nothing -> mAcc
              m2 = foldl resolveThemeSlot m1 [ (th, sl) | th <- usedThemes, sl <- textureSlots ]

              -- 4. Explicit visual / theme file paths from assets.json
              explicitVisualPaths = nub . filter (not . null) $ concat
                [ [ dtWall dt, dtFloor dt, dtCeiling dt, dtDoor dt
                  , dtSecretDoor dt, dtStairsUp dt, dtStairsDown dt ]
                | dt <- Map.elems (amDungeonThemes am)
                ]
                ++ concat
                [ maybe [] (:[]) (vaImagePath v)
                  ++ maybe [] (:[]) (vaCuiPath v)
                  ++ vaLayers v
                | v <- Map.elems (amVisuals am)
                ]

              -- 5. Audio paths (all default BGM/SE + scenario audio.json + event PlayBGM/PlaySE)
              (evBgmKeys, evSeKeys) = collectEventAudioKeys sc
              resolveBgmKey k =
                case Map.lookup k (audBgmEvents audM) of
                  Just sp -> bgmFile sp
                  Nothing -> case Map.lookup k (audBgmDefaults audM) of
                    Just sp -> bgmFile sp
                    Nothing -> case Map.lookup k (audBgmEvents defaultAudioManifest) of
                      Just sp -> bgmFile sp
                      Nothing -> case Map.lookup k (audBgmDefaults defaultAudioManifest) of
                        Just sp -> bgmFile sp
                        Nothing -> k
              resolveSeKey k =
                case Map.lookup k (audSeMap audM) of
                  Just fp -> fp
                  Nothing -> case Map.lookup k (audSeMap defaultAudioManifest) of
                    Just fp -> fp
                    Nothing -> k

              allAudioSpecs = nub . filter (not . null) $ concat
                [ map resolveBgmKey defaultBgmKeys
                , map bgmFile (Map.elems (audBgmDefaults audM))
                , map bgmFile (Map.elems (audBgmMazeFloors audM))
                , map bgmFile (Map.elems (audBgmBattleBoss audM))
                , map bgmFile (Map.elems (audBgmEvents audM))
                , map resolveSeKey defaultSeKeys
                , Map.elems (audSeMap audM)
                , map resolveBgmKey evBgmKeys
                , map resolveSeKey evSeKeys
                ]

              -- Also check convention `audio/title.(ogg|mp3|wav)` in srcDir
              mTitleConv = firstMatch lookupSc [ "audio/title" ++ ext | ext <- audioExts ]
              m2b = case mTitleConv of
                Just r  -> addEntry m2 r (srcDir ++ "/" ++ r) True
                Nothing -> m2

              -- Helper to resolve a path (scenario-local OR res/... OR bare audio key)
              resolveExplicitPath isAudio (mAcc, missAcc) rawFp =
                let norm = normalizeRelPath rawFp
                in if null norm || "http://" `isPrefixOf` rawFp || "https://" `isPrefixOf` rawFp
                     then (mAcc, missAcc)
                     else case resolvePathCand isAudio norm of
                       Just (archKey, diskSrc, fromSc) ->
                         (addEntry mAcc archKey diskSrc fromSc, missAcc)
                       Nothing ->
                         (mAcc, norm : missAcc)

              resolvePathCand isAudio norm =
                let exts = if isAudio then audioExts else imageExts
                    hasKnownExt = any (`isSuffixOf` map toLower norm) (imageExts ++ audioExts ++ [".txt"])
                    stripRes s = if "res/" `isPrefixOf` map toLower s then drop 4 s else s
                    bareKey
                      | "res/bgm/" `isPrefixOf` map toLower norm = drop 8 norm
                      | "res/se/"  `isPrefixOf` map toLower norm = drop 7 norm
                      | "res/"     `isPrefixOf` map toLower norm = drop 4 norm
                      | "audio/"   `isPrefixOf` map toLower norm = drop 6 norm
                      | otherwise                                = norm
                    scCands
                      | "res/" `isPrefixOf` map toLower norm = []
                      | hasKnownExt = [norm]
                      | isAudio     = [norm ++ e | e <- exts] ++ ["audio/" ++ bareKey ++ e | e <- exts]
                      | otherwise   = [norm ++ e | e <- exts]
                    rtpCands
                      | hasKnownExt = [stripRes norm]
                      | isAudio     = [stripRes norm ++ e | e <- exts]
                                   ++ ["bgm/" ++ bareKey ++ e | e <- exts]
                                   ++ ["se/"  ++ bareKey ++ e | e <- exts]
                      | otherwise   = [stripRes norm ++ e | e <- exts]
                in case firstMatch lookupSc scCands of
                     Just r -> Just (r, srcDir ++ "/" ++ r, True)
                     Nothing -> case firstMatch lookupRtp rtpCands of
                       Just r ->
                         let archKey =
                               if "res/" `isPrefixOf` map toLower norm
                                 then "res/" ++ r
                                 else if "pictures/" `isPrefixOf` map toLower r || "textures/" `isPrefixOf` map toLower r
                                   then r
                                   else "res/" ++ r
                         in Just (archKey, rtpDir ++ "/" ++ r, False)
                       Nothing -> Nothing

              (m3, missVisRev) = foldl (resolveExplicitPath False) (m2b, []) explicitVisualPaths
              (m4, missAudRev) = foldl (resolveExplicitPath True)  (m3,  []) allAudioSpecs

              -- 6. Optional: include unused scenario files
              m5 = if poIncludeUnusedScenario opts
                     then foldl (\m r -> addEntry m r (srcDir ++ "/" ++ r) True) m4 scAll
                     else m4

              -- 7. Optional: include unused shared RTP files
              m6 = if poIncludeUnusedRtp opts
                     then foldl addRtpUnused m5 rtpAll
                     else m5
                where
                  addRtpUnused m r =
                    let lr = map toLower r
                        archKey
                          | "pictures/" `isPrefixOf` lr = r
                          | "textures/" `isPrefixOf` lr = r
                          | "bgm/"      `isPrefixOf` lr = "res/" ++ r
                          | "se/"       `isPrefixOf` lr = "res/" ++ r
                          | otherwise                   = "res/" ++ r
                    in addEntry m archKey (rtpDir ++ "/" ++ r) False

          -- Compute skipped scenario files (files in srcDir not included in final bundle)
          let finalKeysLower = Set.fromList (map (map toLower) (Map.keys m6))
              skippedSc = [ r | r <- scAll, not (Set.member (map toLower r) finalKeysLower) ]
              scenarioCount = length [ () | (_, (_, True))  <- Map.toList m6 ]
              rtpCount      = length [ () | (_, (_, False)) <- Map.toList m6 ]
              filePairs     = [ (k, src) | (k, (src, _)) <- Map.toList m6 ]

          ePacked <- packFileMapToHizpack key dstPath filePairs
          case ePacked of
            Left err -> return (Left err)
            Right (totalCnt, outBytes) ->
              return $ Right PackReport
                { prTotalFiles        = totalCnt
                , prScenarioFiles     = scenarioCount
                , prRtpSupplemented   = rtpCount
                , prSkippedScenario   = sort skippedSc
                , prMissingPictureIds = sort (nub missingPidsRev)
                , prMissingAssetPaths = sort (nub (missVisRev ++ missAudRev))
                , prOutputSizeBytes   = outBytes
                }

firstMatch :: (FilePath -> Maybe FilePath) -> [FilePath] -> Maybe FilePath
firstMatch _ []     = Nothing
firstMatch f (x:xs) = case f x of
  Just hit -> Just hit
  Nothing  -> firstMatch f xs

isJust' :: Maybe a -> Bool
isJust' (Just _) = True
isJust' Nothing  = False
