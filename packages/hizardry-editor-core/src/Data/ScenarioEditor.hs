{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioEditor
  ( EditorError(..)
  , editorErrorCode
  , editorErrorMessage
  , editorErrorToAeson
  , computeRevision
  , computeScenarioRevision
  , listEditableScenarios
  , createScenarioFromTemplate
  , getScenarioOverview
  , readScenarioJson
  , writeScenarioJson
  , getEditableMaze
  , patchMazeFloor
  , createMazeFloor
  , listEditHistory
  , rollbackEdit
  , validateScenarioJson
  , getDbCategory
  , upsertDbEntity
  , deleteDbEntity
  , evalFormulaPreview
  , evalFormulaPreviewWithSeed
  , listScenarioAssets
  , uploadScenarioAsset
  , deleteScenarioAsset
  , getEventsData
  , upsertEventDef
  , deleteEventDef
  , setEventHooks
  , testAiNpcProfile
  , renderMazeCuiPreview
  , getPictureAaPreview
  , aesonToJValue
  , jValueToAeson
  ) where

import PreludeL
import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM, forM_, when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=), (.:), (.:?), (.!=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isAscii, isDigit, toLower, toUpper)
import Data.Foldable (toList)
import Data.List (find, isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory
  ( copyFile
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getModificationTime
  , listDirectory
  , removeDirectory
  , removeFile
  , renameFile
  )
import System.IO.Error (tryIOError)
import System.Random (StdGen, mkStdGen, randomIO)
import Text.Read (readMaybe)

import qualified BuiltinPictures
import Data.Formula (evalFormula, formulaBounds, formulaHasDice, formulaVars, parseStrict)
import Data.Manifest
  ( AssetManifest(..)
  , DungeonTheme(..)
  , defaultAssetManifest
  , emptyDungeonTheme
  , resolveDungeonTheme
  , resolveDungeonThemeName
  )
import Data.Maze
  ( Coord2D
  , Direction(..)
  , Face(..)
  , Grid(..)
  , Notice(..)
  , Position(..)
  , Size2D
  , faceOf
  , fromText
  )
import Data.PlayEvent (AiNpcRequest(..), AiNpcResponse(..))
import Data.Primitive (PictureID(..), PictureInf(..))
import Data.World (InitWorld(..), Language(..), Place(..), World(..), WorldOption(..), defaultWorldOption, initWorld)
import Data.ScenarioExporter (encodePrettyJson, mazeToAsciiLines)
import Data.ScenarioLoader (LoadedScenario(..), MazeFloorSummary(..), loadScenarioFromPath)
import Data.ScenarioPack (decodeBase64, defaultPackKey, normalizeRelPath, openDirectoryStore)
import Engine.AiClient (AiConfig(..), askAiNpc, isAiEnabled, loadAiConfig, resolveApiKey)
import Engine.GameAuto (Scenario(..))
import qualified Engine.GameAuto as GA
import Engine.InCastle (inCastle)
import MCP.Json (JValue(..), encodeJson, parseJson)
import MCP.Serialize (craphicToText)
import UI.Bridge (resolveThemeTextureUrl)
import UI.CuiRender.DungeonView (dungeonView)

-- ==========================================================================
-- Error Types
-- ==========================================================================

data EditorError
  = ErrNotFound String
  | ErrInvalidInput String
  | ErrConflict
      { errConflictFile     :: !FilePath
      , errExpectedRevision :: !String
      , errActualRevision   :: !String
      }
  | ErrLocked String
  | ErrIO String
  deriving (Show, Eq)

editorErrorCode :: EditorError -> String
editorErrorCode (ErrNotFound _)     = "NOT_FOUND"
editorErrorCode (ErrInvalidInput _) = "INVALID_INPUT"
editorErrorCode ErrConflict{}       = "CONFLICT"
editorErrorCode (ErrLocked _)       = "LOCKED"
editorErrorCode (ErrIO _)           = "IO_ERROR"

editorErrorMessage :: EditorError -> String
editorErrorMessage (ErrNotFound s)     = s
editorErrorMessage (ErrInvalidInput s) = s
editorErrorMessage (ErrConflict f ex ac) =
  "Revision conflict on '" ++ f ++ "': expected " ++ ex ++ ", but disk has " ++ ac
editorErrorMessage (ErrLocked s)       = s
editorErrorMessage (ErrIO s)           = s

editorErrorToAeson :: EditorError -> Aeson.Value
editorErrorToAeson e = case e of
  ErrConflict f ex ac -> Aeson.object
    [ "code"             .= ("CONFLICT" :: String)
    , "message"          .= editorErrorMessage e
    , "file"             .= f
    , "expectedRevision" .= ex
    , "actualRevision"   .= ac
    ]
  _ -> Aeson.object
    [ "code"    .= editorErrorCode e
    , "message" .= editorErrorMessage e
    ]

-- ==========================================================================
-- Aeson <-> MCP.Json Conversion
-- ==========================================================================

aesonToJValue :: Aeson.Value -> JValue
aesonToJValue v =
  let txt = T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode v)))
  in either (const JNull) id (parseJson txt)

jValueToAeson :: JValue -> Aeson.Value
jValueToAeson jv =
  let bs = TE.encodeUtf8 (T.pack (encodeJson jv))
  in fromMaybe Aeson.Null (Aeson.decodeStrict bs)

-- ==========================================================================
-- Deterministic 128-bit Content Revision Hash (Zero Extra Dependencies)
-- ==========================================================================

fnv1a64With :: Word64 -> BS.ByteString -> Word64
fnv1a64With seed = BS.foldl' step seed
  where
    step h b = (h `xor` fromIntegral b) * 0x100000001b3

padHex16 :: Word64 -> String
padHex16 w =
  let s = showHex w ""
  in replicate (16 - length s) '0' ++ s

computeRevision :: BS.ByteString -> String
computeRevision bs =
  let h1 = fnv1a64With 0xcbf29ce484222325 bs
      h2 = fnv1a64With 0x84222325cbf29ce4 (BS.reverse bs)
  in padHex16 h1 ++ padHex16 h2

computeScenarioRevision :: [(FilePath, String)] -> String
computeScenarioRevision pairs =
  let canonical = concat [ normalizeRelPath p ++ ":" ++ r ++ "\n" | (p, r) <- sortOn fst pairs ]
  in computeRevision (TE.encodeUtf8 (T.pack canonical))

-- ==========================================================================
-- Safe Paths, Locking, Atomic Write & History
-- ==========================================================================

editorMetaDir :: FilePath -> FilePath
editorMetaDir scDir = scDir ++ "/.hizardry-editor"

historyDir :: FilePath -> FilePath
historyDir scDir = editorMetaDir scDir ++ "/history"

snapshotDir :: FilePath -> FilePath
snapshotDir scDir = historyDir scDir ++ "/snapshots"

historyIndexPath :: FilePath -> FilePath
historyIndexPath scDir = historyDir scDir ++ "/index.json"

lockDirPath :: FilePath -> FilePath
lockDirPath scDir = editorMetaDir scDir ++ "/.lock"

validateScenarioDir :: FilePath -> IO (Either EditorError FilePath)
validateScenarioDir scDir = do
  let norm = stripTrailingSlash (map (\c -> if c == '\\' then '/' else c) scDir)
  isDir <- doesDirectoryExist norm
  if not isDir
    then return $ Left (ErrNotFound ("Scenario directory not found: " ++ norm))
    else do
      hasMeta <- doesFileExist (norm ++ "/scenario.json")
      if not hasMeta
        then return $ Left (ErrInvalidInput ("Not a plain editable scenario directory (missing scenario.json): " ++ norm))
        else return $ Right norm

stripTrailingSlash :: String -> String
stripTrailingSlash s =
  case reverse s of
    '/':rest | not (null rest) -> stripTrailingSlash (reverse rest)
    _ -> s

sanitizeRelJsonPath :: FilePath -> Either EditorError FilePath
sanitizeRelJsonPath raw =
  let norm = normalizeRelPath raw
      segs = splitSlash norm
  in if null norm
       then Left (ErrInvalidInput "Empty relative path.")
       else if any (\sg -> sg == ".." || sg == "." || null sg || "." `isPrefixOf` sg) segs
         then Left (ErrInvalidInput ("Invalid relative path: " ++ raw))
         else if not (".json" `isSuffixOf` map toLower norm)
           then Left (ErrInvalidInput ("Only .json files can be edited via JSON API: " ++ raw))
           else Right norm

splitSlash :: String -> [String]
splitSlash [] = []
splitSlash s  =
  let (a, b) = break (== '/') s
  in case b of
       []   -> [a]
       _:xs -> a : splitSlash xs

-- | Cross-platform directory-based mutex with stale-lock recovery.
withScenarioLock :: FilePath -> IO (Either EditorError a) -> IO (Either EditorError a)
withScenarioLock scDir action = do
  createDirectoryIfMissing True (editorMetaDir scDir)
  let lockP = lockDirPath scDir
  acquired <- tryAcquire lockP (40 :: Int)
  if not acquired
    then return $ Left (ErrLocked ("Scenario is currently locked by another editor operation: " ++ scDir))
    else action `finally` (tryIOError (removeDirectory lockP) >> return ())
  where
    tryAcquire _     0 = return False
    tryAcquire lockP n = do
      res <- tryIOError (createDirectory lockP)
      case res of
        Right () -> return True
        Left _ -> do
          -- Check for stale lock (> 15s old)
          eTime <- tryIOError (getModificationTime lockP)
          now   <- getCurrentTime
          case eTime of
            Right mt | diffUTCTime now mt > 15 -> do
              _ <- tryIOError (removeDirectory lockP)
              tryAcquire lockP (n - 1)
            _ -> do
              threadDelay 50000
              tryAcquire lockP (n - 1)

atomicWriteBytes :: FilePath -> BS.ByteString -> IO (Either EditorError ())
atomicWriteBytes dst bs = do
  nonce <- randomIO :: IO Word64
  let tmp = dst ++ ".hiztmp." ++ padHex16 nonce
  res <- tryIOError $ do
    BS.writeFile tmp bs
    ren <- tryIOError (renameFile tmp dst)
    case ren of
      Right () -> return ()
      Left _   -> do
        ex <- doesFileExist dst
        when ex (removeFile dst)
        renameFile tmp dst
  case res of
    Right () -> return (Right ())
    Left e   -> do
      _ <- tryIOError (removeFile tmp)
      return (Left (ErrIO ("Atomic write failed for " ++ dst ++ ": " ++ show e)))

data HistoryEntry = HistoryEntry
  { heId           :: !String
  , heTimestamp    :: !String
  , heActor        :: !String
  , heSummary      :: !String
  , heFile         :: !FilePath
  , hePrevRevision :: !(Maybe String)
  , heNewRevision  :: !String
  , heSnapshotFile :: !(Maybe FilePath)
  } deriving (Show, Eq)

instance Aeson.ToJSON HistoryEntry where
  toJSON h = Aeson.object
    [ "id"           .= heId h
    , "timestamp"    .= heTimestamp h
    , "actor"        .= heActor h
    , "summary"      .= heSummary h
    , "file"         .= heFile h
    , "prevRevision" .= hePrevRevision h
    , "newRevision"  .= heNewRevision h
    , "snapshotFile" .= heSnapshotFile h
    ]

instance Aeson.FromJSON HistoryEntry where
  parseJSON = Aeson.withObject "HistoryEntry" $ \o ->
    HistoryEntry
      <$> o .:  "id"
      <*> o .:  "timestamp"
      <*> o .:  "actor"
      <*> o .:  "summary"
      <*> o .:  "file"
      <*> o .:? "prevRevision"
      <*> o .:  "newRevision"
      <*> o .:? "snapshotFile"

loadHistoryIndex :: FilePath -> IO [HistoryEntry]
loadHistoryIndex scDir = do
  let p = historyIndexPath scDir
  ex <- doesFileExist p
  if not ex
    then return []
    else do
      eBs <- tryIOError (BS.readFile p)
      return $ case eBs of
        Right bs -> fromMaybe [] (Aeson.decodeStrict bs)
        Left _   -> []

saveHistoryEntry :: FilePath
                 -> String         -- ^ actor ("human" | "ai")
                 -> String         -- ^ summary
                 -> FilePath       -- ^ relative file path
                 -> Maybe BS.ByteString -- ^ previous bytes (Nothing if newly created)
                 -> Maybe String   -- ^ previous revision
                 -> String         -- ^ new revision
                 -> IO String      -- ^ generated historyId
saveHistoryEntry scDir actor summary relFile mPrevBytes mPrevRev newRev = do
  createDirectoryIfMissing True (snapshotDir scDir)
  now <- getCurrentTime
  nonce <- randomIO :: IO Word64
  let tsIso = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
      tsKey = formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now
      hid   = tsKey ++ "-" ++ take 8 (padHex16 nonce)
  mSnap <- case mPrevBytes of
    Nothing -> return Nothing
    Just prevBs -> do
      let snapName = hid ++ ".prev.json"
          snapPath = snapshotDir scDir ++ "/" ++ snapName
      _ <- atomicWriteBytes snapPath prevBs
      return (Just snapName)
  let entry = HistoryEntry
        { heId           = hid
        , heTimestamp    = tsIso
        , heActor        = if null actor then "human" else actor
        , heSummary      = summary
        , heFile         = relFile
        , hePrevRevision = mPrevRev
        , heNewRevision  = newRev
        , heSnapshotFile = mSnap
        }
  old <- loadHistoryIndex scDir
  let (kept, dropped) = splitAt 100 (entry : old)
  -- Clean up pruned snapshot files best-effort
  forM_ dropped $ \d ->
    case heSnapshotFile d of
      Just sf -> tryIOError (removeFile (snapshotDir scDir ++ "/" ++ sf)) >> return ()
      Nothing -> return ()
  let idxBytes = LBS.toStrict (encodePrettyJson (Aeson.toJSON kept))
  _ <- atomicWriteBytes (historyIndexPath scDir) idxBytes
  return hid

-- ==========================================================================
-- Scenario Discovery, Creation & Overview
-- ==========================================================================

listScenarioJsonFiles :: FilePath -> IO [(FilePath, BS.ByteString, String)]
listScenarioJsonFiles scDir = do
  topEntries <- listDirectory scDir
  let topJson = sort [ e | e <- topEntries, not ("." `isPrefixOf` e), ".json" `isSuffixOf` map toLower e ]
  mazesExist <- doesDirectoryExist (scDir ++ "/mazes")
  mazeJson <- if mazesExist
    then do
      ms <- listDirectory (scDir ++ "/mazes")
      return $ sort [ "mazes/" ++ m | m <- ms, not ("." `isPrefixOf` m), ".json" `isSuffixOf` map toLower m ]
    else return []
  catMaybes <$> forM (topJson ++ mazeJson) (\rel -> do
    let full = scDir ++ "/" ++ rel
    isF <- doesFileExist full
    if not isF
      then return Nothing
      else do
        eBs <- tryIOError (BS.readFile full)
        return $ case eBs of
          Right bs -> Just (rel, bs, computeRevision bs)
          Left _   -> Nothing)

listEditableScenarios :: FilePath -> IO [Aeson.Value]
listEditableScenarios scenariosRoot = do
  ex <- doesDirectoryExist scenariosRoot
  if not ex
    then return []
    else do
      entries <- sort <$> listDirectory scenariosRoot
      catMaybes <$> forM entries (\e -> do
        if "." `isPrefixOf` e
          then return Nothing
          else do
            let dir = stripTrailingSlash scenariosRoot ++ "/" ++ e
            isD <- doesDirectoryExist dir
            hasMeta <- if isD then doesFileExist (dir ++ "/scenario.json") else return False
            if not hasMeta
              then return Nothing
              else do
                files <- listScenarioJsonFiles dir
                let scRev = computeScenarioRevision [(r, rev) | (r, _, rev) <- files]
                    mazeCount = length [ () | (r, _, _) <- files, "mazes/" `isPrefixOf` r ]
                    metaId = case find (\(r, _, _) -> r == "scenario.json") files of
                      Just (_, bs, _) -> case Aeson.decodeStrict bs of
                        Just (Aeson.Object o) -> case KM.lookup "id" o of
                          Just (Aeson.String t) -> T.unpack t
                          _ -> e
                        _ -> e
                      Nothing -> e
                return $ Just $ Aeson.object
                  [ "slug"             .= e
                  , "id"               .= metaId
                  , "path"             .= dir
                  , "scenarioRevision" .= scRev
                  , "mazeCount"        .= mazeCount
                  , "fileCount"        .= length files
                  ])

isValidSlug :: String -> Bool
isValidSlug s =
  not (null s)
  && length s <= 64
  && all (\c -> isAscii c && (isAlphaNum c || c == '_' || c == '-')) s
  && not ("." `isPrefixOf` s)

copyDirRecursiveNoDots :: FilePath -> FilePath -> IO ()
copyDirRecursiveNoDots src dst = do
  createDirectoryIfMissing True dst
  entries <- filter (not . isPrefixOf ".") <$> listDirectory src
  forM_ entries $ \e -> do
    let sPath = src ++ "/" ++ e
        dPath = dst ++ "/" ++ e
    isD <- doesDirectoryExist sPath
    if isD
      then copyDirRecursiveNoDots sPath dPath
      else copyFile sPath dPath

createScenarioFromTemplate
  :: FilePath      -- ^ scenarios root (e.g. "scenarios")
  -> String        -- ^ new slug (directory name)
  -> Maybe String  -- ^ optional scenario id (defaults to slug)
  -> Maybe String  -- ^ optional display title
  -> Maybe FilePath -- ^ optional template dir (defaults to "scenarios/mini_crypt")
  -> IO (Either EditorError Aeson.Value)
createScenarioFromTemplate scenariosRoot slug mId mTitle mTemplate = do
  if not (isValidSlug slug)
    then return $ Left (ErrInvalidInput "Scenario slug must be 1-64 ASCII alphanumeric, '_' or '-' characters.")
    else do
      let tplDir = fromMaybe (stripTrailingSlash scenariosRoot ++ "/mini_crypt") mTemplate
          dstDir = stripTrailingSlash scenariosRoot ++ "/" ++ slug
      tplOk <- doesDirectoryExist tplDir
      dstExists <- doesDirectoryExist dstDir
      if not tplOk
        then return $ Left (ErrNotFound ("Template scenario directory not found: " ++ tplDir))
        else if dstExists
          then return $ Left (ErrInvalidInput ("Scenario directory already exists: " ++ dstDir))
          else do
            res <- tryIOError $ do
              copyDirRecursiveNoDots tplDir dstDir
              let metaPath = dstDir ++ "/scenario.json"
              bs <- BS.readFile metaPath
              case Aeson.eitherDecodeStrict bs of
                Right (Aeson.Object o) -> do
                  let newId = fromMaybe slug mId
                      o1 = KM.insert "id" (Aeson.String (T.pack newId)) o
                      o2 = case mTitle of
                        Just t | not (null t) ->
                          KM.insert "enteringMazeMessage" (Aeson.String (T.pack ("\n\n  *** " ++ t ++ " ***\n\n"))) o1
                        _ -> o1
                  BS.writeFile metaPath (LBS.toStrict (encodePrettyJson (Aeson.Object o2)))
                _ -> return ()
            case res of
              Left e   -> return $ Left (ErrIO ("Failed to create scenario: " ++ show e))
              Right () -> getScenarioOverview dstDir

-- ==========================================================================
-- Validation Helper
-- ==========================================================================

serializeFloorSummary :: MazeFloorSummary -> Aeson.Value
serializeFloorSummary mfs = Aeson.object
  [ "z"                .= mfsZ mfs
  , "name"             .= mfsName mfs
  , "infinite"         .= mfsInfinite mfs
  , "doors"            .= mfsDoorCount mfs
  , "enclosedRooms"    .= mfsEnclosedRooms mfs
  , "roomBattles"      .= mfsRoomBattleCount mfs
  , "validRoomBattles" .= mfsValidRoomBattles mfs
  , "roomGroups"       .= mfsRoomGroupCount mfs
  , "unreachableTiles" .= mfsUnreachableTiles mfs
  ]

validateScenarioJson :: FilePath -> IO Aeson.Value
validateScenarioJson scDir = do
  res <- loadScenarioFromPath inCastle defaultPackKey scDir
  return $ case res of
    Left err -> Aeson.object
      [ "valid"        .= False
      , "error"        .= err
      , "warningCount" .= (0 :: Int)
      , "warnings"     .= ([] :: [String])
      , "mazes"        .= ([] :: [Aeson.Value])
      ]
    Right ls ->
      let s  = loadedScenario ls
          ws = loadedWarnings ls
      in Aeson.object
        [ "valid"        .= null ws
        , "scenarioName" .= scenarioName s
        , "warningCount" .= length ws
        , "warnings"     .= ws
        , "mazes"        .= map serializeFloorSummary (loadedMazeSummaries ls)
        , "counts"       .= Aeson.object
            [ "races"   .= length (races s)
            , "jobs"    .= length (jobs s)
            , "spells"  .= Map.size (GA.spells s)
            , "items"   .= Map.size (GA.items s)
            , "enemies" .= Map.size (enemies s)
            , "events"  .= Map.size (mazeEvents s)
            ]
        ]

getScenarioOverview :: FilePath -> IO (Either EditorError Aeson.Value)
getScenarioOverview rawDir = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> do
      files <- listScenarioJsonFiles scDir
      let scRev = computeScenarioRevision [(r, rev) | (r, _, rev) <- files]
          fileObjs =
            [ Aeson.object
                [ "file"      .= rel
                , "revision"  .= rev
                , "sizeBytes" .= BS.length bs
                ]
            | (rel, bs, rev) <- files
            ]
          mazeHeaders = sortOn fst $ catMaybes
            [ case Aeson.decodeStrict bs of
                Just (Aeson.Object o) ->
                  let mzZ = fromMaybe 0 (lookupIntField "z" o)
                      inf = fromMaybe False (lookupBoolField "infinite" o)
                      nm  = fromMaybe (Aeson.object ["en" .= rel, "jp" .= rel]) (KM.lookup "name" o)
                      sz  = KM.lookup "size" o
                      org = KM.lookup "origin" o
                      thm = KM.lookup "theme" o
                  in Just (mzZ, Aeson.object
                       [ "file"     .= rel
                       , "revision" .= rev
                       , "z"        .= mzZ
                       , "name"     .= nm
                       , "infinite" .= inf
                       , "origin"   .= org
                       , "size"     .= sz
                       , "theme"    .= thm
                       ])
                _ -> Nothing
            | (rel, bs, rev) <- files
            , "mazes/" `isPrefixOf` rel
            ]
          metaVal = case find (\(r, _, _) -> r == "scenario.json") files of
            Just (_, bs, _) -> fromMaybe Aeson.Null (Aeson.decodeStrict bs)
            Nothing         -> Aeson.Null
      valJ <- validateScenarioJson scDir
      hist <- take 25 <$> loadHistoryIndex scDir
      return $ Right $ Aeson.object
        [ "path"             .= scDir
        , "scenarioRevision" .= scRev
        , "meta"             .= metaVal
        , "files"            .= fileObjs
        , "mazes"            .= map snd mazeHeaders
        , "validation"       .= valJ
        , "history"          .= hist
        ]

-- ==========================================================================
-- Generic JSON File Read / Write (with ETag + Lock + History)
-- ==========================================================================

readScenarioJson :: FilePath -> FilePath -> IO (Either EditorError Aeson.Value)
readScenarioJson rawDir rawRel = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case sanitizeRelJsonPath rawRel of
      Left err -> return (Left err)
      Right rel -> do
        let full = scDir ++ "/" ++ rel
        ex <- doesFileExist full
        if not ex
          then return $ Left (ErrNotFound ("File not found: " ++ rel))
          else do
            eBs <- tryIOError (BS.readFile full)
            case eBs of
              Left e -> return $ Left (ErrIO (show e))
              Right bs ->
                let rev = computeRevision bs
                    txt = either (const "") T.unpack (TE.decodeUtf8' bs)
                in case (Aeson.eitherDecodeStrict bs :: Either String Aeson.Value) of
                  Left err -> return $ Left (ErrInvalidInput ("Invalid JSON in " ++ rel ++ ": " ++ err))
                  Right v  -> return $ Right $ Aeson.object
                    [ "file"     .= rel
                    , "revision" .= rev
                    , "content"  .= v
                    , "rawText"  .= txt
                    ]

writeScenarioJson
  :: FilePath
  -> FilePath
  -> Maybe String   -- ^ expectedRevision (Nothing = force)
  -> String         -- ^ actor ("human" | "ai")
  -> String         -- ^ summary
  -> Aeson.Value    -- ^ new JSON content
  -> IO (Either EditorError Aeson.Value)
writeScenarioJson rawDir rawRel mExpectedRev actor summary newVal = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case sanitizeRelJsonPath rawRel of
      Left err -> return (Left err)
      Right rel -> withScenarioLock scDir $ do
        let full = scDir ++ "/" ++ rel
        ex <- doesFileExist full
        ePrev <- if ex
          then do
            r <- tryIOError (BS.readFile full)
            return $ case r of
              Right bs -> Right (Just (bs, computeRevision bs))
              Left e   -> Left (ErrIO (show e))
          else return (Right Nothing)
        case ePrev of
          Left err -> return (Left err)
          Right mPrev -> do
            let actualRev = snd <$> mPrev
            case (mExpectedRev, actualRev) of
              (Just expR, Just actR) | expR /= actR ->
                return $ Left (ErrConflict rel expR actR)
              (Just expR, Nothing) | not (null expR) ->
                return $ Left (ErrConflict rel expR "<missing>")
              _ -> do
                -- Ensure parent dir exists (e.g. mazes/)
                when ("mazes/" `isPrefixOf` rel) (createDirectoryIfMissing True (scDir ++ "/mazes"))
                let outBs  = LBS.toStrict (encodePrettyJson newVal)
                    newRev = computeRevision outBs
                wRes <- atomicWriteBytes full outBs
                case wRes of
                  Left err -> return (Left err)
                  Right () -> do
                    hid <- saveHistoryEntry scDir actor summary rel (fst <$> mPrev) actualRev newRev
                    files <- listScenarioJsonFiles scDir
                    let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                    valJ <- validateScenarioJson scDir
                    return $ Right $ Aeson.object
                      [ "ok"               .= True
                      , "file"             .= rel
                      , "prevRevision"     .= actualRev
                      , "revision"         .= newRev
                      , "scenarioRevision" .= scRev
                      , "historyId"        .= hid
                      , "validation"       .= valJ
                      ]

-- ==========================================================================
-- Editable Maze Model & Patch Engine
-- ==========================================================================

normalizeMazeRelPath :: FilePath -> Either EditorError FilePath
normalizeMazeRelPath raw =
  let norm = normalizeRelPath raw
      withPrefix = if "mazes/" `isPrefixOf` norm then norm else "mazes/" ++ norm
  in sanitizeRelJsonPath withPrefix

faceToStr :: Face -> String
faceToStr Wall       = "Wall"
faceToStr Door       = "Door"
faceToStr SecretDoor = "SecretDoor"
faceToStr Passage    = "Passage"

parseFaceStr :: String -> Maybe Face
parseFaceStr s = case map toLower s of
  "wall"        -> Just Wall
  "door"        -> Just Door
  "secretdoor"  -> Just SecretDoor
  "secret_door" -> Just SecretDoor
  "passage"     -> Just Passage
  _             -> Nothing

parseDirStr :: String -> Maybe Direction
parseDirStr s = case map toUpper s of
  "N"     -> Just N
  "NORTH" -> Just N
  "E"     -> Just E
  "EAST"  -> Just E
  "S"     -> Just S
  "SOUTH" -> Just S
  "W"     -> Just W
  "WEST"  -> Just W
  _       -> Nothing

oppDir :: Direction -> Direction
oppDir N = S
oppDir S = N
oppDir E = W
oppDir W = E

stepCoord :: Coord2D -> Direction -> Coord2D
stepCoord (cx, cy) N = (cx, cy + 1)
stepCoord (cx, cy) S = (cx, cy - 1)
stepCoord (cx, cy) E = (cx + 1, cy)
stepCoord (cx, cy) W = (cx - 1, cy)

noticeToStr :: Notice -> String
noticeToStr Up    = "Up"
noticeToStr Down  = "Down"
noticeToStr Dark  = "Dark"
noticeToStr Stone = "Stone"

parseNoticeStr :: String -> Maybe Notice
parseNoticeStr s = case map toLower s of
  "up"    -> Just Up
  "down"  -> Just Down
  "dark"  -> Just Dark
  "stone" -> Just Stone
  _       -> Nothing

setGridFace :: Direction -> Face -> Grid -> Grid
setGridFace N f (Grid (_, e, s, w) ns) = Grid (f, e, s, w) ns
setGridFace E f (Grid (n, _, s, w) ns) = Grid (n, f, s, w) ns
setGridFace S f (Grid (n, e, _, w) ns) = Grid (n, e, f, w) ns
setGridFace W f (Grid (n, e, s, _) ns) = Grid (n, e, s, f) ns

setGridNotices :: [Notice] -> Grid -> Grid
setGridNotices ns (Grid faces _) = Grid faces (nub ns)

decodeFiniteGridMap :: Coord2D -> Size2D -> [String] -> Map.Map Coord2D Grid
decodeFiniteGridMap (ox, oy) (w, h) ls =
  let mz = fromText ls (ox, oy) (w, h)
  in Map.fromList
       [ ((gx, gy), mz (gx, gy))
       | gy <- [oy .. oy + h - 1]
       , gx <- [ox .. ox + w - 1]
       ]

encodeGridMapToLines :: Coord2D -> Size2D -> Map.Map Coord2D Grid -> [String]
encodeGridMapToLines (ox, oy) (w, h) gMap =
  let defaultGrid = Grid (Wall, Wall, Wall, Wall) []
      mzFn c = Map.findWithDefault defaultGrid c gMap
  in mazeToAsciiLines (ox, oy) (w, h) mzFn

serializeCell :: Coord2D -> Grid -> Aeson.Value
serializeCell (gx, gy) (Grid (fn, fe, fs, fw) nts) = Aeson.object
  [ "x"       .= gx
  , "y"       .= gy
  , "n"       .= faceToStr fn
  , "e"       .= faceToStr fe
  , "s"       .= faceToStr fs
  , "w"       .= faceToStr fw
  , "notices" .= map noticeToStr nts
  ]

-- | Collect event pins from events.json that lie on floor Z.
extractEventsOnFloor :: FilePath -> Int -> IO [Aeson.Value]
extractEventsOnFloor scDir floorZ = do
  let evPath = scDir ++ "/events.json"
  ex <- doesFileExist evPath
  if not ex
    then return []
    else do
      eBs <- tryIOError (BS.readFile evPath)
      case eBs of
        Left _ -> return []
        Right bs -> case Aeson.decodeStrict bs of
          Just (Aeson.Object o) ->
            let ems = parseHookList "eventMap"    "enter"   o
                eds = parseHookList "eventMapDir" "dir"     o
                ins = parseHookList "eventInspect" "inspect" o
            in return (ems ++ eds ++ ins)
          _ -> return []
  where
    parseHookList field kindStr obj = case KM.lookup field obj of
      Just (Aeson.Array arr) -> mapMaybe (parseOne kindStr) (toList arr)
      _                      -> []
    parseOne kindStr (Aeson.Object h) = do
      evId <- lookupIntField "eventId" h
      case (KM.lookup "coord" h, KM.lookup "position" h) of
        (Just (Aeson.Array cArr), _) -> do
          [cx, cy, cz] <- mapM asInt (toList cArr)
          if cz == floorZ
            then Just $ Aeson.object
              [ "kind"    .= (kindStr :: String)
              , "x"       .= cx
              , "y"       .= cy
              , "z"       .= cz
              , "eventId" .= evId
              ]
            else Nothing
        (_, Just (Aeson.Object pObj)) -> do
          px <- lookupIntField "x" pObj
          py <- lookupIntField "y" pObj
          pz <- lookupIntField "z" pObj
          let mDir = lookupStrField "direction" pObj
          if pz == floorZ
            then Just $ Aeson.object
              [ "kind"      .= (kindStr :: String)
              , "x"         .= px
              , "y"         .= py
              , "z"         .= pz
              , "direction" .= mDir
              , "eventId"   .= evId
              ]
            else Nothing
        _ -> Nothing
    parseOne _ _ = Nothing

resolveFloorThemeJson :: FilePath -> AssetManifest -> Int -> Maybe String -> IO Aeson.Value
resolveFloorThemeJson scDir am floorZ mExplicitTheme = do
  eStore <- openDirectoryStore scDir
  let mStore = either (const Nothing) Just eStore
      themeName = case mExplicitTheme of
        Just t | not (null t) -> t
        _ -> resolveDungeonThemeName am defaultAssetManifest floorZ
      theme = fromMaybe
        (emptyDungeonTheme "#0b0d13" 1.2 5.5)
        (Map.lookup themeName (amDungeonThemes am)
         `orElse` Map.lookup themeName (amDungeonThemes defaultAssetManifest)
         `orElse` resolveDungeonTheme am defaultAssetManifest floorZ)
  uWall   <- resolveThemeTextureUrl mStore (Just scDir) themeName "wall"        (dtWall theme)
  uFloor  <- resolveThemeTextureUrl mStore (Just scDir) themeName "floor"       (dtFloor theme)
  uCeil   <- resolveThemeTextureUrl mStore (Just scDir) themeName "ceiling"     (dtCeiling theme)
  uDoor   <- resolveThemeTextureUrl mStore (Just scDir) themeName "door"        (dtDoor theme)
  uSecret <- resolveThemeTextureUrl mStore (Just scDir) themeName "secret_door" (dtSecretDoor theme)
  uStUp   <- resolveThemeTextureUrl mStore (Just scDir) themeName "stairs_up"   (dtStairsUp theme)
  uStDn   <- resolveThemeTextureUrl mStore (Just scDir) themeName "stairs_down" (dtStairsDown theme)
  return $ Aeson.object
    [ "name"       .= themeName
    , "wall"       .= fromMaybe "" uWall
    , "floor"      .= fromMaybe "" uFloor
    , "ceiling"    .= fromMaybe "" uCeil
    , "door"       .= fromMaybe "" uDoor
    , "secretDoor" .= fromMaybe "" uSecret
    , "stairsUp"   .= fromMaybe "" uStUp
    , "stairsDown" .= fromMaybe "" uStDn
    , "fogColor"   .= dtFogColor theme
    , "fogNear"    .= dtFogNear theme
    , "fogFar"     .= dtFogFar theme
    ]
  where
    orElse (Just x) _ = Just x
    orElse Nothing  y = y

getEditableMaze :: FilePath -> FilePath -> IO (Either EditorError Aeson.Value)
getEditableMaze rawDir rawMazeFile = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case normalizeMazeRelPath rawMazeFile of
      Left err -> return (Left err)
      Right rel -> do
        let full = scDir ++ "/" ++ rel
        ex <- doesFileExist full
        if not ex
          then return $ Left (ErrNotFound ("Maze file not found: " ++ rel))
          else do
            eBs <- tryIOError (BS.readFile full)
            case eBs of
              Left e -> return $ Left (ErrIO (show e))
              Right bs -> case Aeson.eitherDecodeStrict bs of
                Left err -> return $ Left (ErrInvalidInput ("Invalid maze JSON in " ++ rel ++ ": " ++ err))
                Right (Aeson.Object o) -> do
                  let rev      = computeRevision bs
                      floorZ   = fromMaybe 0 (lookupIntField "z" o)
                      inf      = fromMaybe False (lookupBoolField "infinite" o)
                      nameVal  = fromMaybe (Aeson.object ["en" .= rel, "jp" .= rel]) (KM.lookup "name" o)
                      themeStr = lookupStrField "theme" o
                      (ox, oy) = fromMaybe (0, 0) (lookupPairInt "origin" o)
                      (w, h)   = fromMaybe (0, 0) (lookupPairInt "size" o)
                      rawLines = fromMaybe [] (lookupStrList "lines" o)
                      cellsJ   = if inf || w <= 0 || h <= 0
                        then []
                        else
                          let gMap = decodeFiniteGridMap (ox, oy) (w, h) rawLines
                          in [ serializeCell (gx, gy) (Map.findWithDefault (Grid (Wall,Wall,Wall,Wall) []) (gx, gy) gMap)
                             | gy <- [oy .. oy + h - 1]
                             , gx <- [ox .. ox + w - 1]
                             ]
                  evPins <- extractEventsOnFloor scDir floorZ
                  eLoaded <- loadScenarioFromPath inCastle defaultPackKey scDir
                  let (am, mSummary, warnings) = case eLoaded of
                        Right ls ->
                          ( loadedAssetManifest ls
                          , find (\s -> mfsZ s == floorZ) (loadedMazeSummaries ls)
                          , loadedWarnings ls
                          )
                        Left err -> (defaultAssetManifest, Nothing, ["Load error: " ++ err])
                  themeJ <- resolveFloorThemeJson scDir am floorZ themeStr
                  return $ Right $ Aeson.object
                    [ "file"         .= rel
                    , "revision"     .= rev
                    , "z"            .= floorZ
                    , "name"         .= nameVal
                    , "infinite"     .= inf
                    , "origin"       .= [ox, oy]
                    , "size"         .= [w, h]
                    , "theme"        .= themeStr
                    , "themeAssets"  .= themeJ
                    , "lines"        .= rawLines
                    , "cells"        .= cellsJ
                    , "flagPatches"  .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "flagPatches" o)
                    , "encounters"   .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "encounters" o)
                    , "roomBattles"  .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "roomBattles" o)
                    , "rooms"        .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "rooms" o)
                    , "generator"    .= fromMaybe Aeson.Null (KM.lookup "generator" o)
                    , "eventsOnFloor".= evPins
                    , "floorSummary" .= fmap serializeFloorSummary mSummary
                    , "warnings"     .= warnings
                    ]
                Right _ -> return $ Left (ErrInvalidInput ("Maze file root must be a JSON object: " ++ rel))

-- | Apply structured patches to a maze floor JSON file atomically with ETag check & history.
patchMazeFloor
  :: FilePath
  -> FilePath
  -> Maybe String   -- ^ expectedRevision
  -> String         -- ^ actor
  -> String         -- ^ summary
  -> Aeson.Value    -- ^ patch object
  -> IO (Either EditorError Aeson.Value)
patchMazeFloor rawDir rawMazeFile mExpectedRev actor summary patchVal = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case normalizeMazeRelPath rawMazeFile of
      Left err -> return (Left err)
      Right rel -> case patchVal of
        Aeson.Object pObj -> do
          wRes <- withScenarioLock scDir $ do
            let full = scDir ++ "/" ++ rel
            ex <- doesFileExist full
            if not ex
              then return $ Left (ErrNotFound ("Maze file not found: " ++ rel))
              else do
                eBs <- tryIOError (BS.readFile full)
                case eBs of
                  Left e -> return $ Left (ErrIO (show e))
                  Right prevBs -> do
                    let prevRev = computeRevision prevBs
                    case mExpectedRev of
                      Just expR | expR /= prevRev ->
                        return $ Left (ErrConflict rel expR prevRev)
                      _ -> case Aeson.eitherDecodeStrict prevBs of
                        Left err -> return $ Left (ErrInvalidInput ("Existing maze JSON is invalid: " ++ err))
                        Right (Aeson.Object origObj) ->
                          case applyMazePatchObj origObj pObj of
                            Left err -> return (Left err)
                            Right updatedObj -> do
                              let outBs  = LBS.toStrict (encodePrettyJson (Aeson.Object updatedObj))
                                  newRev = computeRevision outBs
                              res <- atomicWriteBytes full outBs
                              case res of
                                Left err -> return (Left err)
                                Right () -> do
                                  hid <- saveHistoryEntry scDir actor summary rel (Just prevBs) (Just prevRev) newRev
                                  files <- listScenarioJsonFiles scDir
                                  let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                                  return $ Right (prevRev, newRev, scRev, hid)
                        Right _ -> return $ Left (ErrInvalidInput "Maze file root must be a JSON object.")
          case wRes of
            Left err -> return (Left err)
            Right (prevRev, newRev, scRev, hid) -> do
              eMaze <- getEditableMaze scDir rel
              valJ  <- validateScenarioJson scDir
              return $ case eMaze of
                Left err -> Left err
                Right mazeJ -> Right $ Aeson.object
                  [ "ok"               .= True
                  , "file"             .= rel
                  , "prevRevision"     .= prevRev
                  , "revision"         .= newRev
                  , "scenarioRevision" .= scRev
                  , "historyId"        .= hid
                  , "maze"             .= mazeJ
                  , "validation"       .= valJ
                  ]
        _ -> return $ Left (ErrInvalidInput "Patch payload must be a JSON object.")

applyMazePatchObj :: KM.KeyMap Aeson.Value -> KM.KeyMap Aeson.Value -> Either EditorError (KM.KeyMap Aeson.Value)
applyMazePatchObj orig p = do
  -- 1. Metadata & array replacements
  let o1 = applyIfPresent "z"           p
         . applyIfPresent "name"        p
         . applyIfPresent "theme"       p
         . applyIfPresent "flagPatches" p
         . applyIfPresent "encounters"  p
         . applyIfPresent "roomBattles" p
         . applyIfPresent "rooms"       p
         . applyIfPresent "generator"   p
         $ orig
      isInf = fromMaybe False (lookupBoolField "infinite" o1)
  if isInf
    then return o1
    else do
      -- 2. Finite grid geometry: optional direct lines override, then resize, then setCells/setEdges/setNotices
      let origOrigin = fromMaybe (0, 0) (lookupPairInt "origin" o1)
          origSize   = fromMaybe (4, 4) (lookupPairInt "size" o1)
          baseLines  = case lookupStrList "lines" p of
                         Just ls -> ls
                         Nothing -> fromMaybe [] (lookupStrList "lines" o1)
      let gMap0 = decodeFiniteGridMap origOrigin origSize baseLines
      -- Optional resize
      (newOrigin@(ox, oy), newSize@(w, h), gMap1) <- case KM.lookup "resize" p of
        Nothing -> return (origOrigin, origSize, gMap0)
        Just (Aeson.Object rObj) -> do
          let no@(nox, noy) = fromMaybe origOrigin (lookupPairInt "origin" rObj)
              ns@(nw, nh)   = fromMaybe origSize   (lookupPairInt "size" rObj)
          if nw < 1 || nw > 80 || nh < 1 || nh > 80
            then Left (ErrInvalidInput "Maze resize dimensions must be between 1x1 and 80x80.")
            else return (no, ns, resizeGridMap no ns gMap0)
        Just _ -> Left (ErrInvalidInput "'resize' must be an object with origin/size.")
      -- Apply setCells
      gMap2 <- case KM.lookup "setCells" p of
        Nothing -> return gMap1
        Just (Aeson.Array arr) -> foldlM' (applySetCell newOrigin newSize) gMap1 (toList arr)
        Just _ -> Left (ErrInvalidInput "'setCells' must be an array.")
      -- Apply setEdges
      gMap3 <- case KM.lookup "setEdges" p of
        Nothing -> return gMap2
        Just (Aeson.Array arr) -> foldlM' (applySetEdge newOrigin newSize) gMap2 (toList arr)
        Just _ -> Left (ErrInvalidInput "'setEdges' must be an array.")
      -- Apply setNotices
      gMap4 <- case KM.lookup "setNotices" p of
        Nothing -> return gMap3
        Just (Aeson.Array arr) -> foldlM' (applySetNotices newOrigin newSize) gMap3 (toList arr)
        Just _ -> Left (ErrInvalidInput "'setNotices' must be an array.")
      let newLines = encodeGridMapToLines newOrigin newSize gMap4
          o2 = KM.insert "origin" (Aeson.toJSON [ox, oy])
             . KM.insert "size"   (Aeson.toJSON [w, h])
             . KM.insert "lines"  (Aeson.toJSON newLines)
             $ o1
      return o2
  where
    applyIfPresent k src dst = case KM.lookup k src of
      Just v  -> KM.insert k v dst
      Nothing -> dst

inBounds :: Coord2D -> Size2D -> Coord2D -> Bool
inBounds (ox, oy) (w, h) (cx, cy) =
  cx >= ox && cx < ox + w && cy >= oy && cy < oy + h

resizeGridMap :: Coord2D -> Size2D -> Map.Map Coord2D Grid -> Map.Map Coord2D Grid
resizeGridMap (ox, oy) (w, h) oldMap =
  Map.fromList
    [ ((gx, gy), cellAt (gx, gy))
    | gy <- [oy .. oy + h - 1]
    , gx <- [ox .. ox + w - 1]
    ]
  where
    cellAt c@(gx, gy) = case Map.lookup c oldMap of
      Just g  -> enforceOuterBoundary (gx, gy) g
      Nothing ->
        let fn = if gy == oy + h - 1 then Wall else Passage
            fs = if gy == oy         then Wall else Passage
            fe = if gx == ox + w - 1 then Wall else Passage
            fw = if gx == ox         then Wall else Passage
        in Grid (fn, fe, fs, fw) []
    enforceOuterBoundary (gx, gy) (Grid (fn, fe, fs, fw) nts) =
      Grid
        ( if gy == oy + h - 1 && not (Map.member (gx, gy + 1) oldMap) then Wall else fn
        , if gx == ox + w - 1 && not (Map.member (gx + 1, gy) oldMap) then Wall else fe
        , if gy == oy         && not (Map.member (gx, gy - 1) oldMap) then Wall else fs
        , if gx == ox         && not (Map.member (gx - 1, gy) oldMap) then Wall else fw
        )
        nts

applySetEdge :: Coord2D -> Size2D -> Map.Map Coord2D Grid -> Aeson.Value -> Either EditorError (Map.Map Coord2D Grid)
applySetEdge boundsOrg boundsSz gMap (Aeson.Object o) = do
  cx <- maybe (Left (ErrInvalidInput "setEdges entry missing 'x'")) Right (lookupIntField "x" o)
  cy <- maybe (Left (ErrInvalidInput "setEdges entry missing 'y'")) Right (lookupIntField "y" o)
  dStr <- maybe (Left (ErrInvalidInput "setEdges entry missing 'dir'")) Right (lookupStrField "dir" o)
  fStr <- maybe (Left (ErrInvalidInput "setEdges entry missing 'face'")) Right (lookupStrField "face" o)
  dir <- maybe (Left (ErrInvalidInput ("Invalid dir: " ++ dStr))) Right (parseDirStr dStr)
  face <- maybe (Left (ErrInvalidInput ("Invalid face: " ++ fStr))) Right (parseFaceStr fStr)
  let oneWay = fromMaybe False (lookupBoolField "oneWay" o)
      c      = (cx, cy)
  if not (inBounds boundsOrg boundsSz c)
    then Left (ErrInvalidInput ("setEdges coordinate out of bounds: " ++ show c))
    else do
      let gMap1 = Map.adjust (setGridFace dir face) c gMap
          nb    = stepCoord c dir
          nbFace = if oneWay then Wall else face
          gMap2 = if inBounds boundsOrg boundsSz nb
                    then Map.adjust (setGridFace (oppDir dir) nbFace) nb gMap1
                    else gMap1
      return gMap2
applySetEdge _ _ _ _ = Left (ErrInvalidInput "Each entry in 'setEdges' must be an object.")

applySetNotices :: Coord2D -> Size2D -> Map.Map Coord2D Grid -> Aeson.Value -> Either EditorError (Map.Map Coord2D Grid)
applySetNotices boundsOrg boundsSz gMap (Aeson.Object o) = do
  cx <- maybe (Left (ErrInvalidInput "setNotices entry missing 'x'")) Right (lookupIntField "x" o)
  cy <- maybe (Left (ErrInvalidInput "setNotices entry missing 'y'")) Right (lookupIntField "y" o)
  nsStr <- maybe (Left (ErrInvalidInput "setNotices entry missing 'notices'")) Right (lookupStrList "notices" o)
  nts <- mapM (\s -> maybe (Left (ErrInvalidInput ("Invalid notice: " ++ s))) Right (parseNoticeStr s)) nsStr
  let c = (cx, cy)
  if not (inBounds boundsOrg boundsSz c)
    then Left (ErrInvalidInput ("setNotices coordinate out of bounds: " ++ show c))
    else return (Map.adjust (setGridNotices nts) c gMap)
applySetNotices _ _ _ _ = Left (ErrInvalidInput "Each entry in 'setNotices' must be an object.")

applySetCell :: Coord2D -> Size2D -> Map.Map Coord2D Grid -> Aeson.Value -> Either EditorError (Map.Map Coord2D Grid)
applySetCell boundsOrg boundsSz gMap (Aeson.Object o) = do
  cx <- maybe (Left (ErrInvalidInput "setCells entry missing 'x'")) Right (lookupIntField "x" o)
  cy <- maybe (Left (ErrInvalidInput "setCells entry missing 'y'")) Right (lookupIntField "y" o)
  let c = (cx, cy)
      syncNb = fromMaybe True (lookupBoolField "syncNeighbors" o)
  if not (inBounds boundsOrg boundsSz c)
    then Left (ErrInvalidInput ("setCells coordinate out of bounds: " ++ show c))
    else do
      let applyDir d key gm = case lookupStrField key o of
            Nothing -> Right gm
            Just fs -> case parseFaceStr fs of
              Nothing -> Left (ErrInvalidInput ("Invalid face '" ++ fs ++ "' for " ++ Key.toString key))
              Just f  ->
                let gm1 = Map.adjust (setGridFace d f) c gm
                    nb  = stepCoord c d
                in Right $ if syncNb && inBounds boundsOrg boundsSz nb
                             then Map.adjust (setGridFace (oppDir d) f) nb gm1
                             else gm1
      gm1 <- applyDir N "n" gMap
      gm2 <- applyDir E "e" gm1
      gm3 <- applyDir S "s" gm2
      gm4 <- applyDir W "w" gm3
      case lookupStrList "notices" o of
        Nothing -> return gm4
        Just nsStr -> do
          nts <- mapM (\s -> maybe (Left (ErrInvalidInput ("Invalid notice: " ++ s))) Right (parseNoticeStr s)) nsStr
          return (Map.adjust (setGridNotices nts) c gm4)
applySetCell _ _ _ _ = Left (ErrInvalidInput "Each entry in 'setCells' must be an object.")

foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' _ acc []     = return acc
foldlM' f acc (x:xs) = do
  acc' <- f acc x
  foldlM' f acc' xs

createMazeFloor
  :: FilePath
  -> FilePath      -- ^ fileName (e.g. "b3f.json")
  -> Int           -- ^ z
  -> String        -- ^ en name
  -> String        -- ^ jp name
  -> (Int, Int)    -- ^ (width, height)
  -> Maybe String  -- ^ theme
  -> String        -- ^ actor
  -> IO (Either EditorError Aeson.Value)
createMazeFloor rawDir fileName floorZ nameEn nameJp (w, h) mTheme actor = do
  if w < 1 || w > 80 || h < 1 || h > 80
    then return $ Left (ErrInvalidInput "Floor dimensions must be between 1x1 and 80x80.")
    else case normalizeMazeRelPath fileName of
      Left err -> return (Left err)
      Right rel -> do
        eDir <- validateScenarioDir rawDir
        case eDir of
          Left err -> return (Left err)
          Right scDir -> do
            ex <- doesFileExist (scDir ++ "/" ++ rel)
            if ex
              then return $ Left (ErrInvalidInput ("Maze file already exists: " ++ rel))
              else do
                let gMap = Map.fromList
                      [ ((gx, gy), Grid
                          ( if gy == h - 1 then Wall else Passage
                          , if gx == w - 1 then Wall else Passage
                          , if gy == 0     then Wall else Passage
                          , if gx == 0     then Wall else Passage
                          )
                          (if gx == 0 && gy == 0 then [Up] else []))
                      | gy <- [0 .. h - 1]
                      , gx <- [0 .. w - 1]
                      ]
                    ls = encodeGridMapToLines (0, 0) (w, h) gMap
                    obj = Aeson.object $
                      [ "z"           .= floorZ
                      , "name"        .= Aeson.object ["en" .= nameEn, "jp" .= nameJp]
                      , "origin"      .= ([0, 0] :: [Int])
                      , "size"        .= [w, h]
                      , "lines"       .= ls
                      , "flagPatches" .= ([] :: [Aeson.Value])
                      , "encounters"  .= ([] :: [Aeson.Value])
                      , "roomBattles" .= ([] :: [Aeson.Value])
                      , "rooms"       .= ([] :: [Aeson.Value])
                      ] ++ maybe [] (\t -> ["theme" .= t]) mTheme
                writeScenarioJson scDir rel Nothing actor ("Create floor " ++ rel ++ " (z=" ++ show floorZ ++ ")") obj

-- ==========================================================================
-- History Listing & Rollback
-- ==========================================================================

listEditHistory :: FilePath -> Int -> IO (Either EditorError Aeson.Value)
listEditHistory rawDir limitN = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> do
      hist <- loadHistoryIndex scDir
      let lim = max 1 (min 100 limitN)
      return $ Right $ Aeson.object
        [ "path"    .= scDir
        , "total"   .= length hist
        , "entries" .= take lim hist
        ]

rollbackEdit :: FilePath -> String -> String -> IO (Either EditorError Aeson.Value)
rollbackEdit rawDir historyId actor = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> withScenarioLock scDir $ do
      hist <- loadHistoryIndex scDir
      case find (\h -> heId h == historyId) hist of
        Nothing -> return $ Left (ErrNotFound ("History entry not found: " ++ historyId))
        Just target -> do
          let rel  = heFile target
              full = scDir ++ "/" ++ rel
          curExists <- doesFileExist full
          mCurBytes <- if curExists
            then either (const Nothing) Just <$> tryIOError (BS.readFile full)
            else return Nothing
          let mCurRev = computeRevision <$> mCurBytes
          case (hePrevRevision target, heSnapshotFile target) of
            (Nothing, Nothing) -> do
              -- Original action created a new file; rollback removes it
              when curExists (tryIOError (removeFile full) >> return ())
              hid <- saveHistoryEntry scDir actor ("Rollback (delete) " ++ historyId ++ ": " ++ heSummary target) rel mCurBytes mCurRev "<deleted>"
              files <- listScenarioJsonFiles scDir
              let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
              valJ <- validateScenarioJson scDir
              return $ Right $ Aeson.object
                [ "ok"               .= True
                , "rolledBackId"     .= historyId
                , "file"             .= rel
                , "deleted"          .= True
                , "scenarioRevision" .= scRev
                , "historyId"        .= hid
                , "validation"       .= valJ
                ]
            (_, Just snapName) -> do
              let snapPath = snapshotDir scDir ++ "/" ++ snapName
              eSnap <- tryIOError (BS.readFile snapPath)
              case eSnap of
                Left e -> return $ Left (ErrNotFound ("Snapshot missing for " ++ historyId ++ ": " ++ show e))
                Right snapBs -> do
                  wRes <- atomicWriteBytes full snapBs
                  case wRes of
                    Left err -> return (Left err)
                    Right () -> do
                      let restoredRev = computeRevision snapBs
                      hid <- saveHistoryEntry scDir actor ("Rollback " ++ historyId ++ ": " ++ heSummary target) rel mCurBytes mCurRev restoredRev
                      files <- listScenarioJsonFiles scDir
                      let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                      valJ <- validateScenarioJson scDir
                      return $ Right $ Aeson.object
                        [ "ok"               .= True
                        , "rolledBackId"     .= historyId
                        , "file"             .= rel
                        , "revision"         .= restoredRev
                        , "scenarioRevision" .= scRev
                        , "historyId"        .= hid
                        , "validation"       .= valJ
                        ]
            _ -> return $ Left (ErrNotFound ("No snapshot recorded for history entry: " ++ historyId))

-- ==========================================================================
-- Phase 2: Entity-Level Database CRUD (enemies / items / spells / jobs / races)
-- ==========================================================================

data DbCatSpec = DbCatSpec
  { dcsName      :: !String
  , dcsFile      :: !FilePath
  , dcsNumericId :: !Bool
  }

resolveDbCategory :: String -> Either EditorError DbCatSpec
resolveDbCategory raw = case map toLower raw of
  "enemies" -> Right (DbCatSpec "enemies" "enemies.json" True)
  "enemy"   -> Right (DbCatSpec "enemies" "enemies.json" True)
  "items"   -> Right (DbCatSpec "items"   "items.json"   True)
  "item"    -> Right (DbCatSpec "items"   "items.json"   True)
  "spells"  -> Right (DbCatSpec "spells"  "spells.json"  True)
  "spell"   -> Right (DbCatSpec "spells"  "spells.json"  True)
  "jobs"    -> Right (DbCatSpec "jobs"    "jobs.json"    False)
  "job"     -> Right (DbCatSpec "jobs"    "jobs.json"    False)
  "races"   -> Right (DbCatSpec "races"   "races.json"   False)
  "race"    -> Right (DbCatSpec "races"   "races.json"   False)
  _ -> Left (ErrInvalidInput ("Unsupported DB category '" ++ raw ++ "'. Expected one of: enemies, items, spells, jobs, races."))

data DbEntityId
  = DbNumId !Int
  | DbStrId !String
  deriving (Eq, Ord, Show)

dbEntityIdToAeson :: DbEntityId -> Aeson.Value
dbEntityIdToAeson (DbNumId n) = Aeson.toJSON n
dbEntityIdToAeson (DbStrId s) = Aeson.toJSON s

dbEntityIdLabel :: DbEntityId -> String
dbEntityIdLabel (DbNumId n) = "#" ++ show n
dbEntityIdLabel (DbStrId s) = "'" ++ s ++ "'"

extractDbEntityId :: DbCatSpec -> Aeson.Value -> Either EditorError DbEntityId
extractDbEntityId spec (Aeson.Object o) = case KM.lookup "id" o of
  Nothing -> Left (ErrInvalidInput ("Entity in " ++ dcsName spec ++ " is missing required 'id' field."))
  Just v  -> parseDbEntityIdValue spec v
extractDbEntityId spec _ = Left (ErrInvalidInput ("Entity in " ++ dcsName spec ++ " must be a JSON object."))

parseDbEntityIdValue :: DbCatSpec -> Aeson.Value -> Either EditorError DbEntityId
parseDbEntityIdValue spec v
  | dcsNumericId spec = case asInt v of
      Just n -> Right (DbNumId n)
      Nothing -> case v of
        Aeson.String t -> case readMaybe (T.unpack t) of
          Just n  -> Right (DbNumId n)
          Nothing -> Left (ErrInvalidInput ("Expected integer 'id' for " ++ dcsName spec))
        _ -> Left (ErrInvalidInput ("Expected integer 'id' for " ++ dcsName spec))
  | otherwise = case v of
      Aeson.String t | not (T.null (T.strip t)) -> Right (DbStrId (T.unpack t))
      _ -> Left (ErrInvalidInput ("Expected non-empty string 'id' for " ++ dcsName spec))

entityDisplayLabel :: Aeson.Value -> String
entityDisplayLabel (Aeson.Object o) = case KM.lookup "name" o of
  Just (Aeson.String t) -> T.unpack t
  Just (Aeson.Object no) ->
    fromMaybe "" (lookupStrField "jp" no `orM` lookupStrField "en" no)
  _ -> ""
  where
    orM (Just x) _ | not (null x) = Just x
    orM _ y = y
entityDisplayLabel _ = ""

getDbCategory :: FilePath -> String -> IO (Either EditorError Aeson.Value)
getDbCategory rawDir rawCat = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case resolveDbCategory rawCat of
      Left err -> return (Left err)
      Right spec -> do
        let full = scDir ++ "/" ++ dcsFile spec
        ex <- doesFileExist full
        if not ex
          then return $ Left (ErrNotFound ("Database file not found: " ++ dcsFile spec))
          else do
            eBs <- tryIOError (BS.readFile full)
            case eBs of
              Left e -> return $ Left (ErrIO (show e))
              Right bs -> case (Aeson.eitherDecodeStrict bs :: Either String Aeson.Value) of
                Left err -> return $ Left (ErrInvalidInput ("Invalid JSON in " ++ dcsFile spec ++ ": " ++ err))
                Right (Aeson.Array arr) ->
                  return $ Right $ Aeson.object
                    [ "category" .= dcsName spec
                    , "file"     .= dcsFile spec
                    , "revision" .= computeRevision bs
                    , "count"    .= length (toList arr)
                    , "entries"  .= toList arr
                    ]
                Right _ -> return $ Left (ErrInvalidInput ("Expected JSON array in " ++ dcsFile spec))

upsertDbEntity
  :: FilePath
  -> String         -- ^ category: enemies | items | spells | jobs | races
  -> Aeson.Value    -- ^ entity JSON object (must include "id")
  -> Maybe String   -- ^ expectedRevision
  -> String         -- ^ actor ("human" | "ai")
  -> Maybe String   -- ^ optional summary
  -> IO (Either EditorError Aeson.Value)
upsertDbEntity rawDir rawCat entityVal mExpectedRev actor mSummary = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case resolveDbCategory rawCat of
      Left err -> return (Left err)
      Right spec -> case extractDbEntityId spec entityVal of
        Left err -> return (Left err)
        Right eid -> withScenarioLock scDir $ do
          let rel  = dcsFile spec
              full = scDir ++ "/" ++ rel
          ex <- doesFileExist full
          if not ex
            then return $ Left (ErrNotFound ("Database file not found: " ++ rel))
            else do
              eBs <- tryIOError (BS.readFile full)
              case eBs of
                Left e -> return $ Left (ErrIO (show e))
                Right prevBs -> do
                  let prevRev = computeRevision prevBs
                  case mExpectedRev of
                    Just expR | expR /= prevRev ->
                      return $ Left (ErrConflict rel expR prevRev)
                    _ -> case (Aeson.eitherDecodeStrict prevBs :: Either String [Aeson.Value]) of
                      Left err -> return $ Left (ErrInvalidInput ("Invalid JSON array in " ++ rel ++ ": " ++ err))
                      Right existing -> do
                        let matches v = extractDbEntityId spec v == Right eid
                            existed   = any matches existing
                            updated0  =
                              if existed
                                then map (\v -> if matches v then entityVal else v) existing
                                else existing ++ [entityVal]
                            updated =
                              if dcsNumericId spec
                                then sortOn (\v -> either (const (DbNumId maxBound)) id (extractDbEntityId spec v)) updated0
                                else updated0
                            outBs  = LBS.toStrict (encodePrettyJson (Aeson.toJSON updated))
                            newRev = computeRevision outBs
                            disp   = entityDisplayLabel entityVal
                            autoSummary =
                              (if existed then "Update " else "Create ")
                              ++ dcsName spec ++ " " ++ dbEntityIdLabel eid
                              ++ (if null disp then "" else " (" ++ disp ++ ")")
                            finalSummary = fromMaybe autoSummary mSummary
                        wRes <- atomicWriteBytes full outBs
                        case wRes of
                          Left err -> return (Left err)
                          Right () -> do
                            hid <- saveHistoryEntry scDir actor finalSummary rel (Just prevBs) (Just prevRev) newRev
                            files <- listScenarioJsonFiles scDir
                            let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                            valJ <- validateScenarioJson scDir
                            return $ Right $ Aeson.object
                              [ "ok"               .= True
                              , "category"         .= dcsName spec
                              , "file"             .= rel
                              , "id"               .= dbEntityIdToAeson eid
                              , "created"          .= not existed
                              , "prevRevision"     .= prevRev
                              , "revision"         .= newRev
                              , "scenarioRevision" .= scRev
                              , "historyId"        .= hid
                              , "validation"       .= valJ
                              ]

deleteDbEntity
  :: FilePath
  -> String         -- ^ category
  -> Aeson.Value    -- ^ id value (Int or String)
  -> Maybe String   -- ^ expectedRevision
  -> String         -- ^ actor
  -> Maybe String   -- ^ optional summary
  -> IO (Either EditorError Aeson.Value)
deleteDbEntity rawDir rawCat idVal mExpectedRev actor mSummary = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case resolveDbCategory rawCat of
      Left err -> return (Left err)
      Right spec -> case parseDbEntityIdValue spec idVal of
        Left err -> return (Left err)
        Right eid -> withScenarioLock scDir $ do
          let rel  = dcsFile spec
              full = scDir ++ "/" ++ rel
          ex <- doesFileExist full
          if not ex
            then return $ Left (ErrNotFound ("Database file not found: " ++ rel))
            else do
              eBs <- tryIOError (BS.readFile full)
              case eBs of
                Left e -> return $ Left (ErrIO (show e))
                Right prevBs -> do
                  let prevRev = computeRevision prevBs
                  case mExpectedRev of
                    Just expR | expR /= prevRev ->
                      return $ Left (ErrConflict rel expR prevRev)
                    _ -> case (Aeson.eitherDecodeStrict prevBs :: Either String [Aeson.Value]) of
                      Left err -> return $ Left (ErrInvalidInput ("Invalid JSON array in " ++ rel ++ ": " ++ err))
                      Right existing -> do
                        let matches v = extractDbEntityId spec v == Right eid
                        if not (any matches existing)
                          then return $ Left (ErrNotFound ("Entity " ++ dbEntityIdLabel eid ++ " not found in " ++ rel))
                          else do
                            let updated = filter (not . matches) existing
                                outBs   = LBS.toStrict (encodePrettyJson (Aeson.toJSON updated))
                                newRev  = computeRevision outBs
                                autoSummary = "Delete " ++ dcsName spec ++ " " ++ dbEntityIdLabel eid
                                finalSummary = fromMaybe autoSummary mSummary
                            wRes <- atomicWriteBytes full outBs
                            case wRes of
                              Left err -> return (Left err)
                              Right () -> do
                                hid <- saveHistoryEntry scDir actor finalSummary rel (Just prevBs) (Just prevRev) newRev
                                files <- listScenarioJsonFiles scDir
                                let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                                valJ <- validateScenarioJson scDir
                                return $ Right $ Aeson.object
                                  [ "ok"               .= True
                                  , "category"         .= dcsName spec
                                  , "file"             .= rel
                                  , "deletedId"        .= dbEntityIdToAeson eid
                                  , "prevRevision"     .= prevRev
                                  , "revision"         .= newRev
                                  , "scenarioRevision" .= scRev
                                  , "historyId"        .= hid
                                  , "validation"       .= valJ
                                  ]

-- ==========================================================================
-- Phase 2: Real Haskell Formula Evaluator / Preview
-- ==========================================================================

defaultFormulaVars :: Map.Map String Int
defaultFormulaVars = Map.fromList
  [ ("lv", 5), ("str", 12), ("iq", 12), ("pie", 12), ("vit", 12), ("agi", 12), ("luk", 12)
  , ("mlv", 1), ("hp", 30), ("maxhp", 30), ("ac", 6), ("age", 20)
  , ("pos", 0), ("exp", 1000), ("gold", 500), ("marks", 10), ("rips", 0)
  , ("o.lv", 3), ("o.str", 10), ("o.iq", 10), ("o.pie", 10), ("o.vit", 10), ("o.agi", 10), ("o.luk", 10)
  , ("o.hp", 20), ("o.maxhp", 20), ("o.ac", 8), ("o.pos", 0)
  , ("num", 1), ("value", 10), ("itemLv", 1)
  , ("partySize", 6), ("enemyCount", 3), ("floor", 1)
  , ("partyLvSum", 30), ("enemyLvSum", 15), ("demoralized", 0)
  ]

evalFormulaPreview :: String -> Map.Map String Int -> Aeson.Value
evalFormulaPreview expr userVars = evalFormulaPreviewWithSeed expr userVars Nothing

evalFormulaPreviewWithSeed :: String -> Map.Map String Int -> Maybe Int -> Aeson.Value
evalFormulaPreviewWithSeed expr userVars mSeed =
  case parseStrict expr of
    Left err -> Aeson.object
      [ "valid" .= False
      , "expr"  .= expr
      , "error" .= show err
      , "vars"  .= ([] :: [String])
      ]
    Right f ->
      let vars    = formulaVars f
          hasDice = formulaHasDice f
          env     = Map.union userVars defaultFormulaVars
          defVal v = if "evf." `isPrefixOf` v then 0 else 1
          envAll  = foldr (\v m -> Map.insertWith (\_ old -> old) v (defVal v) m) env vars
          usedMap = Map.fromList [(v, Map.findWithDefault (defVal v) v envAll) | v <- vars]
          runSamples :: Int -> StdGen -> Either String [Int]
          runSamples 0 _ = Right []
          runSamples n g = case evalFormula envAll f g of
            (Left e, _)   -> Left e
            (Right v, g') -> (v :) <$> runSamples (n - 1) g'
          avgCount   = if hasDice then 1000 else 1
          rollCount  = if hasDice then 10 else 1
          sampleSeed = fromMaybe 1337 mSeed
      in case (formulaBounds envAll f, runSamples avgCount (mkStdGen 1337), runSamples rollCount (mkStdGen sampleSeed)) of
           (Left evalErr, _, _) -> Aeson.object
             [ "valid"    .= False
             , "expr"     .= expr
             , "error"    .= evalErr
             , "vars"     .= vars
             , "usedVars" .= usedMap
             ]
           (_, Left evalErr, _) -> Aeson.object
             [ "valid"    .= False
             , "expr"     .= expr
             , "error"    .= evalErr
             , "vars"     .= vars
             , "usedVars" .= usedMap
             ]
           (_, _, Left evalErr) -> Aeson.object
             [ "valid"    .= False
             , "expr"     .= expr
             , "error"    .= evalErr
             , "vars"     .= vars
             , "usedVars" .= usedMap
             ]
           (Right (thMin, thMax), Right avgXs, Right rollXs) ->
             let avg        = (fromIntegral (sum avgXs) :: Double) / fromIntegral (length avgXs)
                 avgRounded = fromIntegral (round (avg * 100) :: Int) / (100.0 :: Double)
             in Aeson.object
               [ "valid"    .= True
               , "expr"     .= expr
               , "vars"     .= vars
               , "usedVars" .= usedMap
               , "hasDice"  .= hasDice
               , "min"      .= thMin
               , "max"      .= thMax
               , "avg"      .= avgRounded
               , "samples"  .= rollXs
               ]

-- ==========================================================================
-- Phase 2: Asset Catalog (Pictures / Textures / Audio / Backgrounds) & Upload
-- ==========================================================================

assetImgExts :: [String]
assetImgExts = [".png", ".webp", ".jpg", ".jpeg", ".svg"]

assetAudioExts :: [String]
assetAudioExts = [".ogg", ".mp3", ".wav"]

dropFileExt :: FilePath -> (String, String)
dropFileExt fp =
  let rev = reverse fp
  in case break (== '.') rev of
       (extRev, '.':stemRev) | not (null stemRev) -> (reverse stemRev, '.' : reverse extRev)
       _ -> (fp, "")

pictureCategoryOf :: Maybe Int -> String
pictureCategoryOf Nothing = "named"
pictureCategoryOf (Just n)
  | n >= 2000 = "undetermined"
  | n >= 1000 = "enemy"
  | otherwise = "general"

data PicCatalogAcc = PicCatalogAcc
  { pcaScenarioImg :: !(Maybe String)
  , pcaRtpImg      :: !(Maybe String)
  , pcaHasAA       :: !Bool
  , pcaHasRtpAA    :: !Bool
  }

listScenarioAssets :: FilePath -> IO (Either EditorError Aeson.Value)
listScenarioAssets rawDir = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> do
      -- 1. Pictures (scenario pictures/ + RTP res/pictures/)
      scPicFiles  <- safeListDir (scDir ++ "/pictures")
      rtpPicFiles <- safeListDir "res/pictures"
      let emptyAcc = PicCatalogAcc Nothing Nothing False False
          addRtp m fn =
            let (stem, ext) = dropFileExt fn
                lowExt = map toLower ext
            in if lowExt `elem` assetImgExts
                 then Map.alter (\cur -> Just (fromMaybe emptyAcc cur) { pcaRtpImg = Just ("/res/pictures/" ++ fn) }) stem m
                 else if lowExt == ".txt"
                   then Map.alter (\cur -> Just (fromMaybe emptyAcc cur) { pcaHasRtpAA = True }) stem m
                   else m
          addSc m fn =
            let (stem, ext) = dropFileExt fn
                lowExt = map toLower ext
            in if lowExt `elem` assetImgExts
                 then Map.alter (\cur -> Just (fromMaybe emptyAcc cur) { pcaScenarioImg = Just ("/" ++ scDir ++ "/pictures/" ++ fn) }) stem m
                 else if lowExt == ".txt"
                   then Map.alter (\cur -> Just (fromMaybe emptyAcc cur) { pcaHasAA = True }) stem m
                   else m
          picMap0 = foldl addRtp Map.empty (sort rtpPicFiles)
          picMap  = foldl addSc  picMap0   (sort scPicFiles)
          picEntries = sortOn fst
            [ let mNum = readMaybe stem :: Maybe Int
                  sortKey = case mNum of
                    Just n  -> (0 :: Int, n, stem)
                    Nothing -> (1 :: Int, 0, stem)
                  effUrl = case pcaScenarioImg acc of
                    Just u  -> Just u
                    Nothing -> pcaRtpImg acc
              in (sortKey, Aeson.object
                   [ "slot"          .= stem
                   , "numericId"     .= mNum
                   , "category"      .= pictureCategoryOf mNum
                   , "scenarioImage" .= pcaScenarioImg acc
                   , "rtpImage"      .= pcaRtpImg acc
                   , "hasScenarioAA" .= pcaHasAA acc
                   , "hasRtpAA"      .= pcaHasRtpAA acc
                   , "effectiveUrl"  .= effUrl
                   ])
            | (stem, acc) <- Map.toList picMap
            ]

      -- 2. Dungeon Textures (scenario textures/<theme>/ + RTP res/textures/<theme>/)
      scThemes  <- collectThemeTextures (scDir ++ "/textures") ("/" ++ scDir ++ "/textures")
      rtpThemes <- collectThemeTextures "res/textures" "/res/textures"
      let allThemeNames = sort (nub (Map.keys scThemes ++ Map.keys rtpThemes))
          texturesObj = Aeson.object
            [ Key.fromString th .= Aeson.object
                [ "scenario" .= Map.findWithDefault Map.empty th scThemes
                , "rtp"      .= Map.findWithDefault Map.empty th rtpThemes
                ]
            | th <- allThemeNames
            ]

      -- 3. Audio (scenario audio/ + res/bgm/ + res/se/)
      scAudio  <- map (\f -> Aeson.object ["file" .= ("audio/" ++ f), "name" .= f, "scope" .= ("scenario" :: String), "kind" .= ("custom" :: String), "url" .= ("/" ++ scDir ++ "/audio/" ++ f)])
                  . filter (hasExtIn assetAudioExts) . sort <$> safeListDir (scDir ++ "/audio")
      rtpBgm   <- map (\f -> Aeson.object ["file" .= ("res/bgm/" ++ f), "name" .= f, "scope" .= ("rtp" :: String), "kind" .= ("bgm" :: String), "url" .= ("/res/bgm/" ++ f)])
                  . filter (hasExtIn assetAudioExts) . sort <$> safeListDir "res/bgm"
      rtpSe    <- map (\f -> Aeson.object ["file" .= ("res/se/" ++ f), "name" .= f, "scope" .= ("rtp" :: String), "kind" .= ("se" :: String), "url" .= ("/res/se/" ++ f)])
                  . filter (hasExtIn assetAudioExts) . sort <$> safeListDir "res/se"

      -- 4. Town/facility backgrounds (res/pictures/101..108.*)
      let isBgFile fn = case reads (fst (dropFileExt fn)) :: [(Int, String)] of
            [(n, "")] -> n >= 101 && n <= 108 && hasExtIn assetImgExts fn
            _         -> False
      rtpBgs   <- map (\f -> Aeson.object ["file" .= ("res/pictures/" ++ f), "name" .= f, "url" .= ("/res/pictures/" ++ f)])
                  . filter isBgFile . sort <$> safeListDir "res/pictures"

      return $ Right $ Aeson.object
        [ "scenarioPath" .= scDir
        , "pictures"     .= map snd picEntries
        , "textures"     .= texturesObj
        , "audio"        .= (scAudio ++ rtpBgm ++ rtpSe)
        , "backgrounds"  .= rtpBgs
        ]
  where
    hasExtIn exts fn = map toLower (snd (dropFileExt fn)) `elem` exts
    safeListDir d = do
      ex <- doesDirectoryExist d
      if not ex then return [] else filter (not . isPrefixOf ".") <$> listDirectory d
    collectThemeTextures baseDir urlPrefix = do
      themes <- safeListDir baseDir
      pairs <- forM themes $ \th -> do
        let thDir = baseDir ++ "/" ++ th
        isD <- doesDirectoryExist thDir
        if not isD
          then return Nothing
          else do
            fs <- filter (hasExtIn assetImgExts) . sort <$> safeListDir thDir
            let slotMap = Map.fromList [(fst (dropFileExt f), urlPrefix ++ "/" ++ th ++ "/" ++ f) | f <- fs]
            return (Just (th, slotMap))
      return (Map.fromList (catMaybes pairs))

isSafeBaseFileName :: String -> Bool
isSafeBaseFileName s =
  not (null s)
  && length s <= 128
  && not ("." `isPrefixOf` s)
  && not ("/" `isInfixOf` s)
  && not ("\\" `isInfixOf` s)
  && not (".." `isInfixOf` s)
  && all (\c -> isAscii c && (isAlphaNum c || c `elem` ("_-. " :: String))) s

uploadScenarioAsset
  :: FilePath
  -> String        -- ^ kind: "picture" | "rtp_picture" | "texture" | "audio"
  -> String        -- ^ fileName (e.g. "1332.png", "wall.png", "boss.ogg")
  -> String        -- ^ dataBase64 (raw base64 or data:...;base64,...)
  -> Maybe String  -- ^ optional theme subdir for kind == "texture"
  -> IO (Either EditorError Aeson.Value)
uploadScenarioAsset rawDir kind rawFileName rawB64 mTheme = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir ->
      if not (isSafeBaseFileName rawFileName)
        then return $ Left (ErrInvalidInput ("Invalid asset fileName: " ++ rawFileName))
        else do
          let ext = map toLower (snd (dropFileExt rawFileName))
              eTarget = case map toLower kind of
                "picture" ->
                  if ext `elem` (assetImgExts ++ [".txt"])
                    then Right (scDir ++ "/pictures", "pictures/" ++ rawFileName, "/" ++ scDir ++ "/pictures/" ++ rawFileName)
                    else Left (ErrInvalidInput ("Unsupported picture extension: " ++ ext))
                "rtp_picture" ->
                  if ext `elem` (assetImgExts ++ [".txt"])
                    then Right ("res/pictures", "res/pictures/" ++ rawFileName, "/res/pictures/" ++ rawFileName)
                    else Left (ErrInvalidInput ("Unsupported picture extension: " ++ ext))
                "texture" ->
                  let th = fromMaybe "default" mTheme
                  in if not (isValidSlug th)
                       then Left (ErrInvalidInput ("Invalid texture theme name: " ++ th))
                       else if ext `elem` assetImgExts
                         then Right (scDir ++ "/textures/" ++ th, "textures/" ++ th ++ "/" ++ rawFileName, "/" ++ scDir ++ "/textures/" ++ th ++ "/" ++ rawFileName)
                         else Left (ErrInvalidInput ("Unsupported texture extension: " ++ ext))
                "audio" ->
                  if ext `elem` assetAudioExts
                    then Right (scDir ++ "/audio", "audio/" ++ rawFileName, "/" ++ scDir ++ "/audio/" ++ rawFileName)
                    else Left (ErrInvalidInput ("Unsupported audio extension: " ++ ext))
                other -> Left (ErrInvalidInput ("Unsupported asset kind: " ++ other))
          case eTarget of
            Left err -> return (Left err)
            Right (targetDir, relPath, pubUrl) ->
              let cleanB64 = case dropWhile (/= ',') rawB64 of
                    ',':rest | "data:" `isPrefixOf` rawB64 -> filter (\c -> c /= '\n' && c /= '\r' && c /= ' ') rest
                    _ -> filter (\c -> c /= '\n' && c /= '\r' && c /= ' ') rawB64
              in case decodeBase64 cleanB64 of
                Left bErr -> return $ Left (ErrInvalidInput ("Invalid base64 asset data: " ++ bErr))
                Right bytes ->
                  if BS.length bytes > 8 * 1024 * 1024
                    then return $ Left (ErrInvalidInput "Asset file exceeds 8MB limit.")
                    else do
                      createDirectoryIfMissing True targetDir
                      let full = targetDir ++ "/" ++ rawFileName
                      wRes <- atomicWriteBytes full bytes
                      case wRes of
                        Left err -> return (Left err)
                        Right () -> return $ Right $ Aeson.object
                          [ "ok"        .= True
                          , "kind"      .= map toLower kind
                          , "relPath"   .= relPath
                          , "url"       .= pubUrl
                          , "sizeBytes" .= BS.length bytes
                          ]

deleteScenarioAsset
  :: FilePath
  -> String        -- ^ kind: "picture" | "rtp_picture" | "texture" | "rtp_texture" | "audio" | "rtp_bgm" | "rtp_se"
  -> String        -- ^ slotOrFile (e.g. "3001", "wall", "boss.ogg")
  -> Maybe String  -- ^ optional theme subdir for texture kinds
  -> Maybe String  -- ^ optional target for picture kinds: "image" | "aa" | "both" (default "both")
  -> IO (Either EditorError Aeson.Value)
deleteScenarioAsset rawDir kind rawSlot mTheme mTarget = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir ->
      if not (isSafeBaseFileName rawSlot)
        then return $ Left (ErrInvalidInput ("Invalid asset slot/fileName: " ++ rawSlot))
        else do
          let lowKind = map toLower kind
              tgtMode = map toLower (fromMaybe "both" mTarget)
              ePlan = case lowKind of
                "picture" ->
                  Right (scDir ++ "/pictures", True, pictureExtsFor tgtMode)
                "rtp_picture" ->
                  Right ("res/pictures", True, pictureExtsFor tgtMode)
                "texture" ->
                  let th = fromMaybe "default" mTheme
                  in if isValidSlug th
                       then Right (scDir ++ "/textures/" ++ th, True, assetImgExts)
                       else Left (ErrInvalidInput ("Invalid texture theme name: " ++ th))
                "rtp_texture" ->
                  let th = fromMaybe "default" mTheme
                  in if isValidSlug th
                       then Right ("res/textures/" ++ th, True, assetImgExts)
                       else Left (ErrInvalidInput ("Invalid texture theme name: " ++ th))
                "audio" ->
                  if map toLower (snd (dropFileExt rawSlot)) `elem` assetAudioExts
                    then Right (scDir ++ "/audio", False, [])
                    else Left (ErrInvalidInput ("Unsupported audio fileName: " ++ rawSlot))
                "rtp_bgm" ->
                  if map toLower (snd (dropFileExt rawSlot)) `elem` assetAudioExts
                    then Right ("res/bgm", False, [])
                    else Left (ErrInvalidInput ("Unsupported audio fileName: " ++ rawSlot))
                "rtp_se" ->
                  if map toLower (snd (dropFileExt rawSlot)) `elem` assetAudioExts
                    then Right ("res/se", False, [])
                    else Left (ErrInvalidInput ("Unsupported audio fileName: " ++ rawSlot))
                other -> Left (ErrInvalidInput ("Unsupported asset kind: " ++ other))
          case ePlan of
            Left err -> return (Left err)
            Right (dir, byStem, allowedExts) -> do
              exDir <- doesDirectoryExist dir
              if not exDir
                then return $ Left (ErrNotFound ("Asset directory not found: " ++ dir))
                else do
                  targets <- if byStem
                    then do
                      fs <- filter (not . isPrefixOf ".") <$> listDirectory dir
                      let rawStem = fst (dropFileExt rawSlot)
                          matches fn =
                            let (st, ext) = dropFileExt fn
                            in (fn == rawSlot || st == rawSlot || st == rawStem)
                               && map toLower ext `elem` allowedExts
                      return (sort (filter matches fs))
                    else do
                      exFile <- doesFileExist (dir ++ "/" ++ rawSlot)
                      return [rawSlot | exFile]
                  if null targets
                    then return $ Left (ErrNotFound ("Asset not found: " ++ dir ++ "/" ++ rawSlot))
                    else do
                      deleted <- fmap catMaybes $ forM targets $ \fn -> do
                        res <- tryIOError (removeFile (dir ++ "/" ++ fn))
                        return $ case res of
                          Right () -> Just (dir ++ "/" ++ fn)
                          Left _   -> Nothing
                      return $ Right $ Aeson.object
                        [ "ok"           .= True
                        , "kind"         .= lowKind
                        , "deleted"      .= deleted
                        , "deletedCount" .= length deleted
                        ]
  where
    pictureExtsFor "image" = assetImgExts
    pictureExtsFor "aa"    = [".txt"]
    pictureExtsFor _       = assetImgExts ++ [".txt"]

-- ==========================================================================
-- Phase 3: Events CRUD (events.json) & Live AiTalk Test Sandbox
-- ==========================================================================

emptyEventsObj :: KM.KeyMap Aeson.Value
emptyEventsObj = KM.fromList
  [ ("events",       Aeson.toJSON ([] :: [Aeson.Value]))
  , ("eventMap",     Aeson.toJSON ([] :: [Aeson.Value]))
  , ("eventMapDir",  Aeson.toJSON ([] :: [Aeson.Value]))
  , ("eventInspect", Aeson.toJSON ([] :: [Aeson.Value]))
  ]

readEventsObject :: FilePath -> IO (Either EditorError (Maybe BS.ByteString, String, KM.KeyMap Aeson.Value))
readEventsObject scDir = do
  let full = scDir ++ "/events.json"
  ex <- doesFileExist full
  if not ex
    then return $ Right (Nothing, "", emptyEventsObj)
    else do
      eBs <- tryIOError (BS.readFile full)
      case eBs of
        Left e -> return $ Left (ErrIO (show e))
        Right bs -> case (Aeson.eitherDecodeStrict bs :: Either String Aeson.Value) of
          Left err -> return $ Left (ErrInvalidInput ("Invalid JSON in events.json: " ++ err))
          Right (Aeson.Object o) -> return $ Right (Just bs, computeRevision bs, o)
          Right _ -> return $ Left (ErrInvalidInput "events.json root must be a JSON object.")

getEventsData :: FilePath -> IO (Either EditorError Aeson.Value)
getEventsData rawDir = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> do
      eEv <- readEventsObject scDir
      return $ case eEv of
        Left err -> Left err
        Right (_, rev, o) -> Right $ Aeson.object
          [ "file"                .= ("events.json" :: String)
          , "revision"            .= rev
          , "events"              .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "events" o)
          , "eventMap"            .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "eventMap" o)
          , "eventMapDir"         .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "eventMapDir" o)
          , "eventInspect"        .= fromMaybe (Aeson.toJSON ([] :: [Aeson.Value])) (KM.lookup "eventInspect" o)
          , "castleReturnEventId" .= fromMaybe Aeson.Null (KM.lookup "castleReturnEventId" o)
          ]

eventEntryId :: Aeson.Value -> Maybe Int
eventEntryId (Aeson.Object o) = lookupIntField "id" o
eventEntryId _                = Nothing

upsertEventDef
  :: FilePath
  -> Int            -- ^ event ID
  -> Aeson.Value    -- ^ event body JSON object
  -> Maybe String   -- ^ expectedRevision
  -> String         -- ^ actor
  -> Maybe String   -- ^ optional summary
  -> IO (Either EditorError Aeson.Value)
upsertEventDef rawDir evId bodyVal mExpectedRev actor mSummary = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case bodyVal of
      Aeson.Object _ -> withScenarioLock scDir $ do
        eEv <- readEventsObject scDir
        case eEv of
          Left err -> return (Left err)
          Right (mPrevBs, prevRev, o) ->
            case mExpectedRev of
              Just expR | expR /= prevRev ->
                return $ Left (ErrConflict "events.json" expR prevRev)
              _ -> do
                let curEvents = case KM.lookup "events" o of
                      Just (Aeson.Array arr) -> toList arr
                      _                      -> []
                    newEntry  = Aeson.object ["id" .= evId, "body" .= bodyVal]
                    existed   = any (\v -> eventEntryId v == Just evId) curEvents
                    updated0  = if existed
                      then map (\v -> if eventEntryId v == Just evId then newEntry else v) curEvents
                      else curEvents ++ [newEntry]
                    updated   = sortOn (fromMaybe maxBound . eventEntryId) updated0
                    nextObj   = KM.insert "events" (Aeson.toJSON updated) o
                    outBs     = LBS.toStrict (encodePrettyJson (Aeson.Object nextObj))
                    newRev    = computeRevision outBs
                    full      = scDir ++ "/events.json"
                    bodyKind  = case bodyVal of
                      Aeson.Object bo -> fromMaybe "" (lookupStrField "kind" bo)
                      _               -> ""
                    autoSum   = (if existed then "Update event #" else "Create event #")
                                ++ show evId ++ (if null bodyKind then "" else " (" ++ bodyKind ++ ")")
                    finalSum  = fromMaybe autoSum mSummary
                wRes <- atomicWriteBytes full outBs
                case wRes of
                  Left err -> return (Left err)
                  Right () -> do
                    hid <- saveHistoryEntry scDir actor finalSum "events.json" mPrevBs (if null prevRev then Nothing else Just prevRev) newRev
                    files <- listScenarioJsonFiles scDir
                    let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                    valJ <- validateScenarioJson scDir
                    return $ Right $ Aeson.object
                      [ "ok"               .= True
                      , "file"             .= ("events.json" :: String)
                      , "id"               .= evId
                      , "created"          .= not existed
                      , "prevRevision"     .= prevRev
                      , "revision"         .= newRev
                      , "scenarioRevision" .= scRev
                      , "historyId"        .= hid
                      , "validation"       .= valJ
                      ]
      _ -> return $ Left (ErrInvalidInput "Event 'body' must be a JSON object.")

deleteEventDef
  :: FilePath
  -> Int            -- ^ event ID
  -> Bool           -- ^ cleanHooks: also remove eventMap/eventMapDir/eventInspect entries pointing to this eventId
  -> Maybe String   -- ^ expectedRevision
  -> String         -- ^ actor
  -> Maybe String   -- ^ optional summary
  -> IO (Either EditorError Aeson.Value)
deleteEventDef rawDir evId cleanHooks mExpectedRev actor mSummary = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> withScenarioLock scDir $ do
      eEv <- readEventsObject scDir
      case eEv of
        Left err -> return (Left err)
        Right (mPrevBs, prevRev, o) ->
          case mExpectedRev of
            Just expR | expR /= prevRev ->
              return $ Left (ErrConflict "events.json" expR prevRev)
            _ -> do
              let curEvents = case KM.lookup "events" o of
                    Just (Aeson.Array arr) -> toList arr
                    _                      -> []
              if not (any (\v -> eventEntryId v == Just evId) curEvents)
                then return $ Left (ErrNotFound ("Event #" ++ show evId ++ " not found in events.json"))
                else do
                  let keptEvents = filter (\v -> eventEntryId v /= Just evId) curEvents
                      filterHooks field obj = case KM.lookup field obj of
                        Just (Aeson.Array arr) ->
                          let xs   = toList arr
                              kept = filter (\h -> case h of
                                Aeson.Object ho -> lookupIntField "eventId" ho /= Just evId
                                _               -> True) xs
                          in (length xs - length kept, KM.insert field (Aeson.toJSON kept) obj)
                        _ -> (0, obj)
                      o1 = KM.insert "events" (Aeson.toJSON keptEvents) o
                      (rmHooks, nextObj) = if cleanHooks
                        then
                          let (c1, o2) = filterHooks "eventMap" o1
                              (c2, o3) = filterHooks "eventMapDir" o2
                              (c3, o4) = filterHooks "eventInspect" o3
                              o5 = case KM.lookup "castleReturnEventId" o4 >>= asInt of
                                Just cid | cid == evId -> KM.delete "castleReturnEventId" o4
                                _ -> o4
                          in (c1 + c2 + c3, o5)
                        else (0, o1)
                      outBs    = LBS.toStrict (encodePrettyJson (Aeson.Object nextObj))
                      newRev   = computeRevision outBs
                      full     = scDir ++ "/events.json"
                      finalSum = fromMaybe ("Delete event #" ++ show evId) mSummary
                  wRes <- atomicWriteBytes full outBs
                  case wRes of
                    Left err -> return (Left err)
                    Right () -> do
                      hid <- saveHistoryEntry scDir actor finalSum "events.json" mPrevBs (Just prevRev) newRev
                      files <- listScenarioJsonFiles scDir
                      let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                      valJ <- validateScenarioJson scDir
                      return $ Right $ Aeson.object
                        [ "ok"               .= True
                        , "file"             .= ("events.json" :: String)
                        , "deletedId"        .= evId
                        , "removedHooks"     .= rmHooks
                        , "prevRevision"     .= prevRev
                        , "revision"         .= newRev
                        , "scenarioRevision" .= scRev
                        , "historyId"        .= hid
                        , "validation"       .= valJ
                        ]

setEventHooks
  :: FilePath
  -> Aeson.Value    -- ^ object containing optional eventMap, eventMapDir, eventInspect, castleReturnEventId
  -> Maybe String   -- ^ expectedRevision
  -> String         -- ^ actor
  -> Maybe String   -- ^ optional summary
  -> IO (Either EditorError Aeson.Value)
setEventHooks rawDir patchVal mExpectedRev actor mSummary = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case patchVal of
      Aeson.Object pObj -> withScenarioLock scDir $ do
        eEv <- readEventsObject scDir
        case eEv of
          Left err -> return (Left err)
          Right (mPrevBs, prevRev, o) ->
            case mExpectedRev of
              Just expR | expR /= prevRev ->
                return $ Left (ErrConflict "events.json" expR prevRev)
              _ -> do
                let upd k dst = case KM.lookup k pObj of
                      Just Aeson.Null -> KM.delete k dst
                      Just v          -> KM.insert k v dst
                      Nothing         -> dst
                    nextObj  = upd "eventMap" . upd "eventMapDir" . upd "eventInspect" . upd "castleReturnEventId" $ o
                    outBs    = LBS.toStrict (encodePrettyJson (Aeson.Object nextObj))
                    newRev   = computeRevision outBs
                    full     = scDir ++ "/events.json"
                    finalSum = fromMaybe "Update event hooks (eventMap / inspect)" mSummary
                wRes <- atomicWriteBytes full outBs
                case wRes of
                  Left err -> return (Left err)
                  Right () -> do
                    hid <- saveHistoryEntry scDir actor finalSum "events.json" mPrevBs (if null prevRev then Nothing else Just prevRev) newRev
                    files <- listScenarioJsonFiles scDir
                    let scRev = computeScenarioRevision [(r, rv) | (r, _, rv) <- files]
                    valJ <- validateScenarioJson scDir
                    return $ Right $ Aeson.object
                      [ "ok"               .= True
                      , "file"             .= ("events.json" :: String)
                      , "prevRevision"     .= prevRev
                      , "revision"         .= newRev
                      , "scenarioRevision" .= scRev
                      , "historyId"        .= hid
                      , "validation"       .= valJ
                      ]
      _ -> return $ Left (ErrInvalidInput "Hooks patch must be a JSON object.")

-- | Live test sandbox for an AiTalk NPC profile using Engine.AiClient directly.
testAiNpcProfile :: Aeson.Value -> String -> String -> IO (Either EditorError Aeson.Value)
testAiNpcProfile profileVal playerText lang = case profileVal of
  Aeson.Object po -> do
    cfg <- loadAiConfig
    key <- resolveApiKey cfg
    if not (isAiEnabled cfg key)
      then return $ Right $ Aeson.object
        [ "aiEnabled" .= False
        , "provider"  .= acProvider cfg
        , "model"     .= acModel cfg
        , "message"   .= ("AI プロバイダが未設定です。ai_config.json または環境変数（GEMINI_API_KEY 等）を設定してください。" :: String)
        ]
      else do
        let pickLang k = case KM.lookup k po of
              Just (Aeson.String t) -> T.unpack t
              Just (Aeson.Object lo) ->
                if map toUpper lang == "ENG"
                  then fromMaybe (fromMaybe "" (lookupStrField "jp" lo)) (lookupStrField "en" lo)
                  else fromMaybe (fromMaybe "" (lookupStrField "en" lo)) (lookupStrField "jp" lo)
              _ -> ""
            acts = case KM.lookup "actions" po of
              Just (Aeson.Array arr) -> mapMaybe parseAct (toList arr)
              _                      -> []
            parseAct (Aeson.Object ao) = do
              aid <- lookupStrField "id" ao
              let desc = case KM.lookup "description" ao of
                    Just (Aeson.String t) -> T.unpack t
                    Just (Aeson.Object lo) ->
                      if map toUpper lang == "ENG"
                        then fromMaybe (fromMaybe "" (lookupStrField "jp" lo)) (lookupStrField "en" lo)
                        else fromMaybe (fromMaybe "" (lookupStrField "en" lo)) (lookupStrField "jp" lo)
                    _ -> ""
              return (aid, desc)
            parseAct _ = Nothing
            req = AiNpcRequest
              { airNpcId         = fromMaybe "test_npc" (lookupStrField "id" po)
              , airNpcName       = let n = pickLang "name" in if null n then "NPC" else n
              , airPersona       = pickLang "persona"
              , airBackground    = pickLang "background"
              , airForbidden     = pickLang "forbidden"
              , airWorldFacts    = []
              , airMemorySummary = ""
              , airRecentTurns   = []
              , airActions       = acts
              , airLanguage      = if map toUpper lang == "ENG" then "ENG" else "JPN"
              , airPlayerText    = playerText
              , airPic           = Nothing
              }
        resp <- askAiNpc req
        return $ Right $ Aeson.object
          [ "aiEnabled"       .= True
          , "provider"        .= acProvider cfg
          , "model"           .= acModel cfg
          , "reply"           .= aipReply resp
          , "action"          .= aipAction resp
          , "memoryNote"      .= aipMemoryNote resp
          , "endConversation" .= aipEndConversation resp
          , "fallback"        .= aipFallback resp
          ]
  _ -> return $ Left (ErrInvalidInput "profile must be a JSON object.")

-- | Render an authentic 75x40 CUI ASCII dungeon preview using UI.CuiRender.DungeonView.
renderMazeCuiPreview
  :: FilePath
  -> FilePath
  -> Int               -- ^ camera x
  -> Int               -- ^ camera y
  -> String            -- ^ direction ("N" | "E" | "S" | "W")
  -> Bool              -- ^ onLight (Milwa)
  -> Bool              -- ^ superLight (Lomilwa)
  -> Map.Map Int Int   -- ^ simulated activeFlags
  -> String            -- ^ language ("JPN" | "ENG")
  -> IO (Either EditorError Aeson.Value)
renderMazeCuiPreview rawDir rawMazeFile camX camY dirStr onLight superLight activeFlags langStr = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> case normalizeMazeRelPath rawMazeFile of
      Left err -> return (Left err)
      Right rel -> do
        let full = scDir ++ "/" ++ rel
        ex <- doesFileExist full
        if not ex
          then return $ Left (ErrNotFound ("Maze file not found: " ++ rel))
          else do
            eBs <- tryIOError (BS.readFile full)
            case eBs of
              Left e -> return $ Left (ErrIO (show e))
              Right bs -> case (Aeson.eitherDecodeStrict bs :: Either String Aeson.Value) of
                Left err -> return $ Left (ErrInvalidInput ("Invalid maze JSON: " ++ err))
                Right (Aeson.Object o) -> do
                  let inf      = fromMaybe False (lookupBoolField "infinite" o)
                      floorZ   = fromMaybe 0 (lookupIntField "z" o)
                      (ox, oy) = fromMaybe (0, 0) (lookupPairInt "origin" o)
                      (w, h)   = fromMaybe (0, 0) (lookupPairInt "size" o)
                      rawLines = fromMaybe [] (lookupStrList "lines" o)
                      camDir   = fromMaybe N (parseDirStr dirStr)
                  if inf || w <= 0 || h <= 0
                    then return $ Right $ Aeson.object
                      [ "ascii" .= ("(無限プロシージャル階層は CUI プレビュー未対応)" :: String) ]
                    else do
                      let baseMz = fromText rawLines (ox, oy) (w, h)
                          fps = case KM.lookup "flagPatches" o of
                            Just (Aeson.Array arr) -> toList arr
                            _                      -> []
                          applyFlagPatches mz = foldl applyOne mz fps
                          applyOne mz (Aeson.Object fp) =
                            case (lookupIntField "flagIndex" fp, lookupIntField "x" fp, lookupIntField "y" fp) of
                              (Just fIdx, Just fx, Just fy) ->
                                let minV = fromMaybe 1 (lookupIntField "minValue" fp)
                                    curV = Map.findWithDefault 0 fIdx activeFlags
                                in if curV < minV
                                     then mz
                                     else \c ->
                                       let g0 = mz c
                                       in if c /= (fx, fy)
                                            then g0
                                            else
                                              let g1 = case KM.lookup "setFaces" fp of
                                                    Just (Aeson.Object fo) ->
                                                      foldl (\g (k, v) -> case (parseDirStr (Key.toString k), v) of
                                                        (Just d, Aeson.String t) -> case parseFaceStr (T.unpack t) of
                                                          Just f  -> setGridFace d f g
                                                          Nothing -> g
                                                        _ -> g) g0 (KM.toList fo)
                                                    _ -> g0
                                                  g2 = case lookupStrList "setNotices" fp of
                                                    Just nsStr -> setGridNotices (mapMaybe parseNoticeStr nsStr) g1
                                                    Nothing    -> g1
                                              in g2
                              _ -> mz
                          applyOne mz _ = mz
                          effMz = applyFlagPatches baseMz
                          lang  = if map toUpper langStr == "ENG" then ENG else JPN
                          pos    = Position camDir camX camY floorZ
                          dummyInit = InitWorld
                            { initGuideOn         = False
                            , initStatusOn        = False
                            , initWorldOption     = defaultWorldOption { language = lang }
                            , initParty           = []
                            , initPlace           = InMaze pos
                            , initRoomBattled     = []
                            , initPartyLight      = if onLight then 10 else 0
                            , initPartyLight'     = if superLight then 10 else 0
                            , initPartyParamDelta = []
                            , initInTavernMember  = []
                            , initInMazeMember    = []
                            , initShopItems       = Map.empty
                            , initAllCharacters   = Map.empty
                            }
                          dummyW = initWorld dummyInit 0 False
                          crap   = dungeonView pos dummyW onLight superLight True effMz
                          txt    = craphicToText (75, 40) crap
                      return $ Right $ Aeson.object
                        [ "ascii"      .= txt
                        , "onLight"    .= onLight
                        , "superLight" .= superLight
                        ]
                Right _ -> return $ Left (ErrInvalidInput "Maze file root must be a JSON object.")

-- | Render authentic CUI ASCII art (75x40) for a given PictureID.
--   Prefers scenario-local @pictures/<id>.txt@ and falls back to engine built-in AA.
getPictureAaPreview :: FilePath -> Int -> IO (Either EditorError Aeson.Value)
getPictureAaPreview rawDir pid = do
  eDir <- validateScenarioDir rawDir
  case eDir of
    Left err -> return (Left err)
    Right scDir -> do
      let customPath = scDir ++ "/pictures/" ++ show pid ++ ".txt"
      ex <- doesFileExist customPath
      if ex
        then do
          eBs <- tryIOError (BS.readFile customPath)
          case eBs of
            Left e -> return (Left (ErrIO (show e)))
            Right bs ->
              let txt = case TE.decodeUtf8' bs of
                    Right t -> craphicToText (75, 40) (BuiltinPictures.parsePictureAaText t)
                    Left _  -> ""
              in return $ Right $ Aeson.object
                   [ "id"     .= pid
                   , "source" .= ("scenario" :: String)
                   , "ascii"  .= txt
                   ]
        else do
          mCrap <- BuiltinPictures.loadBuiltinPictureById BuiltinPictures.defaultBuiltinPictureDir pid
          let txt   = maybe "" (craphicToText (75, 40)) mCrap
              blank = all (\c -> c == ' ' || c == '\n' || c == '\r') txt
          return $ Right $ Aeson.object
            [ "id"     .= pid
            , "source" .= ((if blank then "none" else "builtin") :: String)
            , "ascii"  .= (if blank then "" else txt)
            ]

-- ==========================================================================
-- Small JSON Field Extractors
-- ==========================================================================

asInt :: Aeson.Value -> Maybe Int
asInt = AesonT.parseMaybe Aeson.parseJSON

lookupIntField :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe Int
lookupIntField k o = KM.lookup k o >>= asInt

lookupBoolField :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe Bool
lookupBoolField k o = case KM.lookup k o of
  Just (Aeson.Bool b) -> Just b
  _                   -> Nothing

lookupStrField :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe String
lookupStrField k o = case KM.lookup k o of
  Just (Aeson.String t) -> Just (T.unpack t)
  _                     -> Nothing

lookupPairInt :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe (Int, Int)
lookupPairInt k o = case KM.lookup k o of
  Just (Aeson.Array arr) -> case mapM asInt (toList arr) of
    Just [a, b] -> Just (a, b)
    _           -> Nothing
  _ -> Nothing

lookupStrList :: Key.Key -> KM.KeyMap Aeson.Value -> Maybe [String]
lookupStrList k o = case KM.lookup k o of
  Just (Aeson.Array arr) -> mapM asStr (toList arr)
  _                      -> Nothing
  where
    asStr (Aeson.String t) = Just (T.unpack t)
    asStr _                = Nothing
