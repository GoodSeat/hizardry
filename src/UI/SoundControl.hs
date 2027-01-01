module UI.SoundControl (
      initSound
    , quitSound
    , playSound
    , playSoundWithResolver
    , AudioPathResolver
    , makeAudioResolver
    , resolveTitleAudioFile
    , resolveAudioPath
    , SETypeToFilePath
    , BGMTypeToFilePath
) where
    
import PreludeL
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, toLower)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, isPrefixOf, isSuffixOf)
import qualified Data.Map as Map
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory)

import Engine.GameAuto
import Data.ScenarioPack (PackStore(..), normalizeRelPath)
import Data.World
import Control.Sound (initAudio, quitAudio, playBGM, stopBGM, playMusicOnce, playBGMIfNoMusic, playSoundEffect)

type SETypeToFilePath  = SEType -> Maybe FilePath
type BGMTypeToFilePath = (Place, FilePath)                -- ^ previous step condition.
                      -> Place                            -- ^ place.
                      -> BGMType                          -- ^ trigger for bgm.
                      -> Maybe (Either FilePath FilePath) -- ^ one time BGM, or loop BGM.
                                                          --   Nothing -> resume BGM, Left "" -> stopBGM, Right "" -> resume BGM.

type AudioPathResolver = FilePath -> IO (Maybe FilePath)

initSound = initAudio
quitSound = quitAudio

audioExts :: [String]
audioExts = [".ogg", ".mp3", ".wav"]

hasAudioExt :: FilePath -> Bool
hasAudioExt p = any (`isSuffixOf` map toLower p) audioExts

-- | Resolve an audio file path on disk, probing common extensions (.ogg/.mp3/.wav)
--   and RTP subdirectories (res/bgm/, res/se/) when a logical ID without extension is supplied.
resolveAudioPath :: FilePath -> IO (Maybe FilePath)
resolveAudioPath "" = return Nothing
resolveAudioPath p = do
  let norm = normalizeRelPath p
  ex <- doesFileExist norm
  if ex then return (Just norm)
  else if hasAudioExt norm
    then return Nothing
    else findExisting $
           [norm ++ ext | ext <- audioExts]
           ++ (if '/' `elem` norm
                 then []
                 else [ dir ++ norm ++ ext
                      | dir <- ["res/bgm/", "res/se/", "res/"]
                      , ext <- audioExts
                      ])
  where
    findExisting []     = return Nothing
    findExisting (c:cs) = do
      ok <- doesFileExist c
      if ok then return (Just c) else findExisting cs

-- | Build a CUI audio file resolver backed by an optional Scenario PackStore
--   (supporting both plain scenario directories and encrypted .hizpack archives)
--   with automatic extension probing and Engine RTP fallback.
makeAudioResolver :: Maybe PackStore -> IO AudioPathResolver
makeAudioResolver mStore = do
  cacheRef <- newIORef (Map.empty :: Map.Map FilePath FilePath)
  return (resolveWithStore mStore cacheRef)

resolveWithStore :: Maybe PackStore -> IORef (Map.Map FilePath FilePath) -> AudioPathResolver
resolveWithStore _ _ "" = return Nothing
resolveWithStore mStore cacheRef rawPath = do
  let norm = normalizeRelPath rawPath
  fromPack <- case mStore of
    Nothing    -> return Nothing
    Just store -> lookupInStore store cacheRef norm
  case fromPack of
    Just resolved -> return (Just resolved)
    Nothing       -> resolveAudioPath norm

lookupInStore :: PackStore -> IORef (Map.Map FilePath FilePath) -> FilePath -> IO (Maybe FilePath)
lookupInStore store cacheRef norm = do
  listed <- packListFiles store ""
  let lowerMap = Map.fromList [(map toLower f, f) | f <- listed]
      cands
        | hasAudioExt norm = [norm]
        | otherwise =
            [norm ++ ext | ext <- audioExts]
            ++ (if "audio/" `isPrefixOf` norm then [] else ["audio/" ++ norm ++ ext | ext <- audioExts])
            ++ (if "res/"   `isPrefixOf` norm then [] else [dir ++ norm ++ ext | dir <- ["res/bgm/", "res/se/", "res/"], ext <- audioExts])
      mHit = find (`Map.member` lowerMap) (map (map toLower) cands) >>= (`Map.lookup` lowerMap)
  case mHit of
    Nothing -> return Nothing
    Just realRel
      | not (packIsEncrypted store) -> do
          let full = normalizeRelPath (packRootName store) ++ "/" ++ realRel
          ex <- doesFileExist full
          return $ if ex then Just full else Nothing
      | otherwise -> do
          cache <- readIORef cacheRef
          case Map.lookup realRel cache of
            Just cached -> do
              ex <- doesFileExist cached
              if ex then return (Just cached) else extractToCache store cacheRef realRel
            Nothing -> extractToCache store cacheRef realRel

extractToCache :: PackStore -> IORef (Map.Map FilePath FilePath) -> FilePath -> IO (Maybe FilePath)
extractToCache store cacheRef realRel = do
  eBytes <- packReadFile store realRel
  case eBytes of
    Left  _  -> return Nothing
    Right bs -> do
      tmpRoot <- getTemporaryDirectory
      let safeRoot = sanitizeTag (packRootName store)
          dstPath  = tmpRoot ++ "/hizardry-audio-cache/" ++ safeRoot ++ "/" ++ realRel
          dstDir   = parentDirOf dstPath
      createDirectoryIfMissing True dstDir
      BS.writeFile dstPath bs
      cache <- readIORef cacheRef
      writeIORef cacheRef (Map.insert realRel dstPath cache)
      return (Just dstPath)
  where
    sanitizeTag s =
      let cleaned = [if isAlphaNum c || c == '_' || c == '-' then c else '_' | c <- s]
      in if null cleaned then "pack" else reverse (take 40 (reverse cleaned))
    parentDirOf p =
      let rev = dropWhile (\c -> c /= '/' && c /= '\\') (reverse p)
      in case rev of
           (_:rest) -> reverse rest
           []       -> "."

-- | Resolve the Title Screen BGM file for CUI:
--   1. Explicit scenario manifest override (bgmDefaults["title"] / bgmEvents["title"])
--   2. Convention file in scenario PackStore: audio/title.(ogg|mp3|wav)
--   3. Engine RTP default (res/bgm/openingTitle.mp3)
resolveTitleAudioFile :: Maybe PackStore
                      -> Maybe FilePath       -- ^ explicit scenario title override
                      -> FilePath             -- ^ RTP default path
                      -> AudioPathResolver
                      -> IO (Maybe FilePath)
resolveTitleAudioFile mStore mExplicit rtpDefault resolver = do
  m1 <- case mExplicit of
          Just fp -> resolver fp
          Nothing -> return Nothing
  case m1 of
    Just p  -> return (Just p)
    Nothing -> do
      m2 <- case mStore of
              Just _  -> resolver "audio/title"
              Nothing -> return Nothing
      case m2 of
        Just p  -> return (Just p)
        Nothing -> resolver rtpDefault

playSound :: IORef (Place, FilePath)
          -> SETypeToFilePath
          -> BGMTypeToFilePath
          -> Event -> World -> IO ()
playSound = playSoundWithResolver resolveAudioPath

playSoundWithResolver :: AudioPathResolver
                      -> IORef (Place, FilePath)
                      -> SETypeToFilePath
                      -> BGMTypeToFilePath
                      -> Event -> World -> IO ()
playSoundWithResolver resolver cp st bt (General d)        w = when (validSE w) (playSE resolver d st) >> playBGM' resolver cp (typeBGM d) w bt
playSoundWithResolver resolver cp st bt (ShowStatus _ _ d) w = when (validSE w) (playSE resolver d st) >> playBGM' resolver cp (typeBGM d) w bt
playSoundWithResolver resolver cp st bt _                  w = playBGM' resolver cp Ambient w bt

playSE :: AudioPathResolver -> Display -> SETypeToFilePath -> IO ()
playSE resolver d st = case st (typeSE d) of
  Nothing   -> return ()
  Just path -> do
    mPath <- resolver path
    maybe (return ()) playSoundEffect mPath

playBGM' :: AudioPathResolver -> IORef (Place, FilePath) -> BGMType -> World -> BGMTypeToFilePath -> IO ()
playBGM' resolver cp typeB w bt
  | not (validBGM w) = stopBGM
  | otherwise        = do
    let np = place w
    (op, opath) <- readIORef cp
    let blockingAmbient = blockTag `isPrefixOf` opath
    let bgm = bt (op, if blockingAmbient then drop (length blockTag) opath else opath) np typeB
    case bgm of
      Nothing -> writeIORef cp (np, "")
      Just (Left "") -> stopBGM >> writeIORef cp (np, "")
      Just (Left path) -> do
        mPath <- resolver path
        case mPath of
          Just p  -> playMusicOnce p >> writeIORef cp (np, "")
          Nothing -> return ()
      Just (Right "") -> return ()
      Just (Right path) -> do
        mPath <- resolver path
        case mPath of
          Nothing -> return ()
          Just p  -> case typeB of
            EventBGM _ ->
              when (opath /= blockTag ++ p) $
                (if opath == "" then playBGMIfNoMusic else playBGM) p
                >> writeIORef cp (np, blockTag ++ p) -- force eternal loop for event bgm until bgm stop.
            _ ->
              when (not blockingAmbient && opath /= p) $
                (if opath == "" then playBGMIfNoMusic else playBGM) p
                >> writeIORef cp (np, p)

blockTag :: String
blockTag = "/BLOCK/"

validSE :: World -> Bool
validSE = switchSE . worldOption

validBGM :: World -> Bool
validBGM = switchBGM . worldOption

