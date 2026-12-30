module UI.SoundControl (
      initSound
    , quitSound
    , playSound
    , resolveAudioPath
    , SETypeToFilePath
    , BGMTypeToFilePath
) where
    
import PreludeL
import Control.Monad (when)
import Data.Char (toLower)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.List (isPrefixOf, isSuffixOf)
import System.Directory (doesFileExist)

import Engine.GameAuto
import Data.World
import Control.Sound (initAudio, quitAudio, playBGM, stopBGM, playMusicOnce, playBGMIfNoMusic, playSoundEffect)

type SETypeToFilePath  = SEType -> Maybe FilePath
type BGMTypeToFilePath = (Place, FilePath)                -- ^ previous step condition.
                      -> Place                            -- ^ place.
                      -> BGMType                          -- ^ trigger for bgm.
                      -> Maybe (Either FilePath FilePath) -- ^ one time BGM, or loop BGM.
                                                          --   Nothing -> resume BGM, Left "" -> stopBGM, Right "" -> resume BGM.

initSound = initAudio
quitSound = quitAudio

audioExts :: [String]
audioExts = [".ogg", ".mp3", ".wav"]

-- | Resolve an audio file path on disk, probing common extensions (.ogg/.mp3/.wav)
--   when a logical ID without extension (e.g. "res/getItem") is supplied.
resolveAudioPath :: FilePath -> IO (Maybe FilePath)
resolveAudioPath "" = return Nothing
resolveAudioPath p = do
  ex <- doesFileExist p
  if ex then return (Just p)
  else if any (`isSuffixOf` map toLower p) audioExts
    then return Nothing
    else findExisting [p ++ ext | ext <- audioExts]
  where
    findExisting []     = return Nothing
    findExisting (c:cs) = do
      ok <- doesFileExist c
      if ok then return (Just c) else findExisting cs

playSound :: IORef (Place, FilePath)
          -> SETypeToFilePath
          -> BGMTypeToFilePath
          -> Event -> World -> IO ()
playSound cp st bt (General d)        w = when (validSE w) (playSE d st) >> playBGM' cp (typeBGM d) w bt
playSound cp st bt (ShowStatus _ _ d) w = when (validSE w) (playSE d st) >> playBGM' cp (typeBGM d) w bt
playSound cp st bt _                  w = playBGM' cp Ambient w bt

playSE :: Display -> SETypeToFilePath -> IO ()
playSE d st = case st (typeSE d) of
  Nothing   -> return ()
  Just path -> do
    mPath <- resolveAudioPath path
    maybe (return ()) playSoundEffect mPath

playBGM' :: IORef (Place, FilePath) -> BGMType -> World -> BGMTypeToFilePath -> IO ()
playBGM' cp typeB w bt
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
        mPath <- resolveAudioPath path
        case mPath of
          Just p  -> playMusicOnce p >> writeIORef cp (np, "")
          Nothing -> return ()
      Just (Right "") -> return ()
      Just (Right path) -> do
        mPath <- resolveAudioPath path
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

