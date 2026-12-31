{-# LANGUAGE OverloadedStrings #-}
module Data.SaveSlot
  ( GameStartMode (..)
  , SaveStatus (..)
  , ScenarioEntry (..)
  , defaultSaveDir
  , rtsdMagic
  , nameOfData
  , pathOfData
  , findData
  , updateBackUpList
  , saveSlotData
  , loadSlotData
  , rtsdPath
  , resetRtsdLog
  , appendRtsdInput
  , loadRtsdInputs
  , inspectSaveStatus
  , replayInputsPure
  , replayInputsPureWithBgm
  , discoverScenarios
  ) where

import PreludeL
import Control.Exception (IOException, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (isSuffixOf, partition, sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getFileSize
  , listDirectory
  , removeFile
  )
import System.IO (IOMode (ReadMode), withBinaryFile)
import Text.Read (readMaybe)

import Data.PlayEvent (Event (..), Input (..))
import Data.SaveData (loadWorldJsonWithKey, saveWorldJsonWithKey)
import Data.ScenarioLoader (defaultScenarioPath)
import Data.ScenarioPack (xorKeystreamAt)
import Data.World (Seed, World)
import Engine.GameAuto (GameMachine, RecoveryState (..), Scenario (..), isInteractiveEvent, saveContextOf, stepGameRecover, trackActiveEventBgm)

-- ==========================================================================
-- Types & Defaults
-- ==========================================================================

data GameStartMode
  = StartNew
  | StartLoad
  | StartResume
  deriving (Show, Eq)

data SaveStatus = SaveStatus
  { ssCanLoad      :: !Bool
  , ssCanResume    :: !Bool
  , ssSlot0        :: !(Maybe (World, Seed))
  , ssResumeInputs :: !(Maybe [Input])
  , ssBackupSlots  :: ![String]
  }

data ScenarioEntry = ScenarioEntry
  { sePath        :: !FilePath
  , seLabel       :: !String
  , seIsEncrypted :: !Bool
  } deriving (Show, Eq)

defaultSaveDir :: FilePath
defaultSaveDir = "savedata"

-- ==========================================================================
-- Unified Save Slot Naming & I/O (Shared by CUI & Web GUI)
-- ==========================================================================

nameOfData :: String -> Scenario -> Int -> String
nameOfData tag s slot = tag ++ "_" ++ scenarioName s ++ "." ++ show slot

pathOfData :: FilePath -> String -> Scenario -> Int -> FilePath
pathOfData dir tag s slot = dir ++ "/" ++ nameOfData tag s slot

findData :: FilePath -> Scenario -> Int -> IO (Maybe (FilePath, String))
findData dir s slot = do
  createDirectoryIfMissing True dir
  ls <- listDirectory dir
  let suffix = nameOfData "" s slot
      ns     = sort $ filter (isSuffixOf suffix) ls
  return $ case ns of
    []    -> Nothing
    (n:_) -> Just (dir ++ "/" ++ n, take (length n - length suffix) n)

updateBackUpList :: FilePath -> Scenario -> IO [String]
updateBackUpList dir s = do
  createDirectoryIfMissing True dir
  forM [1..9] $ \slot -> do
    dat <- findData dir s slot
    return $ case dat of
      Nothing     -> ""
      Just (_, n) -> n

saveSlotData :: FilePath -> Int -> String -> Scenario -> World -> IO (Maybe (World, Seed))
saveSlotData dir slot tag s w = do
  createDirectoryIfMissing True dir
  dat <- findData dir s slot
  case dat of
    Nothing        -> return ()
    Just (path, _) -> do
      _ <- try (removeFile path) :: IO (Either IOException ())
      return ()
  let tag' = if null tag
               then (if slot == 0 then "AutoSave" else "data" ++ show slot)
               else tag
  res <- try (saveWorldJsonWithKey (encKey s) (saveContextOf s) w (pathOfData dir tag' s slot)) :: IO (Either IOException (World, Seed))
  return $ either (const Nothing) Just res

loadSlotData :: FilePath -> Int -> Scenario -> IO (Maybe (World, Seed))
loadSlotData dir slot s = do
  dat <- findData dir s slot
  case dat of
    Nothing        -> return Nothing
    Just (path, _) -> do
      res <- loadWorldJsonWithKey (encKey s) (saveContextOf s) path
      return $ either (const Nothing) Just res

-- ==========================================================================
-- Per-Scenario Real-Time Input Log: savedata/rtsd_<ScenarioName>.iks
-- ==========================================================================

-- | 8-byte magic header identifying an encrypted real-time input log.
rtsdMagic :: BS.ByteString
rtsdMagic = "HIZRTS1\n"

rtsdPath :: FilePath -> Scenario -> FilePath
rtsdPath dir s = dir ++ "/rtsd_" ++ scenarioName s ++ ".iks"

resetRtsdLog :: FilePath -> [Int] -> Scenario -> Seed -> IO ()
resetRtsdLog dir appVer s seed = do
  createDirectoryIfMissing True dir
  let content = show appVer ++ "\n"
             ++ show (scenarioVersion s) ++ "\n"
             ++ show seed ++ "\n"
      plainBs = TE.encodeUtf8 (T.pack content)
      key     = encKey s
      outBs   = if null key
                  then plainBs
                  else rtsdMagic <> xorKeystreamAt key 0 plainBs
  _ <- try (BS.writeFile (rtsdPath dir s) outBs) :: IO (Either IOException ())
  return ()

appendRtsdInput :: FilePath -> Scenario -> Input -> IO ()
appendRtsdInput dir s inp = do
  createDirectoryIfMissing True dir
  let fp      = rtsdPath dir s
      chunkBs = TE.encodeUtf8 (T.pack (show inp ++ "\n"))
      key     = encKey s
  _ <- try (do
        if null key
          then BS.appendFile fp chunkBs
          else do
            ex <- doesFileExist fp
            if not ex
              then BS.writeFile fp (rtsdMagic <> xorKeystreamAt key 0 chunkBs)
              else do
                hdr <- withBinaryFile fp ReadMode (\h -> BS.hGet h (BS.length rtsdMagic))
                if hdr == rtsdMagic
                  then do
                    sz <- getFileSize fp
                    let off = max 0 (fromIntegral sz - BS.length rtsdMagic)
                    BS.appendFile fp (xorKeystreamAt key off chunkBs)
                  else
                    -- Preserve legacy plain-text rtsd log until next resetRtsdLog
                    BS.appendFile fp chunkBs
      ) :: IO (Either IOException ())
  return ()

loadRtsdInputs :: FilePath -> [Int] -> Scenario -> Seed -> IO (Maybe [Input])
loadRtsdInputs dir appVer s expectedSeed = do
  let fp = rtsdPath dir s
  ex <- doesFileExist fp
  if not ex
    then return Nothing
    else do
      eRaw <- try (BS.readFile fp) :: IO (Either IOException BS.ByteString)
      case eRaw of
        Left _ -> return Nothing
        Right raw ->
          let key = encKey s
              mPlainBs
                | rtsdMagic `BS.isPrefixOf` raw =
                    if null key
                      then Nothing
                      else Just (xorKeystreamAt key 0 (BS.drop (BS.length rtsdMagic) raw))
                | otherwise = Just raw -- Backward-compatible plain UTF-8 rtsd log
          in case mPlainBs >>= (either (const Nothing) (Just . T.unpack) . TE.decodeUtf8') of
               Nothing -> return Nothing
               Just c  ->
                 let ls = lines c
                 in if length ls >= 3
                       && (take 3 <$> (readMaybe (ls !! 0) :: Maybe [Int])) == Just (take 3 appVer)
                       && (take 3 <$> (readMaybe (ls !! 1) :: Maybe [Int])) == Just (take 3 (scenarioVersion s))
                       && (readMaybe (ls !! 2) :: Maybe Int) == Just expectedSeed
                    then case mapM readMaybe (filter (not . null) (drop 3 ls)) of
                           Nothing -> return Nothing
                           Just is ->
                             let collapsed = foldl stepAbort [] is
                             in return (Just (reverse collapsed))
                    else return Nothing
  where
    stepAbort acc Abort = case acc of
      []     -> []
      (_:xs) -> xs
    stepAbort acc x = x : acc

inspectSaveStatus :: FilePath -> [Int] -> Scenario -> IO SaveStatus
inspectSaveStatus dir appVer s = do
  slots <- updateBackUpList dir s
  mSlot0 <- loadSlotData dir 0 s
  case mSlot0 of
    Nothing ->
      return SaveStatus
        { ssCanLoad      = False
        , ssCanResume    = False
        , ssSlot0        = Nothing
        , ssResumeInputs = Nothing
        , ssBackupSlots  = slots
        }
    Just (w0, sed0) -> do
      mInputs <- loadRtsdInputs dir appVer s sed0
      return SaveStatus
        { ssCanLoad      = True
        , ssCanResume    = maybe False (const True) mInputs
        , ssSlot0        = Just (w0, sed0)
        , ssResumeInputs = mInputs
        , ssBackupSlots  = slots
        }

-- | Purely replay recorded real-time inputs from an AutoSave state (mirrors Engine.GameAuto.loadGame).
replayInputsPure :: Scenario -> World -> GameMachine -> [Input] -> (Event, World, GameMachine)
replayInputsPure s w g inps =
  let (e, w', g', _) = replayInputsPureWithBgm s w g inps
  in (e, w', g')

-- | Purely replay recorded real-time inputs while also tracking the active
--   looping EventBGM (so Resume restores NPC/boss event BGM faithfully).
replayInputsPureWithBgm :: Scenario -> World -> GameMachine -> [Input] -> (Event, World, GameMachine, Maybe String)
replayInputsPureWithBgm s = go None Nothing Nothing
  where
    go e0 _    mBgm w g []     = (e0, w, g, mBgm)
    go e0 mRec mBgm w g (i:is) =
      let (e1, w', next', didErr) = stepGameRecover s w g mRec
          eu = case e1 of Resume f -> f e0; _ -> e1
          mRec' = if not didErr && isInteractiveEvent eu
                    then Just (RecoveryState eu w' next')
                    else mRec
          mBgm' = trackActiveEventBgm eu w' mBgm
      in go eu mRec' mBgm' w' (next' i) is

-- ==========================================================================
-- Scenario Discovery (for CUI Title Screen Scenario Picker)
-- ==========================================================================

discoverScenarios :: FilePath -> IO [ScenarioEntry]
discoverScenarios scenariosDir = do
  ex <- doesDirectoryExist scenariosDir
  if not ex
    then return []
    else do
      eNames <- try (listDirectory scenariosDir) :: IO (Either IOException [FilePath])
      case eNames of
        Left _ -> return []
        Right names -> do
          found <- fmap concat $ forM (sort names) $ \nm -> do
            let rel = scenariosDir ++ "/" ++ nm
            isDir <- doesDirectoryExist rel
            if isDir
              then do
                hasMeta <- doesFileExist (rel ++ "/scenario.json")
                let label = if rel == defaultScenarioPath
                              then "Echoes of the Endless (" ++ rel ++ ")"
                              else nm ++ " (" ++ rel ++ ")"
                return [ScenarioEntry rel label False | hasMeta]
              else if ".hizpack" `isSuffixOf` map toLower nm
                then return [ScenarioEntry rel (nm ++ " [暗号化]") True]
                else return []
          let (defEntries, otherEntries) = partition (\e -> sePath e == defaultScenarioPath) found
          return (defEntries ++ otherEntries)
