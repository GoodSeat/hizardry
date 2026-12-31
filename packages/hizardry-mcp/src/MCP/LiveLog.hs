{-# LANGUAGE OverloadedStrings #-}
module MCP.LiveLog
  ( LiveLog (..)
  , disabledLiveLog
  , initLiveLog
  , initLiveLogWithLimit
  , emitLiveReset
  , emitLiveFrame
  , defaultMaxSessions
  ) where

import PreludeL
import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonT
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf, sort)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesFileExist
  , listDirectory
  , removeFile
  )
import System.IO (IOMode (AppendMode, WriteMode), hPutStrLn, hSetEncoding, utf8, withFile)

import MCP.Json (JValue (..), encodeJson, jIntVal, (.=))

defaultMaxSessions :: Int
defaultMaxSessions = 50

data LiveLog = LiveLog
  { liveFramesPath   :: !(Maybe FilePath)
  , liveLatestPath   :: !(Maybe FilePath)
  , liveSessionsDir  :: !(Maybe FilePath)
  , liveMaxSessions  :: !Int
  , liveSeqRef       :: !(IORef Int)
  }

disabledLiveLog :: IO LiveLog
disabledLiveLog = LiveLog Nothing Nothing Nothing defaultMaxSessions <$> newIORef 0

initLiveLog :: Maybe FilePath -> IO LiveLog
initLiveLog = initLiveLogWithLimit defaultMaxSessions

initLiveLogWithLimit :: Int -> Maybe FilePath -> IO LiveLog
initLiveLogWithLimit _      Nothing    = disabledLiveLog
initLiveLogWithLimit maxSes (Just dir) = do
  ref <- newIORef 0
  let sep = if not (null dir) && last dir `elem` ['/', '\\'] then "" else "/"
      sesDir = dir ++ sep ++ "sessions"
  res1 <- try (createDirectoryIfMissing True dir)    :: IO (Either IOException ())
  res2 <- try (createDirectoryIfMissing True sesDir) :: IO (Either IOException ())
  case (res1, res2) of
    (Right (), Right ()) ->
      return LiveLog
        { liveFramesPath  = Just (dir ++ sep ++ "frames.jsonl")
        , liveLatestPath  = Just (dir ++ sep ++ "latest.json")
        , liveSessionsDir = Just sesDir
        , liveMaxSessions = max 1 maxSes
        , liveSeqRef      = ref
        }
    _ -> return (LiveLog Nothing Nothing Nothing (max 1 maxSes) ref)

-- | Archive the previous frames.jsonl (if it contains >= 1 frame), rotate unpinned
--   sessions above liveMaxSessions, then write a fresh reset marker.
emitLiveReset :: LiveLog -> String -> IO ()
emitLiveReset (LiveLog Nothing _ _ _ ref) _ = writeIORef ref 0
emitLiveReset ll@(LiveLog (Just fpath) lpath mSesDir maxSes ref) reason = do
  -- Archive previous session before truncating frames.jsonl
  case mSesDir of
    Just sesDir -> archivePreviousSession fpath sesDir maxSes
    Nothing     -> return ()
  writeIORef ref 0
  now <- getCurrentTime
  let ts = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
      rec = encodeJson $ JObj
        [ "type"      .= JStr "reset"
        , "reason"    .= JStr reason
        , "timestamp" .= JStr ts
        , "seq"       .= jIntVal (0 :: Int)
        ]
  _ <- try (writeUtf8 WriteMode fpath rec) :: IO (Either IOException ())
  case lpath of
    Just lp -> do
      _ <- try (writeUtf8 WriteMode lp rec) :: IO (Either IOException ())
      return ()
    Nothing -> return ()
  let _ = ll
  return ()

-- | Append a frame record to frames.jsonl and overwrite latest.json.
--   Errors are intentionally swallowed so viewer I/O never disrupts MCP stdio.
emitLiveFrame :: LiveLog -> JValue -> IO ()
emitLiveFrame (LiveLog Nothing _ _ _ _) _ = return ()
emitLiveFrame (LiveLog (Just fpath) lpath _ _ ref) frame = do
  modifyIORef' ref (+ 1)
  seqNo <- readIORef ref
  let payload = case frame of
        JObj kvs -> JObj (("type" .= JStr "frame") : ("seq" .= jIntVal seqNo) : kvs)
        other    -> JObj ["type" .= JStr "frame", "seq" .= jIntVal seqNo, "data" .= other]
      line = encodeJson payload
  _ <- try (writeUtf8 AppendMode fpath line) :: IO (Either IOException ())
  case lpath of
    Just lp -> do
      _ <- try (writeUtf8 WriteMode lp line) :: IO (Either IOException ())
      return ()
    Nothing -> return ()

-- ==========================================================================
-- Session Archiving & Protected-Aware Rotation
-- ==========================================================================

archivePreviousSession :: FilePath -> FilePath -> Int -> IO ()
archivePreviousSession framesPath sesDir maxUnpinned = do
  ex <- doesFileExist framesPath
  when ex $ do
    bsRes <- try (BS.readFile framesPath) :: IO (Either IOException BS.ByteString)
    case bsRes of
      Left _ -> return ()
      Right bs -> do
        let txt = case TE.decodeUtf8' bs of
                    Right t -> T.unpack t
                    Left  _ -> ""
            hasFrames = "\"type\":\"frame\"" `isInfixOf` txt
        when hasFrames $ do
          now <- getCurrentTime
          let stamp = formatTime defaultTimeLocale "%Y%m%d_%H%M%S" now
              tag   = extractSessionTag txt
              base  = stamp ++ "_" ++ tag
          target <- pickUniqueFile sesDir base ".jsonl" 0
          _ <- try (copyFile framesPath target) :: IO (Either IOException ())
          pruneUnpinnedSessions sesDir maxUnpinned

extractSessionTag :: String -> String
extractSessionTag content =
  case lines content of
    (firstLine : _) ->
      let raw = fromMaybeReason firstLine
          cleaned = take 32 [ if isAlphaNum c || c == '_' || c == '-' then c else '_' | c <- raw ]
      in if null cleaned then "session" else cleaned
    [] -> "session"
  where
    fromMaybeReason l = case extractJsonStr "reason" l of
      Just r | not (null r) -> r
      _                     -> "session"

extractJsonStr :: String -> String -> Maybe String
extractJsonStr key line =
  let pat = "\"" ++ key ++ "\":\""
  in case findAfter pat line of
       Nothing   -> Nothing
       Just rest -> Just (takeWhile (/= '"') rest)
  where
    findAfter _   [] = Nothing
    findAfter pat s@(_:xs)
      | take (length pat) s == pat = Just (drop (length pat) s)
      | otherwise                  = findAfter pat xs

pickUniqueFile :: FilePath -> String -> String -> Int -> IO FilePath
pickUniqueFile dir base ext n = do
  let suffix = if n == 0 then "" else "_" ++ show n
      cand   = dir ++ "/" ++ base ++ suffix ++ ext
  ex <- doesFileExist cand
  if ex then pickUniqueFile dir base ext (n + 1) else return cand

-- | Read sessions/meta.json ("pinned": [...]) and prune only UNPINNED sessions
--   beyond maxUnpinned, so protected sessions are never auto-deleted.
pruneUnpinnedSessions :: FilePath -> Int -> IO ()
pruneUnpinnedSessions sesDir maxUnpinned = do
  pinned <- loadPinnedSet (sesDir ++ "/meta.json")
  eFiles <- try (listDirectory sesDir) :: IO (Either IOException [FilePath])
  case eFiles of
    Left _ -> return ()
    Right files -> do
      let jsonls   = reverse (sort [ f | f <- files, ".jsonl" `isSuffixOf` f ])
          unpinned = filter (`Set.notMember` pinned) jsonls
          toDelete = drop maxUnpinned unpinned
      forM_ toDelete $ \f -> do
        _ <- try (removeFile (sesDir ++ "/" ++ f)) :: IO (Either IOException ())
        return ()

loadPinnedSet :: FilePath -> IO (Set.Set String)
loadPinnedSet metaPath = do
  ex <- doesFileExist metaPath
  if not ex
    then return Set.empty
    else do
      bsRes <- try (BS.readFile metaPath) :: IO (Either IOException BS.ByteString)
      return $ case bsRes of
        Left _   -> Set.empty
        Right bs -> case Aeson.eitherDecodeStrict bs of
          Right val ->
            case AesonT.parseMaybe (Aeson.withObject "Meta" (\o -> o Aeson..: "pinned")) val of
              Just xs -> Set.fromList xs
              Nothing -> Set.empty
          _ -> Set.empty

writeUtf8 :: IOMode -> FilePath -> String -> IO ()
writeUtf8 mode path content =
  withFile path mode $ \h -> do
    hSetEncoding h utf8
    hPutStrLn h content
