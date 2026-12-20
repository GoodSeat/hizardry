module MCP.LiveLog
  ( LiveLog (..)
  , disabledLiveLog
  , initLiveLog
  , emitLiveReset
  , emitLiveFrame
  ) where

import PreludeL
import Control.Exception (IOException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import System.Directory (createDirectoryIfMissing)
import System.IO (IOMode (AppendMode, WriteMode), hPutStrLn, hSetEncoding, utf8, withFile)

import MCP.Json (JValue (..), encodeJson, jIntVal, (.=))

data LiveLog = LiveLog
  { liveFramesPath :: !(Maybe FilePath)
  , liveLatestPath :: !(Maybe FilePath)
  , liveSeqRef     :: !(IORef Int)
  }

disabledLiveLog :: IO LiveLog
disabledLiveLog = LiveLog Nothing Nothing <$> newIORef 0

initLiveLog :: Maybe FilePath -> IO LiveLog
initLiveLog Nothing = disabledLiveLog
initLiveLog (Just dir) = do
  ref <- newIORef 0
  res <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
  case res of
    Left _ -> return (LiveLog Nothing Nothing ref)
    Right () ->
      let sep = if not (null dir) && last dir `elem` ['/', '\\'] then "" else "/"
      in return LiveLog
          { liveFramesPath = Just (dir ++ sep ++ "frames.jsonl")
          , liveLatestPath = Just (dir ++ sep ++ "latest.json")
          , liveSeqRef     = ref
          }

-- | Truncate frames.jsonl and write a reset marker so connected viewers start fresh.
emitLiveReset :: LiveLog -> String -> IO ()
emitLiveReset (LiveLog Nothing _ ref) _ = writeIORef ref 0
emitLiveReset (LiveLog (Just fpath) lpath ref) reason = do
  writeIORef ref 0
  let rec = encodeJson $ JObj
        [ "type"   .= JStr "reset"
        , "reason" .= JStr reason
        , "seq"    .= jIntVal (0 :: Int)
        ]
  _ <- try (writeUtf8 WriteMode fpath rec) :: IO (Either IOException ())
  case lpath of
    Just lp -> do
      _ <- try (writeUtf8 WriteMode lp rec) :: IO (Either IOException ())
      return ()
    Nothing -> return ()

-- | Append a frame record to frames.jsonl and overwrite latest.json.
--   Errors are intentionally swallowed so viewer I/O never disrupts MCP stdio.
emitLiveFrame :: LiveLog -> JValue -> IO ()
emitLiveFrame (LiveLog Nothing _ _) _ = return ()
emitLiveFrame (LiveLog (Just fpath) lpath ref) frame = do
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

writeUtf8 :: IOMode -> FilePath -> String -> IO ()
writeUtf8 mode path content =
  withFile path mode $ \h -> do
    hSetEncoding h utf8
    hPutStrLn h content
