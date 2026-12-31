{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module UI.LiveViewer
  ( LiveViewerEnv
  , newLiveViewerEnv
  , handleLiveViewerHttp
  , stopLiveViewerPoller
  ) where

import PreludeL
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM
  ( TChan
  , TVar
  , atomically
  , dupTChan
  , newBroadcastTChanIO
  , newTVarIO
  , readTChan
  , readTVar
  , readTVarIO
  , writeTChan
  , writeTVar
  )
import Control.Exception (SomeException, bracket, catch, try)
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , getModificationTime
  , listDirectory
  , removeFile
  , renameFile
  )
import System.FilePath ((</>))
import System.IO (IOMode(ReadMode), SeekMode(AbsoluteSeek), hClose, hSeek, openBinaryFile)

import MCP.Json

-- ==========================================================================
-- Live Viewer State (Lazy 250ms Poller + STM TChan SSE Fanout)
-- ==========================================================================

data LiveState = LiveState
  { lsFrames       :: ![JValue]
  , lsStatus       :: !String
  , lsReason       :: !String
  , lsReadOffset   :: !Integer
  , lsPartialLine  :: !String
  , lsSessionsSig  :: !String
  }

data LiveViewerEnv = LiveViewerEnv
  { lveLiveDir     :: !FilePath
  , lveFramesFile  :: !FilePath
  , lveSessionsDir :: !FilePath
  , lveMetaFile    :: !FilePath
  , lveState       :: !(TVar LiveState)
  , lveChan        :: !(TChan BS.ByteString)
  , lvePollerTid   :: !(TVar (Maybe ThreadId))
  }

newLiveViewerEnv :: FilePath -> IO LiveViewerEnv
newLiveViewerEnv liveDir = do
  let framesFile  = liveDir </> "frames.jsonl"
      sessionsDir = liveDir </> "sessions"
      metaFile    = sessionsDir </> "meta.json"
  stVar   <- newTVarIO (LiveState [] "待機中" "" 0 "" "")
  chan    <- newBroadcastTChanIO
  tidVar  <- newTVarIO Nothing
  return LiveViewerEnv
    { lveLiveDir     = liveDir
    , lveFramesFile  = framesFile
    , lveSessionsDir = sessionsDir
    , lveMetaFile    = metaFile
    , lveState       = stVar
    , lveChan        = chan
    , lvePollerTid   = tidVar
    }

ensurePollerRunning :: LiveViewerEnv -> IO ()
ensurePollerRunning env = do
  mTid <- readTVarIO (lvePollerTid env)
  case mTid of
    Just _  -> return ()
    Nothing -> do
      createDirectoryIfMissing True (lveSessionsDir env)
      pollOnce env
      tid <- forkIO (pollerLoop env)
      alreadyRunning <- atomically $ do
        cur <- readTVar (lvePollerTid env)
        case cur of
          Just _  -> return True
          Nothing -> writeTVar (lvePollerTid env) (Just tid) >> return False
      when alreadyRunning (killThread tid)

stopLiveViewerPoller :: LiveViewerEnv -> IO ()
stopLiveViewerPoller env = do
  mTid <- atomically $ do
    t <- readTVar (lvePollerTid env)
    writeTVar (lvePollerTid env) Nothing
    return t
  case mTid of
    Just tid -> killThread tid
    Nothing  -> return ()

broadcastSse :: LiveViewerEnv -> String -> JValue -> IO ()
broadcastSse env evName dat = do
  let payload = TE.encodeUtf8 (T.pack ("event: " ++ evName ++ "\ndata: " ++ encodeJson dat ++ "\n\n"))
  atomically $ writeTChan (lveChan env) payload

pollerLoop :: LiveViewerEnv -> IO ()
pollerLoop env = loop
  where
    loop = do
      threadDelay 250000
      pollOnce env `catch` (\(_ :: SomeException) -> return ())
      loop

pollOnce :: LiveViewerEnv -> IO ()
pollOnce env = do
  pollFramesFile env
  checkSessionsChanged env

pollFramesFile :: LiveViewerEnv -> IO ()
pollFramesFile env = do
  ex <- doesFileExist (lveFramesFile env)
  when ex $ do
    eSz <- try (getFileSize (lveFramesFile env)) :: IO (Either SomeException Integer)
    case eSz of
      Left _ -> return ()
      Right sz -> do
        st0 <- readTVarIO (lveState env)
        st1 <- if sz < lsReadOffset st0
                 then do
                   let resetSt = st0 { lsFrames = [], lsReason = "", lsReadOffset = 0, lsPartialLine = "", lsStatus = "待機中" }
                   atomically $ writeTVar (lveState env) resetSt
                   broadcastSse env "reset" (JObj ["status" .= JStr "新セッション開始"])
                   allS <- listAllSessions env
                   broadcastSse env "sessions_updated" allS
                   return resetSt
                 else return st0
        when (sz > lsReadOffset st1) $ do
          let len = sz - lsReadOffset st1
          eChunk <- try (readSlice (lveFramesFile env) (lsReadOffset st1) len) :: IO (Either SomeException BS.ByteString)
          case eChunk of
            Left _ -> return ()
            Right bs | BS.null bs -> return ()
            Right bs -> do
              let combined = lsPartialLine st1 ++ T.unpack (TE.decodeUtf8 bs)
                  (completeLines, remPartial) = splitCompleteLines combined
                  newOff = lsReadOffset st1 + fromIntegral (BS.length bs)
              atomically $ do
                cur <- readTVar (lveState env)
                writeTVar (lveState env) (cur { lsReadOffset = newOff, lsPartialLine = remPartial })
              forM_ completeLines $ \ln -> do
                let trimmed = trimLine ln
                when (not (null trimmed)) $
                  case parseJson trimmed of
                    Right recJ -> handleFrameRecord env recJ
                    Left _     -> return ()

splitCompleteLines :: String -> ([String], String)
splitCompleteLines s = go [] [] s
  where
    go acc cur []        = (reverse acc, reverse cur)
    go acc cur ('\n':xs) = go (reverse cur : acc) [] xs
    go acc cur ('\r':xs) = go acc cur xs
    go acc cur (c:xs)    = go acc (c:cur) xs

trimLine :: String -> String
trimLine = dropWhile isWs . reverse . dropWhile isWs . reverse
  where isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'

readSlice :: FilePath -> Integer -> Integer -> IO BS.ByteString
readSlice fp off len =
  bracket (openBinaryFile fp ReadMode) hClose $ \h -> do
    hSeek h AbsoluteSeek off
    BS.hGet h (fromIntegral len)

handleFrameRecord :: LiveViewerEnv -> JValue -> IO ()
handleFrameRecord env recJ = case jLookupStr "type" recJ of
  Just "reset" -> do
    let rsn = fromMaybe "" (jLookupStr "reason" recJ)
        stTxt = if null rsn then "プレイ中" else "プレイ中 (" ++ rsn ++ ")"
    atomically $ do
      cur <- readTVar (lveState env)
      writeTVar (lveState env) (cur { lsFrames = [], lsReason = rsn, lsStatus = stTxt })
    broadcastSse env "reset" (JObj ["status" .= JStr stTxt, "reason" .= JStr rsn])
    allS <- listAllSessions env
    broadcastSse env "sessions_updated" allS
  Just "frame" -> do
    let exited = fromMaybe False (jLookupBool "exited" recJ)
        pl     = fromMaybe "" (jLookupStr "place" recJ)
        stTxt  = if exited then "終了" else "プレイ中 (" ++ pl ++ ")"
    atomically $ do
      cur <- readTVar (lveState env)
      writeTVar (lveState env) (cur { lsFrames = lsFrames cur ++ [recJ], lsStatus = stTxt })
    broadcastSse env "frame" recJ
    broadcastSse env "status" (JObj ["status" .= JStr stTxt])
  _ -> return ()

checkSessionsChanged :: LiveViewerEnv -> IO ()
checkSessionsChanged env = do
  eFs <- try (listDirectory (lveSessionsDir env)) :: IO (Either SomeException [FilePath])
  case eFs of
    Left _ -> return ()
    Right fs -> do
      let sig = concatMap (++ "|") (sort (filter (".jsonl" `isSuffixOf`) fs))
      prev <- lsSessionsSig <$> readTVarIO (lveState env)
      when (sig /= prev) $ do
        atomically $ do
          cur <- readTVar (lveState env)
          writeTVar (lveState env) (cur { lsSessionsSig = sig })
        allS <- listAllSessions env
        broadcastSse env "sessions_updated" allS

-- ==========================================================================
-- Session Metadata & Archival Helpers
-- ==========================================================================

data SessionsMeta = SessionsMeta
  { smPinned :: ![String]
  , smLabels :: !(Map.Map String String)
  }

readSessionsMeta :: LiveViewerEnv -> IO SessionsMeta
readSessionsMeta env = do
  ex <- doesFileExist (lveMetaFile env)
  if not ex
    then return (SessionsMeta [] Map.empty)
    else do
      eBs <- try (BS.readFile (lveMetaFile env)) :: IO (Either SomeException BS.ByteString)
      case eBs of
        Left _ -> return (SessionsMeta [] Map.empty)
        Right bs -> case parseJson (T.unpack (TE.decodeUtf8 bs)) of
          Left _ -> return (SessionsMeta [] Map.empty)
          Right jv ->
            let pins = case jLookupArr "pinned" jv of
                  Just xs -> [ s | JStr s <- xs ]
                  Nothing -> []
                lbls = case jLookupObj "labels" jv of
                  Just (JObj kvs) -> Map.fromList [ (k, v) | (k, JStr v) <- kvs ]
                  _               -> Map.empty
            in return (SessionsMeta pins lbls)

writeSessionsMeta :: LiveViewerEnv -> SessionsMeta -> IO ()
writeSessionsMeta env meta = do
  createDirectoryIfMissing True (lveSessionsDir env)
  let tmp = lveMetaFile env ++ ".tmp"
      jv = JObj
        [ "pinned" .= JArr (map JStr (nub (smPinned meta)))
        , "labels" .= JObj [ k .= JStr v | (k, v) <- Map.toAscList (smLabels meta) ]
        ]
  BS.writeFile tmp (TE.encodeUtf8 (T.pack (encodeJson jv ++ "\n")))
  renameFile tmp (lveMetaFile env)

isSafeSessionFilename :: String -> Bool
isSafeSessionFilename fn =
  ".jsonl" `isSuffixOf` fn
  && not ("/" `isInfixOf` fn)
  && not ("\\" `isInfixOf` fn)
  && not (".." `isInfixOf` fn)

parseJsonlFile :: FilePath -> IO (String, String, [JValue])
parseJsonlFile fp = do
  eBs <- try (BS.readFile fp) :: IO (Either SomeException BS.ByteString)
  case eBs of
    Left _ -> return ("", "", [])
    Right bs ->
      let ls = lines (filter (/= '\r') (T.unpack (TE.decodeUtf8 bs)))
          go rsn ts acc [] = (rsn, ts, reverse acc)
          go rsn ts acc (l:rest) =
            let t = trimLine l
            in if null t
                 then go rsn ts acc rest
                 else case parseJson t of
                   Right recJ -> case jLookupStr "type" recJ of
                     Just "reset" ->
                       let rsn' = fromMaybe rsn (jLookupStr "reason" recJ)
                           ts'  = fromMaybe ts  (jLookupStr "timestamp" recJ)
                       in go rsn' ts' acc rest
                     Just "frame" -> go rsn ts (recJ : acc) rest
                     _            -> go rsn ts acc rest
                   Left _ -> go rsn ts acc rest
      in return (go "" "" [] ls)

extractScenarioLabel :: String -> String -> String
extractScenarioLabel reason filename =
  case break (== ':') reason of
    (_, ':':rest) | not (null rest) -> rest
    _ ->
      let base = take (length filename - length (".jsonl" :: String)) filename
      in if null base then "session" else base

listAllSessions :: LiveViewerEnv -> IO JValue
listAllSessions env = do
  meta <- readSessionsMeta env
  let pinSet = Set.fromList (smPinned meta)
  st <- readTVarIO (lveState env)
  let liveLastPlace = case reverse (lsFrames st) of
        (f:_) -> fromMaybe "" (jLookupStr "place" f)
        []    -> ""
  eFs <- try (listDirectory (lveSessionsDir env)) :: IO (Either SomeException [FilePath])
  let jsonlFiles = case eFs of
        Right fs -> reverse (sort (filter (".jsonl" `isSuffixOf`) fs))
        Left _   -> []
  archived <- fmap catM $ forM jsonlFiles $ \fn -> do
    let full = lveSessionsDir env </> fn
    eInfo <- try (do
      sz <- getFileSize full
      mt <- getModificationTime full
      (rsn, ts, fs) <- parseJsonlFile full
      return (sz, mt, rsn, ts, fs)) :: IO (Either SomeException (Integer, UTCTime, String, String, [JValue]))
    case eInfo of
      Left _ -> return Nothing
      Right (sz, mt, rsn, ts, fs) -> do
        let createdAt = if null ts then formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" mt else ts
            lastPl = case reverse fs of
              (f:_) -> fromMaybe "" (jLookupStr "place" f)
              []    -> ""
            scLbl = extractScenarioLabel rsn fn
            lbl = fromMaybe "" (Map.lookup fn (smLabels meta))
        return $ Just $ JObj
          [ "id"         .= JStr fn
          , "createdAt"  .= JStr createdAt
          , "reason"     .= JStr (if null rsn then "session" else rsn)
          , "scenario"   .= JStr scLbl
          , "frameCount" .= jIntVal (length fs)
          , "lastPlace"  .= JStr lastPl
          , "sizeBytes"  .= jIntVal (fromIntegral sz)
          , "pinned"     .= JBool (Set.member fn pinSet)
          , "label"      .= JStr lbl
          ]
  return $ JObj
    [ "live" .= JObj
        [ "id"         .= JStr "live"
        , "status"     .= JStr (lsStatus st)
        , "reason"     .= JStr (lsReason st)
        , "frameCount" .= jIntVal (length (lsFrames st))
        , "lastPlace"  .= JStr liveLastPlace
        ]
    , "sessions" .= JArr archived
    ]
  where
    catM []           = []
    catM (Nothing:xs) = catM xs
    catM (Just x :xs) = x : catM xs

-- ==========================================================================
-- HTTP Handler (Mounted cleanly into UI.WebServer)
-- ==========================================================================

handleLiveViewerHttp
  :: LiveViewerEnv
  -> FilePath -- ^ public dir (e.g. web/public or bin/web/public)
  -> Bool     -- ^ standalone live mode (also serve live UI at "/" and "/index.html")
  -> Wai.Request
  -> HTTP.ResponseHeaders
  -> (Wai.Response -> IO Wai.ResponseReceived)
  -> IO (Maybe Wai.ResponseReceived)
handleLiveViewerHttp env publicDir standalone req corsHdrs respond = do
  let method  = Wai.requestMethod req
      rawPath = T.unpack (TE.decodeUtf8 (HTTP.urlDecode False (Wai.rawPathInfo req)))
      replyJson st jv = Just <$> respond (Wai.responseLBS st
        (corsHdrs ++ [("Content-Type", "application/json; charset=utf-8"), ("Cache-Control", "no-store")])
        (LBS.fromStrict (TE.encodeUtf8 (T.pack (encodeJson jv)))))
      replyFile fp mime = do
        ex <- doesFileExist fp
        if not ex
          then Just <$> respond (Wai.responseLBS HTTP.status404 corsHdrs "Not Found")
          else Just <$> respond (Wai.responseFile HTTP.status200
                 (corsHdrs ++ [("Content-Type", mime), ("Cache-Control", "no-store")]) fp Nothing)
      liveHtmlPath = publicDir </> "live" </> "index.html"

  case (method, rawPath) of
    ("GET", p) | standalone && (p == "/" || p == "/index.html") -> do
      ensurePollerRunning env
      replyFile liveHtmlPath "text/html; charset=utf-8"

    ("GET", "/live") ->
      Just <$> respond (Wai.responseLBS HTTP.status302 (corsHdrs ++ [("Location", "/live/")]) LBS.empty)

    ("GET", p) | p == "/live/" || p == "/live/index.html" -> do
      ensurePollerRunning env
      replyFile liveHtmlPath "text/html; charset=utf-8"

    ("GET", "/assets/maze2d.js") ->
      replyFile (publicDir </> "maze2d.js") "application/javascript; charset=utf-8"

    ("GET", "/assets/maze3d.js") ->
      replyFile (publicDir </> "maze3d.js") "application/javascript; charset=utf-8"

    ("GET", "/state") -> do
      ensurePollerRunning env
      st <- readTVarIO (lveState env)
      replyJson HTTP.status200 $ JObj
        [ "status"     .= JStr (lsStatus st)
        , "frames"     .= JArr (lsFrames st)
        , "framesFile" .= JStr (lveFramesFile env)
        , "liveDir"    .= JStr (lveLiveDir env)
        ]

    ("GET", "/frames.jsonl") -> do
      ensurePollerRunning env
      ex <- doesFileExist (lveFramesFile env)
      if not ex
        then Just <$> respond (Wai.responseLBS HTTP.status200
               (corsHdrs ++ [("Content-Type", "application/x-ndjson; charset=utf-8")]) LBS.empty)
        else Just <$> respond (Wai.responseFile HTTP.status200
               (corsHdrs ++ [("Content-Type", "application/x-ndjson; charset=utf-8")]) (lveFramesFile env) Nothing)

    ("GET", "/events") -> do
      ensurePollerRunning env
      chan <- atomically $ dupTChan (lveChan env)
      let hdrs = corsHdrs ++
            [ ("Content-Type", "text/event-stream; charset=utf-8")
            , ("Cache-Control", "no-cache")
            , ("Connection", "keep-alive")
            ]
      Just <$> respond (Wai.responseStream HTTP.status200 hdrs $ \write flush -> do
        write (BSB.byteString ": connected\n\n")
        flush
        let streamLoop = do
              chunk <- atomically (readTChan chan)
              write (BSB.byteString chunk)
              flush
              streamLoop
        streamLoop `catch` (\(_ :: SomeException) -> return ()))

    ("GET", "/api/sessions") -> do
      ensurePollerRunning env
      allS <- listAllSessions env
      replyJson HTTP.status200 allS

    ("DELETE", "/api/sessions") -> do
      ensurePollerRunning env
      meta <- readSessionsMeta env
      let pinSet = Set.fromList (smPinned meta)
      eFs <- try (listDirectory (lveSessionsDir env)) :: IO (Either SomeException [FilePath])
      let targets = case eFs of
            Right fs -> [ f | f <- fs, ".jsonl" `isSuffixOf` f, not (Set.member f pinSet) ]
            Left _   -> []
      deletedList <- forM targets $ \f -> do
        eDel <- try (removeFile (lveSessionsDir env </> f)) :: IO (Either SomeException ())
        return $ case eDel of { Right () -> Just f; Left _ -> Nothing }
      let delNames = [ f | Just f <- deletedList ]
          meta'    = meta { smLabels = foldr Map.delete (smLabels meta) delNames }
      writeSessionsMeta env meta'
      allS <- listAllSessions env
      broadcastSse env "sessions_updated" allS
      replyJson HTTP.status200 $ JObj ["ok" .= JBool True, "deleted" .= jIntVal (length delNames)]

    (_, p) | "/api/sessions/" `isPrefixOf` p -> do
      ensurePollerRunning env
      let rest = drop (length ("/api/sessions/" :: String)) p
      handleSessionSubroute env method rest req corsHdrs respond

    _ -> return Nothing

handleSessionSubroute
  :: LiveViewerEnv
  -> HTTP.Method
  -> String
  -> Wai.Request
  -> HTTP.ResponseHeaders
  -> (Wai.Response -> IO Wai.ResponseReceived)
  -> IO (Maybe Wai.ResponseReceived)
handleSessionSubroute env method rest req corsHdrs respond =
  let replyJson st jv = Just <$> respond (Wai.responseLBS st
        (corsHdrs ++ [("Content-Type", "application/json; charset=utf-8"), ("Cache-Control", "no-store")])
        (LBS.fromStrict (TE.encodeUtf8 (T.pack (encodeJson jv)))))
  in case splitSlash rest of
    [sid, "pin"] | method == "POST" -> do
      if not (isSafeSessionFilename sid)
        then replyJson HTTP.status404 (JObj ["error" .= JStr "Session not found"])
        else do
          ex <- doesFileExist (lveSessionsDir env </> sid)
          if not ex
            then replyJson HTTP.status404 (JObj ["error" .= JStr "Session not found"])
            else do
              rawBody <- Wai.strictRequestBody req
              let txt = T.unpack (TE.decodeUtf8 (LBS.toStrict rawBody))
              case parseJson (if null txt then "{}" else txt) of
                Left err -> replyJson HTTP.status400 (JObj ["error" .= JStr err])
                Right bodyJ -> do
                  meta <- readSessionsMeta env
                  let pinSet0 = Set.fromList (smPinned meta)
                      pinSet1 = case jLookupBool "pinned" bodyJ of
                        Just True  -> Set.insert sid pinSet0
                        Just False -> Set.delete sid pinSet0
                        Nothing    -> pinSet0
                      lbls1 = case jLookupStr "label" bodyJ of
                        Just l ->
                          let tl = trimLine l
                          in if null tl then Map.delete sid (smLabels meta) else Map.insert sid tl (smLabels meta)
                        Nothing -> smLabels meta
                      meta' = SessionsMeta (Set.toList pinSet1) lbls1
                  writeSessionsMeta env meta'
                  allS <- listAllSessions env
                  broadcastSse env "sessions_updated" allS
                  replyJson HTTP.status200 $ JObj
                    [ "ok"     .= JBool True
                    , "id"     .= JStr sid
                    , "pinned" .= JBool (Set.member sid pinSet1)
                    , "label"  .= JStr (fromMaybe "" (Map.lookup sid lbls1))
                    ]

    [sid, "download"] | method == "GET" -> do
      let mTarget
            | sid == "live"              = Just (lveFramesFile env, "hizardry-live.jsonl")
            | isSafeSessionFilename sid  = Just (lveSessionsDir env </> sid, sid)
            | otherwise                  = Nothing
      case mTarget of
        Nothing -> Just <$> respond (Wai.responseLBS HTTP.status404 corsHdrs "Not Found")
        Just (fp, dlName) -> do
          ex <- doesFileExist fp
          if not ex
            then Just <$> respond (Wai.responseLBS HTTP.status404 corsHdrs "Not Found")
            else Just <$> respond (Wai.responseFile HTTP.status200
                   (corsHdrs ++
                     [ ("Content-Type", "application/x-ndjson; charset=utf-8")
                     , ("Content-Disposition", BSC.pack ("attachment; filename=\"" ++ dlName ++ "\""))
                     ]) fp Nothing)

    [sid] | method == "GET" -> do
      if sid == "live"
        then do
          st <- readTVarIO (lveState env)
          replyJson HTTP.status200 $ JObj ["id" .= JStr "live", "frames" .= JArr (lsFrames st)]
        else if not (isSafeSessionFilename sid)
          then replyJson HTTP.status400 (JObj ["error" .= JStr "Invalid session id"])
          else do
            let full = lveSessionsDir env </> sid
            ex <- doesFileExist full
            if not ex
              then replyJson HTTP.status404 (JObj ["error" .= JStr "Session not found"])
              else do
                (rsn, ts, fs) <- parseJsonlFile full
                replyJson HTTP.status200 $ JObj
                  [ "id"        .= JStr sid
                  , "reason"    .= JStr rsn
                  , "timestamp" .= JStr ts
                  , "frames"    .= JArr fs
                  ]

    [sid] | method == "DELETE" -> do
      if not (isSafeSessionFilename sid)
        then replyJson HTTP.status400 (JObj ["error" .= JStr "Invalid session id"])
        else do
          let full = lveSessionsDir env </> sid
          ex <- doesFileExist full
          if not ex
            then replyJson HTTP.status404 (JObj ["error" .= JStr "Session not found"])
            else do
              meta <- readSessionsMeta env
              let qForce = lookup "force" (Wai.queryString req) == Just (Just "true")
              if not qForce && sid `elem` smPinned meta
                then replyJson HTTP.status409 (JObj ["error" .= JStr "保護中のセッションは削除できません。先に保護を解除してください。"])
                else do
                  removeFile full
                  let meta' = SessionsMeta (filter (/= sid) (smPinned meta)) (Map.delete sid (smLabels meta))
                  writeSessionsMeta env meta'
                  allS <- listAllSessions env
                  broadcastSse env "sessions_updated" allS
                  replyJson HTTP.status200 $ JObj ["ok" .= JBool True, "id" .= JStr sid]

    _ -> return Nothing

splitSlash :: String -> [String]
splitSlash [] = []
splitSlash s =
  let (a, b) = break (== '/') s
  in a : case b of
           []     -> []
           (_:rs) -> splitSlash rs
