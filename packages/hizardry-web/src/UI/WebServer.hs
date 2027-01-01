{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module UI.WebServer
  ( WebServerConfig(..)
  , defaultWebServerConfig
  , runWebServer
  , listAvailableScenarios
  ) where

import PreludeL
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , readTVarIO
  , writeTVar
  )
import Control.Exception (SomeException, bracket, catch, finally, try)
import Control.Monad (forM, forM_, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import qualified Data.CaseInsensitive as CI
import Data.Char (isDigit, isSpace, toLower)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Network.HTTP.Types as HTTP
import qualified Network.Socket as NS
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.Wai.Handler.WebSockets as WaiWS
import qualified Network.WebSockets as WS
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getCurrentDirectory
  , getFileSize
  , getModificationTime
  , listDirectory
  , setCurrentDirectory
  )
import System.FilePath ((</>), takeExtension)
import System.IO
  ( BufferMode(LineBuffering)
  , Handle
  , IOMode(ReadMode)
  , SeekMode(AbsoluteSeek)
  , hClose
  , hFlush
  , hSeek
  , hSetBuffering
  , hSetEncoding
  , openBinaryFile
  , stderr
  , stdout
  , utf8
  )
import Text.Read (readMaybe)

import qualified BuiltinPictures
import Data.ScenarioEditor (EditorError, getScenarioOverview)
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath)
import Data.ScenarioPack (PackStore(..), defaultPackKey, normalizeRelPath)
import Engine.InCastle (inCastle)
import MCP.Json
import UI.Bridge
  ( BridgeConfig(..)
  , BridgeScenarioData(..)
  , BridgeSession(..)
  , checkBridgeSaves
  , handleRpc
  )
import UI.EditorBridge (handleEditorRpc)
import UI.LiveViewer
  ( LiveViewerEnv
  , handleLiveViewerHttp
  , newLiveViewerEnv
  , stopLiveViewerPoller
  )

-- ==========================================================================
-- Configuration & Runtime State
-- ==========================================================================

defaultScenarioPath :: FilePath
defaultScenarioPath = "scenarios/echoes_of_the_endless"

data WebServerConfig = WebServerConfig
  { wscPort            :: !Int
  , wscHost            :: !String
  , wscDefaultScenario :: !FilePath
  , wscDefaultKey      :: !(Maybe String)
  , wscRootDir         :: !(Maybe FilePath)
  , wscLiveDir         :: !(Maybe FilePath)
  , wscLiveOnly        :: !Bool
  , wscServerVer       :: !String
  , wscOnListening     :: !(Maybe (Int -> IO ()))
  }

defaultWebServerConfig :: WebServerConfig
defaultWebServerConfig = WebServerConfig
  { wscPort            = 8780
  , wscHost            = "127.0.0.1"
  , wscDefaultScenario = defaultScenarioPath
  , wscDefaultKey      = Nothing
  , wscRootDir         = Nothing
  , wscLiveDir         = Nothing
  , wscLiveOnly        = False
  , wscServerVer       = "0.1.0.0"
  , wscOnListening     = Nothing
  }

data WatchRoom = WatchRoom
  { wrFiles   :: !(Map.Map FilePath UTCTime)
  , wrClients :: !(Map.Map Int WS.Connection)
  }

data HttpGameState = HttpGameState
  { hgsKey     :: !String
  , hgsConfig  :: !BridgeConfig
  , hgsSessRef :: !(IORef (Maybe BridgeSession))
  }

data ServerEnv = ServerEnv
  { seConfig       :: !WebServerConfig
  , seRootDir      :: !FilePath
  , sePublicDir    :: !FilePath
  , seLiveViewer   :: !LiveViewerEnv
  , seEditorLock   :: !(MVar ())
  , seHttpGameLock :: !(MVar (Maybe HttpGameState))
  , seActivePack   :: !(TVar (Maybe PackStore))
  , seWatchRooms   :: !(TVar (Map.Map FilePath WatchRoom))
  , seNextClientId :: !(TVar Int)
  }

normalizeScenarioPath :: Maybe String -> FilePath -> FilePath
normalizeScenarioPath Nothing  defSc = defSc
normalizeScenarioPath (Just p) defSc
  | null p || p == "builtin" = defSc
  | otherwise                = p

lastScenarioFile :: FilePath -> FilePath
lastScenarioFile rootDir = rootDir </> "savedata" </> "last_scenario.txt"

readLastScenario :: FilePath -> IO (Maybe FilePath)
readLastScenario rootDir = do
  let fp = lastScenarioFile rootDir
  ex <- doesFileExist fp
  if not ex
    then return Nothing
    else do
      eBs <- try (BS.readFile fp) :: IO (Either SomeException BS.ByteString)
      case eBs of
        Left _ -> return Nothing
        Right bs ->
          let s = trimSpaces (T.unpack (TE.decodeUtf8 bs))
          in if null s then return Nothing else return (Just s)
  where
    trimSpaces = dropWhile isSpace . reverse . dropWhile isSpace . reverse

writeLastScenario :: FilePath -> FilePath -> IO ()
writeLastScenario rootDir scPath = do
  let saveDir = rootDir </> "savedata"
      fp      = lastScenarioFile rootDir
  _ <- (try (do
          createDirectoryIfMissing True saveDir
          BS.writeFile fp (TE.encodeUtf8 (T.pack scPath))
        ) :: IO (Either SomeException ()))
  return ()

makeBridgeConfig :: ServerEnv -> FilePath -> Maybe String -> BridgeConfig
makeBridgeConfig env rawSc mKey =
  let scPath  = normalizeScenarioPath (Just rawSc) (wscDefaultScenario (seConfig env))
      packKey = fromMaybe (fromMaybe defaultPackKey (wscDefaultKey (seConfig env))) mKey
  in BridgeConfig
    { bcInitScenario = do
        res <- loadScenarioFromPath inCastle packKey scPath
        case res of
          Left err -> error ("Failed to load scenario '" ++ scPath ++ "': " ++ err)
          Right ls -> do
            let store = loadedPackStore ls
            atomically $ writeTVar (seActivePack env) (Just store)
            builtinAAs <- BuiltinPictures.loadBuiltinPictureMap BuiltinPictures.defaultBuiltinPictureDir
            return BridgeScenarioData
              { bsdScenario      = loadedScenario ls
              , bsdInitWorld     = loadedInitWorld ls
              , bsdAssetManifest = loadedAssetManifest ls
              , bsdAudioManifest = loadedAudioManifest ls
              , bsdPackStore     = Just store
              , bsdPictureAAs    = Map.union (loadedPictureAAs ls) builtinAAs
              }
    , bcPicOf        = BuiltinPictures.pic
    , bcScenarioPath = Just scPath
    , bcSaveDir      = "savedata"
    , bcServerVer    = wscServerVer (seConfig env)
    }

-- ==========================================================================
-- Entry Point
-- ==========================================================================

runWebServer :: WebServerConfig -> IO ()
runWebServer cfg = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering

  case wscRootDir cfg of
    Just dir | not (null dir) -> setCurrentDirectory dir
    _                         -> return ()
  rootDir <- canonicalizePath =<< getCurrentDirectory
  publicDir <- resolvePublicDir rootDir
  let liveDir = rootDir </> fromMaybe ".hizardry-live" (wscLiveDir cfg)
  liveEnv <- newLiveViewerEnv liveDir

  edLock   <- newMVar ()
  httpLock <- newMVar Nothing
  packVar  <- newTVarIO Nothing
  roomsVar <- newTVarIO Map.empty
  cidVar   <- newTVarIO 1

  let env = ServerEnv
        { seConfig       = cfg
        , seRootDir      = rootDir
        , sePublicDir    = publicDir
        , seLiveViewer   = liveEnv
        , seEditorLock   = edLock
        , seHttpGameLock = httpLock
        , seActivePack   = packVar
        , seWatchRooms   = roomsVar
        , seNextClientId = cidVar
        }

  pollerTid <- forkIO (watchPollerLoop env)
  let app = WaiWS.websocketsOr WS.defaultConnectionOptions (wsRouter env) (httpApp env)
  bracket (bindLoopbackSocket (wscHost cfg) (wscPort cfg)) (NS.close . fst) $ \(sock, actualPort) -> do
    let settings =
          Warp.setPort actualPort
          $ Warp.setHost (fromString (wscHost cfg))
          $ Warp.setBeforeMainLoop (do
              let baseUrl = "http://" ++ wscHost cfg ++ ":" ++ show actualPort ++ "/"
              putStrLn $ "HIZARDRY_READY " ++ baseUrl
              if wscLiveOnly cfg
                then do
                  putStrLn $ "Hizardry MCP Live Viewer listening on " ++ baseUrl
                  putStrLn $ "Watching: " ++ liveDir
                else do
                  putStrLn $ "hizardry Native Haskell Web Server listening on " ++ baseUrl
                  putStrLn $ "hizardry Scenario Editor listening on " ++ baseUrl ++ "editor/"
                  putStrLn $ "hizardry MCP Live Viewer listening on " ++ baseUrl ++ "live/"
                  putStrLn $ "Default scenario: " ++ wscDefaultScenario cfg
              putStrLn $ "Root directory: " ++ rootDir
              putStrLn $ "Public directory: " ++ publicDir
              hFlush stdout
              case wscOnListening cfg of
                Just cb -> cb actualPort
                Nothing -> return ()
            )
          $ Warp.defaultSettings
    Warp.runSettingsSocket settings sock app `finally` (killThread pollerTid >> stopLiveViewerPoller liveEnv)

-- | Locate static web assets: prefers repo layout `web/public`, falls back to portable ZIP layout `bin/web/public`.
resolvePublicDir :: FilePath -> IO FilePath
resolvePublicDir rootDir = do
  let devDir  = rootDir </> "web" </> "public"
      distDir = rootDir </> "bin" </> "web" </> "public"
  hasDev <- doesDirectoryExist devDir
  if hasDev
    then return devDir
    else do
      hasDist <- doesDirectoryExist distDir
      return (if hasDist then distDir else devDir)

-- | Bind a TCP listening socket on host:port (supports port 0 for OS-assigned ephemeral free port).
bindLoopbackSocket :: String -> Int -> IO (NS.Socket, Int)
bindLoopbackSocket host port = do
  let hints = NS.defaultHints
        { NS.addrFlags      = [NS.AI_PASSIVE]
        , NS.addrSocketType = NS.Stream
        , NS.addrFamily     = NS.AF_INET
        }
  addrs <- NS.getAddrInfo (Just hints) (Just host) (Just (show port))
  let addr = head addrs
  sock <- NS.openSocket addr
  NS.setSocketOption sock NS.ReuseAddr 1
  NS.bind sock (NS.addrAddress addr) `catch` (\(ex :: SomeException) -> do
    NS.close sock
    error $ "ポート " ++ host ++ ":" ++ show port
      ++ " のバインドに失敗しました（別プロセスが使用中、または Windows 予約ポートの可能性があります）。\n"
      ++ "既存プロセスを終了するか、`--port <別ポート>`（自動割当なら `--port 0`）を指定してください。\n"
      ++ "詳細: " ++ show ex
    )
  NS.listen sock 128
  boundPort <- fromIntegral <$> NS.socketPort sock
  return (sock, boundPort)

-- ==========================================================================
-- Scenario Discovery (GET /api/scenarios)
-- ==========================================================================

listAvailableScenarios :: FilePath -> IO JValue
listAvailableScenarios rootDir = do
  let scRoot = rootDir </> "scenarios"
  ex <- doesDirectoryExist scRoot
  if not ex
    then return (JArr [])
    else do
      names <- sortOn id <$> listDirectory scRoot
      entries <- fmap catMaybes' $ forM names $ \nm -> do
        let full = scRoot </> nm
            rel  = "scenarios/" ++ nm
        isDir <- doesDirectoryExist full
        if isDir
          then do
            let metaPath = full </> "scenario.json"
            hasMeta <- doesFileExist metaPath
            if not hasMeta
              then return Nothing
              else do
                let isDef = rel == defaultScenarioPath
                mBs <- try (BS.readFile metaPath) :: IO (Either SomeException BS.ByteString)
                let (sid, uiModes) = case mBs of
                      Right bs -> case parseJson (T.unpack (TE.decodeUtf8 bs)) of
                        Right jv ->
                          let i = fromMaybe nm (jLookupStr "id" jv)
                              u = case jLookup "capabilities" jv >>= jLookupArr "uiModes" of
                                    Just xs | not (null xs) -> xs
                                    _                       -> [JStr "cui"]
                          in (i, u)
                        Left _ -> (nm, [JStr "cui"])
                      Left _ -> (nm, [JStr "cui"])
                return $ Just (isDef, JObj
                  [ "id"          .= JStr sid
                  , "name"        .= JStr (if isDef then "Echoes of the Endless" else sid)
                  , "path"        .= JStr rel
                  , "encrypted"   .= JBool False
                  , "uiModes"     .= JArr uiModes
                  , "description" .= JStr (if isDef
                      then "公式シナリオ1『忘却の星鐘』（CUI / 2D / 3D 全UI＆全操作方式対応 / " ++ rel ++ "）"
                      else "シナリオパック (" ++ rel ++ ")")
                  ])
          else if ".hizpack" `isSuffixOf` map toLower nm
            then do
              let base = take (length nm - length (".hizpack" :: String)) nm
              return $ Just (False, JObj
                [ "id"          .= JStr base
                , "name"        .= JStr (base ++ " (.hizpack)")
                , "path"        .= JStr rel
                , "encrypted"   .= JBool True
                , "uiModes"     .= JArr [JStr "cui", JStr "gui2d", JStr "gui3d"]
                , "description" .= JStr ("暗号化シナリオアーカイブ (" ++ rel ++ ")")
                ])
            else return Nothing
      -- Place default flagship scenario first
      let sorted = map snd $ sortOn (\(isDef, _) -> if isDef then (0 :: Int) else 1) entries
      return (JArr sorted)
  where
    catMaybes' []           = []
    catMaybes' (Nothing:xs) = catMaybes' xs
    catMaybes' (Just x :xs) = x : catMaybes' xs

-- ==========================================================================
-- HTTP Application
-- ==========================================================================

httpApp :: ServerEnv -> Wai.Application
httpApp env req respond = do
  let mOrigin = lookup "Origin" (Wai.requestHeaders req)
      corsHdrs = case mOrigin of
        Just o | isLocalOrigin o ->
          [ ("Access-Control-Allow-Origin", o)
          , ("Access-Control-Allow-Methods", "GET, POST, DELETE, OPTIONS")
          , ("Access-Control-Allow-Headers", "Content-Type")
          ]
        _ -> []
      addCors (st, hdrs, body) = (st, corsHdrs ++ hdrs, body)
      replyJson st jv =
        respond $ Wai.responseLBS st
          (corsHdrs ++ [("Content-Type", "application/json; charset=utf-8")])
          (LBS.fromStrict (TE.encodeUtf8 (T.pack (encodeJson jv))))
      replyText st msg =
        respond $ Wai.responseLBS st
          (corsHdrs ++ [("Content-Type", "text/plain; charset=utf-8")])
          (LBS.fromStrict (TE.encodeUtf8 (T.pack msg)))
      method = Wai.requestMethod req
      rawPath = T.unpack (TE.decodeUtf8 (HTTP.urlDecode False (Wai.rawPathInfo req)))
      root = seRootDir env

  if method == HTTP.methodOptions && not (null corsHdrs)
    then respond $ Wai.responseLBS HTTP.status204 corsHdrs LBS.empty
    else do
      mLiveResp <- handleLiveViewerHttp (seLiveViewer env) (sePublicDir env) (wscLiveOnly (seConfig env)) req corsHdrs respond
      case mLiveResp of
        Just received -> return received
        Nothing -> case (method, rawPath) of
          ("GET", "/api/health") ->
            replyJson HTTP.status200 $ JObj
              [ "ok"              .= JBool True
              , "server"          .= JStr "hizardry-web"
              , "exe"             .= JStr "hizardry-web (native Haskell)"
              , "defaultScenario" .= JStr (wscDefaultScenario (seConfig env))
              ]

          ("GET", "/api/scenarios") -> do
            scs <- listAvailableScenarios root
            mLast0 <- readLastScenario root
            let availPaths = case scs of
                  JArr xs -> [ p | x <- xs, Just p <- [jLookupStr "path" x] ]
                  _       -> []
                mLastValid = case mLast0 of
                  Just p | p `elem` availPaths -> Just p
                  _                            -> Nothing
            replyJson HTTP.status200 $ JObj
              [ "scenarios"       .= scs
              , "defaultScenario" .= JStr (wscDefaultScenario (seConfig env))
              , "lastScenario"    .= maybe JNull JStr mLastValid
              ]

          ("POST", "/api/editor/rpc") -> do
            rawBody <- Wai.strictRequestBody req
            let txt = T.unpack (TE.decodeUtf8 (LBS.toStrict rawBody))
            case parseJson (if null txt then "{}" else txt) of
              Left err ->
                replyJson HTTP.status400 $ JObj
                  [ "jsonrpc" .= JStr "2.0"
                  , "id"      .= jIntVal 1
                  , "error"   .= JObj ["code" .= jIntVal (-32700), "message" .= JStr ("Invalid JSON: " ++ err)]
                  ]
              Right bodyJ ->
                case jLookupStr "method" bodyJ of
                  Just m | "editor/" `isPrefixOf` m -> do
                    eResp <- try (withMVar (seEditorLock env) (\() -> handleEditorRpc bodyJ))
                              :: IO (Either SomeException JValue)
                    case eResp of
                      Right respJ -> replyJson HTTP.status200 respJ
                      Left ex ->
                        replyJson HTTP.status500 $ JObj
                          [ "jsonrpc" .= JStr "2.0"
                          , "id"      .= fromMaybe (jIntVal 1) (jLookup "id" bodyJ)
                          , "error"   .= JObj ["code" .= jIntVal (-32000), "message" .= JStr (show ex)]
                          ]
                  _ ->
                    replyJson HTTP.status400 $ JObj
                      [ "jsonrpc" .= JStr "2.0"
                      , "id"      .= fromMaybe (jIntVal 1) (jLookup "id" bodyJ)
                      , "error"   .= JObj ["code" .= jIntVal (-32600), "message" .= JStr "Editor RPC method must start with 'editor/'"]
                      ]

          ("POST", "/api/rpc") -> do
            rawBody <- Wai.strictRequestBody req
            let txt = T.unpack (TE.decodeUtf8 (LBS.toStrict rawBody))
            case parseJson (if null txt then "{}" else txt) of
              Left err -> replyJson HTTP.status400 $ JObj ["error" .= JStr ("Invalid JSON: " ++ err)]
              Right bodyJ -> do
                eResp <- try (handleHttpGameRpc env bodyJ) :: IO (Either SomeException JValue)
                case eResp of
                  Right respJ -> replyJson HTTP.status200 respJ
                  Left ex     -> replyJson HTTP.status500 $ JObj ["error" .= JStr (show ex)]

          ("GET", p) | "/api/pack-asset/" `isPrefixOf` p -> do
            let rel = normalizeRelPath (drop (length ("/api/pack-asset/" :: String)) p)
            if ".." `isInfixOf` rel
              then replyText HTTP.status403 "Forbidden"
              else do
                mStore <- readTVarIO (seActivePack env)
                case mStore of
                  Nothing -> replyText HTTP.status404 "No active scenario pack session"
                  Just store -> do
                    res <- packReadFile store rel
                    case res of
                      Left err -> replyText HTTP.status404 err
                      Right bs ->
                        let mime = mimeTypeFor rel
                        in serveBytesWithRange req corsHdrs mime bs respond

          ("GET", p) | "/res/" `isPrefixOf` p ->
            serveFileSafe (root </> "res") (drop 5 p) req corsHdrs respond

          ("GET", p) | "/scenarios/" `isPrefixOf` p ->
            serveFileSafe (root </> "scenarios") (drop 11 p) req corsHdrs respond

          ("GET", "/editor") ->
            respond $ Wai.responseLBS HTTP.status302 (corsHdrs ++ [("Location", "/editor/")]) LBS.empty

          ("GET", p) | "/editor/" `isPrefixOf` p ->
            let sub = drop 8 p
                rel = if null sub then "index.html" else sub
            in serveFileSafe (sePublicDir env </> "editor") rel req corsHdrs respond

          ("GET", p) ->
            let rel = if p == "/" || null p then "index.html" else dropWhile (== '/') p
            in serveFileSafe (sePublicDir env) rel req corsHdrs respond

          _ ->
            let (st, hdrs, b) = addCors (HTTP.status404, [("Content-Type", "text/plain")], "Not Found")
            in respond $ Wai.responseLBS st hdrs b

isLocalOrigin :: BS.ByteString -> Bool
isLocalOrigin bs =
  let s = map toLower (BSC.unpack bs)
  in "http://127.0.0.1" `isPrefixOf` s
  || "http://localhost" `isPrefixOf` s
  || "https://127.0.0.1" `isPrefixOf` s
  || "https://localhost" `isPrefixOf` s

-- | Handle HTTP POST /api/rpc (shared session like web/server.js)
handleHttpGameRpc :: ServerEnv -> JValue -> IO JValue
handleHttpGameRpc env bodyJ = do
  let mMeth  = jLookupStr "method" bodyJ
      params = fromMaybe (JObj []) (jLookup "params" bodyJ)
      reqId  = fromMaybe (jIntVal 1) (jLookup "id" bodyJ)
  modifyMVar (seHttpGameLock env) $ \mCur -> do
    st <- case (mMeth, mCur) of
      (Just "ui/init", _) -> do
        let scPath = normalizeScenarioPath (jLookupStr "scenarioPath" params) (wscDefaultScenario (seConfig env))
            mKey   = jLookupStr "key" params
            cfg    = makeBridgeConfig env scPath mKey
        sRef <- newIORef Nothing
        return (HttpGameState (scPath ++ "::" ++ fromMaybe "" mKey) cfg sRef)
      (_, Just existing) -> return existing
      (_, Nothing) -> do
        let scPath = wscDefaultScenario (seConfig env)
            cfg    = makeBridgeConfig env scPath Nothing
        sRef <- newIORef Nothing
        return (HttpGameState (scPath ++ "::") cfg sRef)
    resp0 <- handleRpc (hgsConfig st) (hgsSessRef st) bodyJ
    resp1 <- case (mMeth, jLookup "result" resp0) of
      (Just m, Just resJ) | m /= "ui/ai_reply" -> do
        resFinal <- resolveAiFrames Nothing (hgsConfig st) (hgsSessRef st) resJ
        return $ JObj ["jsonrpc" .= JStr "2.0", "id" .= reqId, "result" .= resFinal]
      _ -> return resp0
    syncActivePackFromRef env (hgsSessRef st)
    return (Just st, resp1)

syncActivePackFromRef :: ServerEnv -> IORef (Maybe BridgeSession) -> IO ()
syncActivePackFromRef env sRef = do
  mSess <- readIORef sRef
  case mSess >>= bsPackStore of
    Just store -> atomically $ writeTVar (seActivePack env) (Just store)
    Nothing    -> return ()

-- | Automatically step through pending RequestAiNpc frames (up to 4 iterations),
--   optionally notifying a WebSocket client with `ai_thinking` before each LLM call.
resolveAiFrames :: Maybe WS.Connection -> BridgeConfig -> IORef (Maybe BridgeSession) -> JValue -> IO JValue
resolveAiFrames mConn cfg sessRef = go (0 :: Int)
  where
    go n frame
      | n >= 4    = return frame
      | otherwise = case jLookupObj "aiRequest" frame of
          Nothing -> return frame
          Just aiReq -> do
            case mConn of
              Just conn ->
                wsSendJson conn $ JObj
                  [ "type"     .= JStr "ai_thinking"
                  , "npcId"    .= JStr (fromMaybe "" (jLookupStr "npcId" aiReq))
                  , "npcName"  .= JStr (fromMaybe "NPC" (jLookupStr "npcName" aiReq))
                  , "language" .= JStr (fromMaybe "JPN" (jLookupStr "language" aiReq))
                  ]
              Nothing -> return ()
            stepResp <- handleRpc cfg sessRef (JObj
              [ "jsonrpc" .= JStr "2.0"
              , "id"      .= jIntVal 0
              , "method"  .= JStr "ui/ai_step"
              , "params"  .= JObj []
              ])
            case jLookup "result" stepResp of
              Just nextFrame -> go (n + 1) nextFrame
              Nothing        -> return frame

-- ==========================================================================
-- Safe Static File Serving & HTTP Range Support (for HTML5 Audio)
-- ==========================================================================

mimeTypeFor :: FilePath -> BS.ByteString
mimeTypeFor fp = case map toLower (takeExtension fp) of
  ".html" -> "text/html; charset=utf-8"
  ".css"  -> "text/css; charset=utf-8"
  ".js"   -> "application/javascript; charset=utf-8"
  ".json" -> "application/json; charset=utf-8"
  ".jpg"  -> "image/jpeg"
  ".jpeg" -> "image/jpeg"
  ".png"  -> "image/png"
  ".webp" -> "image/webp"
  ".svg"  -> "image/svg+xml"
  ".mp3"  -> "audio/mpeg"
  ".ogg"  -> "audio/ogg"
  ".wav"  -> "audio/wav"
  ".txt"  -> "text/plain; charset=utf-8"
  _       -> "application/octet-stream"

parseByteRange :: BS.ByteString -> Integer -> Maybe (Integer, Integer)
parseByteRange hdr totalSize
  | totalSize <= 0 = Nothing
  | otherwise =
      let s = BSC.unpack hdr
      in if "bytes=" `isPrefixOf` s
           then
             let spec = drop 6 s
                 (aStr, rest) = break (== '-') spec
             in case rest of
                  ('-':bStr) ->
                    let mStart = if null aStr then Just 0 else readMaybe aStr
                        mEnd   = if null bStr then Just (totalSize - 1) else readMaybe bStr
                    in case (mStart, mEnd) of
                         (Just st, Just en) | st >= 0 && st <= en && st < totalSize ->
                           Just (st, min en (totalSize - 1))
                         _ -> Nothing
                  _ -> Nothing
           else Nothing

serveBytesWithRange :: Wai.Request
                    -> HTTP.ResponseHeaders
                    -> BS.ByteString
                    -> BS.ByteString
                    -> (Wai.Response -> IO Wai.ResponseReceived)
                    -> IO Wai.ResponseReceived
serveBytesWithRange req corsHdrs mime bs respond =
  let total = fromIntegral (BS.length bs) :: Integer
      mRange = lookup (CI.mk "Range") (Wai.requestHeaders req) >>= (`parseByteRange` total)
  in case mRange of
       Just (st, en) ->
         let len = en - st + 1
             slice = BS.take (fromIntegral len) (BS.drop (fromIntegral st) bs)
             cr = BSC.pack ("bytes " ++ show st ++ "-" ++ show en ++ "/" ++ show total)
         in respond $ Wai.responseLBS HTTP.status206
              (corsHdrs ++
                [ ("Content-Type", mime)
                , ("Content-Range", cr)
                , ("Accept-Ranges", "bytes")
                ])
              (LBS.fromStrict slice)
       Nothing ->
         respond $ Wai.responseLBS HTTP.status200
           (corsHdrs ++
             [ ("Content-Type", mime)
             , ("Accept-Ranges", "bytes")
             , ("Cache-Control", "no-store")
             ])
           (LBS.fromStrict bs)

serveFileSafe :: FilePath
              -> FilePath
              -> Wai.Request
              -> HTTP.ResponseHeaders
              -> (Wai.Response -> IO Wai.ResponseReceived)
              -> IO Wai.ResponseReceived
serveFileSafe baseDir rawRel req corsHdrs respond = do
  let cleanRel = dropWhile (\c -> c == '/' || c == '\\') rawRel
  if ".." `isInfixOf` cleanRel
    then respond $ Wai.responseLBS HTTP.status403 corsHdrs "Forbidden"
    else do
      eBase <- try (canonicalizePath baseDir) :: IO (Either SomeException FilePath)
      case eBase of
        Left _ -> respond $ Wai.responseLBS HTTP.status404 corsHdrs "Not Found"
        Right canonBase -> do
          let candidate = canonBase </> cleanRel
          exists <- doesFileExist candidate
          if not exists
            then respond $ Wai.responseLBS HTTP.status404 corsHdrs "Not Found"
            else do
              eCanon <- try (canonicalizePath candidate) :: IO (Either SomeException FilePath)
              case eCanon of
                Left _ -> respond $ Wai.responseLBS HTTP.status404 corsHdrs "Not Found"
                Right canonFile ->
                  if not (canonBase `isPrefixOf` canonFile)
                    then respond $ Wai.responseLBS HTTP.status403 corsHdrs "Forbidden"
                    else do
                      sz <- getFileSize canonFile
                      let mime = mimeTypeFor canonFile
                          mRange = lookup (CI.mk "Range") (Wai.requestHeaders req) >>= (`parseByteRange` sz)
                      case mRange of
                        Just (st, en) -> do
                          let len = en - st + 1
                              cr  = BSC.pack ("bytes " ++ show st ++ "-" ++ show en ++ "/" ++ show sz)
                          chunk <- readFileSlice canonFile st len
                          respond $ Wai.responseLBS HTTP.status206
                            (corsHdrs ++
                              [ ("Content-Type", mime)
                              , ("Content-Range", cr)
                              , ("Accept-Ranges", "bytes")
                              ])
                            (LBS.fromStrict chunk)
                        Nothing ->
                          respond $ Wai.responseFile HTTP.status200
                            (corsHdrs ++
                              [ ("Content-Type", mime)
                              , ("Accept-Ranges", "bytes")
                              , ("Cache-Control", "no-store, no-cache, must-revalidate, max-age=0")
                              , ("Pragma", "no-cache")
                              , ("Expires", "0")
                              ])
                            canonFile
                            Nothing

readFileSlice :: FilePath -> Integer -> Integer -> IO BS.ByteString
readFileSlice fp offset len =
  bracket (openBinaryFile fp ReadMode) hClose $ \h -> do
    hSeek h AbsoluteSeek offset
    BS.hGet h (fromIntegral len)

-- ==========================================================================
-- WebSocket Router (/ws for Game, /ws/editor for Studio & Live Sync)
-- ==========================================================================

wsSendJson :: WS.Connection -> JValue -> IO ()
wsSendJson conn jv =
  WS.sendTextData conn (TE.encodeUtf8 (T.pack (encodeJson jv)))

wsRouter :: ServerEnv -> WS.ServerApp
wsRouter env pending = do
  let rawPath = BSC.unpack (WS.requestPath (WS.pendingRequest pending))
      pathOnly = takeWhile (/= '?') rawPath
  case pathOnly of
    "/ws"        -> handleGameWs env pending
    "/ws/editor" -> handleEditorWs env pending
    _            -> WS.rejectRequest pending "Unsupported WebSocket path"

-- --------------------------------------------------------------------------
-- Game WebSocket (/ws) — In-Memory BridgeSession (Zero Subprocess Overhead!)
-- --------------------------------------------------------------------------

handleGameWs :: ServerEnv -> WS.ServerApp
handleGameWs env pending = do
  conn <- WS.acceptRequest pending
  WS.withPingThread conn 30 (return ()) $ do
    stateRef <- newIORef (Nothing :: Maybe HttpGameState)
    let ensureSession scPath mKey = do
          let normSc = normalizeScenarioPath scPath (wscDefaultScenario (seConfig env))
              k      = normSc ++ "::" ++ fromMaybe "" mKey
          mCur <- readIORef stateRef
          case mCur of
            Just cur | hgsKey cur == k -> return cur
            _ -> do
              let cfg = makeBridgeConfig env normSc mKey
              sRef <- newIORef Nothing
              let st = HttpGameState k cfg sRef
              writeIORef stateRef (Just st)
              return st

        loop = do
          eRaw <- try (WS.receiveData conn) :: IO (Either SomeException BS.ByteString)
          case eRaw of
            Left _ -> return ()
            Right bs -> do
              let txt = T.unpack (TE.decodeUtf8 bs)
              case parseJson txt of
                Left _ ->
                  wsSendJson conn (JObj ["type" .= JStr "error", "message" .= JStr "Invalid JSON"])
                Right msg ->
                  handleGameWsMsg env conn stateRef ensureSession msg
                    `catch` (\(ex :: SomeException) ->
                      let mid = fromMaybe JNull (jLookup "id" msg)
                      in wsSendJson conn (JObj ["type" .= JStr "error", "id" .= mid, "message" .= JStr (show ex)])
                    )
              loop
    loop

handleGameWsMsg :: ServerEnv
                -> WS.Connection
                -> IORef (Maybe HttpGameState)
                -> (Maybe String -> Maybe String -> IO HttpGameState)
                -> JValue
                -> IO ()
handleGameWsMsg env conn stateRef ensureSession msg = do
  let mType = jLookupStr "type" msg
      mId   = fromMaybe JNull (jLookup "id" msg)
      defSc = wscDefaultScenario (seConfig env)
      defK  = wscDefaultKey (seConfig env)
  case mType of
    Just "check_saves" -> do
      let scPath   = normalizeScenarioPath (jLookupStr "scenarioPath" msg) defSc
          mKey     = case jLookupStr "key" msg of { Just k -> Just k; Nothing -> defK }
          remember = fromMaybe False (jLookupBool "remember" msg)
      when remember (writeLastScenario (seRootDir env) scPath)
      st <- ensureSession (Just scPath) mKey
      info <- checkBridgeSaves (hgsConfig st)
      wsSendJson conn $ JObj
        [ "type"         .= JStr "save_status"
        , "id"           .= mId
        , "scenarioPath" .= JStr scPath
        , "info"         .= info
        ]

    Just "start" -> do
      let scPath = normalizeScenarioPath (jLookupStr "scenarioPath" msg) defSc
          mKey   = case jLookupStr "key" msg of { Just k -> Just k; Nothing -> defK }
          isPlaytest = case jLookup "playtest" msg of
            Just JNull -> False
            Just _     -> True
            Nothing    -> False
      when (not isPlaytest) (writeLastScenario (seRootDir env) scPath)
      st <- ensureSession (Just scPath) mKey
      let loadSave = fromMaybe False (jLookupBool "loadSave" msg)
          startMode = fromMaybe (if loadSave then "load" else "new") (jLookupStr "startMode" msg)
          initParams = JObj $
            [ "clientUIModes"    .= fromMaybe (JArr [JStr "cui", JStr "gui2d", JStr "gui3d"]) (jLookup "clientUIModes" msg)
            , "clientInputModes" .= fromMaybe (JArr [JStr "direct_key", JStr "cursor_menu"]) (jLookup "clientInputModes" msg)
            , "preferredUI"      .= JStr (fromMaybe "gui3d" (jLookupStr "preferredUI" msg))
            , "preferredInput"   .= JStr (fromMaybe "cursor_menu" (jLookupStr "preferredInput" msg))
            , "language"         .= JStr (fromMaybe "JPN" (jLookupStr "language" msg))
            , "startMode"        .= JStr startMode
            , "loadSave"         .= JBool loadSave
            ]
            ++ [ "seed"     .= v | Just v <- [jLookup "seed" msg] ]
            ++ [ "playtest" .= v | Just v <- [jLookup "playtest" msg] ]
      runFrameRpc env conn st mId "ui/init" initParams True

    Just "input" -> withStartedSession stateRef conn mId $ \st -> do
      let keyStr = fromMaybe "" (jLookupStr "key" msg)
          params = JObj $ ("key" .= JStr keyStr)
                        : [ "raw" .= v | Just v <- [jLookup "raw" msg] ]
      runFrameRpc env conn st mId "ui/input" params True

    Just "preferences" -> withStartedSession stateRef conn mId $ \st -> do
      let prefs = fromMaybe (JObj []) (jLookup "prefs" msg)
      runFrameRpc env conn st mId "ui/set_preferences" prefs False

    Just "save" -> withStartedSession stateRef conn mId $ \st -> do
      let slot = fromMaybe 0 (jLookupInt "slot" msg)
      runFrameRpc env conn st mId "ui/save_now" (JObj ["slot" .= jIntVal slot]) False

    Just "reset" -> withStartedSession stateRef conn mId $ \st -> do
      let loadSave = fromMaybe False (jLookupBool "loadSave" msg)
          params = JObj $
            ("loadSave" .= JBool loadSave)
            : [ "language" .= v | Just v <- [jLookup "language" msg] ]
            ++ [ "seed"    .= v | Just v <- [jLookup "seed" msg] ]
      runFrameRpc env conn st mId "ui/reset" params True

    Just "rpc" -> withStartedSession stateRef conn mId $ \st -> do
      let meth   = fromMaybe "" (jLookupStr "method" msg)
          params = fromMaybe (JObj []) (jLookup "params" msg)
      resp <- handleRpc (hgsConfig st) (hgsSessRef st) (JObj
        [ "jsonrpc" .= JStr "2.0"
        , "id"      .= mId
        , "method"  .= JStr meth
        , "params"  .= params
        ])
      syncActivePackFromRef env (hgsSessRef st)
      case jLookup "error" resp of
        Just errObj ->
          let eMsg = fromMaybe (encodeJson errObj) (jLookupStr "message" errObj)
          in wsSendJson conn (JObj ["type" .= JStr "error", "id" .= mId, "message" .= JStr eMsg])
        Nothing ->
          wsSendJson conn (JObj ["type" .= JStr "rpc_result", "id" .= mId, "result" .= fromMaybe JNull (jLookup "result" resp)])

    _ -> return ()

withStartedSession :: IORef (Maybe HttpGameState) -> WS.Connection -> JValue -> (HttpGameState -> IO ()) -> IO ()
withStartedSession stateRef conn mId action = do
  mSt <- readIORef stateRef
  case mSt of
    Nothing -> wsSendJson conn (JObj ["type" .= JStr "error", "id" .= mId, "message" .= JStr "Session not started"])
    Just st -> action st

runFrameRpc :: ServerEnv -> WS.Connection -> HttpGameState -> JValue -> String -> JValue -> Bool -> IO ()
runFrameRpc env conn st mId meth params resolveAi = do
  resp <- handleRpc (hgsConfig st) (hgsSessRef st) (JObj
    [ "jsonrpc" .= JStr "2.0"
    , "id"      .= mId
    , "method"  .= JStr meth
    , "params"  .= params
    ])
  syncActivePackFromRef env (hgsSessRef st)
  case jLookup "error" resp of
    Just errObj ->
      let eMsg = fromMaybe (encodeJson errObj) (jLookupStr "message" errObj)
      in wsSendJson conn (JObj ["type" .= JStr "error", "id" .= mId, "message" .= JStr eMsg])
    Nothing -> do
      let frame0 = fromMaybe JNull (jLookup "result" resp)
      frame1 <- if resolveAi
                  then resolveAiFrames (Just conn) (hgsConfig st) (hgsSessRef st) frame0
                  else return frame0
      wsSendJson conn $ JObj
        [ "type"  .= JStr "frame"
        , "id"    .= mId
        , "frame" .= frame1
        ]

-- --------------------------------------------------------------------------
-- Editor WebSocket (/ws/editor) & Live Sync Polling Hub
-- --------------------------------------------------------------------------

handleEditorWs :: ServerEnv -> WS.ServerApp
handleEditorWs env pending = do
  conn <- WS.acceptRequest pending
  cid <- atomically $ do
    c <- readTVar (seNextClientId env)
    writeTVar (seNextClientId env) (c + 1)
    return c
  watchedRef <- newIORef (Nothing :: Maybe FilePath)

  let unsubCurrent = do
        mOld <- readIORef watchedRef
        case mOld of
          Nothing -> return ()
          Just oldKey -> do
            writeIORef watchedRef Nothing
            atomically $ modifyTVar' (seWatchRooms env) $ \rooms ->
              case Map.lookup oldKey rooms of
                Nothing -> rooms
                Just rm ->
                  let cs' = Map.delete cid (wrClients rm)
                  in if Map.null cs'
                       then Map.delete oldKey rooms
                       else Map.insert oldKey (rm { wrClients = cs' }) rooms

      subScenario rawSc = do
        unsubCurrent
        let key = normalizeWatchKey rawSc
        when (not (null key)) $ do
          let absDir = seRootDir env </> key
          ex <- doesDirectoryExist absDir
          when ex $ do
            snap <- scanScenarioJsonTimes absDir
            writeIORef watchedRef (Just key)
            atomically $ modifyTVar' (seWatchRooms env) $ \rooms ->
              case Map.lookup key rooms of
                Nothing -> Map.insert key (WatchRoom snap (Map.singleton cid conn)) rooms
                Just rm -> Map.insert key (rm { wrClients = Map.insert cid conn (wrClients rm) }) rooms

      loop = do
        eRaw <- try (WS.receiveData conn) :: IO (Either SomeException BS.ByteString)
        case eRaw of
          Left _ -> return ()
          Right bs -> do
            let txt = T.unpack (TE.decodeUtf8 bs)
            case parseJson txt of
              Left _ ->
                wsSendJson conn (JObj ["type" .= JStr "error", "message" .= JStr "Invalid JSON"])
              Right msg -> case jLookupStr "type" msg of
                Just "watch" -> case jLookupStr "scenarioPath" msg of
                  Just scPath -> do
                    subScenario scPath
                    wsSendJson conn (JObj ["type" .= JStr "watching", "scenarioPath" .= JStr scPath])
                  Nothing -> return ()
                Just "unwatch" -> unsubCurrent
                Just "rpc" -> do
                  let mId    = fromMaybe JNull (jLookup "id" msg)
                      meth   = fromMaybe "" (jLookupStr "method" msg)
                      params = fromMaybe (JObj []) (jLookup "params" msg)
                      rpcReq = JObj ["jsonrpc" .= JStr "2.0", "id" .= mId, "method" .= JStr meth, "params" .= params]
                  eResp <- try (withMVar (seEditorLock env) (\() -> handleEditorRpc rpcReq))
                            :: IO (Either SomeException JValue)
                  case eResp of
                    Left ex ->
                      wsSendJson conn (JObj
                        [ "type"  .= JStr "rpc_error"
                        , "id"    .= mId
                        , "error" .= JObj ["code" .= jIntVal (-32000), "message" .= JStr (show ex)]
                        ])
                    Right respJ -> case jLookup "error" respJ of
                      Just errObj ->
                        wsSendJson conn (JObj ["type" .= JStr "rpc_error", "id" .= mId, "error" .= errObj])
                      Nothing ->
                        wsSendJson conn (JObj ["type" .= JStr "rpc_result", "id" .= mId, "result" .= fromMaybe JNull (jLookup "result" respJ)])
                _ -> return ()
            loop

  WS.withPingThread conn 30 (return ()) (loop `finally` unsubCurrent)

normalizeWatchKey :: String -> FilePath
normalizeWatchKey s =
  let slash = map (\c -> if c == '\\' then '/' else c) s
  in reverse (dropWhile (== '/') (reverse slash))

scanScenarioJsonTimes :: FilePath -> IO (Map.Map FilePath UTCTime)
scanScenarioJsonTimes absDir = do
  top  <- scanDir absDir ""
  mzs  <- scanDir (absDir </> "mazes") "mazes"
  return (Map.union top mzs)
  where
    scanDir dir prefix = do
      ex <- doesDirectoryExist dir
      if not ex
        then return Map.empty
        else do
          eFs <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
          case eFs of
            Left _ -> return Map.empty
            Right fs -> do
              pairs <- forM fs $ \fn ->
                if "." `isPrefixOf` fn || ".hiztmp." `isInfixOf` fn || not (".json" `isSuffixOf` map toLower fn)
                  then return Nothing
                  else do
                    eT <- try (getModificationTime (dir </> fn)) :: IO (Either SomeException UTCTime)
                    let rel = if null prefix then fn else prefix ++ "/" ++ fn
                    return $ case eT of
                      Right t -> Just (rel, t)
                      Left _  -> Nothing
              return $ Map.fromList [ kv | Just kv <- pairs ]

watchPollerLoop :: ServerEnv -> IO ()
watchPollerLoop env = loop
  where
    loop = do
      threadDelay 600000
      rooms <- readTVarIO (seWatchRooms env)
      forM_ (Map.toList rooms) $ \(scKey, rm) -> do
        when (not (Map.null (wrClients rm))) $ do
          let absDir = seRootDir env </> scKey
          newSnap <- scanScenarioJsonTimes absDir
          let oldSnap = wrFiles rm
              changed = diffSnapshots oldSnap newSnap
          when (not (null changed)) $ do
            atomically $ modifyTVar' (seWatchRooms env) $
              Map.adjust (\r -> r { wrFiles = newSnap }) scKey
            eOv <- try (withMVar (seEditorLock env) (\() -> getScenarioOverview scKey))
                     :: IO (Either SomeException (Either EditorError Aeson.Value))
            let (mRev, mHist) = case eOv of
                  Right (Right ovA) ->
                    case parseJson (T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode ovA)))) of
                      Right ovJ ->
                        let rev = jLookup "scenarioRevision" ovJ
                            hs  = case jLookupArr "history" ovJ of
                                    Just (h:_) -> Just h
                                    _          -> Nothing
                        in (fromMaybe JNull rev, fromMaybe JNull hs)
                      Left _ -> (JNull, JNull)
                  _ -> (JNull, JNull)
            now <- getCurrentTime
            let tsStr = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
                payload = JObj
                  [ "type"             .= JStr "scenario_changed"
                  , "scenarioPath"     .= JStr scKey
                  , "changedFiles"     .= JArr (map JStr changed)
                  , "scenarioRevision" .= mRev
                  , "latestHistory"    .= mHist
                  , "timestamp"        .= JStr tsStr
                  ]
            curRooms <- readTVarIO (seWatchRooms env)
            case Map.lookup scKey curRooms of
              Nothing -> return ()
              Just curRm ->
                forM_ (Map.elems (wrClients curRm)) $ \c ->
                  wsSendJson c payload `catch` (\(_ :: SomeException) -> return ())
      loop

diffSnapshots :: Map.Map FilePath UTCTime -> Map.Map FilePath UTCTime -> [FilePath]
diffSnapshots oldM newM =
  let allKeys = Map.keys (Map.union oldM newM)
  in [ k | k <- allKeys, Map.lookup k oldM /= Map.lookup k newM ]
