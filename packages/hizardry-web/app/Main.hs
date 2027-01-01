module Main (main) where

import PreludeL
import Data.Maybe (fromMaybe)
import Data.Version (showVersion)
import Paths_hizardry_web (version)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitSuccess)
import Text.Read (readMaybe)

import qualified BuiltinPictures
import Data.ScenarioLoader (LoadedScenario(..), defaultScenarioPath, loadScenarioFromPath)
import Data.ScenarioPack (defaultPackKey)
import Engine.InCastle (inCastle)
import MCP.Server (McpConfig(..), runMcpServer)
import UI.CuiApp (runCuiCli)
import UI.WebServer (WebServerConfig(..), defaultWebServerConfig, runWebServer)

main :: IO ()
main = do
  rawArgs <- getArgs
  let args = dropWhile (== "--") rawArgs
  case args of
    ("--help" : _) -> printHelp >> exitSuccess
    ("-h"     : _) -> printHelp >> exitSuccess
    ("--cui"  : rest) -> runCuiCli rest
    ("--mcp"  : rest) -> runMcpCli rest
    ("--live" : rest) -> runLiveCli rest
    ("--web"  : rest) -> runWebCli rest
    (flag : _)
      | flag `elem` ["--pack", "--validate", "--list-models", "--test-ai", "--ui-bridge"] ->
          runCuiCli args
    _ -> runWebCli args

printHelp :: IO ()
printHelp = do
  putStrLn "Hizardry Unified Core (Web/WS Server, MCP Live Viewer, CUI Game, MCP Server)"
  putStrLn "Usage:"
  putStrLn "  hizardry-web [--web] [--port PORT] [--host ADDR] [--scenario PATH] [--key KEY] [--root DIR]"
  putStrLn "  hizardry-web --live [--port PORT] [--host ADDR] [--dir LIVE_DIR] [--root DIR]"
  putStrLn "  hizardry-web --cui [--scenario PATH] [--key KEY]"
  putStrLn "  hizardry-web --mcp [--scenario PATH] [--key KEY] [--live-dir DIR | --no-live]"
  putStrLn "  hizardry-web --pack SRC_DIR DST_HIZPACK [KEY]"
  putStrLn "  hizardry-web --validate SCENARIO_PATH"

runWebCli :: [String] -> IO ()
runWebCli args = do
  envPort <- lookupEnv "HIZARDRY_GUI_PORT"
  let mArgPort = parseFlag "--port" args >>= readMaybe
      mEnvPort = envPort >>= readMaybe
      port     = fromMaybe 8780 (mArgPort `orElse` mEnvPort)
      host     = fromMaybe "127.0.0.1" (parseFlag "--host" args)
      sc       = fromMaybe (wscDefaultScenario defaultWebServerConfig) (parseFlag "--scenario" args)
      mKey     = parseFlag "--key" args
      mRoot    = parseFlag "--root" args
  runWebServer defaultWebServerConfig
    { wscPort            = port
    , wscHost            = host
    , wscDefaultScenario = sc
    , wscDefaultKey      = mKey
    , wscRootDir         = mRoot
    , wscServerVer       = showVersion version
    }

runLiveCli :: [String] -> IO ()
runLiveCli args = do
  envPort <- lookupEnv "HIZARDRY_VIEWER_PORT"
  envDir  <- lookupEnv "HIZARDRY_LIVE_DIR"
  let mArgPort = parseFlag "--port" args >>= readMaybe
      mEnvPort = envPort >>= readMaybe
      port     = fromMaybe 8765 (mArgPort `orElse` mEnvPort)
      host     = fromMaybe "127.0.0.1" (parseFlag "--host" args)
      mDir     = parseFlag "--dir" args `orElse` parseFlag "--live-dir" args `orElse` envDir
      mRoot    = parseFlag "--root" args
  runWebServer defaultWebServerConfig
    { wscPort      = port
    , wscHost      = host
    , wscRootDir   = mRoot
    , wscLiveDir   = mDir
    , wscLiveOnly  = True
    , wscServerVer = showVersion version
    }

runMcpCli :: [String] -> IO ()
runMcpCli args = do
  liveDir <- resolveLiveDir args
  fallbackPic <- BuiltinPictures.loadBuiltinPicFn BuiltinPictures.defaultBuiltinPictureDir
  let scPath  = fromMaybe defaultScenarioPath (parseFlag "--scenario" args)
      packKey = fromMaybe defaultPackKey (parseFlag "--key" args)
  runMcpServer McpConfig
    { cfgInitScenario = do
        res <- loadScenarioFromPath inCastle packKey defaultScenarioPath
        case res of
          Left err -> error ("Failed to load default scenario '" ++ defaultScenarioPath ++ "': " ++ err)
          Right ls -> return (loadedScenario ls, loadedInitWorld ls)
    , cfgDefaultScenario = Just scPath
    , cfgDefaultPackKey  = packKey
    , cfgFallbackPic     = fallbackPic
    , cfgServerName      = "hizardry-mcp"
    , cfgServerVer       = showVersion version
    , cfgLiveDir         = liveDir
    }

resolveLiveDir :: [String] -> IO (Maybe FilePath)
resolveLiveDir args
  | "--no-live" `elem` args = return Nothing
  | otherwise = case parseFlag "--live-dir" args of
      Just dir -> return (Just dir)
      Nothing  -> do
        mEnv <- lookupEnv "HIZARDRY_LIVE_DIR"
        case mEnv of
          Just "" -> return Nothing
          Just d  -> return (Just d)
          Nothing -> return (Just ".hizardry-live")

parseFlag :: String -> [String] -> Maybe String
parseFlag flag (k : v : rest)
  | k == flag = Just v
  | otherwise = parseFlag flag (v : rest)
parseFlag _ _ = Nothing

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing  y = y
