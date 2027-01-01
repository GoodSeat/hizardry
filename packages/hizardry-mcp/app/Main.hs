module Main where

import PreludeL
import Data.Version (showVersion)
import Paths_hizardry_mcp (version)
import System.Environment (getArgs, lookupEnv)

import qualified BuiltinPictures
import Data.ScenarioLoader (LoadedScenario(..), defaultScenarioPath, loadScenarioFromPath)
import Data.ScenarioPack (defaultPackKey)
import Engine.InCastle (inCastle)
import MCP.Server (McpConfig (..), runMcpServer)

resolveLiveDir :: [String] -> IO (Maybe FilePath)
resolveLiveDir args
  | "--no-live" `elem` args = return Nothing
  | otherwise = case parseArg "--live-dir" args of
      Just dir -> return (Just dir)
      Nothing  -> do
        mEnv <- lookupEnv "HIZARDRY_LIVE_DIR"
        case mEnv of
          Just "" -> return Nothing
          Just d  -> return (Just d)
          Nothing -> return (Just ".hizardry-live")

parseArg :: String -> [String] -> Maybe String
parseArg flag (f : v : _) | f == flag = Just v
parseArg flag (_ : rest)              = parseArg flag rest
parseArg _    []                      = Nothing

main :: IO ()
main = do
  args <- getArgs
  liveDir <- resolveLiveDir args
  fallbackPic <- BuiltinPictures.loadBuiltinPicFn BuiltinPictures.defaultBuiltinPictureDir
  let scPath  = maybe defaultScenarioPath id (parseArg "--scenario" args)
      packKey = maybe defaultPackKey id (parseArg "--key" args)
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
