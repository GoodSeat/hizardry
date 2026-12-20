module Main where

import PreludeL
import Data.Version (showVersion)
import Paths_hizardry (version)
import System.Environment (getArgs, lookupEnv)

import Engine.GameAuto (initScenario)
import Engine.InCastle (inCastle)
import MCP.Server (McpConfig (..), runMcpServer)
import qualified SampleScenario.Home as SampleScenario

resolveLiveDir :: [String] -> IO (Maybe FilePath)
resolveLiveDir args
  | "--no-live" `elem` args = return Nothing
  | otherwise = case parseLiveDirArg args of
      Just dir -> return (Just dir)
      Nothing  -> do
        mEnv <- lookupEnv "HIZARDRY_LIVE_DIR"
        case mEnv of
          Just "" -> return Nothing
          Just d  -> return (Just d)
          Nothing -> return (Just ".hizardry-live")
  where
    parseLiveDirArg ("--live-dir" : d : _) = Just d
    parseLiveDirArg (_ : rest)             = parseLiveDirArg rest
    parseLiveDirArg []                     = Nothing

main :: IO ()
main = do
  args <- getArgs
  liveDir <- resolveLiveDir args
  runMcpServer McpConfig
    { cfgInitScenario = do
        (is, iw) <- SampleScenario.initScenario
        let s' = initScenario is inCastle
            s  = SampleScenario.modScenario s'
        return (s, iw)
    , cfgPicOf      = maybe mempty SampleScenario.pic
    , cfgServerName = "hizardry-mcp"
    , cfgServerVer  = showVersion version
    , cfgLiveDir    = liveDir
    }
