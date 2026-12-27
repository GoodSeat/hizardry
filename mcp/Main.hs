module Main where

import PreludeL
import Data.Version (showVersion)
import Paths_hizardry (version)
import System.Environment (getArgs, lookupEnv)

import Data.ScenarioPack (defaultPackKey)
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath, resolveScenarioPic)
import Engine.GameAuto (initScenario)
import Engine.InCastle (inCastle)
import MCP.Server (McpConfig (..), runMcpServer)
import qualified Scenario1.Home as Scenario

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
  let mScPath = parseArg "--scenario" args
      packKey = maybe defaultPackKey id (parseArg "--key" args)
  (initFn, picFn) <- case mScPath of
    Nothing ->
      return
        ( do
            (is, iw) <- Scenario.initScenario
            let s' = initScenario is inCastle
                s  = Scenario.modScenario s'
            return (s, iw)
        , maybe mempty Scenario.pic
        )
    Just scPath -> do
      res <- loadScenarioFromPath inCastle packKey scPath
      case res of
        Left err -> error ("Failed to load external scenario: " ++ err)
        Right ls ->
          return
            ( return (loadedScenario ls, loadedInitWorld ls)
            , resolveScenarioPic (loadedPictureAAs ls) Scenario.pic
            )
  runMcpServer McpConfig
    { cfgInitScenario = initFn
    , cfgPicOf        = picFn
    , cfgServerName   = "hizardry-mcp"
    , cfgServerVer    = showVersion version
    , cfgLiveDir      = liveDir
    }
