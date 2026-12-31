module Main (main) where

import PreludeL
import Data.Maybe (fromMaybe)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitSuccess)
import Text.Read (readMaybe)

import UI.WebServer (WebServerConfig(..), defaultWebServerConfig, runWebServer)

main :: IO ()
main = do
  args <- getArgs
  if "--help" `elem` args || "-h" `elem` args
    then do
      putStrLn "Usage: hizardry-web [--port PORT] [--host ADDR] [--scenario PATH] [--key KEY] [--root DIR]"
      exitSuccess
    else do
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
        }

parseFlag :: String -> [String] -> Maybe String
parseFlag flag (k : v : rest)
  | k == flag = Just v
  | otherwise = parseFlag flag (v : rest)
parseFlag _ _ = Nothing

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing  y = y
