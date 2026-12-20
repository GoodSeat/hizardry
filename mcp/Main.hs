module Main where

import PreludeL
import Data.Version (showVersion)
import Paths_hizardry (version)

import Engine.GameAuto (initScenario)
import Engine.InCastle (inCastle)
import MCP.Server (McpConfig (..), runMcpServer)
import qualified SampleScenario.Home as SampleScenario

main :: IO ()
main = runMcpServer McpConfig
  { cfgInitScenario = do
      (is, iw) <- SampleScenario.initScenario
      let s' = initScenario is inCastle
          s  = SampleScenario.modScenario s'
      return (s, iw)
  , cfgPicOf      = maybe mempty SampleScenario.pic
  , cfgServerName = "hizardry-mcp"
  , cfgServerVer  = showVersion version
  }
