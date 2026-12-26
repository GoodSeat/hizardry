module UI.BridgeSpec (spec) where

import PreludeL
import Test.Hspec

import Data.Manifest (emptyAssetManifest, defaultAudioManifest)
import Data.PlayEvent (Input(..))
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath)
import Data.ScenarioPack (defaultPackKey)
import Data.World (InputMode(..), Language(..), UIMode(..), Place(..), World(..), WorldOption(..))
import Engine.InCastle (inCastle)
import MCP.Json (JValue(..), jLookup, jLookupArr, jLookupBool, jLookupInt, jLookupStr)
import UI.Bridge
  ( BridgeConfig(..)
  , BridgeSession(..)
  , initBridgeSession
  , parseClientInput
  , resolvePlaceBackground
  , serializeUiFrame
  , stepBridgeInput
  )

miniCryptBridgeConfig :: BridgeConfig
miniCryptBridgeConfig = BridgeConfig
  { bcInitScenario = do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> error err
        Right ls -> return (loadedScenario ls, loadedInitWorld ls, loadedAssetManifest ls, loadedAudioManifest ls)
  , bcPicOf        = const mempty
  , bcScenarioPath = Just "scenarios/mini_crypt"
  , bcSaveDir      = "savedata"
  , bcServerVer    = "test"
  }

spec :: Spec
spec = describe "Phase 4 UI.Bridge (JSON-RPC UI Frame & Maze Geometry)" $ do
  it "resolves Engine RTP backgrounds for town places when scenario manifest is empty" $ do
    resolvePlaceBackground emptyAssetManifest InCastle
      `shouldBe` Just "res/backgrounds/inCastle.jpg"
    resolvePlaceBackground emptyAssetManifest Gilgamesh'sTavern
      `shouldBe` Just "res/backgrounds/inTavern.jpg"
    resolvePlaceBackground emptyAssetManifest TotalAnnihilation
      `shouldBe` Just "res/backgrounds/annihilation.jpg"

  it "parses client special keys and raw text phrases accurately" $ do
    parseClientInput False "ESC"    `shouldBe` Key "\ESC"
    parseClientInput False "ENTER"  `shouldBe` Key "\n"
    parseClientInput False "SPACE"  `shouldBe` Key " "
    parseClientInput False "CLOCK"  `shouldBe` Clock
    parseClientInput True  "CLOCK"  `shouldBe` Key "CLOCK"

  it "negotiates gui2d capability, emits town frame, and builds 2D perspective mazeView on entry" $ do
    s0 <- initBridgeSession miniCryptBridgeConfig [UICui, UIGui2D] [DirectKey, CursorMenu] (Just 42) False (Just JPN)
    let w0 = bsWorld s0
        s0Pref = s0 { bsWorld = w0 { worldOption = (worldOption w0) { preferredUI = UIGui2D, preferredInput = CursorMenu } } }
    f0 <- serializeUiFrame miniCryptBridgeConfig s0Pref
    (jLookup "resolved" f0 >>= jLookupStr "activeUI")    `shouldBe` Just "gui2d"
    (jLookup "resolved" f0 >>= jLookupStr "activeInput") `shouldBe` Just "cursor_menu"
    (jLookup "visual" f0   >>= jLookupStr "backgroundPath") `shouldBe` Just "res/backgrounds/inCastle.jpg"
    (jLookup "audio" f0 >>= jLookup "bgm" >>= jLookupStr "path") `shouldBe` Just "res/inCastle.mp3"

    -- Form 3-member party (g -> a -> 1 -> 1 -> 1 -> l) and enter B1F Maze (e -> m -> l)
    let keys = ["g", "a", "1", "1", "1", "l", "e", "m", "l"]
    sMaze <- foldM (\acc k -> stepBridgeInput miniCryptBridgeConfig acc (Key k)) s0Pref keys
    fMaze <- serializeUiFrame miniCryptBridgeConfig sMaze
    let mv = jLookup "mazeView" fMaze
    (mv >>= jLookupInt "z") `shouldBe` Just 0
    (mv >>= jLookupBool "isInfinite") `shouldBe` Just False
    let relCount = length <$> (mv >>= jLookupArr "relativeView")
        locCount = length <$> (mv >>= jLookupArr "localCells")
    -- Without light: depth 0..1 (2) * offset -1..1 (3) = 6 relative perspective cells
    relCount `shouldBe` Just 6
    -- Local grid: radius 6 => 13 * 13 = 169 cells around player
    locCount `shouldBe` Just 169
  where
    foldM _ a []     = return a
    foldM f a (x:xs) = f a x >>= \a' -> foldM f a' xs
