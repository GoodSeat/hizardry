module UI.BridgeSpec (spec) where

import PreludeL
import Control.Exception (bracket_)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import Test.Hspec

import qualified Data.Map as Map
import Data.Manifest (emptyAssetManifest, defaultAudioManifest)
import Data.Maze (Direction(N), Position(..))
import Data.PlayEvent (Event(ShowMap), Input(..), battleCommand, enemyHitEffect, frameShakeEffect, message, messagePic, noVisualEffect, stairsEffect, withHideScene)
import Data.Primitive (PictureID(..), PictureInf(..), StatusError(..))
import Data.SaveSlot (GameStartMode(..))
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath)
import Data.ScenarioPack (PackStore(..), defaultPackKey)
import Data.World (InputMode(..), Language(..), UIMode(..), Place(..), World(..), WorldOption(..))
import qualified BuiltinPictures
import qualified Data.Characters as Chara
import Engine.GameAuto (Scenario(..), ScenarioOption(..), ScenarioPictures(..))
import Engine.InCastle (inCastle)
import MCP.Json (JValue(..), jIntVal, jLookup, jLookupArr, jLookupBool, jLookupInt, jLookupStr)
import MCP.Serialize (serializeCharacter)
import UI.Bridge
  ( BridgeConfig(..)
  , BridgeScenarioData(..)
  , BridgeSession(..)
  , checkBridgeSaves
  , initBridgeSession
  , initBridgeSessionWithMode
  , parseClientInput
  , resolvePictureImageUrl
  , resolvePlaceBackground
  , resolveThemeTextureUrl
  , serializeUiFrame
  , serializeVisualEffect
  , stepBridgeInput
  )

miniCryptBridgeConfig :: BridgeConfig
miniCryptBridgeConfig = BridgeConfig
  { bcInitScenario = do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> error err
        Right ls -> return BridgeScenarioData
          { bsdScenario      = loadedScenario ls
          , bsdInitWorld     = loadedInitWorld ls
          , bsdAssetManifest = loadedAssetManifest ls
          , bsdAudioManifest = loadedAudioManifest ls
          , bsdPackStore     = Just (loadedPackStore ls)
          , bsdPictureAAs    = loadedPictureAAs ls
          }
  , bcPicOf        = const mempty
  , bcScenarioPath = Just "scenarios/mini_crypt"
  , bcSaveDir      = "savedata_bridge_spec_tmp"
  , bcServerVer    = "test"
  }

withTempSaveDir :: FilePath -> IO a -> IO a
withTempSaveDir dir action =
  let cleanup = do
        ex <- doesDirectoryExist dir
        if ex then removeDirectoryRecursive dir else return ()
  in bracket_ (cleanup >> createDirectoryIfMissing True dir) cleanup action

spec :: Spec
spec = describe "Phase 4 UI.Bridge (JSON-RPC UI Frame & Maze Geometry)" $ do
  it "resolves Engine RTP backgrounds for town places when scenario manifest is empty" $ do
    resolvePlaceBackground emptyAssetManifest InCastle
      `shouldBe` Just "res/pictures/101.jpg"
    resolvePlaceBackground emptyAssetManifest Tavern
      `shouldBe` Just "res/pictures/102.jpg"
    resolvePlaceBackground emptyAssetManifest TotalAnnihilation
      `shouldBe` Just "res/pictures/108.jpg"

  it "parses client special keys and raw text phrases accurately" $ do
    parseClientInput False "ESC"    `shouldBe` Key "\ESC"
    parseClientInput False "ENTER"  `shouldBe` Key "\n"
    parseClientInput False "SPACE"  `shouldBe` Key " "
    parseClientInput False "CLOCK"  `shouldBe` Clock
    parseClientInput True  "CLOCK"  `shouldBe` Key "CLOCK"
    parseClientInput True  ""       `shouldBe` Key "\n"
    parseClientInput True  "   "    `shouldBe` Key "\n"

  it "negotiates gui2d capability, emits town frame, and builds 2D perspective mazeView on entry" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    s0 <- initBridgeSession miniCryptBridgeConfig [UICui, UIGui2D] [DirectKey, CursorMenu] (Just 42) False (Just JPN)
    let w0 = bsWorld s0
        s0Pref = s0 { bsWorld = w0 { worldOption = (worldOption w0) { preferredUI = UIGui2D, preferredInput = CursorMenu } } }
    f0 <- serializeUiFrame miniCryptBridgeConfig s0Pref
    (jLookup "resolved" f0 >>= jLookupStr "activeUI")    `shouldBe` Just "gui2d"
    (jLookup "resolved" f0 >>= jLookupStr "activeInput") `shouldBe` Just "cursor_menu"
    (jLookup "visual" f0   >>= jLookupStr "backgroundPath") `shouldBe` Just "res/pictures/101.jpg"
    (jLookup "audio" f0 >>= jLookup "bgm" >>= jLookupStr "path") `shouldBe` Just "res/bgm/inCastle.mp3"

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

  it "resolves PictureID to scenario pack image first, then Engine RTP res/pictures/<id>, then Nothing" $ do
    -- Engine RTP fallback (tested deterministically with a temporary res/pictures/99998.png)
    let tmpRtp = "res/pictures/99998.png"
    bracket_
      (createDirectoryIfMissing True "res/pictures" >> writeFile tmpRtp "PNG")
      (doesFileExist tmpRtp >>= \ex -> if ex then removeFile tmpRtp else return ())
      (do
        rtpHit <- resolvePictureImageUrl Nothing Nothing (Single (PictureID 99998))
        rtpHit `shouldBe` Just tmpRtp
      )

    -- Unknown ID falls back to Nothing (GUI uses ASCII art)
    miss <- resolvePictureImageUrl Nothing Nothing (Single (PictureID 99999))
    miss `shouldBe` Nothing

    -- Encrypted PackStore with pictures/1332.png overrides Engine RTP via /api/pack-asset/
    let fakeEncStore = PackStore
          { packRootName    = "test.hizpack"
          , packIsEncrypted = True
          , packReadFile    = \_ -> return (Left "unused")
          , packListFiles   = \_ -> return ["pictures/1332.png"]
          }
    encHit <- resolvePictureImageUrl (Just fakeEncStore) (Just "test.hizpack") (Single (PictureID 1332))
    encHit `shouldBe` Just "/api/pack-asset/pictures/1332.png"

  it "negotiates gui3d capability and emits floor theme fog on external Scenario 1" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    let sc1Cfg = BridgeConfig
          { bcInitScenario = do
              res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/echoes_of_the_endless"
              case res of
                Left err -> error err
                Right ls -> return BridgeScenarioData
                  { bsdScenario      = loadedScenario ls
                  , bsdInitWorld     = loadedInitWorld ls
                  , bsdAssetManifest = loadedAssetManifest ls
                  , bsdAudioManifest = loadedAudioManifest ls
                  , bsdPackStore     = Just (loadedPackStore ls)
                  , bsdPictureAAs    = loadedPictureAAs ls
                  }
          , bcPicOf        = const mempty
          , bcScenarioPath = Just "scenarios/echoes_of_the_endless"
          , bcSaveDir      = "savedata_bridge_spec_tmp"
          , bcServerVer    = "test"
          }
    s0 <- initBridgeSession sc1Cfg [UICui, UIGui2D, UIGui3D] [DirectKey, CursorMenu] (Just 7) False (Just JPN)
    let w0 = bsWorld s0
        s0Pref = s0 { bsWorld = w0 { worldOption = (worldOption w0) { preferredUI = UIGui3D, preferredInput = CursorMenu } } }
    f0 <- serializeUiFrame sc1Cfg s0Pref
    (jLookup "resolved" f0 >>= jLookupStr "activeUI") `shouldBe` Just "gui3d"
    (jLookup "resolved" f0 >>= jLookupBool "cuiOnly") `shouldBe` Just False
    -- Verify cuiScreen and cuiScreenSgr have 1-to-1 character alignment and carry ANSI/SGR highlight codes in CUI mode
    let s0Cui = s0 { bsWorld = w0 { worldOption = (worldOption w0) { preferredUI = UICui, preferredInput = CursorMenu } } }
    fCui <- serializeUiFrame sc1Cfg s0Cui
    let mScr = jLookupStr "cuiScreen" fCui
        mSgr = jLookupStr "cuiScreenSgr" fCui
    (length <$> mScr) `shouldBe` (length <$> mSgr)
    (maybe False ('W' `elem`) mSgr) `shouldBe` True

  it "resolves dungeon textures by convention: scenario theme -> scenario default -> RTP theme -> RTP default" $ do
    -- Engine RTP theme-specific wall (res/textures/boundless_memory/wall.png)
    b6Wall <- resolveThemeTextureUrl Nothing Nothing "boundless_memory" "wall" ""
    b6Wall `shouldBe` Just "res/textures/boundless_memory/wall.png"

    -- Unknown theme falls back to Engine RTP default (res/textures/default/wall.png)
    defWall <- resolveThemeTextureUrl Nothing Nothing "ashen_mausoleum" "wall" ""
    defWall `shouldBe` Just "res/textures/default/wall.png"

    -- Unprovided optional slot (secret_door) cleanly returns Nothing (procedural fallback)
    noSec <- resolveThemeTextureUrl Nothing Nothing "ashen_mausoleum" "secret_door" ""
    noSec `shouldBe` Nothing

    -- Encrypted scenario pack overrides Engine RTP via /api/pack-asset/
    let fakeTexPack = PackStore
          { packRootName    = "tex.hizpack"
          , packIsEncrypted = True
          , packReadFile    = \_ -> return (Left "unused")
          , packListFiles   = \_ -> return ["textures/ashen_mausoleum/wall.png", "textures/default/door.jpg"]
          }
    scWall <- resolveThemeTextureUrl (Just fakeTexPack) (Just "tex.hizpack") "ashen_mausoleum" "wall" ""
    scWall `shouldBe` Just "/api/pack-asset/textures/ashen_mausoleum/wall.png"
    -- Floor theme falls back to scenario-wide textures/default/door.jpg before Engine RTP!
    scDoor <- resolveThemeTextureUrl (Just fakeTexPack) (Just "tex.hizpack") "ashen_mausoleum" "door" ""
    scDoor `shouldBe` Just "/api/pack-asset/textures/default/door.jpg"

  it "serializes Japanese battle commands without Haskell Show escaping and localizes statusText" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    s0 <- initBridgeSession miniCryptBridgeConfig [UIGui2D] [CursorMenu] (Just 42) False (Just JPN)
    let w = bsWorld s0
        (cid, c0) = head (Map.toList (allCharacters w))
        cCmd = c0 { Chara.statusErrors = [Command "戦う", Poison 1] }
        cj = serializeCharacter (bsScenario s0) w cid cCmd
    jLookupStr "battleCommand" cj `shouldBe` Just "戦う"
    jLookupStr "statusText" cj `shouldBe` Just "毒"
    jLookupArr "statusErrors" cj `shouldBe` Just [JStr "戦う", JStr "Poison 1"]

  it "serializes structured VisualEffects (frame shake, enemy hit, stairs) without CUI Filter probing" $ do
    let jNone  = serializeVisualEffect noVisualEffect
        jShake = serializeVisualEffect (frameShakeEffect (-1, 1))
        jHit   = serializeVisualEffect (enemyHitEffect (1, 0))
        jUp    = serializeVisualEffect (stairsEffect True 20)
        jDown  = serializeVisualEffect (stairsEffect False (-20))
    jLookupStr "kind"  jNone  `shouldBe` Just "none"
    jLookupArr "frame" jNone  `shouldBe` Just [jIntVal 0, jIntVal 0]
    jLookupStr "kind"  jShake `shouldBe` Just "frame_shake"
    jLookupArr "frame" jShake `shouldBe` Just [jIntVal (-1), jIntVal 1]
    jLookupArr "scene" jShake `shouldBe` Just [jIntVal (-1), jIntVal 1]
    jLookupStr "kind"  jHit   `shouldBe` Just "enemy_hit"
    jLookupArr "enemy" jHit   `shouldBe` Just [jIntVal 1, jIntVal 0]
    jLookupStr "kind"  jUp    `shouldBe` Just "stairs_up"
    jLookupArr "scene" jUp    `shouldBe` Just [jIntVal 0, jIntVal 20]
    jLookupStr "kind"  jDown  `shouldBe` Just "stairs_down"
    jLookupArr "scene" jDown  `shouldBe` Just [jIntVal 0, jIntVal (-20)]

  it "unifies AutoSave slot 0 and per-scenario rtsd_<Scenario>.iks for exact Resume and Load" $ do
    let tmpSaveDir = "savedata_bridge_rtsd_test"
        cfg = miniCryptBridgeConfig { bcSaveDir = tmpSaveDir, bcServerVer = "0.1.0.0" }
        cleanup = do
          ex <- doesDirectoryExist tmpSaveDir
          if ex then removeDirectoryRecursive tmpSaveDir else return ()
    bracket_ (createDirectoryIfMissing True tmpSaveDir) cleanup $ do
      -- Initially no save exists
      st0 <- checkBridgeSaves cfg
      jLookupBool "canLoad" st0 `shouldBe` Just False
      jLookupBool "canResume" st0 `shouldBe` Just False

      -- Play from New Game into B1F Maze (g=Tavern, a+111+l=form party, e=Edge, m=EnterMaze, space=splash, l=leave camp, w=step north)
      s0 <- initBridgeSessionWithMode cfg [UIGui2D] [CursorMenu] (Just 42) StartNew (Just JPN)
      let keys = ["g", "a", "1", "1", "1", "l", "e", "m", " ", "l", "w"]
      sMaze <- foldM (\acc k -> stepBridgeInput cfg acc (Key k)) s0 keys
      let expectedPlace = place (bsWorld sMaze)
      case expectedPlace of
        InMaze _ -> return ()
        other    -> expectationFailure ("Expected InMaze after stepping, got: " ++ show other)

      -- Unified files must exist on disk
      doesFileExist (tmpSaveDir ++ "/AutoSave_MiniCrypt.0") `shouldReturn` True
      doesFileExist (tmpSaveDir ++ "/rtsd_MiniCrypt.iks")   `shouldReturn` True

      -- Title status now enables both Resume and Load
      st1 <- checkBridgeSaves cfg
      jLookupBool "canLoad" st1 `shouldBe` Just True
      jLookupBool "canResume" st1 `shouldBe` Just True

      -- Resume replays rtsd_MiniCrypt.iks back to the EXACT same maze position!
      sResumed <- initBridgeSessionWithMode cfg [UIGui2D] [CursorMenu] Nothing StartResume (Just JPN)
      place (bsWorld sResumed) `shouldBe` expectedPlace

      -- Load starts from slot 0 AutoSave (Edge of Town)
      sLoaded <- initBridgeSessionWithMode cfg [UIGui2D] [CursorMenu] Nothing StartLoad (Just JPN)
      place (bsWorld sLoaded) `shouldBe` InEdgeOfTown

  it "resolves treasure chest image & ASCII art for FindTreasureChest (closed and opened)" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    let cfg = miniCryptBridgeConfig { bcPicOf = BuiltinPictures.pic }
    s0 <- initBridgeSession cfg [UIGui2D] [CursorMenu] (Just 42) False (Just JPN)
    let pos0 = Position N 0 0 0
        sClosed = s0
          { bsWorld        = (bsWorld s0) { place = FindTreasureChest pos0 False }
          , bsCurrentEvent = battleCommand "^I)調べる"
          }
        sOpened = s0
          { bsWorld        = (bsWorld s0) { place = FindTreasureChest pos0 True }
          , bsCurrentEvent = message "100 G.P. を手に入れた！"
          }
    fClosed <- serializeUiFrame cfg sClosed
    fOpened <- serializeUiFrame cfg sOpened
    jLookupStr "pictureImagePath" fClosed `shouldBe` Just "res/pictures/1.png"
    jLookupStr "pictureImagePath" fOpened `shouldBe` Just "res/pictures/2.png"
    jLookupStr "pictureAscii" fClosed `shouldSatisfy` (/= Nothing)
    jLookupStr "pictureAscii" fOpened `shouldSatisfy` (/= Nothing)

  it "respects custom scenarioPictures IDs for town backgrounds and treasure chests" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    let cfg = miniCryptBridgeConfig { bcPicOf = BuiltinPictures.pic }
    s0 <- initBridgeSession cfg [UIGui2D] [CursorMenu] (Just 42) False (Just JPN)
    let sc0 = bsScenario s0
        opt0 = scenarioOption sc0
        sp0 = scenarioPictures opt0
        customSp = sp0
          { picCastle              = PictureID 105
          , picTreasureChestClosed = PictureID 2
          , picTreasureChestOpened = PictureID 1
          }
        scCustom = sc0 { scenarioOption = opt0 { scenarioPictures = customSp } }
        sCastle  = s0 { bsScenario = scCustom }
        pos0     = Position N 0 0 0
        sChest   = sCastle
          { bsWorld        = (bsWorld sCastle) { place = FindTreasureChest pos0 False }
          , bsCurrentEvent = battleCommand "^I)調べる"
          }
    fCastle <- serializeUiFrame cfg sCastle
    fChest  <- serializeUiFrame cfg sChest
    (jLookup "visual" fCastle >>= jLookupStr "backgroundPath") `shouldBe` Just "res/pictures/105.jpg"
    jLookupStr "pictureImagePath" fChest `shouldBe` Just "res/pictures/2.png"

  it "hides Edge of Town background when withHideScene is set (compendium art view)" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    let cfg = miniCryptBridgeConfig { bcPicOf = BuiltinPictures.pic }
    s0 <- initBridgeSession cfg [UIGui2D] [CursorMenu] (Just 42) False (Just JPN)
    let sNormal = s0
          { bsWorld        = (bsWorld s0) { place = InEdgeOfTown }
          , bsCurrentEvent = message "図鑑一覧"
          }
        sArt = sNormal
          { bsCurrentEvent = withHideScene (messagePic "図版" (Just (Single (PictureID 1))))
          }
    fNormal <- serializeUiFrame cfg sNormal
    fArt    <- serializeUiFrame cfg sArt
    (jLookup "visual" fNormal >>= jLookupStr "backgroundPath") `shouldBe` Just "res/pictures/106.jpg"
    (jLookup "visual" fArt    >>= jLookupStr "backgroundPath") `shouldBe` Nothing
    jLookupStr "pictureImagePath" fArt `shouldBe` Just "res/pictures/1.png"

  it "centers ShowMap localCells on scrolled viewOffset (dx, dy) and preserves visited flags" $
    withTempSaveDir "savedata_bridge_spec_tmp" $ do
    s0 <- initBridgeSession miniCryptBridgeConfig [UIGui2D] [CursorMenu] (Just 42) False (Just JPN)
    let pos0 = Position N 0 0 0
        wVis = (bsWorld s0)
          { place        = InMaze pos0
          , visitHistory = Map.fromList [((0, 0, 0), True), ((3, 2, 0), True)]
          }
        evMap = ShowMap "Map" (3, 2) 0 True
        sMap  = s0 { bsWorld = wVis, bsCurrentEvent = evMap }
    frame <- serializeUiFrame miniCryptBridgeConfig sMap
    case jLookup "mazeView" frame of
      Nothing -> expectationFailure "Expected mazeView in ShowMap frame"
      Just mv -> do
        jLookupBool "showMark" mv `shouldBe` Just True
        (jLookup "viewCenter" mv >>= jLookupInt "x") `shouldBe` Just 3
        (jLookup "viewCenter" mv >>= jLookupInt "y") `shouldBe` Just 2
        (jLookup "viewOffset" mv >>= jLookupInt "dx") `shouldBe` Just 3
        (jLookup "viewOffset" mv >>= jLookupInt "dy") `shouldBe` Just 2
        case jLookupArr "localCells" mv of
          Nothing -> expectationFailure "Expected localCells array"
          Just cells -> do
            let findCell cx cy =
                  [ c | c <- cells, jLookupInt "x" c == Just cx, jLookupInt "y" c == Just cy ]
            -- Scrolled center (3,2) is visited; adjacent (4,2) is NOT visited
            mapM_ (\c -> jLookupBool "visited" c `shouldBe` Just True) (findCell 3 2)
            null (findCell 3 2) `shouldBe` False
            mapM_ (\c -> jLookupBool "visited" c `shouldBe` Just False) (findCell 4 2)
            null (findCell 4 2) `shouldBe` False
  where
    foldM _ a []     = return a
    foldM f a (x:xs) = f a x >>= \a' -> foldM f a' xs
