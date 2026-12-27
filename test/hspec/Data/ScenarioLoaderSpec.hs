{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioLoaderSpec (spec) where

import PreludeL
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map
import qualified Data.Text as T
import System.Directory (doesFileExist, removeFile)
import Test.Hspec

import Data.Maybe (fromMaybe)
import Data.Primitive
import Data.Maze
import Data.World
import Data.Manifest
import Data.PlayEvent (Event(..), Display(..), Input(..))
import qualified Data.Characters as Chara
import Data.ScenarioPack
import Data.ScenarioLoader
import Engine.GameAuto
import Engine.InCastle (inCastle)

spec :: Spec
spec = describe "Phase 3 External Scenario Loader & Encrypted .hizpack" $ do
  describe "HIZPACK1 encrypted archive codec" $ do
    it "encrypts plaintext secrets, round-trips UTF-8 files, and detects tampering or wrong key" $ do
      let files = Map.fromList
            [ ("scenario.json", T.pack "{\"secret\":\"TOMORROW_DAWN\"}")
            , ("mazes/b1f.json", T.pack "{\"jp\":\"試練の小霊廟\"}")
            ]
          blob = encodeHizpack "my-secret-key" 0x123456789abcdef0 files
      -- Magic header present & secret plaintext NOT visible in encrypted archive!
      BS.take 8 blob `shouldBe` BS8.pack "HIZPACK1"
      BS8.pack "TOMORROW_DAWN" `BS.isInfixOf` blob `shouldBe` False
      -- Valid key decrypts identically
      decodeHizpack "my-secret-key" blob `shouldBe` Right files
      -- Wrong key fails integrity MAC check
      case decodeHizpack "wrong-key" blob of
        Left err -> err `shouldContain` "integrity"
        Right _  -> expectationFailure "Expected failure for wrong key"
      -- 1-byte flip tampers MAC and fails cleanly
      let tampered = BS.take (BS.length blob - 1) blob <> BS.singleton (BS.last blob + 1)
      case decodeHizpack "my-secret-key" tampered of
        Left err -> err `shouldContain` "integrity"
        Right _  -> expectationFailure "Expected failure for tampered archive"

  describe "Loading scenarios/mini_crypt/ (plain directory & encrypted .hizpack)" $ do
    it "loads scenario metadata, capabilities, finite flag-patched B1F, and infinite B2F" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              iw = loadedInitWorld ls
              w0 = initWorld iw 42 False
          scenarioName s `shouldBe` "MiniCrypt"
          loadedWarnings ls `shouldBe` []
          supportedUIModes (scenarioCapabilities (scenarioOption s)) `shouldBe` [UICui, UIGui2D, UIGui3D]
          Map.size (enemies s) `shouldBe` 4
          Map.size (initAllCharacters iw) `shouldBe` 3

          -- Verify dynamic flag_patches on B1F (1,1) N wall: Wall before evf.1=1, Door after!
          case runGameState s w0 (mazes s 0) of
            (Right (Just (_, Just _, mz0)), _) -> faceOf (mz0 (1, 1)) N `shouldBe` Wall
            _ -> expectationFailure "Unexpected B1F maze before flag"

          let wFlag1 = w0 { eventFlags = 0 : 1 : repeat 0 }
          case runGameState s wFlag1 (mazes s 0) of
            (Right (Just (_, Just _, mz1)), _) -> do
              faceOf (mz1 (1, 1)) N `shouldBe` Door
              faceOf (mz1 (1, 2)) S `shouldBe` Door
            _ -> expectationFailure "Unexpected B1F maze after flag"

          -- Verify infinite procedural B2F (size = Nothing, periodic pillars at multiples of 5, override at (5,5))
          case runGameState s w0 (mazes s 1) of
            (Right (Just (_, Nothing, mz2)), _) -> do
              let Grid _ nts10 = mz2 (10, -15)
                  Grid (fn5, _, _, _) nts5 = mz2 (5, 5)
                  Grid _ nts1 = mz2 (1, 2)
              nts10 `shouldBe` [Up]
              fn5   `shouldBe` Wall
              nts5  `shouldBe` [Down]
              nts1  `shouldBe` []
            _ -> expectationFailure "Unexpected infinite B2F maze"

          -- Verify theme & encounter zone resolution
          dtFogColor <$> resolveDungeonTheme (loadedAssetManifest ls) emptyAssetManifest 1 `shouldBe` Just "#e8eef5"
          encountMap s (1, 1, 0) `shouldBe` Just (4, [EnemyID 1])
          encountMap s (3, 3, 0) `shouldBe` Just (5, [EnemyID 1, EnemyID 2])

    it "packs scenarios/mini_crypt into an encrypted .hizpack and loads it identically" $ do
      let tmpPack = "mini_crypt.spec.hizpack"
      pkRes <- packDirectoryToHizpack defaultPackKey "scenarios/mini_crypt" tmpPack
      case pkRes of
        Left err -> expectationFailure err
        Right cnt -> cnt `shouldSatisfy` (>= 10)
      rawBlob <- BS.readFile tmpPack
      -- Plaintext Japanese title / spoiler text should NOT appear in .hizpack!
      BS8.pack "MiniCrypt" `BS.isInfixOf` rawBlob `shouldBe` False
      loadRes <- loadScenarioFromPath inCastle defaultPackKey tmpPack
      ex <- doesFileExist tmpPack
      if ex then removeFile tmpPack else return ()
      case loadRes of
        Left err -> expectationFailure err
        Right ls -> do
          scenarioName (loadedScenario ls) `shouldBe` "MiniCrypt"
          loadedWarnings ls `shouldBe` []
          Map.size (enemies (loadedScenario ls)) `shouldBe` 4

    it "round-trips binary assets (PNG/JPG) losslessly inside encrypted .hizpack via base64" $ do
      let sampleBytes = BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0xff, 0xfe, 0x42]
          encoded = encodeBase64 sampleBytes
      decodeBase64 encoded `shouldBe` Right sampleBytes
      let files = Map.fromList [("pictures/1306.png", T.pack ("__HIZ_B64__:" ++ encoded))]
          blob = encodeHizpack defaultPackKey 0x9988776655443322 files
          tmpPack = "binary_asset.spec.hizpack"
      BS.writeFile tmpPack blob
      stRes <- openHizpackStore defaultPackKey tmpPack
      ex <- doesFileExist tmpPack
      if ex then removeFile tmpPack else return ()
      case stRes of
        Left err -> expectationFailure err
        Right st -> do
          r <- packReadFile st "pictures/1306.png"
          r `shouldBe` Right sampleBytes

  describe "Phase 5 Externalized Scenario 1 (scenarios/echoes_of_the_endless/)" $ do
    it "loads all 7 floors, 115 enemies, B1F dynamic gates, B3F 50x30, and infinite B6F solid pillars" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/echoes_of_the_endless"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              iw = loadedInitWorld ls
              w0 = initWorld iw 7 False
          scenarioName s `shouldBe` "EchoesOfTheEndless"
          loadedWarnings ls `shouldBe` []
          supportedUIModes (scenarioCapabilities (scenarioOption s)) `shouldBe` [UICui, UIGui2D, UIGui3D]
          Map.size (enemies s) `shouldBe` 115
          Map.size (initAllCharacters iw) `shouldBe` 6

          -- B1F Gareth gate (14,15) N wall opens when evf.1 >= 1
          case runGameState s w0 (mazes s 0) of
            (Right (Just (_, Just ((-10, -2), (28, 22)), mz0)), _) ->
              faceOf (mz0 (14, 15)) N `shouldBe` Wall
            _ -> expectationFailure "Unexpected B1F maze"
          let wGareth = w0 { eventFlags = 0 : 1 : repeat 0 }
          case runGameState s wGareth (mazes s 0) of
            (Right (Just (_, _, mz1)), _) -> do
              faceOf (mz1 (14, 15)) N `shouldBe` Door
              faceOf (mz1 (14, 16)) S `shouldBe` Door
            _ -> expectationFailure "Unexpected B1F maze with evf.1=1"

          -- B3F Grand 50x30 maze bounds
          case runGameState s w0 (mazes s 2) of
            (Right (Just (_, Just ((-20, -15), (50, 30)), _)), _) -> return ()
            _ -> expectationFailure "Expected B3F 50x30 bounds"

          -- B6F Infinite Boundless Field of Memory (periodic solid Stone pillars + landmarks)
          case runGameState s w0 (mazes s 5) of
            (Right (Just (_, Nothing, mz6)), _) -> do
              let Grid _ ntsPillar = mz6 (5, 5)
                  Grid _ ntsOrigin = mz6 (0, 0)
                  Grid _ ntsGate   = mz6 (12, -7)
              ntsPillar `shouldBe` [Stone]
              ntsOrigin `shouldBe` [Up]
              ntsGate   `shouldBe` [Down]
            _ -> expectationFailure "Unexpected infinite B6F maze"

          -- B6F ethereal mist theme
          dtFogColor <$> resolveDungeonTheme (loadedAssetManifest ls) emptyAssetManifest 5
            `shouldBe` Just "#dde5ef"

          -- Castle return ending hook present and triggers cleanly on Item 227 / 228
          castleReturnEvent s `shouldBe` Just (GameEventID 101100)
          let evMsg (General d) = fromMaybe "" (messageBox d)
              evMsg _           = ""
              stepUntilMsg sc w gm =
                let (ev, w1, nxt) = stepGame sc w gm
                in case ev of
                     SaveGame _ _ -> stepUntilMsg sc w1 (nxt Clock)
                     _            -> (ev, w1, nxt)
              c1 = initAllCharacters iw Map.! CharacterID 1
              withPartyItem iid wBase =
                let cur = allCharacters wBase Map.! CharacterID 1
                in wBase
                  { party = [CharacterID 1]
                  , allCharacters = Map.insert (CharacterID 1)
                      (cur { Chara.items = Chara.items cur ++ [ItemInf (ItemID iid) True] })
                      (allCharacters wBase)
                  }
          -- Without clear item: lands directly on Castle menu without ending
          let (evPlain, _, _) = stepUntilMsg s (w0 { party = [CharacterID 1] }) inCastle
          evMsg evPlain `shouldContain` "ギルガメッシュ"
          -- With Dawn Crest (227): triggers Normal Ending ceremony, sets evf.40 = 1, bestows title
          let finishEnding sc w gm = go (0 :: Int) w gm
                where
                  go n wc g
                    | n > 30 = wc
                    | otherwise =
                        let (ev, w1, nxt) = stepUntilMsg sc wc g
                        in if "ギルガメッシュ" `elem` words (evMsg ev) || "ギルガメッシュの酒場" `T.isInfixOf` T.pack (evMsg ev)
                             then w1
                             else go (n + 1) w1 (nxt (Key " "))
          let (evNorm, wNorm0, _) = stepUntilMsg s (withPartyItem 227 w0) inCastle
          evMsg evNorm `shouldContain` "夜明けの証"
          (eventFlags wNorm0 !! 40) `shouldBe` 1
          let wNorm = finishEnding s (withPartyItem 227 w0) inCastle
          Chara.titles (allCharacters wNorm Map.! CharacterID 1) `shouldBe` ["夜明けの守護者"]
          -- With Astral Chime (228) even after evf.40=1: triggers True Ending, sets evf.40 = 2, bestows title
          let (evTrue, wTrue0, _) = stepUntilMsg s (withPartyItem 228 wNorm) inCastle
          evMsg evTrue `shouldContain` "星鐘の響き"
          (eventFlags wTrue0 !! 40) `shouldBe` 2
          let wTrue = finishEnding s (withPartyItem 228 wNorm) inCastle
          Chara.titles (allCharacters wTrue Map.! CharacterID 1) `shouldBe` ["夜明けの守護者", "星鐘の解放者"]
          -- Subsequent castle entry with evf.40=2: does NOT re-trigger ending
          let (evAfter, _, _) = stepUntilMsg s wTrue inCastle
          evMsg evAfter `shouldContain` "ギルガメッシュ"

    it "packs scenarios/echoes_of_the_endless into an encrypted .hizpack and reloads cleanly" $ do
      let tmpPack = "echoes.spec.hizpack"
      pkRes <- packDirectoryToHizpack defaultPackKey "scenarios/echoes_of_the_endless" tmpPack
      case pkRes of
        Left err -> expectationFailure err
        Right cnt -> cnt `shouldSatisfy` (>= 16)
      loadRes <- loadScenarioFromPath inCastle defaultPackKey tmpPack
      ex <- doesFileExist tmpPack
      if ex then removeFile tmpPack else return ()
      case loadRes of
        Left err -> expectationFailure err
        Right ls -> do
          scenarioName (loadedScenario ls) `shouldBe` "EchoesOfTheEndless"
          loadedWarnings ls `shouldBe` []
          Map.size (enemies (loadedScenario ls)) `shouldBe` 115
