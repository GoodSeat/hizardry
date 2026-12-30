module Engine.ModularCoreSpec (spec) where

import PreludeL
import qualified Data.Map as Map
import Test.Hspec

import Data.Primitive (EnemyID(..))
import Data.Maze (Position(..), Direction(..))
import Data.PlayEvent
import Data.World
import Data.Manifest
import Data.ScenarioPack (openDirectoryStore)
import UI.SoundControl (makeAudioResolver, resolveAudioPath, resolveTitleAudioFile)
import Engine.GameAuto
import UI.CuiRender (highlightCursorInText)

spec :: Spec
spec = describe "Phase 2 Modular Core (Capabilities, MenuOptions, Manifests)" $ do
  describe "Capability negotiation" $ do
    it "restricts CUI-only scenarios to UICui even if player prefers UIGui3D" $ do
      let cuiOnly = defaultCapabilities { supportedUIModes = [UICui], defaultUIMode = UICui }
      resolveUIMode cuiOnly [UICui, UIGui2D, UIGui3D] UIGui3D `shouldBe` UICui

    it "honors player UI preference when supported by both scenario and frontend" $ do
      let allUI = defaultCapabilities
            { supportedUIModes = [UICui, UIGui2D, UIGui3D]
            , defaultUIMode    = UIGui2D
            }
      resolveUIMode allUI [UICui, UIGui2D, UIGui3D] UIGui3D `shouldBe` UIGui3D
      -- Falls back to defaultUIMode if frontend doesn't support 3D
      resolveUIMode allUI [UICui, UIGui2D] UIGui3D `shouldBe` UIGui2D

    it "negotiates DirectKey vs CursorMenu cleanly" $ do
      resolveInputMode defaultCapabilities [DirectKey, CursorMenu] CursorMenu `shouldBe` CursorMenu
      resolveInputMode defaultCapabilities [DirectKey] CursorMenu `shouldBe` DirectKey

  describe "Structured MenuOption extraction" $ do
    it "extracts labeled options and default '*' from battle command text" $ do
      let txt = "FIG1 の行動\n\n^F)戦う`*\n^P)防御\n^U)アイテム\n^R)逃げる\n"
          opts = extractMenuOptionsFromText txt [("f", True), ("p", True), ("u", True), ("r", True)]
      opts `shouldBe`
        [ MenuOption "f" "戦う"     True True
        , MenuOption "p" "防御"     True False
        , MenuOption "u" "アイテム" True False
        , MenuOption "r" "逃げる"   True False
        ]

    it "preserves disabled flag and generates numeric target options" $ do
      let txt = "^#)選択\n^L)離れる `[`E`S`C`]"
          opts = extractMenuOptionsFromText txt [("1", True), ("2", False), ("l", True)]
      opts `shouldBe`
        [ MenuOption "1" "#1"   True  True
        , MenuOption "2" "#2"   False False
        , MenuOption "l" "離れる" True  False
        ]

    it "sets PromptMenu on Display via attachMenuFromKeys" $ do
      let ev = attachMenuFromKeys [("g", True), ("a", True)] (message "^G)酒場\n^A)宿屋")
      case eventDisplay ev of
        Nothing -> expectationFailure "Expected Display"
        Just d  -> do
          promptMode d `shouldBe` PromptMenu
          map optKey (menuOptions d) `shouldBe` ["g", "a"]

    it "highlights selected option key in CUI text without mangling other lines" $ do
      let txt = "^G)酒場\n^A)宿屋\n"
      highlightCursorInText "a" txt `shouldBe` "^G)酒場\n`>^A)宿屋\n"

    it "orders options in visual display order even when key transitions are scrambled" $ do
      let txt = "^A)加える\n^R)外す\n^L)離れる\n"
          opts = extractMenuOptionsFromText txt [("l", True), ("r", True), ("a", True)]
      map optKey opts `shouldBe` ["a", "r", "l"]

    it "extracts and highlights (^Y/^N) shorthand prompts cleanly" $ do
      let txt = "アストリアへ続く上り階段がある。\n登りますか？\n\n(^Y/^N)"
          opts = extractMenuOptionsFromText txt [("y", True), ("n", True)]
      map optKey opts `shouldBe` ["y", "n"]
      highlightCursorInText "y" txt `shouldBe` "アストリアへ続く上り階段がある。\n登りますか？\n\n(`>^Y/^N)"
      highlightCursorInText "n" txt `shouldBe` "アストリアへ続く上り階段がある。\n登りますか？\n\n(^Y/`>^N)"

    it "does not jump #6 cursor into (^1~^6) range text and keeps numeric targets before cancel" $ do
      let txt = "対象とする味方を選択 (^1~^6)\n\n^C)キャンセル `[`E`S`C`]"
          opts = extractMenuOptionsFromText txt [("c", True), ("1", True), ("2", True), ("3", True), ("4", True), ("5", True), ("6", True)]
      map optKey opts `shouldBe` ["1", "2", "3", "4", "5", "6", "c"]
      highlightCursorInText "6" txt `shouldBe` txt

    it "extracts single-option menu (e.g. Inn ^W)起きる) on skippable WaitClock prompt" $ do
      let ev = attachMenuFromKeys [("w", True)] (messageTime (-1000) "FIG1 は寝ています。\n\n^W)起きる `[`E`S`C`]" Nothing)
      case eventDisplay ev of
        Nothing -> expectationFailure "Expected Display"
        Just d  -> do
          promptMode d `shouldBe` PromptWait
          map optKey (menuOptions d) `shouldBe` ["w"]
          highlightCursorInText "w" (maybe "" id (messageBox d))
            `shouldBe` "FIG1 は寝ています。\n\n`>^W)起きる `[`E`S`C`]"

    it "extracts and highlights spellbook ^A`)spell entries while skipping ^A~^Z) range" $ do
      let txt = "魔術呪文\n LV1:  ^A`)halito ^B`)katino\n呪文の選択:\n  ^A~^Z)説明を見る  ^L)離れる `[`E`S`C`]"
          opts = extractMenuOptionsFromText txt [("l", True), ("a", True), ("b", True)]
      opts `shouldBe`
        [ MenuOption "a" "halito" True False
        , MenuOption "b" "katino" True False
        , MenuOption "l" "離れる" True False
        ]
      highlightCursorInText "b" " LV1:  ^A`)halito ^B`)katino"
        `shouldBe` " LV1:  ^A`)halito`>^B`)katino"

    it "extracts and highlights ^/) direct-input and ^-) cancel menu tokens" $ do
      let txt = "Select trap (1/2)\n^1)Poison Needle\n^9)Prev  ^0)Next  ^/)Type Name  ^-)Leave `[`E`S`C`]"
          opts = extractMenuOptionsFromText txt [("1", True), ("9", False), ("0", True), ("/", True), ("-", True)]
      map optKey opts `shouldBe` ["1", "9", "0", "/", "-"]
      optEnabled (opts !! 1) `shouldBe` False
      highlightCursorInText "/" txt `shouldContain` "`>^/)Type Name"
      highlightCursorInText "-" txt `shouldContain` "`>^-)Leave"

  describe "Visual & Audio Manifest with RTP fallback" $ do
    it "resolves scenario floor/boss/event BGM overrides and falls back to RTP defaults" $ do
      let scAudio = AudioManifest
            { audBgmDefaults   = Map.empty
            , audBgmMazeFloors = Map.fromList [(5, BgmSpec "audio/endless.ogg" True 500)]
            , audBgmBattleBoss = Map.fromList [(EnemyID 205, BgmSpec "audio/final.ogg" True 200)]
            , audBgmEvents     = Map.fromList [("bell_chime", BgmSpec "audio/chime.ogg" False 0)]
            , audSeMap         = Map.fromList [("walk", "audio/step_custom.wav")]
            }
          prev = (InCastle, "")
      -- Floor 5 override
      resolveAudioBgm scAudio defaultAudioManifest prev (InMaze (Position N 0 0 5)) Ambient
        `shouldBe` Just (Right "audio/endless.ogg")
      -- Floor 0 falls back to Engine RTP maze BGM
      resolveAudioBgm scAudio defaultAudioManifest prev (InMaze (Position N 0 0 0)) Ambient
        `shouldBe` Just (Right "res/bgm/inMaze1.mp3")
      -- Logical event BGM ID
      resolveAudioBgm scAudio defaultAudioManifest prev InCastle (EventBGMOnce "bell_chime")
        `shouldBe` Just (Left "audio/chime.ogg")
      -- Built-in RTP event BGM IDs resolve with extensions for CUI playback
      resolveAudioBgm scAudio defaultAudioManifest prev InCastle (EventBGMOnce "getItem")
        `shouldBe` Just (Left "res/se/getItem.wav")
      resolveAudioBgm scAudio defaultAudioManifest prev InCastle (EventBGM "event_calm")
        `shouldBe` Just (Right "res/bgm/eventCalm.mp3")
      resolveAudioBgm scAudio defaultAudioManifest prev InCastle (EventBGM "title")
        `shouldBe` Just (Right "res/bgm/openingTitle.mp3")
      resolveTitleBgm scAudio defaultAudioManifest
        `shouldBe` "res/bgm/openingTitle.mp3"
      -- Scenario title override applies to both title screen and PlayBGM "title"
      let scWithTitle = scAudio { audBgmDefaults = Map.fromList [("title", BgmSpec "audio/title.mp3" True 300)] }
      resolveTitleBgm scWithTitle defaultAudioManifest
        `shouldBe` "audio/title.mp3"
      resolveAudioBgm scWithTitle defaultAudioManifest prev InCastle (EventBGM "title")
        `shouldBe` Just (Right "audio/title.mp3")
      -- Custom SE override vs RTP fallback
      resolveAudioSe scAudio defaultAudioManifest Walk `shouldBe` Just "audio/step_custom.wav"
      resolveAudioSe scAudio defaultAudioManifest KickDoor `shouldBe` Just "res/se/kickDoor.wav"

    it "resolves bare audio paths and scenario-local title BGM in CUI SoundControl" $ do
      resolveAudioPath "res/se/getItem" `shouldReturn` Just "res/se/getItem.wav"
      resolveAudioPath "getItem" `shouldReturn` Just "res/se/getItem.wav"
      resolveAudioPath "res/bgm/eventCalm" `shouldReturn` Just "res/bgm/eventCalm.mp3"
      resolveAudioPath "eventCalm" `shouldReturn` Just "res/bgm/eventCalm.mp3"
      resolveAudioPath "res/se/getItem.wav" `shouldReturn` Just "res/se/getItem.wav"
      resolveAudioPath "" `shouldReturn` Nothing
      resolveAudioPath "res/nonexistent_track_xyz" `shouldReturn` Nothing
      eStore <- openDirectoryStore "scenarios/echoes_of_the_endless"
      case eStore of
        Left err -> expectationFailure err
        Right store -> do
          resolver <- makeAudioResolver (Just store)
          resolver "audio/title.mp3" `shouldReturn` Just "scenarios/echoes_of_the_endless/audio/title.mp3"
          resolveTitleAudioFile (Just store) (Just "audio/title.mp3") "res/bgm/openingTitle.mp3" resolver
            `shouldReturn` Just "scenarios/echoes_of_the_endless/audio/title.mp3"
          resolveTitleAudioFile (Just store) Nothing "res/bgm/openingTitle.mp3" resolver
            `shouldReturn` Just "scenarios/echoes_of_the_endless/audio/title.mp3"
          resolver "res/bgm/eventCalm.mp3" `shouldReturn` Just "res/bgm/eventCalm.mp3"

    it "resolves visual assets and dungeon themes with RTP fallback" $ do
      let rtpM = emptyAssetManifest
            { amVisuals = Map.fromList
                [(BgCastle, VisualAssetEntry (Just "rtp/castle.txt") (Just "rtp/castle.jpg") [])]
            , amDungeonThemes = Map.fromList
                [("stone", DungeonTheme "w.png" "f.png" "c.png" "d.png" "" "" "" "#000" 1.0 5.0)]
            , amFloorThemes = Map.fromList [(0, "stone")]
            }
          scM = emptyAssetManifest
            { amVisuals = Map.fromList
                [(BgTavern, VisualAssetEntry Nothing (Just "sc/tavern.png") [])]
            }
      vaImagePath <$> resolveVisualAsset scM rtpM BgTavern `shouldBe` Just (Just "sc/tavern.png")
      vaImagePath <$> resolveVisualAsset scM rtpM BgCastle `shouldBe` Just (Just "rtp/castle.jpg")
      dtWall <$> resolveDungeonTheme scM rtpM 0 `shouldBe` Just "w.png"
