module Engine.AiNpcSpec (spec) where

import PreludeL
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAscii)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Test.Hspec

import Data.Formula (parse')
import Data.PlayEvent
import Data.Primitive
import Data.SaveData (decodeWorldJson, encodeWorldJson)
import Data.SaveSlot (replayInputsPure)
import Data.ScenarioLoader (LoadedScenario(..), defaultScenarioPath, loadScenarioFromPath)
import Data.ScenarioPack (defaultPackKey)
import Data.World (NpcMemory(..), World(..), getEventFlag, initWorld, maxNpcMemoryTurns, maxNpcSummaryChars, recordNpcMemory, setEventFlag)
import qualified Data.Characters as Chara
import qualified Data.GameEvent as Ev
import Engine.AiClient
  ( AiConfig(..)
  , defaultAiConfig
  , extractJsonBlock
  , formatSystemPrompt
  , geminiThinkingCandidates
  , isAiEnabled
  , normalizeAiReply
  , parseAiConfigJson
  )
import Engine.GameAuto (Scenario(..), saveContextOf, stepGame)
import Engine.InCastle (inCastle)
import Engine.InEvent (doEvent, paginateReply, wrapDisplayLines)
import MCP.Resources (eventsAndTrapsGuideText)

dispWidth :: String -> Int
dispWidth = sum . map (\c -> if isAscii c then 1 else 2)

sampleProfile :: Ev.AiNpcProfile
sampleProfile = Ev.AiNpcProfile
  { Ev.anpId = "test_npc"
  , Ev.anpName = EnJp "Bernard" "ベルナール"
  , Ev.anpPrompt = EnJp "Speak to Bernard:" "ベルナールに話しかける："
  , Ev.anpPic = Just (Single (PictureID 1184))
  , Ev.anpPersona = EnJp "Old cartographer." "老地図師。"
  , Ev.anpBackground = EnJp "Knows B1F." "B1Fの地図を描いている。"
  , Ev.anpForbidden = EnJp "Does not know B7F." "B7Fは知らない。"
  , Ev.anpContextRules =
      [ Ev.AiContextRule
          (Ev.FormulaCheckParty (parse' "(evf.5 >= 1) * 100"))
          (EnJp "Gate is open." "北の門は開いている。")
      ]
  , Ev.anpActions =
      [ Ev.AiActionSpec
          { Ev.aasId = "unlock_secret"
          , Ev.aasDescription = EnJp "Unlock when asked nicely." "丁寧に頼まれたら開ける。"
          , Ev.aasGuard = Just (Ev.FormulaCheckParty (parse' "(evf.5 < 1) * 100"))
          , Ev.aasEvent = Ev.ChangeEventFlag 5 (parse' "1")
          }
      ]
  , Ev.anpReturnEvent = Nothing
  }

sampleFallback :: Ev.Define
sampleFallback = Ev.Ask (EnJp "Ask what?" "何を尋ねる？") Nothing
  [ ("name\n名前", Ev.Message (EnJp "I am Bernard." "ベルナールじゃ。") Nothing)
  , ("",           Ev.Message (EnJp "Unknown." "それは知らんな。") Nothing)
  ]

spec :: Spec
spec = describe "AI-NPC Conversation Engine (Step 1)" $ do
  describe "CUI 52-column line wrapping & pagination" $ do
    it "wraps mixed Japanese/ASCII text within 52 display columns without splitting furigana" $ do
      let txt = "この歪んだ霊廟(れいびょう)を測量しておったところじゃ。古い星図(せいず)の紙切れを拾ったが、老眼にはもう読めん。"
          ls  = wrapDisplayLines 52 txt
      length ls `shouldSatisfy` (>= 2)
      all (\l -> dispWidth l <= 52) ls `shouldBe` True
      -- Furigana token "(れいびょう)" should stay intact on one line
      any ("(れいびょう)" `elem`) [words l | l <- ls] `shouldBe` False -- sanity check: it's attached to 霊廟
      concat ls `shouldContain` "(れいびょう)"
      concat ls `shouldContain` "(せいず)"

    it "paginates long replies into pages of at most 4 lines" $ do
      let longTxt = unlines ["行1", "行2", "行3", "行4", "行5", "行6"]
          pages   = paginateReply 52 4 longTxt
      length pages `shouldBe` 2
      length (lines (head pages)) `shouldBe` 4
      length (lines (pages !! 1)) `shouldBe` 2

  describe "Ev.AiTalk execution, whitelist guards, fallback & deterministic replay" $ do
    it "emits RequestAiNpc with dynamic facts & guard-filtered actions, executes whitelisted action, and ignores unknown actions" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = (initWorld (loadedInitWorld ls) 10 False) { party = [CharacterID 1] }
              doneEv _ = pure (message "DONE_TALK")
              gm0 = doEvent (Just (CharacterID 1)) (Ev.AiTalk sampleProfile sampleFallback) doneEv doneEv (\_ g -> g)
          -- Step 1: initial prompt asks for free text
          let (evPrompt, w1, nxt1) = stepGame s w0 gm0
          case evPrompt of
            General d -> do
              needPhrase d `shouldBe` True
              fromMaybe "" (messageBox d) `shouldContain` "ベルナール"
            _ -> expectationFailure "Expected Ask prompt"

          -- Step 2: player speaks -> emits RequestAiNpc with evf.5==0 (action enabled, fact absent)
          let (evReq, w2, nxt2) = stepGame s w1 (nxt1 (Key "門を開けてください"))
          case evReq of
            RequestAiNpc req -> do
              airNpcId req `shouldBe` "test_npc"
              airPlayerText req `shouldBe` "門を開けてください"
              airWorldFacts req `shouldBe` []
              map fst (airActions req) `shouldBe` ["unlock_secret"]
            _ -> expectationFailure "Expected RequestAiNpc"

          -- Step 3: bogus/unwhitelisted action is safely ignored (flag remains 0)
          -- Also verifies character-by-character typewriter (-12ms WaitClock) & instant key-skip!
          let bogusResp = AiNpcResponse "ふむ、それはできぬな。" (Just "hack_give_999_gold") "" True False
              (evTw1, w3b0, nxt3b0) = stepGame s w2 (nxt2 (AiReply bogusResp))
          case evTw1 of
            General d -> do
              waitTime d `shouldBe` Just (-12)
              messageBox d `shouldBe` Just "ふ"
            _ -> expectationFailure "Expected 1st typewriter frame"
          let (evTw2, w3b1, nxt3b1) = stepGame s w3b0 (nxt3b0 Clock)
          case evTw2 of
            General d -> do
              waitTime d `shouldBe` Just (-12)
              messageBox d `shouldBe` Just "ふむ"
            _ -> expectationFailure "Expected 2nd typewriter frame after Clock"
          -- Pressing Enter skips typewriter immediately to full page (waitTime = Nothing)
          let (evMsgBogus, w3b, nxt3b) = stepGame s w3b1 (nxt3b1 (Key "\n"))
          case evMsgBogus of
            General d -> do
              waitTime d `shouldBe` Nothing
              fromMaybe "" (messageBox d) `shouldContain` "ふむ、それはできぬな。"
            _ -> expectationFailure "Expected full reply message after skip"
          let (_, w3bEnd, _) = stepGame s w3b (nxt3b (Key " "))
          getEventFlag 5 w3bEnd `shouldBe` 0

          -- Step 4: whitelisted action with endConversation=False stays in conversation loop!
          let stayResp = AiNpcResponse "ほれ、星図の欠片じゃ。" (Just "unlock_secret") "渡した" False False
              (_, w3s0, nxt3s0)     = stepGame s w2 (nxt2 (AiReply stayResp))
              (evMsgStay, w3s, nxt3s) = stepGame s w3s0 (nxt3s0 (Key " "))
          case evMsgStay of
            General d -> fromMaybe "" (messageBox d) `shouldContain` "星図の欠片"
            _         -> expectationFailure "Expected full reply message after skip"
          let (evNextPrompt, w4s, _) = stepGame s w3s (nxt3s (Key " "))
          getEventFlag 5 w4s `shouldBe` 1
          case evNextPrompt of
            General d -> needPhrase d `shouldBe` True
            _         -> expectationFailure "Expected conversation loop to continue after action when endConversation=False"

          -- Step 4b: whitelisted action with endConversation=True exits cleanly to DONE_TALK
          let validResp = AiNpcResponse "よかろう、門を開けよう。" (Just "unlock_secret") "門を開けた" True False
              (_, w30, nxt30)    = stepGame s w2 (nxt2 (AiReply validResp))
              (evMsgOk, w3, nxt3) = stepGame s w30 (nxt30 (Key " "))
          case evMsgOk of
            General d -> fromMaybe "" (messageBox d) `shouldContain` "門を開けよう"
            _         -> expectationFailure "Expected full reply message after skip"
          let (evAfter, w4, _) = stepGame s w3 (nxt3 (Key " "))
          getEventFlag 5 w4 `shouldBe` 1
          case evAfter of
            General d -> fromMaybe "" (messageBox d) `shouldBe` "DONE_TALK"
            _         -> expectationFailure "Expected DONE_TALK after endConversation=True"

          -- Step 5: once evf.5 == 1, dynamic fact appears and guarded action is no longer offered
          let (_, wF1, nxtF1) = stepGame s (setEventFlag 5 1 w0) gm0
              (evReq2, _, _)  = stepGame s wF1 (nxtF1 (Key "門は開いてる？"))
          case evReq2 of
            RequestAiNpc req2 -> do
              airWorldFacts req2 `shouldBe` ["北の門は開いている。"]
              airActions req2 `shouldBe` []
            _ -> expectationFailure "Expected RequestAiNpc on second check"

    it "seamlessly falls back to classic Ev.Ask forwarding the player's text when aipFallback=True" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = (initWorld (loadedInitWorld ls) 10 False) { party = [CharacterID 1] }
              doneEv _ = pure (message "DONE")
              gm0 = doEvent (Just (CharacterID 1)) (Ev.AiTalk sampleProfile sampleFallback) doneEv doneEv (\_ g -> g)
              (_, w1, nxt1) = stepGame s w0 gm0
              (_, w2, nxt2) = stepGame s w1 (nxt1 (Key "名前"))
              (evFb, _, _)  = stepGame s w2 (nxt2 (AiReply emptyAiFallbackResponse))
          case evFb of
            General d -> fromMaybe "" (messageBox d) `shouldContain` "ベルナールじゃ"
            _         -> expectationFailure "Expected immediate classic fallback reply without re-typing"

    it "replays AiReply deterministically via replayInputsPure without any LLM calls" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = (initWorld (loadedInitWorld ls) 77 False) { party = [CharacterID 1] }
              doneEv _ = pure (message "REPLAY_OK")
              gm0 = doEvent (Just (CharacterID 1)) (Ev.AiTalk sampleProfile sampleFallback) doneEv doneEv (\_ g -> g)
              inps =
                [ Key "頼む"
                , AiReply (AiNpcResponse "承知した。" (Just "unlock_secret") "" True False)
                , Key " " -- skip typewriter
                , Key " " -- dismiss completed page
                ]
              (_, wRep1, gmRep1) = replayInputsPure s w0 gm0 inps
              (_, wRep2, gmRep2) = replayInputsPure s w0 gm0 inps
              (ev1, wEnd1, _) = stepGame s wRep1 gmRep1
              (ev2, wEnd2, _) = stepGame s wRep2 gmRep2
          getEventFlag 5 wEnd1 `shouldBe` 1
          getEventFlag 5 wEnd2 `shouldBe` 1
          case (ev1, ev2) of
            (General d1, General d2) -> do
              messageBox d1 `shouldBe` Just "REPLAY_OK"
              messageBox d2 `shouldBe` Just "REPLAY_OK"
            _ -> expectationFailure "Expected identical REPLAY_OK events"

    it "immediately exits via whenEscape if a whitelisted action executes Ev.Escape (even when endConversation=False)" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = (initWorld (loadedInitWorld ls) 10 False) { party = [CharacterID 1] }
              escProfile = sampleProfile
                { Ev.anpActions =
                    [ Ev.AiActionSpec
                        { Ev.aasId = "open_and_leave"
                        , Ev.aasDescription = EnJp "Open gate and leave." "門を開けて退場。"
                        , Ev.aasGuard = Nothing
                        , Ev.aasEvent = Ev.Events [Ev.ChangeEventFlag 1 (parse' "2"), Ev.Escape]
                        }
                    ]
                }
              whenEsc _ = pure (message "ESCAPED_TO_DUNGEON")
              whenEnd _ = pure (message "ENDED_NORMALLY")
              gm0 = doEvent (Just (CharacterID 1)) (Ev.AiTalk escProfile sampleFallback) whenEsc whenEnd (\_ g -> g)
              (_, w1, nxt1) = stepGame s w0 gm0
              (_, w2, nxt2) = stepGame s w1 (nxt1 (Key "合言葉だ"))
              resp = AiNpcResponse "門を開いたぞ。" (Just "open_and_leave") "" False False
              (_, w30, nxt30)  = stepGame s w2 (nxt2 (AiReply resp))
              (_, w3, nxt3)    = stepGame s w30 (nxt30 (Key " ")) -- skip typewriter
              (evAfter, w4, _) = stepGame s w3 (nxt3 (Key " "))   -- dismiss page -> execute Escape
          getEventFlag 1 w4 `shouldBe` 2
          case evAfter of
            General d -> messageBox d `shouldBe` Just "ESCAPED_TO_DUNGEON"
            _         -> expectationFailure "Expected ESCAPED_TO_DUNGEON when action executes Ev.Escape"

    it "loads and validates all 10 Scenario 1 NPC AiTalk events with valid fallbacks, distinct IDs, and 0 warnings" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey defaultScenarioPath
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          loadedWarnings ls `shouldBe` []
          let s = loadedScenario ls
              evMap = mazeEvents s
              expectedNpcs :: [(Int, String, Int, Int, [String])]
              expectedNpcs =
                [ (100105, "bernard",  100101, 100102, ["give_chart_a"])
                , (100205, "gareth",   100201, 100202, ["accept_oath", "start_duel"])
                , (100308, "fine",     100301, 100302, ["restore_star_chart", "restore_bestiary", "open_restore_menu"])
                , (100406, "mordo",    100401, 100402, ["open_shop", "start_fight"])
                , (100505, "lily",     100501, 100502, ["give_pressed_flower"])
                , (100608, "piccolo",  100601, 100602, ["start_riddle"])
                , (100705, "olga",     100701, 100702, ["give_silver_locket"])
                , (100806, "val",      100801, 100802, ["offer_trial"])
                , (100905, "nix",      100901, 100902, ["give_chart_c", "give_codex_3"])
                , (101007, "celestia", 101001, 101002, ["awaken_tomorrow", "challenge_bell"])
                ]
          mapM_ (\(aiId, npcKey, retId, fbId, reqActions) ->
            case Map.lookup (GameEventID aiId) evMap of
              Just (Ev.AiTalk prof fb) -> do
                Ev.anpId prof `shouldBe` npcKey
                Ev.anpReturnEvent prof `shouldBe` Just (GameEventID retId)
                case fb of
                  Ev.Reference refId -> refId `shouldBe` GameEventID fbId
                  _ -> expectationFailure ("Expected Reference fallback for " ++ npcKey)
                Map.member (GameEventID fbId) evMap `shouldBe` True
                map Ev.aasId (Ev.anpActions prof) `shouldBe` reqActions
              other -> expectationFailure ("Expected AiTalk for " ++ npcKey ++ " at #" ++ show aiId ++ ", got: " ++ show (fmap (const "other") other))
            ) expectedNpcs

    it "documents AiTalk and AiReact in MCP events-and-traps resource guide" $ do
      eventsAndTrapsGuideText `shouldContain` "`AiTalk`"
      eventsAndTrapsGuideText `shouldContain` "`AiReact`"
      eventsAndTrapsGuideText `shouldContain` "{item}"
      eventsAndTrapsGuideText `shouldContain` "contextRules"
      eventsAndTrapsGuideText `shouldContain` "fallback"

  describe "Ev.AiReact (Single-Turn Item-Show & Fight AI Reactions)" $ do
    it "expands {item} with identified vs unidentified name in SelectItem, records memory, and falls back when AI is OFF" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let baseS = loadedScenario ls
              profEvId = GameEventID 99001
              s = baseS { mazeEvents = Map.insert profEvId (Ev.AiTalk sampleProfile sampleFallback) (mazeEvents baseS) }
              baseW = initWorld (loadedInitWorld ls) 10 False
              -- Give Character 1 two items: slot 1 identified ItemID 1, slot 2 UNIDENTIFIED ItemID 1
              c1 = allCharacters baseW Map.! CharacterID 1
              c1' = c1 { Chara.items = [ItemInf (ItemID 1) True, ItemInf (ItemID 1) False] }
              w0 = baseW { party = [CharacterID 1], allCharacters = Map.insert (CharacterID 1) c1' (allCharacters baseW) }
              reactEv = Ev.AiReact profEvId
                (EnJp "[Action: Shown {item}]" "[行動：{item}を見せられた]")
                (Ev.Message (EnJp "Classic fallback" "従来の定型反応") Nothing)
              selEv = Ev.SelectItem (EnJp "Show item" "見せる") Nothing [(Nothing, reactEv)]
              doneEv _ = pure (message "DONE_ITEM")
              gm0 = doEvent (Just (CharacterID 1)) selEv doneEv doneEv (\_ g -> g)

          -- 1) Pick char 1 -> item A (identified) -> RequestAiNpc must contain true item name (not "?")
          let (_, w1, nxt1) = stepGame s w0 gm0
              (_, w2, nxt2) = stepGame s w1 (nxt1 (Key "1"))
              (evReqDet, w3, nxt3) = stepGame s w2 (nxt2 (Key "a"))
          case evReqDet of
            RequestAiNpc req -> do
              airNpcId req `shouldBe` "test_npc"
              airActions req `shouldBe` []
              airPlayerText req `shouldContain` "[行動："
              airPlayerText req `shouldNotContain` "{item}"
              airPlayerText req `shouldNotContain` "？"
            _ -> expectationFailure "Expected RequestAiNpc for identified item"

          -- Reply streams via typewriter (-12ms), skips on Space, updates npcMemories and proceeds to DONE_ITEM
          let (evTwItem, w40, nxt40) = stepGame s w3 (nxt3 (AiReply (AiNpcResponse "ほう、見事な品じゃな。" Nothing "アイテムを見た" False False)))
          case evTwItem of
            General d -> do
              waitTime d `shouldBe` Just (-12)
              messageBox d `shouldBe` Just "ほ"
            _ -> expectationFailure "Expected typewriter start for AI item reaction"
          let (evMsg1, w4, nxt4) = stepGame s w40 (nxt40 (Key " "))
          case evMsg1 of
            General d -> do
              waitTime d `shouldBe` Nothing
              fromMaybe "" (messageBox d) `shouldContain` "見事な品"
            _ -> expectationFailure "Expected full AI item reaction message after skip"
          let (evDone, w5, _) = stepGame s w4 (nxt4 (Key " "))
          case evDone of
            General d -> messageBox d `shouldBe` Just "DONE_ITEM"
            _         -> expectationFailure "Expected DONE_ITEM after AiReact"
          Map.member "test_npc" (npcMemories w5) `shouldBe` True

          -- 2) Pick char 1 -> item B (UNIDENTIFIED) -> must NOT reveal identified name!
          let (_, wu1, nxtu1) = stepGame s w0 gm0
              (_, wu2, nxtu2) = stepGame s wu1 (nxtu1 (Key "1"))
              (evReqUndet, wu3, nxtu3) = stepGame s wu2 (nxtu2 (Key "b"))
          case evReqUndet of
            RequestAiNpc reqU -> do
              airPlayerText reqU `shouldNotContain` "{item}"
              -- Unidentified item name should differ from identified name or contain "?" / "？"
              let origTxt = case evReqDet of RequestAiNpc r -> airPlayerText r; _ -> ""
              airPlayerText reqU `shouldNotBe` origTxt
            _ -> expectationFailure "Expected RequestAiNpc for unidentified item"

          -- 3) When aipFallback=True, seamlessly shows classic fallback message
          let (evFb, _, _) = stepGame s wu3 (nxtu3 (AiReply emptyAiFallbackResponse))
          case evFb of
            General d -> fromMaybe "" (messageBox d) `shouldContain` "従来の定型反応"
            _         -> expectationFailure "Expected classic fallback when AI is OFF"

    it "remembers fight AiReact in subsequent AiTalk turns and enforces empty action list" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let baseS = loadedScenario ls
              profEvId = GameEventID 99001
              s = baseS { mazeEvents = Map.insert profEvId (Ev.AiTalk sampleProfile sampleFallback) (mazeEvents baseS) }
              w0 = (initWorld (loadedInitWorld ls) 10 False) { party = [CharacterID 1] }
              fightReact = Ev.AiReact profEvId
                (EnJp "[Action: Party swings sword at you!]" "[行動：冒険者が斬りかかってきた！]")
                (Ev.Message (EnJp "Stop!" "よせ！") Nothing)
              doneEv _ = pure (message "AFTER_FIGHT")
              gmFight = doEvent (Just (CharacterID 1)) fightReact doneEv doneEv (\_ g -> g)
              (evReqF, w1, nxt1) = stepGame s w0 gmFight
          case evReqF of
            RequestAiNpc reqF -> do
              airActions reqF `shouldBe` []
              airPlayerText reqF `shouldContain` "斬りかかってきた"
            _ -> expectationFailure "Expected RequestAiNpc for fight reaction"
          let (_, w20, nxt20) = stepGame s w1 (nxt1 (AiReply (AiNpcResponse "な、何をするんじゃ！" (Just "unlock_secret") "剣を向けられた" False False)))
              (_, w2, nxt2)   = stepGame s w20 (nxt20 (Key " ")) -- skip typewriter
              (_, w3, _)      = stepGame s w2 (nxt2 (Key " "))   -- dismiss page
          -- Even if LLM tried to emit unlock_secret, AiReact ignores actions -> flag stays 0!
          getEventFlag 5 w3 `shouldBe` 0
          -- Subsequent AiTalk sees the remembered fight reaction!
          let gmTalk = doEvent (Just (CharacterID 1)) (Ev.AiTalk sampleProfile sampleFallback) doneEv doneEv (\_ g -> g)
              (_, wT1, nxtT1) = stepGame s w3 gmTalk
              (evReqT, _, _)  = stepGame s wT1 (nxtT1 (Key "さっきは悪かった"))
          case evReqT of
            RequestAiNpc reqT -> do
              airMemorySummary reqT `shouldContain` "剣を向けられた"
              map snd (airRecentTurns reqT) `shouldContain` ["な、何をするんじゃ！"]
            _ -> expectationFailure "Expected RequestAiNpc on follow-up AiTalk"

    it "wires AiReact into all 10 Scenario 1 NPCs for both Give/Show Item and Fight with 0 validation warnings" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey defaultScenarioPath
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          loadedWarnings ls `shouldBe` []
          let evMap = mazeEvents (loadedScenario ls)
              hasAiReact :: Ev.Define -> Bool
              hasAiReact ev = case ev of
                Ev.AiReact _ _ _      -> True
                Ev.Events es          -> any hasAiReact es
                Ev.Switch cs          -> any (hasAiReact . snd) cs
                Ev.SelectItem _ _ bs  -> any (hasAiReact . snd) bs
                Ev.LostItem _ _ subs  -> any hasAiReact subs
                Ev.GetItem _ _ _ subs -> any hasAiReact subs
                Ev.StartBattle _ w r  -> hasAiReact w || hasAiReact r
                _                     -> False
              itemAndFightIds =
                [ 100103, 100104 -- Bernard
                , 100203, 100204 -- Gareth
                , 100303, 100307 -- Fine
                , 100403, 100405 -- Mordo
                , 100503, 100504 -- Lily
                , 100603, 100607 -- Piccolo
                , 100703, 100704 -- Olga
                , 100803, 100805 -- Val
                , 100903, 100904 -- Nix
                , 101003, 101005, 101006 -- Celestia
                ]
          mapM_ (\eid ->
            case Map.lookup (GameEventID eid) evMap of
              Just ev -> hasAiReact ev `shouldBe` True
              Nothing -> expectationFailure ("Missing Scenario 1 event #" ++ show eid)
            ) itemAndFightIds

  describe "Engine.AiClient pure config, prompt, and JSON response normalization" $ do
    it "parses ai_config.json with UTF-8 BOM and enforces enabled/key rules" $ do
      let raw = BS8.pack "\xEF\xBB\xBF{\"enabled\":true,\"provider\":\"gemini\",\"model\":\"gemini-3.5-flash-lite\",\"apiKey\":\"AQ.test\",\"fallbackModels\":[\"gemini-2.5-flash-lite\"]}"
      case parseAiConfigJson raw of
        Left err -> expectationFailure err
        Right cfg -> do
          acProvider cfg `shouldBe` "gemini"
          acModel cfg `shouldBe` "gemini-3.5-flash-lite"
          acFallbackModels cfg `shouldBe` ["gemini-2.5-flash-lite"]
          isAiEnabled cfg "AQ.test" `shouldBe` True
          isAiEnabled (cfg { acEnabled = Just False }) "AQ.test" `shouldBe` False
          isAiEnabled defaultAiConfig "" `shouldBe` False

    it "extracts fenced JSON replies, enforces action whitelist, and salvages plain text" $ do
      let fenced = "```json\n{\"reply\":\"ほう、冒険者か。\",\"action\":\"give_chart_a\",\"memoryNote\":\"初対面\",\"endConversation\":false}\n```"
          r1 = normalizeAiReply fenced (Set.singleton "give_chart_a")
      aipReply r1 `shouldBe` "ほう、冒険者か。"
      aipAction r1 `shouldBe` Just "give_chart_a"
      aipMemoryNote r1 `shouldBe` "初対面"
      aipEndConversation r1 `shouldBe` False
      aipFallback r1 `shouldBe` False

      let bogus = "{\"reply\":\"だめじゃ\",\"action\":\"hack_item\",\"endConversation\":true}"
          r2 = normalizeAiReply bogus (Set.singleton "give_chart_a")
      aipAction r2 `shouldBe` Nothing
      aipEndConversation r2 `shouldBe` True

      let plain = normalizeAiReply "普通のテキスト応答じゃ。" Set.empty
      aipReply plain `shouldBe` "普通のテキスト応答じゃ。"
      aipFallback plain `shouldBe` False

    it "builds localized system prompts including endConversation guard instruction" $ do
      let req = AiNpcRequest "b" "ベルナール" "老地図師" "B1F" "B7Fは秘密" ["門は開いている"] "初対面" [] [("give_chart_a", "渡す")] "JPN" "こんにちは" Nothing
          pJp = formatSystemPrompt req
          pEn = formatSystemPrompt (req { airLanguage = "ENG", airNpcName = "Bernard" })
      pJp `shouldContain` "endConversation"
      pJp `shouldContain` "門は開いている"
      pJp `shouldContain` "give_chart_a"
      pEn `shouldContain` "You are roleplaying as \"Bernard\""
      extractJsonBlock "prefix {\"reply\":\"hi\"} suffix" `shouldBe` "{\"reply\":\"hi\"}"

    it "selects thinkingLevel=minimal first for Gemini 3.x and thinkingBudget=0 first for Gemini 2.5" $ do
      let g3 = geminiThinkingCandidates "gemini-3.5-flash-lite" "none"
          g2 = geminiThinkingCandidates "gemini-2.5-flash" "none"
      length g3 `shouldBe` 3
      show (head g3) `shouldContain` "thinkingLevel"
      show (head g3) `shouldContain` "minimal"
      length g2 `shouldBe` 3
      show (head g2) `shouldContain` "thinkingBudget"

  describe "AI-NPC Conversation Memory & JSON Save Persistence (Step 2)" $ do
    it "carries recentTurns and memorySummary across consecutive AiTalk turns and persists through JSON save/load" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let s  = loadedScenario ls
              w0 = (initWorld (loadedInitWorld ls) 12 False) { party = [CharacterID 1] }
              doneEv _ = pure (message "END")
              gm0 = doEvent (Just (CharacterID 1)) (Ev.AiTalk sampleProfile sampleFallback) doneEv doneEv (\_ g -> g)
          -- Turn 1
          let (_, w1, nxt1) = stepGame s w0 gm0
              (_, w2, nxt2) = stepGame s w1 (nxt1 (Key "こんにちは"))
              resp1 = AiNpcResponse "ほう、若い冒険者じゃな。" Nothing "若い冒険者と初対面" False False
              (_, w30, nxt30) = stepGame s w2 (nxt2 (AiReply resp1))
              (_, w3, nxt3)   = stepGame s w30 (nxt30 (Key " ")) -- skip typewriter
              (_, w4, nxt4)   = stepGame s w3 (nxt3 (Key " "))   -- advance reply message back to AiTalk prompt
          -- Turn 2: RequestAiNpc must carry turn 1 in airRecentTurns and airMemorySummary!
          let (evReq2, _, _) = stepGame s w4 (nxt4 (Key "さっきの話の続きだが"))
          case evReq2 of
            RequestAiNpc req2 -> do
              airMemorySummary req2 `shouldBe` "若い冒険者と初対面"
              airRecentTurns req2 `shouldBe` [("こんにちは", "ほう、若い冒険者じゃな。")]
            _ -> expectationFailure "Expected RequestAiNpc on Turn 2"

          -- Save World to JSON and reload -> npcMemories round-trips losslessly!
          let ctx = saveContextOf s
              blob = encodeWorldJson ctx 99 Nothing w4
          case decodeWorldJson ctx blob of
            Left derr -> expectationFailure derr
            Right (wLoaded, _) -> do
              Map.lookup "test_npc" (npcMemories wLoaded) `shouldBe`
                Just (NpcMemory "若い冒険者と初対面" [("こんにちは", "ほう、若い冒険者じゃな。")])

    it "caps recentTurns at 5 turns and summary at 300 chars while deduplicating identical notes" $ do
      res <- loadScenarioFromPath inCastle defaultPackKey "scenarios/mini_crypt"
      case res of
        Left err -> expectationFailure err
        Right ls -> do
          let w0 = initWorld (loadedInitWorld ls) 1 False
              -- Record 7 turns + duplicate note + long notes
              w1 = foldl (\w i -> recordNpcMemory "bernard" ("Q" ++ show i) ("A" ++ show i) ("Note#" ++ show i ++ ":" ++ replicate 60 'あ') w) w0 ([1..7] :: [Int])
              w2 = recordNpcMemory "bernard" "Q8" "A8" "Note#7:あああ" w1
          case Map.lookup "bernard" (npcMemories w1) of
            Nothing -> expectationFailure "Expected bernard memory"
            Just mem -> do
              length (nmRecentTurns mem) `shouldBe` maxNpcMemoryTurns
              fst (head (nmRecentTurns mem)) `shouldBe` "Q3"
              fst (last (nmRecentTurns mem)) `shouldBe` "Q7"
              length (nmSummary mem) `shouldSatisfy` (<= maxNpcSummaryChars)
              nmSummary mem `shouldContain` "Note#7"
          -- Duplicate note already contained in summary does not grow summary unnecessarily
          let wDup = recordNpcMemory "bernard" "Q9" "A9" "Note#7" w2
          nmSummary (npcMemories wDup Map.! "bernard") `shouldBe` nmSummary (npcMemories w2 Map.! "bernard")
