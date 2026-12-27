{-# LANGUAGE OverloadedStrings #-}
module Scenario1.Events
  ( mazeEvents
  , eventMap
  , eventMapDir
  , eventInspect
  ) where

import PreludeL
import qualified Data.Map as Map
import qualified Data.GameEvent as Ev
import qualified Data.Spells as Spell

import Data.Primitive
import Data.Maze
import Data.Formula
import Data.PlayEvent
import Scenario1.NpcDialogs (npcEventsPhase1)
import Scenario1.NpcDialogsPhase2 (npcEventsPhase2)
import Scenario1.NpcDialogsPhase3 (npcEventsPhase3)

mazeEvents :: Ev.DB
mazeEvents = Map.unions
  [ npcEventsPhase1
  , npcEventsPhase2
  , npcEventsPhase3
  , floorEvents
  , spellEvents
  ]

-- ============================================================================
-- Event-driven Spells (HAMAN / MAHAMAN / KANDI / LOKTOFEIT)
-- Defined purely as reusable data-driven GameEvents (no engine hardcoding).
-- ============================================================================

hamanChoices :: [(LanguageSet String, Ev.Define)]
hamanChoices =
  [ ( EnJp "Teleport monsters" "魔物をテレポートする"
    , Ev.Message
        (EnJp "The monsters were teleported away!"
              "魔物たちはどこかへ飛ばされた！")
        Nothing
      <> Ev.DismissEnemies False
    )
  , ( EnJp "Silence monsters" "魔物を黙らせる"
    , Ev.ApplySpellEffect Spell.OpponentAll
        (Spell.AddStatusError
          [(Silence, read "999", EnJp " was silenced!" " は呪文を封じられた！")])
    )
  , ( EnJp "Cure party" "パーティを治療する"
    , Ev.ApplySpellEffect Spell.AllyAll
        (Spell.Cure (read "0") [Sleep, Paralysis, Silence, Stoned, Fear 0, Poison 0])
    )
  , ( EnJp "Heal party" "パーティを回復する"
    , Ev.ApplySpellEffect Spell.AllyAll
        (Spell.Cure (read "9999999") [])
    )
  , ( EnJp "Augment magic" "魔力を増大する"
    , Ev.ApplySpellEffect Spell.Party
        (Spell.ChangeParam
          (emptyAdParam { adName = "pierce_resist" })
          OnlyInBattle
          (EnJp "Magic power surges! Enemy magic resistance is nullified."
                "魔力が増大した！ 敵の呪文抵抗力を打ち消した。"))
    )
  ]

mahamanExtraChoices :: [(LanguageSet String, Ev.Define)]
mahamanExtraChoices =
  [ ( EnJp "Protect party" "パーティを守る"
    , Ev.ApplySpellEffect Spell.AllyAll
        (Spell.ChangeParam
          (emptyAdParam { adAC = read "-20" })
          OnlyInBattle
          (EnJp "'s AC dropped dramatically!" " のACが大幅に下がった！"))
    )
  , ( EnJp "Raise the dead" "死者を生き返らせる"
    , Ev.ApplySpellEffect Spell.AllyAll
        (Spell.Resurrection (read "o.maxhp") [(Dead, read "100"), (Ash, read "100")])
      <> Ev.ApplySpellEffect Spell.AllyAll
           (Spell.Cure (read "9999999") [Sleep, Paralysis, Silence, Stoned, Fear 0, Poison 0])
    )
  ]

spellEvents :: Ev.DB
spellEvents = Map.fromList
  [ -- HAMAN (Mage Lv6): requires Lv13+, drains 1 level, forgets HAMAN, 3 random wishes from 5
    (GameEventID 10064, Ev.Switch
      [ ( Ev.FormulaCheckLeader (parse' "(lv>=13)*100")
        , Ev.ChangeLevel Ev.Leader (read "-1")
          <> Ev.ForgetSpell Ev.Leader (SpellID 64)
          <> Ev.SelectRandom 3
               (EnJp "A miraculous power responds! Choose your wish:"
                     "不思議な力が応えた！ 願いを選べ：")
               Nothing
               hamanChoices
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "Nothing happened. (Requires level 13 or higher.)"
                  "何も起こらなかった。（レベル13以上が必要）")
            Nothing
        )
      ])
    -- MAHAMAN (Mage Lv7): requires Lv13+, drains 1 level, forgets MAHAMAN, 3 random wishes from 7
  , (GameEventID 10072, Ev.Switch
      [ ( Ev.FormulaCheckLeader (parse' "(lv>=13)*100")
        , Ev.ChangeLevel Ev.Leader (read "-1")
          <> Ev.ForgetSpell Ev.Leader (SpellID 72)
          <> Ev.SelectRandom 3
               (EnJp "A greater miraculous power responds! Choose your wish:"
                     "強大な力が応えた！ 願いを選べ：")
               Nothing
               (hamanChoices ++ mahamanExtraChoices)
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "Nothing happened. (Requires level 13 or higher.)"
                  "何も起こらなかった。（レベル13以上が必要）")
            Nothing
        )
      ])
    -- KANDI (Priest Lv5): locate missing adventurer in the maze (rough direction / floor)
  , (GameEventID 10154, Ev.LocateInMaze
      (EnJp "No missing adventurers are sensed in the maze."
            "迷宮内に行方不明の仲間はいないようだ。")
      (EnJp "Whose presence do you seek?"
            "誰の気配を探りますか？"))
    -- LOKTOFEIT (Priest Lv6): emergency return to castle (loses living members' gear & 90% gold)
  , (GameEventID 100164, Ev.Events
      [ Ev.StripItems Ev.All False
      , Ev.SetGold Ev.All (read "gold / 10")
      , Ev.Message
          (EnJp "The party was whisked back to the castle,\nleaving gear and most gold behind..."
                "パーティは装備とほとんどの所持金を失い、\n城へと送り返された……")
          Nothing
      , Ev.ReturnCastle
      ])
  ]

-- Helper for B1F 3-Censer puzzle (evf.20, 21, 22 -> evf.23 opens Hidden Ossuary Vault)
censerEvent :: Int -> String -> String -> Ev.Define
censerEvent flgIdx enName jpName =
  Ev.Switch
    [ ( Ev.FormulaCheckParty (parse' $ "(evf." ++ show flgIdx ++ ">=1)*100")
      , Ev.Message
          (EnJp ("The " ++ enName ++ " censer burns quietly.")
                (jpName ++ "の燭台(しょくだい)は静かに灯っている。"))
          Nothing
      )
    , ( Ev.Otherwise
      , Ev.ChangeEventFlag flgIdx (parse' "1")
        <> Ev.Message
             (EnJp ("You lit the cold " ++ enName ++ " censer.")
                   ("冷えた" ++ jpName ++ "の燭台(しょくだい)に\n火を灯した。"))
             Nothing
        <> Ev.Switch
             [ ( Ev.FormulaCheckParty (parse' "(evf.20+evf.21+evf.22>=3)*100")
               , Ev.ChangeEventFlag 23 (parse' "1")
                 <> Ev.PlaySoundEffect KickDoor
                 <> Ev.Message
                      (EnJp "All three censers burn.\nA stone door opened in the northwest wing."
                            "三つの燭台(しょくだい)すべてに火が灯った。\n北西の区画で石の扉が開く音がした。")
                      Nothing
               )
             , ( Ev.Otherwise, Ev.Events [] )
             ]
      )
    ]

-- Helper for B5F 3-Banner memorial puzzle (evf.33, 34, 35 -> evf.36 opens Knights' Armory)
bannerEvent :: Int -> String -> String -> Ev.Define
bannerEvent flgIdx enText jpText =
  Ev.Switch
    [ ( Ev.FormulaCheckParty (parse' $ "(evf." ++ show flgIdx ++ ">=1)*100")
      , Ev.Message (EnJp enText jpText) Nothing
      )
    , ( Ev.Otherwise
      , Ev.ChangeEventFlag flgIdx (parse' "1")
        <> Ev.Message (EnJp enText jpText) Nothing
        <> Ev.Switch
             [ ( Ev.FormulaCheckParty (parse' "(evf.33+evf.34+evf.35>=3)*100")
               , Ev.ChangeEventFlag 36 (parse' "1")
                 <> Ev.PlaySoundEffect KickDoor
                 <> Ev.Message
                      (EnJp "The fallen order's three banners are honored.\nA stone lock released in the southeast armory."
                            "騎士団の三つの軍旗を見届けた。\n南東の隠し武器庫の錠が外れる音がした。")
                      Nothing
               )
             , ( Ev.Otherwise, Ev.Events [] )
             ]
      )
    ]

floorEvents :: Ev.DB
floorEvents = Map.fromList
  [ -- ========================================================================
    -- Stairs & Lifts (Expanded B1F <-> B2F <-> B3F <-> B4F <-> B5F <-> B6F <-> B7F)
    -- ========================================================================
    (GameEventID 10100, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to Astoria.\nGo up?\n\n(^Y/^N)"
                "アストリアへ続く上り階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.ReturnCastle)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10110, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs descend to B2F.\nGo down?\n\n(^Y/^N)"
                "地下2階へ続く石の階段がある。\n降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (-2, 1, 1) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10200, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B1F.\nGo up?\n\n(^Y/^N)"
                "地下1階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (14, 18, 0) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10210, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs descend to B3F.\nGo down?\n\n(^Y/^N)"
                "地下3階へ続く石の階段がある。\n降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (-17, 12, 2) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10300, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B2F.\nGo up?\n\n(^Y/^N)"
                "地下2階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (27, 12, 1) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10305, Ev.Events
      [ Ev.Select
          (EnJp "An old lift shaft ascends directly to B1F.\nRide up?\n\n(^Y/^N)"
                "地下1階へ直通する古い昇降路がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (0, 0, 0) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10310, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs descend to B4F.\nGo down?\n\n(^Y/^N)"
                "地下4階へ続く石の階段がある。\n降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (0, -16, 3) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10400, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B3F.\nGo up?\n\n(^Y/^N)"
                "地下3階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (26, 10, 2) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10410, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs descend to B5F.\nGo down?\n\n(^Y/^N)"
                "地下5階へ続く石の階段がある。\n降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (-9, -8, 4) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10500, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B4F.\nGo up?\n\n(^Y/^N)"
                "地下4階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (6, 15, 3) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10505, Ev.Events
      [ Ev.Select
          (EnJp "An express lift ascends directly to B1F.\nRide up?\n\n(^Y/^N)"
                "地下1階へ直通する昇降路がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (0, 0, 0) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10510, Ev.Switch
      [ ( Ev.Or [Ev.PartyHasItem (ItemID 226) False, Ev.FormulaCheckParty (parse' "(evf.12>=1)*100")]
        , Ev.Select
            (EnJp "A silver portal opens into white mist.\nDescend to B6F?\n\n(^Y/^N)"
                  "白い霧へと続く銀の門が開いている。\n地下6階へ降りますか？\n\n(^Y/^N)")
            Nothing
            [ ("y", Ev.StairsToLower (0, 0, 5) <> Ev.End)
            , ("n", Ev.Escape)
            ]
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "The silver gate is sealed shut.\nA pendulum socket stands empty."
                  "銀の門は固く閉ざされている。\n振り子を嵌める窪みが空いている。")
            Nothing
        )
      ])
  , (GameEventID 10600, Ev.Events
      [ Ev.Select
          (EnJp "A silver portal returns to B5F.\nGo up?\n\n(^Y/^N)"
                "地下5階へ戻る銀の門がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (3, 13, 4) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10610, Ev.Events
      [ Ev.Select
          (EnJp "A towering archway hums with starlight.\nDescend to B7F?\n\n(^Y/^N)"
                "星光を帯びた巨大な門が低く唸っている。\n地下7階へ降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (0, -6, 6) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10700, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.16>=1)*100")
        , Ev.Select
            (EnJp "Stone stairs ascend to B6F, and a gentle beam\nof dawn light leads straight to Astoria Castle.\n\n  ^1) Return to Astoria Castle\n  ^2) Ascend to B6F\n  ^N) Stay here"
                  "地下6階への石段の傍らに、アストリア城へ\n直通する温かな夜明けの光が差している。\n\n  ^1) アストリア城へ帰還する\n  ^2) 地下6階へ登る\n  ^N) ここに留まる")
            Nothing
            [ ("1", Ev.ReturnCastle)
            , ("2", Ev.StairsToUpper (12, -7, 5) <> Ev.End)
            , ("n", Ev.Escape)
            ]
        )
      , ( Ev.Otherwise
        , Ev.Select
            (EnJp "Stone stairs ascend to B6F.\nGo up?\n\n(^Y/^N)"
                  "地下6階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
            Nothing
            [ ("y", Ev.StairsToUpper (12, -7, 5) <> Ev.End)
            , ("n", Ev.Escape)
            ]
        )
      ])

    -- ========================================================================
    -- B1F: Ashen Mausoleum Monuments, 3 Censers, Ossuary Vault & Stone Basin
    -- ========================================================================
  , (GameEventID 10120, Ev.Events
      [ Ev.Message
          (EnJp "An old stone tablet is inscribed:\n'Here sleeps Astoria's Night of Ashes.\nWhen the Astral Bell stopped, time broke.'"
                "古びた石碑(せきひ)に刻まれている。\n『ここにアストリア《灰の夜》を記す。\n　《星鐘(せいしょう)》が止みし夜、\n　地下の時空は砕けた。』")
          Nothing
      ])
  , (GameEventID 10121, Ev.Events
      [ Ev.Message
          (EnJp "A knights' monument stands in the room.\n'In honor of Albert, Val, and Gareth.\nOur oath: SWEAR BY THE STARS, shield the dawn.'"
                "小部屋に騎士団の碑文(ひぶん)がある。\n『アルベルト、ヴァル、ガレスの名を刻む。\n　我らの誓い――「星に誓う」、夜明けを護る。』")
          Nothing
      ])
  , (GameEventID 10130, censerEvent 20 "west wing" "西翼")
  , (GameEventID 10131, censerEvent 21 "south crypt" "南霊廟")
  , (GameEventID 10132, censerEvent 22 "east wing" "東翼")
  , (GameEventID 10133, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.24>=1)*100")
        , Ev.Message
            (EnJp "The ossuary offering box is empty."
                  "納骨堂(のうこつどう)の供物箱は空だ。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 24 (parse' "1")
          <> Ev.Message
               (EnJp "An ancient offering box rests in the ossuary."
                     "隠し納骨堂(のうこつどう)の奥に\n古い供物箱(くもつばこ)が置かれている。")
               Nothing
          <> Ev.GetItem Ev.All (read "301") True
               [ Ev.PlayBGM (EventBGMOnce "getItem")
                 <> Ev.Message (EnJp "You picked up Silver Dagger." "銀の短剣を拾った。") Nothing
                 <> Ev.PlayBGM Ambient
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
          <> Ev.GetItem Ev.All (read "1") True
               [ Ev.Message (EnJp "You picked up Potion of Dios." "傷薬を拾った。") Nothing
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
        )
      ])
  , (GameEventID 10134, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.25>=1)*100")
        , Ev.Message
            (EnJp "The quiet stone basin has run dry."
                  "静かな手水鉢(ちょうずばち)の水は涸れている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 25 (parse' "1")
          <> Ev.ChangeHP Ev.All (parse' "maxhp")
          <> Ev.Message
               (EnJp "Clear water fills a hidden stone basin.\nThe party drank and recovered their wounds."
                     "隠し部屋の手水鉢(ちょうずばち)に澄んだ水が\n湛えられている。喉を潤すと傷が癒えた。")
               Nothing
        )
      ])

    -- ========================================================================
    -- B2F: Clockwork Archive Guide, Great Clock Puzzle, Hidden Shelf & Vault
    -- ========================================================================
  , (GameEventID 10220, Ev.Events
      [ Ev.Message
          (EnJp "A plaque hangs on the shelf.\n'View the west shelves from above.\nInspect the east wall where the arrow points.'"
                "書棚に案内板が掛けられている。\n『西の書棚を上から見渡せ。\n矢印の先、東端の壁を調べよ。』")
          Nothing
      ])
  , (GameEventID 10230, Ev.Events
      [ Ev.Message
          (EnJp "An archivist's log lies open:\n'Ash began falling in the quiet dark before\ndawn, just as the tower bell tolled three.'"
                "司書の日誌が開かれたまま置かれている。\n『夜明け前の闇に灰が降り始めたのは、\n塔の鐘がちょうど三度鳴った刻だった。』")
          Nothing
      ])
  , (GameEventID 10231, Ev.Events
      [ Ev.Message
          (EnJp "A margin note inside a forbidden tome reads:\n'The great clock froze at 3 o'clock.\nSet its brass hands to release the east gate.'"
                "禁書棚の覚え書きに記されている。\n『大時計の針は3時で凍りついた。\n　真鍮(しんちゅう)の針を合わせれば\n　東翼の近道が開く。』")
          Nothing
      ])
  , (GameEventID 10232, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.26>=1)*100")
        , Ev.Message
            (EnJp "The great clock's hands point cleanly to 3.\nThe east wing shortcut stands open."
                  "大時計の針は3時を指したまま止まっている。\n東翼への近道はすでに開いている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "A massive brass clock fills the tower wall.\nIts hands can be turned to any hour (1-12)."
                  "塔の壁一面に巨大な真鍮の大時計がある。\n針は1時から12時まで手動で回せそうだ。")
            Nothing
          <> Ev.Ask
               (EnJp "Set the clock to which hour?"
                     "何時に合わせますか？")
               Nothing
               [ ("3\n３\n3時\n３時\n三時\nさんじ\nthree\n3:00\n午前3時\n午前三時"
                 , Ev.ChangeEventFlag 26 (parse' "1")
                   <> Ev.PlaySoundEffect KickDoor
                   <> Ev.Message
                        (EnJp "Gears click deep inside the wall.\nA shortcut door opened into the east stacks."
                              "壁の奥で歯車が噛み合う音が響いた。\n東の書庫区画へ抜ける近道が開いた。")
                        Nothing
                 )
               , ("\n", Ev.Escape)
               , ("", Ev.Message
                        (EnJp "The gears slip without catching."
                              "歯車は空回りして噛み合わない。")
                        Nothing)
               ]
        )
      ])
  , (GameEventID 10233, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.27>=1)*100")
        , Ev.Message
            (EnJp "The hidden shelf holds only dust."
                  "隠し書棚には埃しか残っていない。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 27 (parse' "1")
          <> Ev.Message
               (EnJp "A concealed case rests behind the fake wall."
                     "隠し扉の奥の書棚に小箱が収められている。")
               Nothing
          <> Ev.GetItem Ev.All (read "313") True
               [ Ev.PlayBGM (EventBGMOnce "getItem")
                 <> Ev.Message (EnJp "You picked up Stargazer's Monocle." "星見の片眼鏡を拾った。") Nothing
                 <> Ev.PlayBGM Ambient
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
          <> Ev.GetItem Ev.All (read "3") True
               [ Ev.Message (EnJp "You picked up Scroll of Katino." "カティノの巻物を拾った。") Nothing
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
        )
      ])
  , (GameEventID 10221, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.3=0)*100")
        , Ev.ChangeEventFlag 3 (parse' "1")
          <> Ev.PlaySoundEffect KickDoor
          <> Ev.Message
               (EnJp "A brass gear is recessed in the east wall.\nYou press it. A door opens to the east."
                     "東の壁に真鍮の歯車が埋め込まれている。\n押し込むと、東の壁に扉が開いた。")
               Nothing
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "The gear in the wall has already been pressed."
                  "壁の歯車はすでに押し込まれている。")
            Nothing
        )
      ])
  , (GameEventID 10222, Ev.Switch
      [ ( Ev.And
            [ Ev.Or [Ev.PartyHasItem (ItemID 202) False, Ev.PartyHasItem (ItemID 204) False]
            , Ev.Or [Ev.PartyHasItem (ItemID 211) False, Ev.PartyHasItem (ItemID 214) False]
            ]
        , Ev.Message
            (EnJp "Nothing remains on the lectern."
                  "書見台には何もない。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.Events
            [ Ev.Message
                (EnJp "Old parchment lies on a dusty lectern."
                      "埃をかぶった書見台に古い紙片がある。")
                Nothing
            , Ev.Switch
                [ ( Ev.Or [Ev.PartyHasItem (ItemID 202) False, Ev.PartyHasItem (ItemID 204) False]
                  , Ev.Events []
                  )
                , ( Ev.Otherwise
                  , Ev.GetItem Ev.All (read "202") True
                      [ Ev.PlayBGM (EventBGMOnce "getItem")
                        <> Ev.Message
                             (EnJp "You picked up Torn Star Chart B."
                                   "破れた星図の欠片Bを拾った。")
                             (Just $ List [Single (PictureID 102), Single (PictureID 51)])
                        <> Ev.PlayBGM Ambient
                      , Ev.Message
                          (EnJp "The party's packs are full."
                                "荷物が一杯だ。")
                          Nothing
                      ]
                  )
                ]
            , Ev.Switch
                [ ( Ev.Or [Ev.PartyHasItem (ItemID 211) False, Ev.PartyHasItem (ItemID 214) False]
                  , Ev.Events []
                  )
                , ( Ev.Otherwise
                  , Ev.GetItem Ev.All (read "211") True
                      [ Ev.PlayBGM (EventBGMOnce "getItem")
                        <> Ev.Message
                             (EnJp "You picked up Charred Codex 1."
                                   "焼け焦げた写本1を拾った。")
                             (Just $ List [Clip (Single (PictureID 1144)) (Single (PictureID 111)), Single (PictureID 51)])
                        <> Ev.PlayBGM Ambient
                      , Ev.Message
                          (EnJp "The party's packs are full."
                                "荷物が一杯だ。")
                          Nothing
                      ]
                  )
                ]
            ]
        )
      ])

    -- ========================================================================
    -- B3F (50x30 City!): Fountain Tablet, Bazaar Memos, Sluice Levers & Island
    -- ========================================================================
  , (GameEventID 10320, Ev.Events
      [ Ev.Message
          (EnJp "A grand dry fountain bears six directions:\n'North: Grand Bazaar. NW: Old Quarters.\nWest: B1F Lift. SW: Festival Theater.\nEast: Mirror Canals. NE: Belfry Stairs.'"
                "大噴水の縁に六地区の案内が刻まれている。\n『北：大市場　北西：旧居住区　西：B1F昇降路\n南西：祝祭劇場　東：水鏡運河　北東：鐘楼階段』")
          Nothing
      ])
  , (GameEventID 10330, Ev.Events
      [ Ev.Message
          (EnJp "A ledger lies atop a deserted market stall:\n'Mordo bought up all the dried rations and\nrelics before the canals fell silent.'"
                "無人の露店に古い帳簿が残されている。\n『運河が沈黙する前、モルドは干し肉と\n騎士団の遺物をすべて買い集めていた。』")
          Nothing
      ])
  , (GameEventID 10331, Ev.Events
      [ Ev.Message
          (EnJp "A notice is nailed to an east bazaar post:\n'Bellkeepers on B4F locked their west quarters\nwith a silver fork resonance seal.'"
                "市場東側の柱に張り紙が残っている。\n『B4F鐘楼西の鐘守控え室は銀の音叉で開く。\n暗闇を抜けるランタンが保管されている。』")
          Nothing
      ])
  , (GameEventID 10332, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.28>=1)*100")
        , Ev.Message
            (EnJp "The north sluice lever is already pulled.\nThe gate between Bazaar and Canals is open."
                  "北水門のレバーはすでに下ろされている。\n市場と北運河を繋ぐ水門は開いている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 28 (parse' "1")
          <> Ev.PlaySoundEffect KickDoor
          <> Ev.Message
               (EnJp "You pulled the heavy iron sluice lever.\nAn iron gate lifted to the east of the Bazaar."
                     "重い鉄の水門レバーを引き下ろした。\n市場の東側で運河の水門が開く音がした。")
               Nothing
        )
      ])
  , (GameEventID 10333, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.29>=1)*100")
        , Ev.Message
            (EnJp "The south canal lever is already pulled.\nThe bridge to the hidden island stands open."
                  "南運河の水門レバーはすでに引かれている。\n水鏡の隠し小島への門は開いている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 29 (parse' "1")
          <> Ev.PlaySoundEffect KickDoor
          <> Ev.Message
               (EnJp "You turned the corroded canal wheel.\nA sluice gate opened toward the eastern island."
                     "錆びた水門のハンドルを回した。\n東運河の奥、隠し小島へ続く水門が開いた。")
               Nothing
        )
      ])
  , (GameEventID 10334, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.30>=1)*100")
        , Ev.Message
            (EnJp "The waterproof chest on the island is empty."
                  "小島の防水宝箱は空だ。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 30 (parse' "1")
          <> Ev.Message
               (EnJp "A sealed waterproof chest sits on the island."
                     "水鏡の隠し小島に防水の宝箱が置かれている。")
               Nothing
          <> Ev.GetItem Ev.All (read "321") True
               [ Ev.PlayBGM (EventBGMOnce "getItem")
                 <> Ev.Message (EnJp "You picked up Mirrorwater Shield." "水鏡の盾を拾った。") Nothing
                 <> Ev.PlayBGM Ambient
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
          <> Ev.GetItem Ev.All (read "324") True
               [ Ev.Message (EnJp "You picked up Sigil of Mending." "癒やしの聖印を拾った。") Nothing
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
        )
      ])

    -- ========================================================================
    -- B4F (18x36 Inverted Bell!): Echo Ritual, Tuning Fork Door & Quarters
    -- ========================================================================
  , (GameEventID 10420, Ev.Events
      [ Ev.Message
          (EnJp "A bronze plaque stands by the center stone:\n'Stand on the Echo Stone and turn in the order\nof the Bellkeeper's lullaby.'"
                "中央の床の傍らに青銅の碑文がある。\n『反響の床に立ち、鐘守の子守唄の順に\n四方へ向きを合わせよ。』")
          Nothing
      ])
  -- Tuning Fork Resonance Door at (-4, 3, 3) -> opens West to (-5, 3, 3) when evf.31 = 1
  , (GameEventID 10440, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.31>=1)*100")
        , Ev.Message
            (EnJp "The resonance door to the west stands open."
                  "西の共鳴扉はすでに開いている。")
            Nothing
        )
      , ( Ev.PartyHasItem (ItemID 223) False
        , Ev.ChangeEventFlag 31 (parse' "1")
          <> Ev.PlaySoundEffect KickDoor
          <> Ev.Message
               (EnJp "The Old Tuning Fork hums against the west wall.\nA clear harmonic unlocks the stone door."
                     "所持している古い音叉が西の壁と共鳴した。\n澄んだ響きとともに、西の石扉が開いた。")
               Nothing
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "A smooth silver plate is set in the west wall.\nA bellkeeper's tuning fork is needed to open it."
                  "西の壁に滑らかな銀の共鳴板が嵌められている。\n開くには鐘守の音叉が必要のようだ。")
            Nothing
        )
      ])
  , (GameEventID 10441, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.32>=1)*100")
        , Ev.Message
            (EnJp "The bellkeeper's locker is empty."
                  "鐘守の備品棚は空だ。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 32 (parse' "1")
          <> Ev.Message
               (EnJp "A lit bellkeeper's quarter lies beyond the seal.\nA starlight lantern rests on the desk."
                     "暗闇の中に明かりの灯る鐘守の控え室がある。\n机の上に星明かりのランタンが残されている。")
               Nothing
          <> Ev.GetItem Ev.All (read "332") True
               [ Ev.PlayBGM (EventBGMOnce "getItem")
                 <> Ev.Message (EnJp "You picked up Everlight Lantern." "常夜のランタンを拾った。") Nothing
                 <> Ev.PlayBGM Ambient
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
        )
      ])
  -- Echo Floor facing North (at (0, -4, 3))
  , (GameEventID 10430, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.9>=1)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=4)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=0)*100")
        , Ev.ChangeEventFlag 8 (parse' "1")
          <> Ev.Message
               (EnJp "A faint chime echoes from the north."
                     "北の方角から微かな鐘の音が響いた。")
               Nothing
        )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=1)*100"), Ev.Events [] )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 8 (parse' "0")
          <> Ev.Message
               (EnJp "The echo turns dull and fades."
                     "響きが濁って消えた。")
               Nothing
        )
      ])
  -- Echo Floor facing East
  , (GameEventID 10431, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.9>=1)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=1)*100")
        , Ev.ChangeEventFlag 8 (parse' "2")
          <> Ev.Message
               (EnJp "A clear note drifts across from the east."
                     "東から澄んだ音が流れた。")
               Nothing
        )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=4)*100")
        , Ev.ChangeEventFlag 8 (parse' "5")
          <> Ev.ChangeEventFlag 9 (parse' "1")
          <> Ev.PlaySoundEffect KickDoor
          <> Ev.Message
               (EnJp "A single pure bell note rings through B4F.\nFar to the north, a stone door opens."
                     "澄んだ鐘の音が一度だけ鐘楼に響いた。\n北の奥で石の扉が開く音がした。")
               Nothing
        )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=2)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=0)*100"), Ev.Events [] )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 8 (parse' "0")
          <> Ev.Message
               (EnJp "The echo turns dull and fades."
                     "響きが濁って消えた。")
               Nothing
        )
      ])
  -- Echo Floor facing South
  , (GameEventID 10432, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.9>=1)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=4)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=2)*100")
        , Ev.ChangeEventFlag 8 (parse' "3")
          <> Ev.Message
               (EnJp "A low bell tone resonates to the south."
                     "南の方角で低い鐘の音が唸った。")
               Nothing
        )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=3)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=0)*100"), Ev.Events [] )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 8 (parse' "0")
          <> Ev.Message
               (EnJp "The echo turns dull and fades."
                     "響きが濁って消えた。")
               Nothing
        )
      ])
  -- Echo Floor facing West
  , (GameEventID 10433, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.9>=1)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=3)*100")
        , Ev.ChangeEventFlag 8 (parse' "4")
          <> Ev.Message
               (EnJp "A hush settles toward the west."
                     "西の静寂に音が吸い込まれた。")
               Nothing
        )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=4)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=0)*100"), Ev.Events [] )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 8 (parse' "0")
          <> Ev.Message
               (EnJp "The echo turns dull and fades."
                     "響きが濁って消えた。")
               Nothing
        )
      ])

    -- ========================================================================
    -- B5F (32x26 Battlefield!): 3 Fallen Banners, Armory, Seal Door & Treasury
    -- ========================================================================
  , (GameEventID 10530, bannerEvent 33
      "A torn vanguard banner leans against the trench.\n'First Company held the south line until dawn.'"
      "折れた前衛の軍旗が塹壕に突き立っている。\n『第一中隊、夜明けまで南防衛線を死守す。』")
  , (GameEventID 10531, bannerEvent 34
      "A scorched midguard banner rests in the fort.\n'Second Company shielded the evacuees upward.'"
      "焦げた中堅の軍旗が砦に立て掛けられている。\n『第二中隊、避難民の地上退避を援護せり。』")
  , (GameEventID 10532, bannerEvent 35
      "A silver rearguard banner stands unbroken.\n'Commander Albert and Sir Val marched north.'"
      "銀の後衛軍旗が折れずに立ち続けている。\n『アルベルト団長とヴァル副官、北門へ進軍。』")
  , (GameEventID 10533, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.37>=1)*100")
        , Ev.Message
            (EnJp "The knights' weapon rack is empty."
                  "騎士団の武器架は空だ。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 37 (parse' "1")
          <> Ev.Message
               (EnJp "A heavy greatsword rests on the armory rack."
                     "隠し武器庫の武器架に大剣が収められている。")
               Nothing
          <> Ev.GetItem Ev.All (read "341") True
               [ Ev.PlayBGM (EventBGMOnce "getItem")
                 <> Ev.Message (EnJp "You picked up Ashen Greatsword." "灰騎士の大剣を拾った。") Nothing
                 <> Ev.PlayBGM Ambient
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
        )
      ])
  , (GameEventID 10520, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.18>=1)*100")
        , Ev.Message
            (EnJp "The east seal door stands open."
                  "東の封印扉はすでに開いている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "A sealed stone door blocks the east.\n'Speak the true name of the stone-winged\nbeast of the Night of Ashes.'"
                  "東を塞ぐ石扉に文字が刻まれている。\n『灰の夜に舞いし石翼の魔物――\nその真の名を告げよ。』")
            Nothing
          <> Ev.Ask
               (EnJp "Speak the name to the door:"
                     "扉に名を告げる：")
               Nothing
               [ ("ashwing gargoyle\nashwing\ngargoyle\n灰翼のガーゴイル\nはいよくのがーごいる\nはいよくのがごいる\nはいよくのガーゴイル\nガーゴイル\nがーごいる\n灰翼\nはいよく"
                 , Ev.ChangeEventFlag 18 (parse' "1")
                   <> Ev.PlaySoundEffect KickDoor
                   <> Ev.Message
                        (EnJp "The seal shatters. The east door opens."
                              "封印が砕け、東の扉が開いた。")
                        Nothing
                 )
               , ("\n", Ev.Escape)
               , ("", Ev.Message
                        (EnJp "The stone door does not stir."
                              "石の扉はぴくりとも動かない。")
                        Nothing)
               ]
        )
      ])
  , (GameEventID 10521, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.19>=1)*100")
        , Ev.Message
            (EnJp "The knights' supply chest is empty."
                  "騎士団の備蓄箱は空だ。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.Events
            [ Ev.Message
                (EnJp "An untouched supply chest of Astoria's\nKnights rests in the vault."
                      "アストリア騎士団の備蓄箱が残っている。")
                Nothing
            , Ev.ChangeEventFlag 19 (parse' "1")
            , Ev.GetItem Ev.All (read "342") True
                [ Ev.PlayBGM (EventBGMOnce "getItem")
                  <> Ev.Message
                       (EnJp "You picked up Starsteel Plate."
                             "星鋼の鎧を拾った。")
                       Nothing
                  <> Ev.PlayBGM Ambient
                , Ev.Message
                    (EnJp "The party's packs are full."
                          "荷物が一杯だ。")
                    Nothing
                ]
            , Ev.GetItem Ev.All (read "343") True
                [ Ev.PlayBGM (EventBGMOnce "getItem")
                  <> Ev.Message
                       (EnJp "You picked up Steadfast Warhelm."
                             "不動の戦兜を拾った。")
                       Nothing
                  <> Ev.PlayBGM Ambient
                , Ev.Message
                    (EnJp "The party's packs are full."
                          "荷物が一杯だ。")
                    Nothing
                ]
            ]
        )
      ])

    -- ========================================================================
    -- B6F (Infinite!): Albert's Monument, Starwater Spring & Monument of Quiet Days
    -- ========================================================================
  , (GameEventID 10620, Ev.Switch
      [ ( Ev.PartyHasItem (ItemID 225) False
        , Ev.ChangeEventFlag 14 (parse' "1")
          <> Ev.PlayBGM (EventBGM "themeOfSoleil")
          <> Ev.Message
               (EnJp "A pale pillar stands alone in the white plain.\nThe silver locket gleams with warm light.\n\nWords surface upon the stone:"
                     "白い平原に一本の石碑が静かに佇んでいる。\n銀のロケットが温かな光を帯びて共鳴した。\n\n石碑の表面に文字が浮かび上がる。")
               Nothing
          <> Ev.Message
               (EnJp "'Celestia. Do not try to redo yesterday.\n Walk forward into TOMORROW.\n                     -- Your brother, Albert'"
                     "『セレスティア。昨日をやり直すな。\n　――あした（TOMORROW）へ進め。\n　　　　　　　　　　　　兄・アルベルト』")
               Nothing
          <> Ev.PlayBGM Ambient
        )
      , ( Ev.Otherwise
        , Ev.Message
            (EnJp "A pale pillar stands alone in the white plain.\nFaint letters shimmer, unreadable without\nthe keepsake that belongs to it."
                  "白い平原に一本の石碑が静かに佇んでいる。\n微かな文字が揺らめいているが、対となる\n形見がなければ読み取れない。")
            Nothing
        )
      ])
  , (GameEventID 10630, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.38>=1)*100")
        , Ev.Message
            (EnJp "The starwater basin shimmers faintly, empty."
                  "星水の泉は静かに乾いている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 38 (parse' "1")
          <> Ev.ChangeHP Ev.All (parse' "maxhp")
          <> Ev.ChangeMP Ev.All Spell.M [1..7] (parse' "9")
          <> Ev.ChangeMP Ev.All Spell.P [1..7] (parse' "9")
          <> Ev.Message
               (EnJp "A luminous pool of starwater wells up amid\nthe white pillars. Drinking from it restores\nthe party's full HP and MP."
                     "白い石柱の間に星明かりを湛えた泉が湧いている。\n口に含むと、パーティ全員のHPとMPが\n完全に回復した。")
               Nothing
        )
      ])
  , (GameEventID 10631, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.39>=1)*100")
        , Ev.Message
            (EnJp "The distant star monument hums warmly."
                  "彼方の星碑は穏やかな余韻を湛えている。")
            Nothing
        )
      , ( Ev.Otherwise
        , Ev.ChangeEventFlag 39 (parse' "1")
          <> Ev.PlayBGM (EventBGM "themeOfSoleil")
          <> Ev.Message
               (EnJp "Far across the endless plain stands a serene\nmonument. A gentle memory of Astoria replays:\n\nBernard sketches charts while Lily laughs."
                     "無辺の記憶野の彼方に穏やかな星碑がある。\n10年前のアストリアの記憶が静かに浮かぶ。\n\n地図を描くベルナールの傍らでリリィが笑い、" )
               Nothing
          <> Ev.Message
               (EnJp "Fine and Celestia share tea in the archive.\nAlbert winds Piccolo's spring as Val and\nGareth trade quiet words by the castle gate."
                     "書庫ではフィーネとセレスティアがお茶を囲む。\nアルベルトがピッコロのネジを巻き、城門では\nヴァルとガレスが穏やかに言葉を交わしている。")
               Nothing
          <> Ev.GetItem Ev.All (read "353") True
               [ Ev.PlayBGM (EventBGMOnce "getItem")
                 <> Ev.Message (EnJp "You picked up Stardust Bracers." "星屑の篭手を拾った。") Nothing
                 <> Ev.PlayBGM Ambient
               , Ev.Message (EnJp "The party's packs are full." "荷物が一杯だ。") Nothing
               ]
          <> Ev.PlayBGM Ambient
        )
      ])
  ]

eventMap :: Map.Map Coord GameEventID
eventMap = Map.fromList
  [ -- B1F (z = 0, 28x22)
    ((0,   0, 0), GameEventID 10100)  -- Stairs up to Astoria
  , ((2,   2, 0), GameEventID 100100) -- NPC #1: Bernard
  , ((5,   8, 0), GameEventID 10120)  -- Central Mausoleum Tablet
  , ((-6, 12, 0), GameEventID 10121)  -- Knights' Monument (oath hint)
  , ((-7,  6, 0), GameEventID 10130)  -- Censer #1 (West Wing)
  , ((4,   1, 0), GameEventID 10131)  -- Censer #2 (South Crypt)
  , ((13,  6, 0), GameEventID 10132)  -- Censer #3 (East Wing)
  , ((-4, 16, 0), GameEventID 10133)  -- Hidden Ossuary Vault (3-censer reward)
  , ((-9, 15, 0), GameEventID 10134)  -- Quiet Stone Basin (behind SecretDoor)
  , ((14, 15, 0), GameEventID 100200) -- NPC #2: Gareth's Checkpoint
  , ((14, 18, 0), GameEventID 10110)  -- Stairs down to B2F
    -- B2F (z = 1, 34x20)
  , ((-2,  1, 1), GameEventID 10200)  -- Stairs up to B1F
  , ((11,  6, 1), GameEventID 10220)  -- Archive Guide Tablet
  , ((12,  6, 1), GameEventID 100300) -- NPC #3: Fine the Archivist
  , ((4,  13, 1), GameEventID 10230)  -- Archive Diary #1 (Clock Tower)
  , ((20, -2, 1), GameEventID 10231)  -- Archive Diary #2 (Forbidden Stacks)
  , ((8,  13, 1), GameEventID 10232)  -- Great Clock Chamber (set to 3)
  , ((27,  9, 1), GameEventID 10233)  -- Hidden Bookshelf (behind SecretDoor)
  , ((27,  6, 1), GameEventID 10222)  -- Secret Vault (Star Chart B + Codex 1)
  , ((27, 12, 1), GameEventID 10210)  -- Stairs down to B3F
    -- B3F (z = 2, 50x30 Grand Subterranean City!)
  , ((-17, 12, 2), GameEventID 10300) -- Stairs up to B2F
  , ((-17,  0, 2), GameEventID 10305) -- Express Lift up to B1F
  , ((0,    0, 2), GameEventID 10320) -- Central Grand Fountain Tablet
  , ((-2,   9, 2), GameEventID 100400)-- NPC #4: Mordo the Peddler
  , ((-5,  11, 2), GameEventID 10330) -- Bazaar Stall Memo #1
  , ((3,   11, 2), GameEventID 10331) -- Bazaar Stall Memo #2 (Tuning Fork hint)
  , ((5,    7, 2), GameEventID 10332) -- Sluice Lever A (North Canal Gate)
  , ((-12, -9, 2), GameEventID 100600)-- NPC #6: Piccolo the Automaton
  , ((14,  -3, 2), GameEventID 100500)-- NPC #5: Lily of the Reflection
  , ((18, -10, 2), GameEventID 10333) -- Sluice Lever B (Hidden Island Gate)
  , ((25,  -4, 2), GameEventID 10334) -- Hidden Mirror Island Treasury
  , ((26,  10, 2), GameEventID 10310) -- Stairs down to B4F
    -- B4F (z = 3, 18x36 Inverted Bell!)
  , ((0,  -16, 3), GameEventID 10400) -- Stairs up to B3F
  , ((1,  -12, 3), GameEventID 100900)-- NPC #9: Nix the Kobold Scribe
  , ((-1,  -4, 3), GameEventID 10420) -- Echo Belfry Tablet
  , ((-4,   3, 3), GameEventID 10440) -- Tuning Fork Resonance Door
  , ((-6,   3, 3), GameEventID 10441) -- Bellkeeper's Quarters (Everlight Lantern)
  , ((0,   14, 3), GameEventID 100700)-- NPC #7: Elder Olga (Hidden Chapel)
  , ((6,   15, 3), GameEventID 10410) -- Stairs down to B5F
    -- B5F (z = 4, 32x26 Battlefield!)
  , ((-9,  -8, 4), GameEventID 10500) -- Stairs up to B4F
  , ((-9,  12, 4), GameEventID 10505) -- Express Lift up to B1F
  , ((-8,  -2, 4), GameEventID 10530) -- Fallen Banner #1 (Vanguard)
  , ((-7,   8, 4), GameEventID 10531) -- Fallen Banner #2 (Midguard)
  , ((14,  -6, 4), GameEventID 10532) -- Fallen Banner #3 (Rearguard)
  , ((11,  -3, 4), GameEventID 10533) -- Knights' Hidden Armory (Ashen Greatsword)
  , ((3,    3, 4), GameEventID 100800)-- NPC #8: Sir Val the Ashen Knight
  , ((13,   3, 4), GameEventID 10520) -- Bestiary Name Seal Door
  , ((16,   3, 4), GameEventID 10521) -- Knights' Relief Treasury
  , ((3,   13, 4), GameEventID 10510) -- Silver Gate to B6F
    -- B6F (z = 5 — Infinite Floor!)
  , ((0,    0, 5), GameEventID 10600) -- Portal up to B5F
  , ((0,    5, 5), GameEventID 101010)-- Celestia Memory Phantom #1
  , ((5,    0, 5), GameEventID 101011)-- Celestia Memory Phantom #2
  , ((-4,   8, 5), GameEventID 101012)-- Celestia Memory Phantom #3
  , ((-8,  15, 5), GameEventID 10620) -- Albert's Memory Monument
  , ((-15,-10, 5), GameEventID 10630) -- Starwater Spring (HP/MP oasis)
  , ((20,  18, 5), GameEventID 10631) -- Monument of Quiet Days
  , ((12,  -7, 5), GameEventID 10610) -- Astral Bell Gate -> B7F
    -- B7F (z = 6, 13x15 Cathedral)
  , ((0,   -6, 6), GameEventID 10700) -- Stairs up to B6F
  , ((0,    0, 6), GameEventID 101000)-- NPC #10: Celestia & The Astral Bell
  ]

eventMapDir :: Map.Map Position GameEventID
eventMapDir = Map.fromList
  [ (Position N 0 (-4) 3, GameEventID 10430)
  , (Position E 0 (-4) 3, GameEventID 10431)
  , (Position S 0 (-4) 3, GameEventID 10432)
  , (Position W 0 (-4) 3, GameEventID 10433)
  ]

eventInspect :: Map.Map Position GameEventID
eventInspect = Map.fromList
  [ (Position E 26 6 1, GameEventID 10221) -- Inspect East at B2F (26, 6) -> opens secret vault
  ]
