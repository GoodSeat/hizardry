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
  ]

floorEvents :: Ev.DB
floorEvents = Map.fromList
  [ -- ========================================================================
    -- Stairs / Transitions (B1F <-> B2F <-> B3F <-> B4F -> B5F)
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
          [ ("y", Ev.StairsToUpper (12, 13, 0) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10210, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs descend to B3F.\nGo down?\n\n(^Y/^N)"
                "地下3階へ続く石の階段がある。\n降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (-8, 8, 2) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10300, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B2F.\nGo up?\n\n(^Y/^N)"
                "地下2階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (18, 10, 1) <> Ev.End)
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
          [ ("y", Ev.StairsToLower (6, -11, 3) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10400, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B3F.\nGo up?\n\n(^Y/^N)"
                "地下3階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (10, 8, 2) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10410, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs descend to B5F.\nGo down?\n\n(^Y/^N)"
                "地下5階へ続く石の階段がある。\n降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (-3, -3, 4) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10500, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B4F.\nGo up?\n\n(^Y/^N)"
                "地下4階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (10, 11, 3) <> Ev.End)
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
          [ ("y", Ev.StairsToUpper (5, 11, 4) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10610, Ev.Events
      [ Ev.Select
          (EnJp "A towering archway hums with starlight.\nDescend to B7F?\n\n(^Y/^N)"
                "星光を帯びた巨大な門が低く唸っている。\n地下7階へ降りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToLower (0, -4, 6) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])
  , (GameEventID 10700, Ev.Events
      [ Ev.Select
          (EnJp "Stone stairs ascend to B6F.\nGo up?\n\n(^Y/^N)"
                "地下6階へ続く石の階段がある。\n登りますか？\n\n(^Y/^N)")
          Nothing
          [ ("y", Ev.StairsToUpper (12, -7, 5) <> Ev.End)
          , ("n", Ev.Escape)
          ]
      ])

    -- ========================================================================
    -- B1F: Ashen Mausoleum Monuments
    -- ========================================================================
  , (GameEventID 10120, Ev.Events
      [ Ev.Message
          (EnJp "An old stone tablet is inscribed:\n'Here sleeps Astoria's Night of Ashes.\nWhen the Astral Bell stopped, time broke.'"
                "古びた石碑に刻まれている。\n『ここにアストリア《灰の夜》を記す。\n《星鐘》が止みし夜、地下の時空は砕けた。』")
          Nothing
      ])
  , (GameEventID 10121, Ev.Events
      [ Ev.Message
          (EnJp "A knights' monument stands in the room.\n'In honor of Albert, Val, and Gareth.\nOur oath: SWEAR BY THE STARS, shield the dawn.'"
                "小部屋に騎士団の碑文がある。\n『アルベルト、ヴァル、ガレスの名を刻む。\n我らの誓い――「星に誓う」、夜明けを護る。』")
          Nothing
      ])

    -- ========================================================================
    -- B2F: Clockwork Archive Guide Tablet, Hidden Door & Secret Vault
    -- ========================================================================
  , (GameEventID 10220, Ev.Events
      [ Ev.Message
          (EnJp "A plaque hangs on the shelf.\n'View the west shelves from above.\nInspect the east wall where the arrow points.'"
                "書棚に案内板が掛けられている。\n『西の書棚を上から見渡せ。\n矢印の先、東端の壁を調べよ。』")
          Nothing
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
                          (EnJp "The leader's pack is full."
                                "先頭の荷物が一杯だ。")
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
                          (EnJp "The leader's pack is full."
                                "先頭の荷物が一杯だ。")
                          Nothing
                      ]
                  )
                ]
            ]
        )
      ])

    -- ========================================================================
    -- B3F: Silent Bazaar & Canals Fountain Tablet
    -- ========================================================================
  , (GameEventID 10320, Ev.Events
      [ Ev.Message
          (EnJp "A dry stone fountain bears worn directions:\n'North: Bazaar. East: Mirror Canals.\nSouthwest: Festival Square. West: B1F Lift.'"
                "涸れた噴水の縁に案内が刻まれている。\n『北：市場　東：水鏡の水路\n南西：祝祭広場　西：地下1階への昇降路』")
          Nothing
      ])

    -- ========================================================================
    -- B4F: Inverted Belfry Tablet & Echo Ritual (eventMapDir on (6, 0, 3))
    -- Sequence from Lily's lullaby: N -> E -> S -> W -> E
    --   evf.8: 0 -> N(1) -> E(2) -> S(3) -> W(4) -> [pass N/S] -> E(5, evf.9=1)
    -- ========================================================================
  , (GameEventID 10420, Ev.Events
      [ Ev.Message
          (EnJp "A bronze plaque stands by the center stone:\n'Stand on the Echo Stone and turn in the order\nof the Bellkeeper's lullaby.'"
                "中央の床の傍らに青銅の碑文がある。\n『反響の床に立ち、鐘守の子守唄の順に\n四方へ向きを合わせよ。』")
          Nothing
      ])
  -- Echo Floor facing North
  , (GameEventID 10430, Ev.Switch
      [ ( Ev.FormulaCheckParty (parse' "(evf.9>=1)*100"), Ev.Events [] )
      , ( Ev.FormulaCheckParty (parse' "(evf.8=4)*100"), Ev.Events [] ) -- pass-through W -> N -> E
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
      , ( Ev.FormulaCheckParty (parse' "(evf.8=4)*100"), Ev.Events [] ) -- pass-through W -> S -> E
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
    -- B5F: Bestiary Name Seal Door (10, 4, 4) & Relief Treasury (12, 4, 4)
    -- ========================================================================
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
    -- B6F: Albert's Memory Monument (-8, 15, 5)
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
  ]

eventMap :: Map.Map Coord GameEventID
eventMap = Map.fromList
  [ -- B1F (z = 0)
    ((0,   0, 0), GameEventID 10100)  -- Stairs up to Astoria
  , ((2,   2, 0), GameEventID 100100) -- NPC #1: Bernard
  , ((6,   6, 0), GameEventID 10120)  -- Central Mausoleum Tablet
  , ((2,  12, 0), GameEventID 10121)  -- Knights' Monument (oath hint)
  , ((12, 11, 0), GameEventID 100200) -- NPC #2: Gareth's Checkpoint
  , ((12, 13, 0), GameEventID 10110)  -- Stairs down to B2F
    -- B2F (z = 1)
  , ((-2,  1, 1), GameEventID 10200)  -- Stairs up to B1F
  , ((7,   6, 1), GameEventID 10220)  -- Archive Guide Tablet
  , ((8,   6, 1), GameEventID 100300) -- NPC #3: Fine the Archivist
  , ((18,  6, 1), GameEventID 10222)  -- Secret Vault (Star Chart B + Charred Codex 1)
  , ((18, 10, 1), GameEventID 10210)  -- Stairs down to B3F
    -- B3F (z = 2)
  , ((-8,  8, 2), GameEventID 10300)  -- Stairs up to B2F
  , ((-8,  0, 2), GameEventID 10305)  -- Express Lift up to B1F
  , ((0,   0, 2), GameEventID 10320)  -- Central Canal Fountain Tablet
  , ((-2,  4, 2), GameEventID 100400) -- NPC #4: Mordo the Peddler
  , ((6,  -3, 2), GameEventID 100500) -- NPC #5: Lily of the Reflection
  , ((-6, -5, 2), GameEventID 100600) -- NPC #6: Piccolo the Automaton
  , ((10,  8, 2), GameEventID 10310)  -- Stairs down to B4F
    -- B4F (z = 3)
  , ((6, -11, 3), GameEventID 10400)  -- Stairs up to B3F
  , ((10, -8, 3), GameEventID 100900) -- NPC #9: Nix the Kobold Scribe
  , ((5,   0, 3), GameEventID 10420)  -- Echo Belfry Tablet
  , ((6,  10, 3), GameEventID 100700) -- NPC #7: Elder Olga (Hidden Chapel)
  , ((10, 11, 3), GameEventID 10410)  -- Stairs down to B5F
    -- B5F (z = 4)
  , ((-3, -3, 4), GameEventID 10500)  -- Stairs up to B4F
  , ((-3, 10, 4), GameEventID 10505)  -- Express Lift up to B1F
  , ((5,   6, 4), GameEventID 100800) -- NPC #8: Sir Val the Ashen Knight
  , ((10,  4, 4), GameEventID 10520)  -- Bestiary Name Seal Door
  , ((12,  4, 4), GameEventID 10521)  -- Knights' Relief Treasury
  , ((5,  11, 4), GameEventID 10510)  -- Gate to B6F (requires Pendulum)
    -- B6F (z = 5 — Infinite Floor!)
  , ((0,   0, 5), GameEventID 10600)  -- Portal up to B5F
  , ((0,   5, 5), GameEventID 101010) -- Celestia Memory Phantom #1
  , ((5,   0, 5), GameEventID 101011) -- Celestia Memory Phantom #2
  , ((-4,  8, 5), GameEventID 101012) -- Celestia Memory Phantom #3
  , ((-8, 15, 5), GameEventID 10620)  -- Albert's Memory Monument
  , ((12, -7, 5), GameEventID 10610)  -- Astral Bell Gate -> B7F
    -- B7F (z = 6)
  , ((0,  -4, 6), GameEventID 10700)  -- Stairs up to B6F
  , ((0,   0, 6), GameEventID 101000) -- NPC #10: Celestia & The Astral Bell
  ]

eventMapDir :: Map.Map Position GameEventID
eventMapDir = Map.fromList
  [ (Position N 6 0 3, GameEventID 10430)
  , (Position E 6 0 3, GameEventID 10431)
  , (Position S 6 0 3, GameEventID 10432)
  , (Position W 6 0 3, GameEventID 10433)
  ]

eventInspect :: Map.Map Position GameEventID
eventInspect = Map.fromList
  [ (Position E 17 6 1, GameEventID 10221) -- Inspect East at B2F (17, 6) -> opens secret vault
  ]
