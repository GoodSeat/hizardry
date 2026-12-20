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

mazeEvents :: Ev.DB
mazeEvents = Map.union npcEventsPhase1 $ Map.fromList
  [ -- ========================================================================
    -- Stairs / Transitions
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
      [ Ev.Message
          (EnJp "Stone stairs descend into white mist.\nThe path ahead is sealed."
                "白い霧の立ち込める下り階段がある。\n先へは進めない。")
          Nothing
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
                  , Ev.GetItem Ev.Leader (read "202") True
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
                  , Ev.GetItem Ev.Leader (read "211") True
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
  ]

eventMap :: Map.Map Coord GameEventID
eventMap = Map.fromList
  [ -- B1F (z = 0)
    ((0,  0, 0), GameEventID 10100)  -- Stairs up to Astoria
  , ((2,  2, 0), GameEventID 100100) -- NPC #1: Bernard
  , ((6,  6, 0), GameEventID 10120)  -- Central Mausoleum Tablet
  , ((2, 12, 0), GameEventID 10121)  -- Knights' Monument (oath hint)
  , ((12,11, 0), GameEventID 100200) -- NPC #2: Gareth's Checkpoint
  , ((12,13, 0), GameEventID 10110)  -- Stairs down to B2F
    -- B2F (z = 1)
  , ((-2, 1, 1), GameEventID 10200)  -- Stairs up to B1F
  , ((7,  6, 1), GameEventID 10220)  -- Archive Guide Tablet
  , ((8,  6, 1), GameEventID 100300) -- NPC #3: Fine the Archivist
  , ((18, 6, 1), GameEventID 10222)  -- Secret Vault (Star Chart B + Charred Codex 1)
  , ((18,10, 1), GameEventID 10210)  -- Stairs down to B3F (Phase 2)
  ]

eventMapDir :: Map.Map Position GameEventID
eventMapDir = Map.empty

eventInspect :: Map.Map Position GameEventID
eventInspect = Map.fromList
  [ (Position E 17 6 1, GameEventID 10221) -- Inspect East at B2F (17, 6) -> opens secret vault
  ]
