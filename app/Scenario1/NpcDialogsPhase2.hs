{-# LANGUAGE OverloadedStrings #-}
module Scenario1.NpcDialogsPhase2
  ( npcEventsPhase2
  , picMordo, picLily, picPiccolo, picOlga, picNix
  ) where

import PreludeL
import qualified Data.Map as Map
import qualified Data.GameEvent as Ev
import Data.Primitive
import Data.Formula
import Data.PlayEvent
import Scenario1.NpcDialogs

-- ==========================================================================
-- Phase 2 NPC Portraits
-- ==========================================================================

picMordo, picLily, picPiccolo, picOlga, picNix :: Maybe PictureInf
picMordo   = Just $ Single $ PictureID 1251 -- Master Thief Hob (peddler)
picLily    = Just $ Single $ PictureID 1120 -- Fairy (ethereal girl)
picPiccolo = Just $ Single $ PictureID 1029 -- Bard (clockwork jester)
picOlga    = Just $ Single $ PictureID 1180 -- High Priest (elder bellkeeper)
picNix     = Just $ Single $ PictureID 1206 -- Kobold (kobold scribe)

-- ==========================================================================
-- Phase 2 NPC Events:
--   #4 Mordo   (B3F -2, 4)  : 100400..100409
--   #5 Lily    (B3F  6,-3)  : 100500..100509
--   #6 Piccolo (B3F -6,-5)  : 100600..100609
--   #7 Olga    (B4F  6,10)  : 100700..100709
--   #9 Nix     (B4F 10,-8)  : 100900..100909
-- All NPCs share the exact same 4-option `npcMenu` (T / G / F / L).
-- All lines are wrapped strictly to <= 54 half-width columns.
-- ==========================================================================

npcEventsPhase2 :: Ev.DB
npcEventsPhase2 = Map.fromList $
     mordoEvents
  ++ lilyEvents
  ++ piccoloEvents
  ++ olgaEvents
  ++ nixEvents

-- Helper for Mordo's gold-for-item purchase (leader pays exact gold, refunds if full)
buyFromMordo :: Int -> Int -> String -> String -> Ev.Define
buyFromMordo price itemId enName jpName =
  Ev.LostGold Ev.Leader (parse' (show price))
    [ Ev.GetItem Ev.All (read (show itemId)) True
        [ Ev.ChangeEventFlag 5 (parse' "1")
          <> Ev.PlayBGM (EventBGMOnce "getItem")
          <> Ev.Message
               (EnJp ("Bought " ++ enName ++ ".") (jpName ++ "を受け取った。"))
               picMordo
          <> Ev.PlayBGM (EventBGM "themeOfSoleil")
        , Ev.GetGold Ev.Leader (parse' (show price))
          <> Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picMordo
        ]
    , say picMordo
        "Not enough gold on your leader.\nPool your coin before talking business."
        "先頭の所持金が足りないぜ。\n金を集めてから出直しな。"
    ]
  <> Ev.Reference (GameEventID 100404)

-- --------------------------------------------------------------------------
-- NPC #4: Mordo the Peddler (B3F -2,4) — IDs 100400..100409
-- --------------------------------------------------------------------------

mordoEvents :: [(GameEventID, Ev.Define)]
mordoEvents =
  [ (GameEventID 100400,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picMordo
         "A grinning man flips a coin amid packed sacks.\n'Customers? I carry rare goods for fair coin.'"
         "荷袋に囲まれた男が金貨を弾いている。\n「おや、お客さんか。掘り出し物ならあるぜ。」"
    <> Ev.Reference (GameEventID 100401)
    )
  , (GameEventID 100401,
       npcMenu (EnJp "Peddler" "闇商人") picMordo
         (GameEventID 100402)
         (GameEventID 100403)
         (GameEventID 100405)
         (say picMordo "Bring coin next time." "また金を持って来な。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  -- Mordo's trade submenu (entered naturally via Talk -> buy/meat/fork/crest)
  , (GameEventID 100404,
       Ev.Select
         (EnJp "Mordo spreads three wares on a cloth.\n\n  ^1) Dried Meat       (500 G.P.)\n  ^2) Old Tuning Fork  (400 G.P.)\n  ^3) Knights' Crest   (800 G.P.)\n  ^L)eave"
               "モルドが布の上に品を並べた。\n\n  ^1) 干し肉             (500 G.P.)\n  ^2) 古い音叉(おんさ)   (400 G.P.)\n  ^3) 騎士の紋章         (800 G.P.)\n  ^L)やめる")
         picMordo
         [ ("1", buyFromMordo 500 222 "Dried Meat"      "干し肉")
         , ("2", buyFromMordo 400 223 "Old Tuning Fork" "古い音叉")
         , ("3", buyFromMordo 800 220 "Knights' Crest"  "騎士の紋章")
         , ("l", Ev.Reference (GameEventID 100401))
         ]
    )
  -- Fight branch: Mordo calls his guards; beating them never soft-locks his goods!
  , (GameEventID 100405,
       Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.5>=2)*100")
           , say picMordo
               "Easy, easy! My guards are already out cold.\nLet us stick to honest trade."
               "おいおい、用心棒はもう伸びてるぜ。\n暴力はなしにして商売しようや。"
             <> Ev.Reference (GameEventID 100401)
           )
         , ( Ev.Otherwise
           , say picMordo
               "Trying to rob Mordo? Boys, show them out."
               "俺から巻き上げようってか。\nおい野郎ども、お客さんをつまみ出しな。"
             <> Ev.StartBattle (read "203")
                  ( Ev.ChangeEventFlag 5 (parse' "2")
                    <> Ev.PlayBGM TurnOff
                    <> say picMordo
                         "Uncle! I yield! Take a pack of Dried Meat\non the house, and put those blades away."
                         "参った、降参だ。ほら、干し肉を一つ\nタダでやるから剣を収めてくれ。"
                    <> Ev.Switch
                         [ ( Ev.PartyHasItem (ItemID 222) False
                           , Ev.Events []
                           )
                         , ( Ev.Otherwise
                           , Ev.GetItem Ev.All (read "222") True
                               [ Ev.Message (EnJp "Received Dried Meat." "干し肉を受け取った。") picMordo
                               , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picMordo
                               ]
                           )
                         ]
                    <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                    <> Ev.Reference (GameEventID 100401)
                  )
                  ( Ev.PlayBGM TurnOff
                    <> say picMordo
                         "Hah! Come back with gold, not steel."
                         "へっ、次は刃物じゃなく金を持って来な。"
                    <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                    <> Ev.Reference (GameEventID 100401)
                  )
           )
         ]
    )
  , (GameEventID 100403,
       Ev.SelectItem (EnJp "Mordo" "モルド") picMordo
         [ ( Just (read "222")
           , say picMordo
               "My finest dried meat. Nix down on B4F\nwill trade his shiny papers for that."
               "俺のとっておきの干し肉だぜ。\nB4Fのニクスに見せれば大喜びするはずだ。"
             <> Ev.Reference (GameEventID 100401)
           )
         , ( Just (read "220")
           , say picMordo
               "A genuine crest of Astoria's Knights.\nGareth on B1F would weep to see it."
               "本物のアストリア騎士団の紋章だ。\nB1Fのガレスに見せりゃ泣いて通すぜ。"
             <> Ev.Reference (GameEventID 100401)
           )
         , ( Just (read "225")
           , say picMordo
               "Commander Albert's silver locket...\nEven I would not put a price on that."
               "アルベルト団長の銀のロケットか……。\nさすがの俺も、それには値をつけられねえな。"
             <> Ev.Reference (GameEventID 100401)
           )
         , ( Nothing
           , say picMordo
               "Not buying that right now.\nAsk to buy if you want my stock."
               "今は買い取りはやってねえな。\n俺の品が欲しけりゃ「買う」と言いな。"
             <> Ev.Reference (GameEventID 100401)
           )
         ]
       <> Ev.Reference (GameEventID 100401)
    )
  , (GameEventID 100402,
       Ev.Ask (EnJp "Ask about what?" "何を尋ねる？") picMordo
         [ (kwBuy,        Ev.Reference (GameEventID 100404))
         , (kwHello,      talkReply (GameEventID 100402) picMordo
                            "Welcome to the Silent Bazaar.\nSay 'buy' if you want to browse my wares."
                            "沈黙の市場へようこそ。\n品物を見たいなら「買う」と言いな。")
         , (kwName,       talkReply (GameEventID 100402) picMordo
                            "Mordo, the last merchant in this maze.\nEverything lost underground ends up in my sack."
                            "モルドだ。この迷宮で唯一の闇商人よ。\n地下に落ちたもんはだいたい俺の袋に集まる。")
         , (kwHelp,       talkReply (GameEventID 100402) picMordo
                            "Need dried meat for a kobold, or a knight's\ncrest? Ask to buy. I also know the gossip."
                            "コボルト用の干し肉か、騎士の紋章か。\n品が要るなら「買う」と言いな。噂話も売るぜ。")
         , (kwFight,      Ev.Reference (GameEventID 100405))
         , (kwRestore,    talkReply (GameEventID 100402) picMordo
                            "Torn paper? Take it to Fine on B2F.\nI trade relics, I do not glue them."
                            "紙の修復ならB2Fのフィーネに頼みな。\n俺は拾って売る専門だ。")
         , (kwBernard,    talkReply (GameEventID 100402) picMordo
                            "Stubborn old mapmaker on B1F.\nStill waiting for his granddaughter Lily."
                            "B1Fの頑固な地図師の爺さんだな。\n孫娘のリリィをずっと待ってるらしい。")
         , (kwGareth,     talkReply (GameEventID 100402) picMordo
                            "Stiff old guard on B1F. Show him the Knights'\nCrest I found and he will let you right through."
                            "B1Fのカチコチ門番だろ。\n俺が拾った騎士の紋章を見せりゃ一発だぜ。")
         , (kwFine,       talkReply (GameEventID 100402) picMordo
                            "Strict librarian on B2F, but her eye for\nold star charts and codices is the real deal."
                            "B2Fの堅物司書だが、古文書と写本の\n目利きだけは本物だぜ。")
         , (kwMordo,      talkReply (GameEventID 100402) picMordo
                            "Best deals below Astoria.\nSay 'buy' anytime your leader has coin."
                            "アストリア地下一の品揃えだ。\n先頭が金を持ってるならいつでも「買う」と言いな。")
         , (kwLily,       talkReply (GameEventID 100402) picMordo
                            "The pale girl singing by the east canal?\nShe repeats an old lullaby about the four winds."
                            "東の水路で唄ってる透き通った娘だろ。\n四方の方角を詠む古い子守唄を繰り返してるぜ。")
         , (kwPiccolo,    talkReply (GameEventID 100402) picMordo
                            "Noisy clockwork doll in the southwest square.\nHe is hoarding a charred bestiary page."
                            "南西の広場で騒いでるからくり人形だ。\n焼け焦げた写本を1枚隠し持ってるらしいぜ。")
         , (kwOlga,       talkReply (GameEventID 100402) picMordo
                            "The old monk hides behind a sealed chapel\non B4F. Only the Echo Ritual opens his door."
                            "B4Fの隠し礼拝堂(れいはいどう)に籠もってる\n老僧(ろうそう)だな。\n反響の儀をこなさねえと扉が開かねえそうだ。")
         , (kwVal,        talkReply (GameEventID 100402) picMordo
                            "The Ash Knight down on B5F.\nDo not cross him unprepared."
                            "B5Fの戦場に棲む最強の亡霊騎士だ。\n生半可な腕で挑むと斬り伏せられるぜ。")
         , (kwNix,        talkReply (GameEventID 100402) picMordo
                            "A timid kobold in the southeast corner of B4F.\nCrazy about my dried meat. Trades rare papers."
                            "B4F南東の隅に棲む臆病なコボルトだ。\n俺の干し肉に目がねえ。珍しい紙と交換してくれるぜ。")
         , (kwCelestia,   talkReply (GameEventID 100402) picMordo
                            "The maiden at the bottom of all this.\nThe whole maze bends around her frozen grief."
                            "この迷宮の主ってやつだな。\n彼女の凍った悲しみが地下全体を歪めてる。")
         , (kwAlbert,     talkReply (GameEventID 100402) picMordo
                            "Commander Albert of Astoria.\nWord is Elder Olga still guards his locket."
                            "アストリア騎士団長アルベルトか。\nオルガの爺さんが彼のロケットを持ってるらしいぜ。")
         , (kwBell,       talkReply (GameEventID 100402) picMordo
                            "The Astral Bell down on B7F.\nAs long as it stays silent, business is booming."
                            "B7Fにあるっていう《星鐘》だな。\nあれが止まったままでいてくれた方が儲かるんだが。")
         , (kwAshes,      talkReply (GameEventID 100402) picMordo
                            "Ten years ago, the whole city nearly died.\nHalf the relics in my sack fell down that night."
                            "10年前、街が滅びかけた夜だ。\n俺の袋の品も半分はあの夜に落ちてきたもんだ。")
         , (kwPaper,      talkReply (GameEventID 100402) picMordo
                            "Torn star chart? Nix on B4F picked up the\nthird piece. Bring him my dried meat."
                            "破れた星図か。3枚目はB4Fのニクスが拾ったぜ。\n俺の干し肉を持っていけば譲ってくれるさ。")
         , (kwCodex,      talkReply (GameEventID 100402) picMordo
                            "Charred monster pages? Piccolo has one here\non B3F, and Nix down on B4F has another."
                            "焦げた魔物写本なら、この階のピッコロと\nB4Fのニクスが1枚ずつ持ってるはずだぜ。")
         , (kwMap,        talkReply (GameEventID 100402) picMordo
                            "There is an express lift back to B1F\non the west side of this floor."
                            "この階の西側に、B1Fへ一気に戻れる\n直通の昇降路(しょうこうろ)があるぜ。補給に使えよ。")
         , (kwSong,       talkReply (GameEventID 100402) picMordo
                            "Lily's lullaby in the east canal.\nListen closely to the directions she names."
                            "東の水路でリリィが唄う子守唄だ。\n歌詞に出てくる方角の順番を聞き逃すなよ。")
         , (kwEcho,       talkReply (GameEventID 100402) picMordo
                            "The Echo Ritual on B4F opens Olga's chapel.\nLily's song tells you which way to turn."
                            "B4Fの反響の儀だ。リリィの唄の通りに\n向きを合わせればオルガの礼拝堂が開くらしい。")
         , (kwLocket,     talkReply (GameEventID 100402) picMordo
                            "Albert's silver locket? Elder Olga on B4F\nwould not sell it to me for any price."
                            "アルベルトの銀のロケットか。\nオルガの爺さんにいくら積んでも断られたぜ。")
         , (kwPendulum,   talkReply (GameEventID 100402) picMordo
                            "Sir Val guards the Bell's pendulum on B5F.\nNot even I dare sneak into that battlefield."
                            "星鐘の振り子はB5Fのヴァルが守ってる。\nさすがの俺もあの戦場には近づけねえ。")
         , (kwEndless,    talkReply (GameEventID 100402) picMordo
                            "A white floor with no walls beneath B5F.\nAsk Piccolo how coordinates work before going."
                            "B5Fの下にある壁のない白い階層だ。\n行く前にピッコロに座標の読み方を聞いときな。")
         , (kwOathSecret, talkReply (GameEventID 100402) picMordo
                            "Fancy knight talk. Say it to Gareth, not me."
                            "立派な騎士の誓いだな。俺じゃなくガレスに言いな。")
         , (kwOathTopic,  talkReply (GameEventID 100402) picMordo
                            "If you want the Knights' Crest instead of\na password, say 'buy' and pay 800 G.P."
                            "合言葉の代わりに騎士の紋章が欲しけりゃ、\n「買う」と言いな。800 G.P. で譲ってやるぜ。")
         , (kwMeat,       talkReply (GameEventID 100402) picMordo
                            "Spiced dried meat, 500 G.P. Nix on B4F\nadores it. Say 'buy' to pick some up."
                            "特製の干し肉なら500 G.P. だ。\nB4Fのニクスの大好物だぜ。「買う」と言いな。")
         , (kwAstoria,    talkReply (GameEventID 100402) picMordo
                            "If the white mist swallows Astoria,\nI will run out of customers. Go fix the Bell."
                            "アストリアが霧に呑まれたら客がいなくなる。\nあんたらが星鐘をどうにかしてくれよ。")
         , (kwTomorrow,   talkReply (GameEventID 100402) picMordo
                            "Tomorrow? I only care about today's gold."
                            "『あした』ねえ。俺は今日稼ぐ金で手一杯だぜ。")
         , (kwMaze,       talkReply (GameEventID 100402) picMordo
                            "B3F is the Silent Bazaar and Canals.\nStairs to B4F are in the northeast corner."
                            "ここはB3F《沈黙の市場と水路》だ。\nB4Fへの階段は北東の隅にあるぜ。")
         , (kwArchive,    talkReply (GameEventID 100402) picMordo
                            "B2F's archive is right above us.\nFine still keeps shop among the dust."
                            "B2Fの書庫はすぐ上だ。\nフィーネが埃の中で本を守ってるよ。")
         , (kwArmor,      talkReply (GameEventID 100402) picMordo
                            "Canal beasts here drop fine gear if you\nare lucky. Mirrorwater Shields fetch a fortune."
                            "この階の魔物は水鏡の盾やら黄金短剣やら\nいい物を落とすぜ。運が良けりゃな。")
         , (kwSearch,     talkReply (GameEventID 100402) picMordo
                            "Half the folks down here are looking for\nsomeone they lost ten years ago."
                            "この地下の連中はみんな10年前に失くした\n誰かを探してうろついてるよ。")
         , (kwFlower,     talkReply (GameEventID 100402) picMordo
                            "Lily presses pale flowers by the east canal.\nSentimental stuff."
                            "東の水路でリリィが押し花を作ってたな。\n金にはならねえが綺麗なもんだったぜ。")
         , (kwFork,       talkReply (GameEventID 100402) picMordo
                            "I picked up an Old Tuning Fork.\nSay 'buy' if you want it for 400 G.P."
                            "古い音叉(おんさ)なら400 G.P. で置いてあるぜ。\n欲しけりゃ「買う」と言いな。")
         , (kwRiddle,     talkReply (GameEventID 100402) picMordo
                            "Piccolo's riddles in the southwest square.\nSolve all three and he parts with a codex page."
                            "南西の広場のピッコロがなぞなぞを出してる。\n3問解くと写本をくれるらしいぜ。")
         , (kwDark,       talkReply (GameEventID 100402) picMordo
                            "B4F's Belfry has a pitch-black middle hall.\nNix knows a shortcut around it."
                            "B4Fの鐘楼の中ほどは真っ暗なダークゾーンだ。\nニクスがそこを迂回する抜け道を知ってるぜ。")
         , (kwBye,        say picMordo "Do not get eaten." "食われるなよ。"
                          <> Ev.Reference (GameEventID 100401))
         , ("\n",         Ev.Reference (GameEventID 100401))
         , ("",           talkReply (GameEventID 100402) picMordo
                            "Never heard of that one."
                            "そいつは聞いたことがねえな。")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #5: Lily of the Reflection (B3F 6,-3) — IDs 100500..100509
-- --------------------------------------------------------------------------

lilyEvents :: [(GameEventID, Ev.Define)]
lilyEvents =
  [ (GameEventID 100500,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picLily
         "Beside the still canal water,\na translucent girl hums softly."
         "静かな水路のほとりで、\n透き通る少女が小さく唄を口ずさんでいる。"
    <> Ev.Reference (GameEventID 100501)
    )
  , (GameEventID 100501,
       npcMenu (EnJp "Girl by the Canal" "水辺の少女") picLily
         (GameEventID 100502)
         (GameEventID 100503)
         (GameEventID 100504)
         (say picLily "May the water stay calm..." "静かな水辺で、また……。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100504,
       say picLily
         "Your blade passes through her pale form.\nShe only looks back with sad eyes."
         "透き通った姿に刃が通り抜けた。\n少女は悲しげにこちらを見つめている。"
       <> Ev.Reference (GameEventID 100501)
    )
  , (GameEventID 100503,
       Ev.SelectItem (EnJp "Lily" "リリィ") picLily
         [ ( Just (read "221")
           , Ev.ChangeEventFlag 6 (parse' "2")
             <> say picLily
                  "Grandfather's brass compass...\nHe always carried it when we mapped Astoria.\nTell him I am no longer afraid."
                  "おじいちゃんの真鍮の羅針盤……。\n昔、二人で街を測量したときの匂いがする。\nもう怖くないから、と伝えてください。"
             <> Ev.Reference (GameEventID 100501)
           )
         , ( Just (read "224")
           , say picLily
               "Please show that pressed flower to\nGrandfather Bernard on B1F."
               "その押し花、B1Fのおじいちゃん――\nベルナールに見せてあげてください。"
             <> Ev.Reference (GameEventID 100501)
           )
         , ( Just (read "223")
           , say picLily
               "An old tuning fork... It rings like\nElder Olga's Belfry on B4F."
               "古い音叉……B4Fのオルガ様の鐘楼と\n同じ澄んだ音がしますね。"
             <> Ev.Reference (GameEventID 100501)
           )
         , ( Nothing
           , say picLily
               "The water reflects it softly, then fades."
               "水面に淡く映って、すっと消えた。"
             <> Ev.Reference (GameEventID 100501)
           )
         ]
       <> Ev.Reference (GameEventID 100501)
    )
  , (GameEventID 100502,
       Ev.Ask (EnJp "Ask about what?" "何を尋ねる？") picLily
         [ (kwHello,      talkReply (GameEventID 100502) picLily
                            "Hello... Can you hear the quiet ripples?"
                            "こんにちは……。水の音、聞こえますか？")
         , (kwName,       talkReply (GameEventID 100502) picLily
                            "Lily... I think that was my name.\nI have been waiting by the water for so long."
                            "リリィ……たぶん、それがわたしの名前です。\nずっとここで誰かを待っている気がします。")
         , (kwHelp,       talkReply (GameEventID 100502) picLily
                            "I remember an old lullaby of four directions,\nand a kind grandfather who drew maps."
                            "覚えているのは、四方の方角を唄う子守唄と、\n地図を描いていた優しいおじいちゃんのことです。")
         , (kwFight,      Ev.Reference (GameEventID 100504))
         , (kwRestore,    talkReply (GameEventID 100502) picLily
                            "Fine on B2F used to mend torn maps for\nGrandfather. She has gentle hands."
                            "B2Fのフィーネお姉さんが、よくおじいちゃんの\n破れた地図を直してくれていました。")
         , (kwBernard,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 224) False
                  , talkReply (GameEventID 100502) picLily
                      "Grandfather Bernard is still on B1F?\nPlease give him the pressed flower I entrusted."
                      "ベルナールおじいちゃん、まだB1Fに……。\nさっきの押し花を渡してあげてください。"
                  )
                , ( Ev.Otherwise
                  , Ev.ChangeEventFlag 6 (parse' "1")
                    <> say picLily
                         "Bernard... Yes, my grandfather!\nI cannot climb back up, so please take\nthis pressed flower to him on B1F."
                         "ベルナール……そう、おじいちゃんの名前！\nわたしはもう地上へ登れないから、\nこの押し花をB1Fへ届けてください。"
                    <> Ev.GetItem Ev.All (read "224") True
                         [ Ev.PlayBGM (EventBGMOnce "getItem")
                           <> Ev.Message
                                (EnJp "Received Pressed Flower."
                                      "記憶の押し花を受け取った。")
                                picLily
                           <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                         , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picLily
                         ]
                    <> Ev.Reference (GameEventID 100502)
                  )
                ]
           )
         , (kwGareth,     talkReply (GameEventID 100502) picLily
                            "The tall knight in gray armor?\nHe used to smile at the castle gate."
                            "大きな鎧の騎士様ですね。\nお城の門でよく笑いかけてくれました。")
         , (kwFine,       talkReply (GameEventID 100502) picLily
                            "Fine smells of old paper and warm ink.\nI liked visiting her library."
                            "古い紙とインクの匂いがするお姉さん。\n書庫へ遊びに行くのが大好きでした。")
         , (kwMordo,      talkReply (GameEventID 100502) picLily
                            "Mordo passes by the market nearby.\nHe once tossed a shiny pebble into my canal."
                            "近くの市場にいる人です。\nときどき水路に綺麗な石を投げてくれます。")
         , (kwLily,       talkReply (GameEventID 100502) picLily
                            "Yes, Lily... I fell asleep on the Night of\nAshes and woke up beside this quiet mirror."
                            "はい、リリィです……。《灰の夜》に眠って、\n気づいたらこの静かな水辺にいました。")
         , (kwPiccolo,    talkReply (GameEventID 100502) picLily
                            "Piccolo dances in the southwest square.\nHe makes the silence feel less lonely."
                            "南西の広場で踊っているお人形です。\nピッコロがいると、少し寂しくありません。")
         , (kwOlga,       talkReply (GameEventID 100502) picLily
                            "Elder Olga taught me the bell's lullaby.\nHe waits behind a hidden door on B4F."
                            "オルガ様が鐘の子守唄を教えてくれました。\nB4Fの隠された扉の奥にいるはずです。")
         , (kwVal,        talkReply (GameEventID 100502) picLily
                            "A knight with kind, tired eyes.\nHe walked past here heading down to B5F."
                            "優しいけれど疲れた目をした騎士様でした。\nB5Fの方へ歩いていきました。")
         , (kwNix,        talkReply (GameEventID 100502) picLily
                            "A small kobold who collects blown pages.\nHe never hurts anyone."
                            "飛んできた紙を集めて遊ぶ小さな子です。\n誰にも意地悪しませんよ。")
         , (kwCelestia,   talkReply (GameEventID 100502) picLily
                            "From far below, I hear her crying.\nShe is afraid of letting yesterday end."
                            "ずっと下から、泣いている声が聞こえます。\n昨日が終わるのを怖がっているみたいです。")
         , (kwAlbert,     talkReply (GameEventID 100502) picLily
                            "Commander Albert... Someone very dear\nto the crying maiden below."
                            "アルベルト様……下で泣いている巫女様の、\nとても大切な人だったのですね。")
         , (kwBell,       talkReply (GameEventID 100502) picLily
                            "When the Astral Bell rings one last time,\nall of us lingering here can rest."
                            "星鐘が最後にもう一度鳴ったら、\nここに残ったみんなも眠れる気がします。")
         , (kwAshes,      talkReply (GameEventID 100502) picLily
                            "Smoke, fever, and white ash falling like snow.\nThat was the last night I saw the sky."
                            "煙と熱と、雪みたいな白い灰……。\n空を見たのは、あの夜が最後でした。")
         , (kwPaper,      talkReply (GameEventID 100502) picLily
                            "Torn star charts? Grandfather always said\nthree torn scraps still make one road."
                            "破れた星図ですね。おじいちゃんはよく、\n切れ端も3枚集めれば道になると言っていました。")
         , (kwCodex,      talkReply (GameEventID 100502) picLily
                            "Scorched pages fluttered down past the water.\nPiccolo and Nix caught two of them."
                            "焦げた紙が水路を通り抜けていきました。\nピッコロとニクスが拾ったみたいです。")
         , (kwMap,        talkReply (GameEventID 100502) picLily
                            "West of the bazaar is a lift straight up\nto B1F, where Grandfather waits."
                            "市場の西側に、おじいちゃんのいるB1Fへ\n真っ直ぐ登れる昇降路がありますよ。")
         , (kwSong,       talkReply (GameEventID 100502) picLily
                            "'Pray to the North star, hear the East wind,\nbow to the South bell, turn to the West night,\nthen face the East dawn once more.'"
                            "『北の星に祈り、東の風を聴き、\n南の鐘に頭を垂れ、西の夜へ帰ろう。\nそしてもう一度、東の朝を待つの。』")
         , (kwEcho,       talkReply (GameEventID 100502) picLily
                            "Stand on the Echo Stone on B4F and face:\nNorth, East, South, West, then East again.\nElder Olga's hidden chapel will open."
                            "B4Fの反響の床の上で、子守唄の順に――\n北、東、南、西、最後にもう一度東を向くの。\nそうすればオルガ様の礼拝堂が開きます。")
         , (kwLocket,     talkReply (GameEventID 100502) picLily
                            "A silver locket shines gently in the dark.\nElder Olga kept it safe on B4F."
                            "暗闇で静かに光る銀のロケットですね。\nB4Fのオルガ様が大切に預かっています。")
         , (kwPendulum,   talkReply (GameEventID 100502) picLily
                            "Without its pendulum, the great bell\ncannot finish its song."
                            "振り子が戻らなければ、\n星鐘は最後の音を鳴らせないのです。")
         , (kwEndless,    talkReply (GameEventID 100502) picLily
                            "A white field with no walls...\nThat is where forgotten memories drift."
                            "壁のない白い野原……。\n忘れられた記憶が流れ着く場所です。")
         , (kwOathSecret, talkReply (GameEventID 100502) picLily
                            "A warm oath of the Astoria Knights."
                            "アストリア騎士団の温かい誓いですね。")
         , (kwOathTopic,  talkReply (GameEventID 100502) picLily
                            "The knights swore by the stars to protect\nthe dawn for everyone in Astoria."
                            "騎士団の人たちは、みんなの夜明けを護ると\n星に誓っていました。")
         , (kwMeat,       talkReply (GameEventID 100502) picLily
                            "Nix loves dried meat from Mordo's stall."
                            "ニクスはモルドさんの干し肉が大好きですよ。")
         , (kwAstoria,    talkReply (GameEventID 100502) picLily
                            "I wonder if the wildflowers still bloom\noutside Astoria's walls."
                            "アストリアの城壁の外に、\n今も野の花は咲いているでしょうか。")
         , (kwTomorrow,   talkReply (GameEventID 100502) picLily
                            "'Tomorrow'... Please carry that word\ndown to the crying maiden."
                            "『あした』……どうかその言葉を、\n下で泣いている巫女様に届けてあげてください。")
         , (kwMaze,       talkReply (GameEventID 100502) picLily
                            "This canal mirrors the silence of Astoria.\nStairs to the Belfry lie to the northeast."
                            "この水路は街の静けさを映しています。\n鐘楼への階段は北東にありますよ。")
         , (kwArchive,    talkReply (GameEventID 100502) picLily
                            "I used to read picture books in Fine's\narchive above this floor."
                            "上の書庫で、よくフィーネお姉さんに\n絵本を読んでもらっていました。")
         , (kwArmor,      talkReply (GameEventID 100502) picLily
                            "Even rusted armor remembers who it swore\nto protect."
                            "錆びた鎧にも、誰かを護ろうとした記憶が\n残っているのですね。")
         , (kwSearch,     talkReply (GameEventID 100502) picLily
                            "I think I was waiting for Grandfather\nto know I am safe."
                            "おじいちゃんに大丈夫だよと伝えたくて、\nずっと待っていたのかもしれません。")
         , (kwBuy,        talkReply (GameEventID 100502) picLily
                            "Mordo in the central bazaar sells things."
                            "買い物は中央の市場のモルドさんですよ。")
         , (kwFlower,     talkReply (GameEventID 100502) picLily
                            "Pressing flowers was my favorite game with\nGrandfather Bernard."
                            "押し花は、ベルナールおじいちゃんと\nよく一緒に作った思い出です。")
         , (kwFork,       talkReply (GameEventID 100502) picLily
                            "A silver tuning fork... Its hum matches\nthe Echo Stone on B4F."
                            "銀の音叉ですね。B4Fの反響の床で\n鳴らすと綺麗に響きそうです。")
         , (kwRiddle,     talkReply (GameEventID 100502) picLily
                            "Piccolo loves telling riddles in the\nsouthwest square."
                            "南西の広場のピッコロがなぞなぞ好きですよ。")
         , (kwDark,       talkReply (GameEventID 100502) picLily
                            "The Belfry on B4F is very dark inside.\nPlease carry a light."
                            "B4Fの鐘楼はとても暗い場所があります。\n明かりを持っていってくださいね。")
         , (kwBye,        say picLily "Listen to the water." "水の音に耳を澄ませて。"
                          <> Ev.Reference (GameEventID 100501))
         , ("\n",         Ev.Reference (GameEventID 100501))
         , ("",           talkReply (GameEventID 100502) picLily
                            "I cannot quite remember that..."
                            "それは、うまく思い出せません……。")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #6: Piccolo the Automaton (B3F -6,-5) — IDs 100600..100609
-- --------------------------------------------------------------------------

piccoloEvents :: [(GameEventID, Ev.Define)]
piccoloEvents =
  [ (GameEventID 100600,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picPiccolo
         "A clockwork jester bows with a metallic click.\n'Tick-tock! Care for a riddle, travelers?'"
         "ゼンマイ仕掛けの道化人形がぎこちなくお辞儀した。\n「チクタク！ 旅人さん、なぞなぞはいかが？」"
    <> Ev.Reference (GameEventID 100601)
    )
  , (GameEventID 100601,
       npcMenu (EnJp "Clockwork Jester" "道化人形") picPiccolo
         (GameEventID 100602)
         (GameEventID 100603)
         (GameEventID 100607)
         (say picPiccolo "Tick-tock, come again!" "チクタク、また遊ぼうね。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100607,
       say picPiccolo
         "Clang! Your blade glances off brass gears.\n'Hey, that will bend my spring!'"
         "からくりの胴が硬い金属音を立てて刃を弾いた。\n「こらっ、ゼンマイが曲がっちゃうよ！」"
       <> Ev.Reference (GameEventID 100601)
    )
  -- Piccolo's 3-riddle sequence -> rewards Charred Codex 2 (ItemID 212) + B6F coord law!
  , (GameEventID 100604,
       Ev.Switch
         [ ( Ev.PartyHasItem (ItemID 212) False
           , say picPiccolo
               "You already solved my riddles!\nRemember B6F's rule: East is +X, North is +Y."
               "なぞなぞはもう全問正解したよ。\nB6Fの法則を忘れずにね。東が+X、北が+Yさ。"
             <> Ev.Reference (GameEventID 100602)
           )
         , ( Ev.PartyHasItem (ItemID 214) False
           , say picPiccolo
               "You restored the whole bestiary!\nRemember B6F's rule: East is +X, North is +Y."
               "魔物写本まで復元したんだね。\nB6Fは東が+X、北が+Yだよ。"
             <> Ev.Reference (GameEventID 100602)
           )
         , ( Ev.Otherwise
           , Ev.Ask
               (EnJp "Riddle 1 of 3:\nWhat relic at the bottom binds time\neven though it stands still?"
                     "第1問：\n止まっているのに時を縛る、\n地下最奥の遺物の名は？")
               picPiccolo
               [ ("bell\nastral\nastral bell\n星鐘\nほしがね\nほしかね\nせいしょう\n鐘\nかね"
                 , say picPiccolo "Correct! Tick-tock, on to Riddle 2." "正解！ チクタク、第2問へ行くよ。"
                   <> Ev.Reference (GameEventID 100605))
               , ("\n", Ev.Reference (GameEventID 100601))
               , ("",   say picPiccolo "Bzzzt! Wrong answer. Try again anytime." "ブブーッ、はずれ。また挑戦してね。"
                        <> Ev.Reference (GameEventID 100602))
               ]
           )
         ]
    )
  , (GameEventID 100605,
       Ev.Ask
         (EnJp "Riddle 2 of 3:\nIn star surveying, when you step one pace East,\ndoes the eastern count increase or decrease?"
               "第2問：\n星見の測量で東へ1歩進むと、\n東の目盛りは「増える」？「減る」？")
         picPiccolo
         [ ("increase\nplus\nup\n+\n増える\nふえる\nぷらす\nプラス\nあがる\n上がる"
           , say picPiccolo "Ding-ding! East is +X, North is +Y.\nLast question!" "ピンポーン！ 東が+X、北が+Yだね。\nさあ最終問題だよ。"
             <> Ev.Reference (GameEventID 100606)
           )
         , ("\n", Ev.Reference (GameEventID 100601))
         , ("",   say picPiccolo "Bzzzt! Check DUMAPIC and try again." "ブブーッ。DUMAPICを見て出直してね。"
                  <> Ev.Reference (GameEventID 100602))
         ]
    )
  , (GameEventID 100606,
       Ev.Ask
         (EnJp "Riddle 3 of 3:\nWhat was the fateful night ten years ago\ncalled in Astoria?"
               "第3問：\n10年前にアストリアを襲った、\nあの夜の名は？")
         picPiccolo
         [ ("ashes\nnight of ashes\nash\n灰の夜\nはいのよる\n灰\nはい"
           , Ev.ChangeEventFlag 7 (parse' "1")
             <> say picPiccolo
                  "Bravo! Three for three!\nIn the Endless Field on B6F, trust DUMAPIC:\nEast is +X, North is +Y. And take this page!"
                  "お見事、全問正解！\nB6F《無辺の記憶野》では東が+X、北が+Yさ。\nご褒美にこの焦げた写本をあげるよ。"
             <> Ev.GetItem Ev.All (read "212") True
                  [ Ev.PlayBGM (EventBGMOnce "getItem")
                    <> Ev.Message
                         (EnJp "Received Charred Codex 2."
                               "焼け焦げた写本2を受け取った。")
                         (Just $ List [Clip (Single (PictureID 1144)) (Single (PictureID 112)), Single (PictureID 51)])
                    <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                  , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picPiccolo
                  ]
             <> Ev.Reference (GameEventID 100601)
           )
         , ("\n", Ev.Reference (GameEventID 100601))
         , ("",   say picPiccolo "Bzzzt! Almost there. Try again anytime." "ブブーッ、惜しいね。また挑戦してよ。"
                  <> Ev.Reference (GameEventID 100602))
         ]
    )
  , (GameEventID 100603,
       Ev.SelectItem (EnJp "Piccolo" "ピッコロ") picPiccolo
         [ ( Just (read "212")
           , say picPiccolo
               "That is the charred page I gave you.\nFine on B2F can join all three."
               "ボクがあげた焼け焦げた写本2だね。\n3枚集めてB2Fのフィーネに渡しなよ。"
             <> Ev.Reference (GameEventID 100601)
           )
         , ( Just (read "204")
           , say picPiccolo
               "A restored star chart! Count east and north as\npositive, west and south as negative on B6F."
               "復元された星図だね。白い霧の階層では、\n東と北を正、西と南を負として数えるんだよ。"
             <> Ev.Reference (GameEventID 100601)
           )
         , ( Nothing
           , say picPiccolo
               "Shiny! Not a wind-up key, though."
               "ピカピカだね。でもゼンマイの鍵じゃないや。"
             <> Ev.Reference (GameEventID 100601)
           )
         ]
       <> Ev.Reference (GameEventID 100601)
    )
  , (GameEventID 100602,
       Ev.Ask (EnJp "Ask about what?" "何を尋ねる？") picPiccolo
         [ (kwRiddle,     Ev.Reference (GameEventID 100604))
         , (kwHello,      talkReply (GameEventID 100602) picPiccolo
                            "Tick-tock! Say 'riddle' if you want a game."
                            "チクタク！ 遊びたいなら「なぞなぞ」と言いなよ。")
         , (kwName,       talkReply (GameEventID 100602) picPiccolo
                            "Piccolo, royal festival automaton!\nCommander Albert wound my spring himself."
                            "城の祝祭人形ピッコロだよ。\nアルベルト団長がいつもネジを巻いてくれたんだ。")
         , (kwHelp,       talkReply (GameEventID 100602) picPiccolo
                            "Ask me a 'riddle'! Solve three and I will\nshare my charred page and B6F's map rule."
                            "「なぞなぞ」って言ってよ。3問解けたら、\n焦げた写本とB6Fの座標の法則を教えるよ。")
         , (kwFight,      Ev.Reference (GameEventID 100607))
         , (kwRestore,    talkReply (GameEventID 100602) picPiccolo
                            "Fine on B2F fixes paper. Wish she fixed gears!"
                            "紙の修復はB2Fのフィーネさ。\nボクの歯車も直してくれないかな。")
         , (kwBernard,    talkReply (GameEventID 100602) picPiccolo
                            "Old mapmaker Bernard! He taught me how\nstar-surveying paces are counted."
                            "地図描きの爺様だね。\n星見の測量の歩数の数え方を教えてくれたんだ。")
         , (kwGareth,     talkReply (GameEventID 100602) picPiccolo
                            "Stiff Sir Gareth on B1F! He never laughed\nat my jokes, not even once."
                            "B1Fのカチコチ門番サマだ。\nボクの冗談で一度も笑ってくれなかったよ。")
         , (kwFine,       talkReply (GameEventID 100602) picPiccolo
                            "Serious Miss Fine on B2F! She can piece\nback any torn chart or bestiary."
                            "B2Fの真面目な司書さんだね。\n破れた星図も写本も繋ぎ合わせてくれるよ。")
         , (kwMordo,      talkReply (GameEventID 100602) picPiccolo
                            "Stingy Mordo! He sells dried meat and\nold relics right north of this square."
                            "ケチな相棒サマだよ。この広場の北で\n干し肉や古い遺物を売ってるんだ。")
         , (kwLily,       talkReply (GameEventID 100602) picPiccolo
                            "Lily sings by the east canal.\nHer lullaby unlocks a secret door on B4F!"
                            "東の水路で唄ってるお嬢ちゃんだよ。\nあの子守唄がB4Fの隠し扉の鍵なんだ。")
         , (kwPiccolo,    talkReply (GameEventID 100602) picPiccolo
                            "My spring is winding down, bit by bit...\nStill enough turns left for one last riddle!"
                            "ボクのゼンマイ、少しずつ弱ってきたんだ。\nでもなぞなぞを出す分くらいはまだ回るよ。")
         , (kwOlga,       talkReply (GameEventID 100602) picPiccolo
                            "Serious Elder Olga on B4F.\nHe hides behind the Echo Ritual's chapel."
                            "むずかしい顔のお坊様だね。\nB4Fの反響の儀の奥に隠れてるよ。")
         , (kwVal,        talkReply (GameEventID 100602) picPiccolo
                            "Scary Sir Val on B5F! Strongest blade\nin Astoria's knights after Albert."
                            "B5Fのこわーい剣士サマだよ。\nアルベルト様の次に剣が強かったんだ。")
         , (kwNix,        talkReply (GameEventID 100602) picPiccolo
                            "My kobold pal on B4F! Give him Mordo's\ndried meat and he will trade his papers."
                            "B4Fのコボルト友達だよ。モルドの干し肉を\nあげれば拾った紙と交換してくれるさ。")
         , (kwCelestia,   talkReply (GameEventID 100602) picPiccolo
                            "Lady Celestia used to clap whenever I danced.\nI want to see her smile again."
                            "昔、ボクが踊るとセレスティア様が笑ってくれた。\nもう一度あの笑顔を見たいな。")
         , (kwAlbert,     talkReply (GameEventID 100602) picPiccolo
                            "Commander Albert wound my spring before\nhe ran down the stairs on the Night of Ashes."
                            "《灰の夜》に地下へ駆けていく直前、\nアルベルト様がボクのネジを巻いてくれたんだ。")
         , (kwBell,       talkReply (GameEventID 100602) picPiccolo
                            "The Astral Bell stopped ticking, just like\nclockwork with a jammed pendulum."
                            "振り子を止められた時計みたいに、\n星鐘もカチッと止まったままなんだ。")
         , (kwAshes,      talkReply (GameEventID 100602) picPiccolo
                            "The Night of Ashes... Nobody held a festival\nin Astoria after that night."
                            "《灰の夜》……あの夜から、\nアストリアでお祭りは一度も開かれてないんだ。")
         , (kwPaper,      talkReply (GameEventID 100602) picPiccolo
                            "A torn star chart? Three pieces show\nwhere to walk in B6F's endless white field."
                            "破れた星図だね。3枚重ねると、\nB6Fの無限の野原の座標が分かるんだよ。")
         , (kwCodex,      talkReply (GameEventID 100602) picPiccolo
                            "I have Charred Codex 2 right here!\nBeat my 'riddle' and it is yours."
                            "焼け焦げた写本2ならボクが持ってるよ。\n「なぞなぞ」に正解したらあげるさ。")
         , (kwMap,        talkReply (GameEventID 100602) picPiccolo
                            "East is +X, West is -X, North is +Y, South\nis -Y! Remember that for B6F."
                            "東が+X、西が-X、北が+Y、南が-Yさ。\nB6Fを歩くときに絶対役に立つよ。")
         , (kwSong,       talkReply (GameEventID 100602) picPiccolo
                            "Lily's lullaby in the east canal tells\nthe exact turns for B4F's Echo Stone."
                            "東の水路のリリィの子守唄が、\nB4Fの反響の床で向く順番を教えてるよ。")
         , (kwEcho,       talkReply (GameEventID 100602) picPiccolo
                            "Stand on the center stone of B4F and turn\njust as Lily's lullaby says!"
                            "B4Fの中央の床で、リリィの子守唄のとおりに\nくるくる向きを変えるんだ。")
         , (kwLocket,     talkReply (GameEventID 100602) picPiccolo
                            "Albert's silver locket. Elder Olga on B4F\nis keeping it for Celestia."
                            "アルベルト様の銀のロケットだね。\nB4Fのオルガ様が大切に預かってるよ。")
         , (kwPendulum,   talkReply (GameEventID 100602) picPiccolo
                            "Sir Val holds the Bell's pendulum on B5F.\nNo pendulum, no entry to B6F."
                            "振り子はB5Fのヴァル様が持ってるよ。\nあれがないとB6Fには入れないんだ。")
         , (kwEndless,    talkReply (GameEventID 100602) picPiccolo
                            "B6F has no edges! Walk using DUMAPIC:\nEast is +X, North is +Y."
                            "B6Fは果てのない無限の階層さ。\nDUMAPICで東=+X、北=+Yを頼りに進むんだよ。")
         , (kwOathSecret, talkReply (GameEventID 100602) picPiccolo
                            "That is the knights' oath!"
                            "おっ、アストリア騎士団の誓いだね。")
         , (kwOathTopic,  talkReply (GameEventID 100602) picPiccolo
                            "The knights' oath opens Gareth's gate on B1F."
                            "騎士団の誓いはB1Fのガレスの関所で使うんだ。")
         , (kwMeat,       talkReply (GameEventID 100602) picPiccolo
                            "I cannot eat meat, only oil! Give Mordo's\ndried meat to Nix down on B4F."
                            "ボクは油しか飲めないよ。\nモルドの干し肉はB4Fのニクスにあげなよ。")
         , (kwAstoria,    talkReply (GameEventID 100602) picPiccolo
                            "I miss the festival lamps of Astoria."
                            "アストリアのお祭りの灯りが恋しいな。")
         , (kwTomorrow,   talkReply (GameEventID 100602) picPiccolo
                            "Clockwork only counts seconds... but humans\nget to walk into tomorrow."
                            "からくりは秒を刻むだけだけど、\n人間は『あした』へ歩いていけるんだね。")
         , (kwMaze,       talkReply (GameEventID 100602) picPiccolo
                            "B3F has Mordo to the north, Lily to the east,\nand stairs to B4F in the northeast."
                            "この階は北にモルド、東にリリィ、\n北東にB4Fへの階段があるよ。")
         , (kwArchive,    talkReply (GameEventID 100602) picPiccolo
                            "Fine's Clockwork Archive is one floor up.\nMore clockwork there than inside me!"
                            "一つ上がフィーネの時計仕掛けの書庫さ。\nボクより歯車が多いんだよ。")
         , (kwArmor,      talkReply (GameEventID 100602) picPiccolo
                            "My brass shell never rusts like Gareth's\nsteel, though my gears creak."
                            "ボクの真鍮はガレスの鎧みたいに錆びないけど、\n最近は歯車が軋むんだ。")
         , (kwSearch,     talkReply (GameEventID 100602) picPiccolo
                            "Looking for charred pages or star charts?\nTry my 'riddle' first."
                            "写本や星図を探してるなら、\nまずはボクの「なぞなぞ」に挑戦しなよ。")
         , (kwBuy,        talkReply (GameEventID 100602) picPiccolo
                            "Mordo runs the stall north of here.\nI trade in riddles, not gold."
                            "買い物は北のモルドだよ。\nボクが欲しいのは金貨じゃなくて正解さ。")
         , (kwFlower,     talkReply (GameEventID 100602) picPiccolo
                            "Lily makes pressed flowers for Bernard."
                            "リリィがベルナール爺様のために作ってたよ。")
         , (kwFork,       talkReply (GameEventID 100602) picPiccolo
                            "A tuning fork! Strikes a crisp bell note."
                            "音叉だね。澄んだ鐘の音が鳴るよ。")
         , (kwDark,       talkReply (GameEventID 100602) picPiccolo
                            "B4F's Belfry is dark in the middle.\nWatch your step or ask Nix for a shortcut."
                            "B4Fの鐘楼の真ん中は真っ暗だよ。\nニクスに抜け道を聞くのも手だね。")
         , (kwBye,        say picPiccolo "Tick-tock!" "チクタク、またね。"
                          <> Ev.Reference (GameEventID 100601))
         , ("\n",         Ev.Reference (GameEventID 100601))
         , ("",           talkReply (GameEventID 100602) picPiccolo
                            "Click-clack... That gear is missing."
                            "カチャカチャ……その歯車は見当たらないや。")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #7: Elder Olga the Bellkeeper (B4F 6,10 — Hidden Chapel) — 100700..100709
-- --------------------------------------------------------------------------

olgaEvents :: [(GameEventID, Ev.Define)]
olgaEvents =
  [ (GameEventID 100700,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picOlga
         "An elderly monk stands before a dim altar.\n'...Someone still heard the Echo Bell.'"
         "薄暗い礼拝堂の祭壇の前に、老僧が佇んでいる。\n「……反響の鐘を聴いた者が、まだおったか。」"
    <> Ev.Reference (GameEventID 100701)
    )
  , (GameEventID 100701,
       npcMenu (EnJp "Elder Monk" "老僧") picOlga
         (GameEventID 100702)
         (GameEventID 100703)
         (GameEventID 100704)
         (say picOlga "Walk gently into the deep." "深き闇に気をつけて進め。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100704,
       say picOlga
         "The old monk keeps his eyes closed in silence.\nYour hand lowers on its own."
         "老僧は静かに目を閉じたまま動かない。\n刃を振り下ろす気力が削がれた。"
       <> Ev.Reference (GameEventID 100701)
    )
  , (GameEventID 100703,
       Ev.SelectItem (EnJp "Elder Olga" "老僧オルガ") picOlga
         [ ( Just (read "225")
           , say picOlga
               "Commander Albert's silver locket.\nCarry it to his memory monument on B6F\nand to Lady Celestia on B7F."
               "アルベルト団長の銀のロケットじゃ。\nB6Fの記憶の碑、そしてB7Fのセレスティア様へ\n届けてやってくれ。"
             <> Ev.Reference (GameEventID 100701)
           )
         , ( Just (read "223")
           , say picOlga
               "My old tuning fork. Its note still matches\nthe Astral Bell's true pitch."
               "わしの古い音叉か。今も星鐘の\n本来の音階を覚えておるな。"
             <> Ev.Reference (GameEventID 100701)
           )
         , ( Just (read "220")
           , say picOlga
               "The crest of Astoria's Knights.\nAlbert and Val wore it with pride."
               "アストリア騎士団の紋章じゃ。\nアルベルト様もヴァル殿も誇りにしておった。"
             <> Ev.Reference (GameEventID 100701)
           )
         , ( Just (read "204")
           , say picOlga
               "The restored star chart. Those coordinates\nlead to the Bell Gate and Albert's monument."
               "復元された星図か。その座標が\n星鐘の門とアルベルト様の碑へ導くじゃろう。"
             <> Ev.Reference (GameEventID 100701)
           )
         , ( Nothing
           , say picOlga
               "I have no need of worldly things now."
               "老いた鐘守には、もう必要のない品じゃ。"
             <> Ev.Reference (GameEventID 100701)
           )
         ]
       <> Ev.Reference (GameEventID 100701)
    )
  , (GameEventID 100702,
       Ev.Ask (EnJp "Ask about what?" "何を尋ねる？") picOlga
         [ (kwHello,      talkReply (GameEventID 100702) picOlga
                            "Peace to you, travelers.\nFew find the way into this hidden chapel."
                            "安らぎを、旅の者よ。\nこの隠し礼拝堂へ辿り着くとは珍しい。")
         , (kwName,       talkReply (GameEventID 100702) picOlga
                            "Olga, the last Bellkeeper of Astoria.\nI witnessed the Night of Ashes to its end."
                            "アストリア最後の鐘守、オルガじゃ。\n10年前の《灰の夜》のすべてを見届けた者よ。")
         , (kwHelp,       talkReply (GameEventID 100702) picOlga
                            "Ask of Albert, Celestia, or the Night of\nAshes. I have kept his final keepsake safe."
                            "アルベルト様、セレスティア様、あるいは\n《灰の夜》について尋ねるがよい。\n最期の遺品を預かっておる。")
         , (kwFight,      Ev.Reference (GameEventID 100704))
         , (kwRestore,    talkReply (GameEventID 100702) picOlga
                            "Fine on B2F can mend the torn star chart\nand charred codex."
                            "破れた星図や写本はB2Fのフィーネ殿が\n復元してくれるはずじゃ。")
         , (kwBernard,    talkReply (GameEventID 100702) picOlga
                            "A good man. His granddaughter Lily's spirit\nstill echoes softly in the B3F canals."
                            "良き男じゃった。孫娘のリリィの想いは\n今もB3Fの水路に静かに響いておる。")
         , (kwGareth,     talkReply (GameEventID 100702) picOlga
                            "Gareth was loyal to the very end.\nEven death could not move him from his post."
                            "忠義の騎士じゃった。\n死してなお、持ち場を離れぬほどにな。")
         , (kwFine,       talkReply (GameEventID 100702) picOlga
                            "Lady Celestia's dearest friend.\nShe stayed underground seeking a gentle cure."
                            "セレスティア様の親友じゃ。\n彼女を傷つけぬ救済を探し続けておる。")
         , (kwMordo,      talkReply (GameEventID 100702) picOlga
                            "A peddler living in the warped bazaar.\nGreedy, yet he causes no true malice."
                            "迷宮の歪みに住み着いた商人か。\n強欲じゃが、根からの悪人ではない。")
         , (kwLily,       talkReply (GameEventID 100702) picOlga
                            "Poor child. She remembered the bell's lullaby\nand guided you here."
                            "哀れな子じゃ。鐘の子守唄を覚えていて、\nそなたらをここへ導いてくれたのだな。")
         , (kwPiccolo,    talkReply (GameEventID 100702) picOlga
                            "An old festival toy from the castle.\nAlbert often wound its spring for his sister."
                            "城の古い玩具じゃ。アルベルト様が妹君を\n笑わせようと、よくネジを巻いておられた。")
         , (kwOlga,       talkReply (GameEventID 100702) picOlga
                            "I stayed in this chapel for ten years,\nwaiting to pass Albert's locket to worthy hands."
                            "アルベルト様のロケットを託せる者を待ち、\nこの礼拝堂に10年留まっておったのじゃ。")
         , (kwVal,        talkReply (GameEventID 100702) picOlga
                            "Vice-Captain Val fell beside his lord on B5F.\nHe guards the Bell's pendulum even now."
                            "副官ヴァル殿はB5Fで主君と共に散った。\n今も星鐘の振り子を守り続けておる。")
         , (kwNix,        talkReply (GameEventID 100702) picOlga
                            "A rare kobold who prefers scraps of paper\nto violence. Treat him kindly."
                            "争いを好まぬ珍しきコボルトじゃ。\n紙片を集めておるゆえ、優しく接してやれ。")
         , (kwCelestia,   talkReply (GameEventID 100702) picOlga
                            "She forced the Bell to save Albert, paying\nwith her own memory. Having forgotten his death,\nshe froze time itself to undo that night."
                            "彼女は兄を救おうと星鐘を強制起動し、\n代償に記憶を失った。兄の死すら忘れたまま、\nあの日をやり直すため時を止め続けておる。")
         , (kwAlbert,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 225) False
                  , talkReply (GameEventID 100702) picOlga
                      "Albert died shielding Celestia from the Bell.\nTake his Silver Locket to B6F's monument\nand deliver his last word to her."
                      "アルベルト様は星鐘の暴走から妹を庇い、\nわしの腕の中で息を引き取った。\n銀のロケットをB6Fの碑と巫女様へ届けよ。"
                  )
                , ( Ev.Otherwise
                  , Ev.ChangeEventFlag 10 (parse' "1")
                    <> say picOlga
                         "Albert died in my arms shielding Celestia.\nWith his last breath he left a word for her\ninscribed with this Silver Locket. Take it."
                         "アルベルト様は妹を庇い、わしの腕の中で\n最期の言葉を遺して逝かれた。\nこの銀のロケットをそなたらに託そう。"
                    <> Ev.GetItem Ev.All (read "225") True
                         [ Ev.PlayBGM (EventBGMOnce "getItem")
                           <> Ev.Message
                                (EnJp "Received Silver Locket."
                                      "銀のロケットを受け取った。")
                                picOlga
                           <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                         , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picOlga
                         ]
                    <> Ev.Reference (GameEventID 100702)
                  )
                ]
           )
         , (kwLocket,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 225) False
                  , talkReply (GameEventID 100702) picOlga
                      "You hold the Silver Locket.\nSeek Albert's monument eight paces west and\nfifteen paces north in the Boundless Field."
                      "銀のロケットはすでに託した。\n無辺の記憶野の入口から西へ8歩、北へ15歩――\nそこに佇む記憶の碑を訪ねよ。"
                  )
                , ( Ev.Otherwise
                  , Ev.ChangeEventFlag 10 (parse' "1")
                    <> say picOlga
                         "This Silver Locket was Commander Albert's\nfinal keepsake for his sister. Take it to B6F."
                         "アルベルト様が妹君へ遺した銀のロケットじゃ。\nこれを持ってB6Fの記憶の碑へ向かえ。"
                    <> Ev.GetItem Ev.All (read "225") True
                         [ Ev.PlayBGM (EventBGMOnce "getItem")
                           <> Ev.Message
                                (EnJp "Received Silver Locket."
                                      "銀のロケットを受け取った。")
                                picOlga
                           <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                         , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picOlga
                         ]
                    <> Ev.Reference (GameEventID 100702)
                  )
                ]
           )
         , (kwBell,       talkReply (GameEventID 100702) picOlga
                            "The Astral Bell rewinds disaster once a century\nat the cost of memory. Celestia halted its\npendulum, trapping both dead and living."
                            "星鐘は記憶を代償に厄災を巻き戻す遺物じゃ。\n振り子を無理やり止めたため、\n生者も亡霊もこの迷宮に閉じ込められた。")
         , (kwAshes,      talkReply (GameEventID 100702) picOlga
                            "Plague and monsters struck Astoria together.\nCelestia ran to the Bell; Albert fell saving\nher; and time fractured into these seven floors."
                            "疫病と魔物が同時に襲った夜じゃ。\n星鐘を動かした妹を庇いアルベルト様は散り、\n砕けた時がこの7つの階層を生んだ。")
         , (kwPaper,      talkReply (GameEventID 100702) picOlga
                            "Albert carved coordinates onto a star chart\nbefore space tore it in three. Restore it\nwith Fine to navigate B6F."
                            "空間が裂ける直前、アルベルト様が座標を\n記した星図じゃ。フィーネ殿に復元してもらい、\nB6Fを歩む道標とせよ。")
         , (kwCodex,      talkReply (GameEventID 100702) picOlga
                            "The charred codex shows the Ashwing Gargoyle.\nIts true name breaks the sealed door on B5F."
                            "焼け焦げた写本に描かれたのは石翼の魔物。\nその真の名がB5Fの封印扉を開く鍵じゃ。")
         , (kwMap,        talkReply (GameEventID 100702) picOlga
                            "On B6F, no walls remain. Only DUMAPIC and\nthe restored star chart will guide your steps."
                            "B6Fには壁がない。DUMAPICと\n復元した星図の座標だけを頼りに進め。")
         , (kwSong,       talkReply (GameEventID 100702) picOlga
                            "The Bellkeeper's lullaby: North, East, South,\nWest, and East once more. You answered it well."
                            "鐘守の子守唄――北、東、南、西、そして東。\n見事に響かせてくれたな。")
         , (kwEcho,       talkReply (GameEventID 100702) picOlga
                            "The Echo Ritual confirmed your resolve.\nNow carry the truth down to B6F and B7F."
                            "反響の儀は果たされた。\nあとは真相をB6FとB7Fへ届けるだけじゃ。")
         , (kwPendulum,   talkReply (GameEventID 100702) picOlga
                            "Sir Val keeps the Bell's pendulum on B5F.\nFace his trial to open the path to B6F."
                            "星鐘の振り子はB5Fのヴァル殿が守っておる。\n彼の試練を越え、B6Fへの道を開け。")
         , (kwEndless,    talkReply (GameEventID 100702) picOlga
                            "The Endless Field holds Celestia's lost memories.\nEight paces west and fifteen north from its\nportal stands Lord Albert's monument."
                            "無辺の記憶野は巫女様が捧げた記憶の残骸じゃ。\n入口から西へ8歩、北へ15歩の彼方に、\nアルベルト様の記憶の碑が佇んでおる。")
         , (kwOathSecret, talkReply (GameEventID 100702) picOlga
                            "'Swear by the stars, shield the dawn.'\nAlbert kept that oath to his last breath."
                            "『星に誓い、夜明けを護る』。\nアルベルト様は最期までその誓いを貫かれた。")
         , (kwOathTopic,  talkReply (GameEventID 100702) picOlga
                            "The knights' oath was born to protect\nAstoria's dawn, not to freeze its yesterday."
                            "騎士団の誓いは昨日を凍らせるためではなく、\n夜明けを護るためにあったのじゃ。")
         , (kwMeat,       talkReply (GameEventID 100702) picOlga
                            "Offer dried meat to Nix on this floor.\nHe guards two pages that fell from above."
                            "この階のニクスに干し肉を分けてやれ。\n上から落ちた2枚の紙片を持っておる。")
         , (kwAstoria,    talkReply (GameEventID 100702) picOlga
                            "Release Celestia from her frozen grief,\nand Astoria will greet the morning again."
                            "凍りついた悲しみから巫女様を解き放てば、\nアストリアに再び朝が訪れるじゃろう。")
         , (kwTomorrow,   talkReply (GameEventID 100702) picOlga
                            "'Tomorrow'... Yes. Albert's final wish was:\n'Do not redo yesterday. Walk into tomorrow.'\nSpeak it to Celestia with his locket."
                            "『あした』……そうじゃ。アルベルト様の\n最期の願いは『昨日をやり直すな、あしたへ進め』。\nロケットと共に巫女様へ伝えてくれ。")
         , (kwMaze,       talkReply (GameEventID 100702) picOlga
                            "Beyond this Belfry lies B5F, the Forgotten\nBattlefield, where Sir Val awaits."
                            "この鐘楼の下はB5F《忘れられた戦場》じゃ。\n灰の騎士ヴァル殿が待っておる。")
         , (kwArchive,    talkReply (GameEventID 100702) picOlga
                            "Fine's archive on B2F preserves what little\nrecord remains of the Bell."
                            "B2Fの書庫には、星鐘にまつわるわずかな\n記録が残されておる。")
         , (kwArmor,      talkReply (GameEventID 100702) picOlga
                            "Steel rusts and flesh turns to ash,\nyet a last wish endures."
                            "鋼は錆び、身は灰となっても、\n遺された願いだけは消えぬものじゃ。")
         , (kwSearch,     talkReply (GameEventID 100702) picOlga
                            "Seek the monument on B6F with Albert's locket,\nthen face Celestia on B7F."
                            "銀のロケットを手にB6Fの記憶の碑を訪ね、\nその後にB7Fのセレスティア様と向き合え。")
         , (kwBuy,        talkReply (GameEventID 100702) picOlga
                            "This is a chapel, not a market."
                            "ここは礼拝堂じゃ。商いの場ではない。")
         , (kwFlower,     talkReply (GameEventID 100702) picOlga
                            "Lily's pressed flower will bring peace\nto old Bernard's heart."
                            "リリィの押し花は、老いたベルナール殿の\n心を慰めるじゃろう。")
         , (kwFork,       talkReply (GameEventID 100702) picOlga
                            "A tuning fork of the Bellkeepers.\nIts note still lingers in these halls."
                            "鐘守が用いた音叉じゃ。\n今もこの鐘楼にその響きが残っておる。")
         , (kwRiddle,     talkReply (GameEventID 100702) picOlga
                            "Piccolo's riddles preserve the old survey laws."
                            "ピッコロのなぞなぞには古い測量の法がある。")
         , (kwDark,       talkReply (GameEventID 100702) picOlga
                            "Darkness blankets the middle Belfry.\nStarlight or LOMILWA pierces it."
                            "鐘楼の中ほどは暗闇に閉ざされておる。\n星明かりかLOMILWAで照らすがよい。")
         , (kwBye,        say picOlga "May dawn find you." "夜明けが訪れますように。"
                          <> Ev.Reference (GameEventID 100701))
         , ("\n",         Ev.Reference (GameEventID 100701))
         , ("",           talkReply (GameEventID 100702) picOlga
                            "Silence answers nothing of that."
                            "それについては語るべき言葉を持たぬ。")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #9: Nix the Kobold Scribe (B4F 10,-8) — IDs 100900..100909
-- --------------------------------------------------------------------------

nixEvents :: [(GameEventID, Ev.Define)]
nixEvents =
  [ (GameEventID 100900,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picNix
         "A small kobold clutches scraps of paper.\n'No fight! Nix good kobold!'"
         "小柄なコボルトが紙片を抱えて身を縮めている。\n「タタカワナイ！ ニクス、イイコボルト！」"
    <> Ev.Reference (GameEventID 100901)
    )
  , (GameEventID 100901,
       npcMenu (EnJp "Kobold" "コボルト") picNix
         (GameEventID 100902)
         (GameEventID 100903)
         (GameEventID 100904)
         (say picNix "Bye-bye, kind humans!" "バイバイ、ヤサシイニンゲン！"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100904,
       say picNix
         "Nix yelps and ducks behind a pile of crates.\n'No hit! Nix not bad monster!'"
         "ニクスは悲鳴を上げて木箱の陰に隠れた。\n「タタカナイデ！ ニクス、ワルクナイ！」"
       <> Ev.Reference (GameEventID 100901)
    )
  , (GameEventID 100903,
       Ev.SelectItem (EnJp "Nix" "ニクス") picNix
         [ ( Just (read "222")
           , Ev.LostItem Ev.Leader (read "222")
               [ Ev.ChangeEventFlag 11 (parse' "1")
                 <> Ev.PlaySoundEffect KickDoor
                 <> say picNix
                      "MEAT! Tasty dried meat!\nNix trades shiny star paper AND burnt monster\npaper! And Nix unlocks the east bypass door!"
                      "ニク！ ウマイ干し肉！\nお礼に光る星図の紙と焦げた写本あげる！\nあと暗闇の手前、東の抜け道も開けたヨ！"
                 <> Ev.Switch
                      [ ( Ev.Or [Ev.PartyHasItem (ItemID 203) False, Ev.PartyHasItem (ItemID 204) False]
                        , Ev.Events []
                        )
                      , ( Ev.Otherwise
                        , Ev.GetItem Ev.All (read "203") True
                            [ Ev.PlayBGM (EventBGMOnce "getItem")
                              <> Ev.Message
                                   (EnJp "Received Torn Star Chart C."
                                         "破れた星図の欠片Cを受け取った。")
                                   (Just $ List [Single (PictureID 103), Single (PictureID 51)])
                              <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                            , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picNix
                            ]
                        )
                      ]
                 <> Ev.Switch
                      [ ( Ev.Or [Ev.PartyHasItem (ItemID 213) False, Ev.PartyHasItem (ItemID 214) False]
                        , Ev.Events []
                        )
                      , ( Ev.Otherwise
                        , Ev.GetItem Ev.All (read "213") True
                            [ Ev.PlayBGM (EventBGMOnce "getItem")
                              <> Ev.Message
                                   (EnJp "Received Charred Codex 3."
                                         "焼け焦げた写本3を受け取った。")
                                   (Just $ List [Clip (Single (PictureID 1144)) (Single (PictureID 113)), Single (PictureID 51)])
                              <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                            , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picNix
                            ]
                        )
                      ]
                 <> Ev.Reference (GameEventID 100901)
               , say picNix
                   "Leader must hold the meat."
                   "先頭のヒトが干し肉を持っててネ。"
                 <> Ev.Reference (GameEventID 100901)
               ]
           )
         , ( Nothing
           , say picNix
               "Not meat... Nix wants Mordo's dried meat!"
               "ニクじゃない……モルドの干し肉がホシイ！"
             <> Ev.Reference (GameEventID 100901)
           )
         ]
       <> Ev.Reference (GameEventID 100901)
    )
  , (GameEventID 100902,
       Ev.Ask (EnJp "Ask about what?" "何を尋ねる？") picNix
         [ (kwHello,      talkReply (GameEventID 100902) picNix
                            "Hi! Nix collects shiny papers here."
                            "コンニチハ！ ニクス、ここで紙を集めてるヨ。")
         , (kwName,       talkReply (GameEventID 100902) picNix
                            "Nix! Scribe kobold. Nix does not bite."
                            "ニクス！ 書記官コボルト。噛みつかないヨ。")
         , (kwHelp,       talkReply (GameEventID 100902) picNix
                            "Nix found two torn papers, and knows a\nshortcut past the dark hall. Bring dried meat!"
                            "破れた紙を2枚拾ったヨ。暗闇を避ける\n抜け道も知ってる。干し肉と交換しよう！")
         , (kwFight,      Ev.Reference (GameEventID 100904))
         , (kwRestore,    talkReply (GameEventID 100902) picNix
                            "Book lady Fine on B2F glues papers together!"
                            "B2Fの本のお姉さんが紙を繋ぐの上手だヨ！")
         , (kwBernard,    talkReply (GameEventID 100902) picNix
                            "Paper-drawing grandpa on B1F! Good human."
                            "紙を描くオジイサン！ イイニンゲン。")
         , (kwGareth,     talkReply (GameEventID 100902) picNix
                            "Scary iron ghost on B1F! Nix stays away."
                            "B1Fのコワイ鉄のオバケ！ 近づかないヨ。")
         , (kwFine,       talkReply (GameEventID 100902) picNix
                            "Book lady on B2F! Take Nix's papers to her."
                            "B2Fの本ばっかり読むヒト。ニクスの紙を見せなヨ。")
         , (kwMordo,      talkReply (GameEventID 100902) picNix
                            "Mordo on B3F has tasty dried meat!\nBring it to Nix!"
                            "B3Fのモルド、ウマイ干し肉持ってる！\nニクスに持ってきてネ！")
         , (kwLily,       talkReply (GameEventID 100902) picNix
                            "Glowing singing girl on B3F! Pretty voice."
                            "B3Fのウタう光るオンナノコ。綺麗な声だヨ。")
         , (kwPiccolo,    talkReply (GameEventID 100902) picNix
                            "Shiny noisy doll on B3F! Nix's friend."
                            "キラキラうるさい人形。ニクスのトモダチ！")
         , (kwOlga,       talkReply (GameEventID 100902) picNix
                            "Kind bell grandpa behind hidden chapel\nup north on this floor."
                            "この階の北の隠し礼拝堂にいる、\nヤサシイ鐘のオジイサンだヨ。")
         , (kwVal,        talkReply (GameEventID 100902) picNix
                            "Strong ash knight on B5F! Nix runs away,\nbut he never swings at Nix."
                            "B5Fのツヨイ灰の騎士！ ニクス逃げるけど、\nあのお兄さんはニクスを斬らないヨ。")
         , (kwNix,        talkReply (GameEventID 100902) picNix
                            "Nix is smart kobold! Hungry, though..."
                            "ニクス、賢いコボルト！ でもお腹ペコペコ……。")
         , (kwCelestia,   talkReply (GameEventID 100902) picNix
                            "Crying lady way down below. Makes white fog."
                            "ずっと下で泣いてるヒト。白い霧を出してる。")
         , (kwAlbert,     talkReply (GameEventID 100902) picNix
                            "Kind grandpa Olga keeps Albert's shiny\nsilver necklace."
                            "鐘のオジイサンがアルベルトの\nキラキラの首飾りを持ってるヨ。")
         , (kwBell,       talkReply (GameEventID 100902) picNix
                            "Big bell stopped ringing. Everything got\ncold and quiet."
                            "大きな鐘が止まって、迷宮が寒くなったヨ。")
         , (kwAshes,      talkReply (GameEventID 100902) picNix
                            "Scary night of falling ash! Papers blew\nall the way down here."
                            "灰が降ったコワイ夜！ 紙がたくさん飛んできた。")
         , (kwPaper,
              Ev.Switch
                [ ( Ev.FormulaCheckParty (parse' "(evf.11>=1)*100")
                  , Ev.Switch
                      [ ( Ev.Or [Ev.PartyHasItem (ItemID 203) False, Ev.PartyHasItem (ItemID 204) False]
                        , talkReply (GameEventID 100902) picNix
                            "Nix already gave you Star Chart C!\nShow A, B, and C to Fine on B2F."
                            "星図の欠片Cはもう渡したヨ！\nB2FのフィーネにA・B・Cを見せなヨ。"
                        )
                      , ( Ev.Otherwise
                        , Ev.GetItem Ev.All (read "203") True
                            [ Ev.Message (EnJp "Received Torn Star Chart C." "破れた星図の欠片Cを受け取った。")
                                (Just $ List [Single (PictureID 103), Single (PictureID 51)])
                            , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picNix
                            ]
                          <> Ev.Reference (GameEventID 100902)
                        )
                      ]
                  )
                , ( Ev.Otherwise
                  , talkReply (GameEventID 100902) picNix
                      "Nix has Torn Star Chart C!\nShow Nix Mordo's dried meat to trade!"
                      "破れた星図の欠片C、ニクス持ってるヨ！\nモルドの干し肉を見せてくれたら交換する！"
                  )
                ]
           )
         , (kwCodex,
              Ev.Switch
                [ ( Ev.FormulaCheckParty (parse' "(evf.11>=1)*100")
                  , Ev.Switch
                      [ ( Ev.Or [Ev.PartyHasItem (ItemID 213) False, Ev.PartyHasItem (ItemID 214) False]
                        , talkReply (GameEventID 100902) picNix
                            "Nix already gave you Charred Codex 3!\nNote says: weak to fire!"
                            "焼け焦げた写本3はもう渡したヨ！\n余白に『炎に弱い』って書いてあったネ！"
                        )
                      , ( Ev.Otherwise
                        , Ev.GetItem Ev.All (read "213") True
                            [ Ev.Message (EnJp "Received Charred Codex 3." "焼け焦げた写本3を受け取った。")
                                (Just $ List [Clip (Single (PictureID 1144)) (Single (PictureID 113)), Single (PictureID 51)])
                            , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picNix
                            ]
                          <> Ev.Reference (GameEventID 100902)
                        )
                      ]
                  )
                , ( Ev.Otherwise
                  , talkReply (GameEventID 100902) picNix
                      "Nix has Charred Codex 3 too!\nBring dried meat from Mordo on B3F!"
                      "焼け焦げた写本3も持ってるヨ！\nB3Fのモルドの干し肉と交換だヨ！"
                  )
                ]
           )
         , (kwMap,        talkReply (GameEventID 100902) picNix
                            "Give Nix dried meat and Nix unlocks\nthe east bypass door before the dark hall!"
                            "干し肉をくれたら、暗闇の手前の東にある\n迂回の抜け道を開けてあげるヨ！")
         , (kwSong,       talkReply (GameEventID 100902) picNix
                            "Lily's song opens kind grandpa's door\non the Echo Stone in the center hall!"
                            "リリィの唄を鐘楼の真ん中の反響の床で\nやると、北のオジイサンの扉が開くヨ！")
         , (kwEcho,       talkReply (GameEventID 100902) picNix
                            "Stand on the Echo Stone by the plaque and\nface North, East, South, West, East! Ding!"
                            "青銅の碑の横の反響の床で、北・東・南・西・\n東を向くの！鐘が鳴って礼拝堂が開くヨ！")
         , (kwLocket,     talkReply (GameEventID 100902) picNix
                            "Kind grandpa Olga has the shiny locket."
                            "キラキラのロケットはオルガ様が持ってるヨ。")
         , (kwPendulum,   talkReply (GameEventID 100902) picNix
                            "Ash knight on B5F guards the pendulum."
                            "振り子はB5Fの灰の騎士が守ってるヨ。")
         , (kwEndless,    talkReply (GameEventID 100902) picNix
                            "Big white nothing below B5F. Too scary!"
                            "B5Fの下の真っ白な広場。コワイヨ！")
         , (kwOathSecret, talkReply (GameEventID 100902) picNix
                            "Pretty knight words!"
                            "カッコイイ騎士の言葉だネ！")
         , (kwOathTopic,  talkReply (GameEventID 100902) picNix
                            "Knights' oath opens the B1F iron ghost gate."
                            "B1Fの鉄のオバケを通る合言葉だネ。")
         , (kwMeat,       talkReply (GameEventID 100902) picNix
                            "DRIED MEAT! Mordo on B3F sells it!\nShow it to Nix for two rare papers!"
                            "干し肉！ B3Fのモルドが売ってるヨ！\n見せてくれたら大事な紙を2枚ともあげる！")
         , (kwAstoria,    talkReply (GameEventID 100902) picNix
                            "Sunny city up top! Nix wants to see it once."
                            "上の明るい街！ 一度だけ見てみたいな。")
         , (kwTomorrow,   talkReply (GameEventID 100902) picNix
                            "Tomorrow means more dried meat!"
                            "『あした』になったら、また干し肉食べたいな！")
         , (kwMaze,       talkReply (GameEventID 100902) picNix
                            "This floor is tall Belfry. Middle is dark,\ntop right has stairs to B5F."
                            "ここは縦長の鐘楼だヨ。真ん中は真っ暗、\n北東にB5Fへの階段があるヨ。")
         , (kwArchive,    talkReply (GameEventID 100902) picNix
                            "B2F has lots of paper. Nix wants to live there."
                            "B2Fは紙がいっぱい。ニクスも住みたいな。")
         , (kwArmor,      talkReply (GameEventID 100902) picNix
                            "Heavy armor clanks loud in the dark hall."
                            "重い鎧は暗闇でガチャンガチャン鳴るヨ。")
         , (kwSearch,     talkReply (GameEventID 100902) picNix
                            "Looking for papers? Trade meat with Nix!"
                            "紙を探してるなら、干し肉と交換しよう！")
         , (kwBuy,        talkReply (GameEventID 100902) picNix
                            "No gold needed! Nix only trades for meat."
                            "お金はイラナイ！ 干し肉だけでいいヨ！")
         , (kwFlower,     talkReply (GameEventID 100902) picNix
                            "Pretty flower from the singing girl."
                            "ウタうお姉さんの綺麗な花だネ。")
         , (kwFork,       talkReply (GameEventID 100902) picNix
                            "Ding-dong metal stick! Sounds like the bell."
                            "チーンって鳴る棒！ 鐘みたいな音だヨ。")
         , (kwRiddle,     talkReply (GameEventID 100902) picNix
                            "Piccolo's riddles make Nix's head spin."
                            "ピッコロのなぞなぞ、ニクスの頭がグルグルする。")
         , (kwDark,       talkReply (GameEventID 100902) picNix
                            "Middle of the belfry is pitch dark! Trade meat\nand Nix opens the east bypass door!"
                            "鐘楼の真ん中は真っ暗だヨ！ 干し肉くれたら\n暗闇の手前、東の抜け道を開けてあげる！")
         , (kwBye,        say picNix "Come back with meat!" "また干し肉持ってきてネ！"
                          <> Ev.Reference (GameEventID 100901))
         , ("\n",         Ev.Reference (GameEventID 100901))
         , ("",           talkReply (GameEventID 100902) picNix
                            "Nix does not know that word..."
                            "ニクス、その言葉はシラナイ……。")
         ]
    )
  ]
