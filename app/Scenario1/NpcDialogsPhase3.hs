{-# LANGUAGE OverloadedStrings #-}
module Scenario1.NpcDialogsPhase3
  ( npcEventsPhase3
  , picVal, picCelestia, picBossFull, picBossWeak
  ) where

import PreludeL
import qualified Data.Map as Map
import qualified Data.GameEvent as Ev
import Data.Primitive
import Data.Formula
import Data.PlayEvent
import Scenario1.NpcDialogs
import Scenario1.NpcDialogsPhase2 (picOlga)

-- ==========================================================================
-- Phase 3 Portraits
-- ==========================================================================

picVal, picCelestia, picBossFull, picBossWeak :: Maybe PictureInf
picVal      = Just $ Single $ PictureID 1326 -- Silent Knight (Sir Val)
picCelestia = Just $ Single $ PictureID 1181 -- High Priestess (Celestia)
picBossFull = Just $ Single $ PictureID 1009 -- Angel (Astral Bell Guardian)
picBossWeak = Just $ Single $ PictureID 1148 -- Ghost (Echo of the Astral Bell)

-- Extra Phase 3 topic keywords
kwTrial :: String
kwTrial = "trial\ntest\nsword\nblade\n試練\nしれん\n剣\nけん\n決闘\nけっとう"

kwSeal :: String
kwSeal = "seal\ngargoyle\nashwing\n封印\nふういん\n扉\nとびら\nガーゴイル\nがーごいる\n灰翼\nはいよく"

kwMonument :: String
kwMonument = "monument\nstone\nword\nmessage\n碑\nひ\n石碑\nせきひ\n言葉\nことば\n真の言葉\nしんのことば"

-- ==========================================================================
-- Phase 3 NPC & Phantom Events:
--   #8  Sir Val          (B5F  5, 6) : 100800..100809
--   #10 Celestia         (B7F  0, 0) : 101000..101009
--   B6F Memory Phantoms  (0,5)(5,0)(-4,8) : 101010..101012
-- All NPCs share the exact same 4-option `npcMenu` (T / G / F / L).
-- All lines are wrapped strictly to <= 54 half-width columns.
-- ==========================================================================

npcEventsPhase3 :: Ev.DB
npcEventsPhase3 = Map.fromList $
     valEvents
  ++ celestiaEvents
  ++ phantomEvents
  ++ castleReturnEndingEvents

-- --------------------------------------------------------------------------
-- NPC #8: Sir Val the Ashen Knight (B5F 5,6) — IDs 100800..100809
-- --------------------------------------------------------------------------

valEvents :: [(GameEventID, Ev.Define)]
valEvents =
  [ (GameEventID 100800,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.12>=1)*100")
           , say picVal
               "Sir Val rests his hands on his greatsword.\n'The north gate stands open. Go on.'"
               "灰の騎士ヴァルが大剣に手を置いて立っている。\n「北の門は開いた。先へ進むがいい。」"
           )
         , ( Ev.Otherwise
           , say picVal
               "A knight in ash-stained plate rises silently.\n'Beyond this ground lies the Boundless Field.'"
               "灰を被った甲冑の騎士が静かに立ち上がった。\n「この戦場の先には、無辺の記憶野がある。」"
           )
         ]
    <> Ev.Reference (GameEventID 100801)
    )
  , (GameEventID 100801,
       npcMenu (EnJp "Ashen Knight" "灰の騎士") picVal
         (GameEventID 100802)
         (GameEventID 100803)
         (GameEventID 100805)
         (say picVal "May the stars guard your steps." "星の導きがあらんことを。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  -- Trial Duel (entered via F)Attack or Talk -> fight/trial/pendulum)
  , (GameEventID 100805,
       Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.12>=1)*100")
           , say picVal
               "'You seek another crossing of blades?\nVery well. Show me your steel once more.'"
               "「再び剣を交えるか。\nよかろう。その刃、もう一度見せてもらおう。」"
           )
         , ( Ev.Otherwise
           , say picVal
               "'Only one who endures my blade may bear\nthe Pendulum into the Boundless Field.\nDraw your weapons!'"
               "「我が剣を受け止めた者にのみ、\n星鐘の振り子を託す定めだ。\n武器を構えよ。」"
           )
         ]
    <> Ev.StartBattle (read "204")
         ( -- Victory
           Ev.PlayBGM (EventBGM "themeOfSoleil")
           <> Ev.Switch
                [ ( Ev.FormulaCheckParty (parse' "(evf.12=0)*100")
                  , Ev.ChangeEventFlag 12 (parse' "1")
                    <> Ev.PlaySoundEffect KickDoor
                    <> say picVal
                         "Val lowers his sword and bows his head.\n'Splendid. Worthier than my own blade.\nTake this pendulum. The north gate is open.'"
                         "ヴァルは剣を収め、深く一礼した。\n「見事だ。我が刃よりはるかに確かな力。\nこの振り子を受け取れ。北の門は開かれた。」"
                    <> Ev.GetItem Ev.All (read "226") True
                         [ Ev.PlayBGM (EventBGMOnce "getItem")
                           <> Ev.Message
                                (EnJp "You received Bell's Pendulum."
                                      "星鐘の振り子を受け取った。")
                                picVal
                           <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                         , Ev.Message
                             (EnJp "The party's packs are full."
                                   "荷物が一杯だ。")
                             picVal
                         ]
                    <> say picVal
                         "'Beyond the gate lies the Boundless Field.\nIf you hold Commander Albert's keepsake,\nfind his monument before facing Celestia.'"
                         "「門の先に広がるのは無辺の記憶野だ。\n団長の形見を持つなら、セレスティアの前に\n彼の記憶の碑を探し出してくれ。」"
                  )
                , ( Ev.Otherwise
                  , Ev.Switch
                      [ ( Ev.PartyHasItem (ItemID 226) False
                        , say picVal
                            "'Your steel has not dulled. Well fought.'"
                            "「変わらぬ見事な剣筋だ。」"
                        )
                      , ( Ev.Otherwise
                        , Ev.GetItem Ev.All (read "226") True
                            [ Ev.Message
                                (EnJp "You received Bell's Pendulum."
                                      "星鐘の振り子を受け取った。")
                                picVal
                            , Ev.Message
                                (EnJp "The party's packs are full."
                                      "荷物が一杯だ。")
                                picVal
                            ]
                        )
                      ]
                  )
                ]
           <> Ev.Reference (GameEventID 100801)
         )
         ( -- Escaped
           Ev.PlayBGM (EventBGM "themeOfSoleil")
           <> say picVal
                "'Wise to step back. Return when ready.'"
                "「退くのもまた戦術。備えてからまた来い。」"
           <> Ev.PlayBGM Ambient
           <> Ev.Escape
         )
    )
  -- Show Item to Sir Val
  , (GameEventID 100803,
       Ev.SelectItem (EnJp "Sir Val" "ヴァル") picVal
         [ ( Just (read "225")
           , say picVal
               "Val kneels at the sight of the silver locket.\n'Commander Albert's keepsake... Olga kept it.\nCarry it to his monument in the Boundless Field.'"
               "ヴァルは銀のロケットを見て片膝をついた。\n「アルベルト団長の形見…オルガ殿が守ったか。\n無辺の記憶野にある団長の碑へ運んでくれ。」"
             <> Ev.Reference (GameEventID 100801)
           )
         , ( Just (read "220")
           , say picVal
               "'Our knights' crest... Gareth still holds the\ngate on B1F, does he? Tell him his watch\nwill end when the Bell rings again.'"
               "「我ら騎士団の紋章か…ガレスはまだ地下1階で\n門を守っているのだな。星鐘が再び鳴れば、\nその務めも終わると伝えてほしい。」"
             <> Ev.Reference (GameEventID 100801)
           )
         , ( Just (read "214")
           , say picVal
               "'That sketch... the Ashwing Gargoyle.\nIts true name unlocks the east seal door\non this floor. Supplies lie within.'"
               "「その姿は…灰翼のガーゴイルか。\n東の封印扉は、その真の名を告げれば開く。\n奥に騎士団の備蓄が残っているはずだ。」"
             <> Ev.Reference (GameEventID 100801)
           )
         , ( Just (read "204")
           , say picVal
               "'The restored star chart. Good.\nWithout those coordinates, the Boundless Field\nswallows even seasoned scouts.'"
               "「復元された星図だな。上出来だ。\nその座標がなければ、無辺の記憶野では\n熟練の斥候でも道を見失う。」"
             <> Ev.Reference (GameEventID 100801)
           )
         , ( Just (read "226")
           , say picVal
               "'Take the Pendulum to the north gate of B5F.\nIt will lead you down to B6F.'"
               "「星鐘の振り子を持って地下5階北の門へ行け。\nそこから地下6階へ降りられる。」"
             <> Ev.Reference (GameEventID 100801)
           )
         , ( Nothing
           , say picVal
               "'I have no need of that.'"
               "「それは私には不要なものだ。」"
             <> Ev.Reference (GameEventID 100801)
           )
         ]
       <> Ev.Reference (GameEventID 100801)
    )
  -- Talk (Ask Keyword) with Sir Val
  , (GameEventID 100802,
       Ev.Ask
         (EnJp "What do you ask Sir Val?"
               "ヴァルに何を尋ねますか？")
         picVal
         [ (kwBye,
              say picVal "Go with steady resolve." "揺るがぬ覚悟を持って行け。"
              <> Ev.Reference (GameEventID 100801))
         , ("\n", Ev.Reference (GameEventID 100801))
         , (kwHello,
              talkReply (GameEventID 100802) picVal
                "'Well met, travelers. Few reach this field.'"
                "「よくぞこの戦場まで辿り着いた。」")
         , (kwName,
              talkReply (GameEventID 100802) picVal
                "'I am Val, once deputy to Commander Albert.\nOnly my oath remains in this armor.'"
                "「私はヴァル。かつてアルベルト団長の副官だった。\n今は誓いだけがこの甲冑に留まっている。」")
         , (kwHelp,
              talkReply (GameEventID 100802) picVal
                "'To reach B6F, you must earn the Pendulum\nthrough my trial. To the east stands a sealed\ndoor bearing a monster's riddle.'"
                "「地下6階へ進むなら、我が試練を越えて\n星鐘の振り子を得るがいい。また東の奥には\n魔物の名を問う封印扉がある。」")
         , (kwFight ++ "\n" ++ kwTrial,
              Ev.Select
                (EnJp "'You accept the knight's trial?'\n\n  ^Y)es   ^N)o"
                      "「騎士の試練を受けるか？」\n\n  ^Y)はい   ^N)いいえ")
                picVal
                [ ("y", Ev.Reference (GameEventID 100805))
                , ("n", say picVal "'Prepare yourself first.'" "「まずは備えを整えよ。」"
                        <> Ev.Reference (GameEventID 100802))
                ])
         , (kwPendulum,
              Ev.Switch
                [ ( Ev.FormulaCheckParty (parse' "(evf.12>=1)*100")
                  , talkReply (GameEventID 100802) picVal
                      "'The Pendulum is yours. Carry it north\nto open the way into B6F.'"
                      "「星鐘の振り子はすでに託した。\n北の門から地下6階へ進むがいい。」"
                  )
                , ( Ev.Otherwise
                  , Ev.Select
                      (EnJp "'I guard the Bell's Pendulum.\nWill you face my blade to claim it?'\n\n  ^Y)es   ^N)o"
                            "「星鐘の振り子は私が預かっている。\n剣を交え、その資格を示すか？」\n\n  ^Y)はい   ^N)いいえ")
                      picVal
                      [ ("y", Ev.Reference (GameEventID 100805))
                      , ("n", say picVal "'When you are ready.'" "「覚悟が決まったら声をかけよ。」"
                              <> Ev.Reference (GameEventID 100802))
                      ]
                  )
                ])
         , (kwBernard,
              talkReply (GameEventID 100802) picVal
                "'Bernard the cartographer... He had a gentle\ngranddaughter. I hope his eyes still hold light.'"
                "「地図師のベルナール殿か…優しい孫娘がいたな。\n彼の瞳にまだ光が残っていればいいが。」")
         , (kwGareth,
              talkReply (GameEventID 100802) picVal
                "'My old comrade Gareth. Stubborn as iron,\nyet loyal past death. He stood watch to the end.'"
                "「戦友ガレスか。鉄のように頑固だが、\n死してもなお忠義を貫く男だ。」")
         , (kwFine,
              talkReply (GameEventID 100802) picVal
                "'Lady Fine survived the Night of Ashes?\nShe was Celestia's dearest friend.'"
                "「フィーネ殿は生き残っておられたか。\nセレスティア様の何よりの親友だった。」")
         , (kwMordo,
              talkReply (GameEventID 100802) picVal
                "'A battlefield scavenger on B3F. Greed drives\nhim, yet he has kept relics from rotting away.'"
                "「地下3階の戦場漁りか。強欲な男だが、\n遺物を朽ちさせずに残した点は悪くない。」")
         , (kwLily,
              talkReply (GameEventID 100802) picVal
                "'One of the young lives we failed to shield\non that night. May her song find peace.'"
                "「あの夜、我らが守り切れなかった命のひとつだ。\nせめてその歌声が安らぎを得られるように。」")
         , (kwPiccolo,
              talkReply (GameEventID 100802) picVal
                "'The festival clockwork still moves?\nCommander Albert used to wind its spring.'"
                "「祝祭のからくり人形がまだ動いているのか。\nかつてアルベルト団長がよくネジを巻いていた。」")
         , (kwOlga,
              talkReply (GameEventID 100802) picVal
                "'Elder Olga witnessed the Commander's final\nmoments. Listen to every word he tells you.'"
                "「老僧オルガ殿は団長の最期を看取った方だ。\n彼の語る真相を胸に刻め。」")
         , (kwVal,
              talkReply (GameEventID 100802) picVal
                "'My sword exists only as a trial.\nStrike it down and walk onward.'"
                "「我が剣は試練のためにのみ在る。\n打ち倒し、先へ進め。」")
         , (kwNix,
              talkReply (GameEventID 100802) picVal
                "'Do not harm that little kobold on B4F.\nHe only gathers fallen scraps of memory.'"
                "「地下4階の小鬼には手を出すな。\nあやつは落ちた記憶の紙片を集めているだけだ。」")
         , (kwCelestia,
              talkReply (GameEventID 100802) picVal
                "'Lady Celestia gave her own memories to hold\ntime still. Free her from eternity, I beg you.'"
                "「セレスティア様は自らの記憶を捧げ時を止めた。\nどうか、彼女を永遠の牢獄から救ってくれ。」")
         , (kwAlbert,
              talkReply (GameEventID 100802) picVal
                "'My lord Commander Albert. He fell shielding\nthe bell chamber, thinking only of his sister.'"
                "「我が主君アルベルト団長。\n最期まで妹君の明日を案じながら散った。」")
         , (kwBell,
              talkReply (GameEventID 100802) picVal
                "'The Astral Bell rests at B7F, beyond the\nBoundless Field. Its power now runs wild.'"
                "「星鐘は地下7階、無辺の記憶野の奥にある。\n今は主の願いを歪め、暴走を続けている。」")
         , (kwAshes,
              talkReply (GameEventID 100802) picVal
                "'Ten years ago, ash rained and monsters poured\ninto the vault. Our order held the line here.'"
                "「10年前の灰の夜、魔物の群れが押し寄せた。\n我ら騎士団はこの戦場で食い止め、果てた。」")
         , (kwPaper ++ "\n" ++ kwRestore,
              talkReply (GameEventID 100802) picVal
                "'Star charts of B6F were torn in the battle.\nIf Fine restored them, follow their numbers.'"
                "「地下6階の星図は戦乱で引き裂かれた。\nフィーネ殿が復元したなら、その座標を頼れ。」")
         , (kwCodex ++ "\n" ++ kwSeal,
              talkReply (GameEventID 100802) picVal
                "'East of this arena stands a sealed door.\nIt opens only to the true name of the stone-\nwinged beast depicted in the charred codex.'"
                "「この広間の東に封印扉がある。\n焼け焦げた写本に描かれた石翼の魔物――\nその真の名を告げれば道が開く。」")
         , (kwMap,
              talkReply (GameEventID 100802) picVal
                "'Use DUMAPIC on B6F without fail.\nThe white plain has no outer walls.'"
                "「地下6階では必ずDUMAPICを使え。\n白い平原には外周の壁が存在しない。」")
         , (kwSong ++ "\n" ++ kwEcho,
              talkReply (GameEventID 100802) picVal
                "'The bellkeepers' lullaby echoed from B4F.\nIt was an old prayer for calm nights.'"
                "「地下4階から響いた鐘守の子守唄か。\n穏やかな夜を願う古い祈りだった。」")
         , (kwLocket ++ "\n" ++ kwMonument,
              talkReply (GameEventID 100802) picVal
                "'Commander Albert left his final word on a\nmonument in B6F. Only his silver locket can\nawaken the words carved there.'"
                "「団長は地下6階の記憶の碑に最期の言葉を\n遺した。銀のロケットがなければ読めぬはずだ。」")
         , (kwEndless,
              talkReply (GameEventID 100802) picVal
                "'B6F is the Boundless Field of Memory.\nWhite pillars stand every five paces.\nNavigate by coordinates alone.'"
                "「地下6階は無辺の記憶野だ。\n5歩ごとに白い石柱が並んでいる。\n座標だけを頼りに進むのだ。」")
         , (kwOathSecret ++ "\n" ++ kwOathTopic,
              talkReply (GameEventID 100802) picVal
                "'Swear by the stars, shield the dawn.\nThat oath bound Albert, Gareth, and myself.'"
                "「『星に誓う、夜明けを護る』――\nそれが団長、ガレス、そして私の誓いだ。」")
         , (kwMeat,
              talkReply (GameEventID 100802) picVal
                "'Rations? I have no hunger left to feed.'"
                "「兵糧か。もはや空腹を覚える身ではない。」")
         , (kwAstoria,
              talkReply (GameEventID 100802) picVal
                "'Does the sun still rise over Astoria?\nThat thought alone is enough for a dead knight.'"
                "「アストリアには今も朝日が昇っているか。\nそれだけで、散った騎士には十分だ。」")
         , (kwTomorrow,
              talkReply (GameEventID 100802) picVal
                "'Tomorrow... Yes. That is the one gift the\nCommander wished his sister to keep.\nDeliver that word to Lady Celestia.'"
                "「あした…そうだ。それこそが団長が\n妹君に託したかった唯一の贈り物だ。\n必ずセレスティア様へ届けてくれ。」")
         , (kwMaze ++ "\n" ++ kwArchive ++ "\n" ++ kwArmor ++ "\n" ++ kwSearch ++ "\n" ++ kwBuy ++ "\n" ++ kwFlower ++ "\n" ++ kwFork ++ "\n" ++ kwRiddle ++ "\n" ++ kwDark,
              talkReply (GameEventID 100802) picVal
                "'The northwest lift leads straight back to B1F.\nResupply in Astoria before descending to B6F.'"
                "「北西の昇降路は地下1階へ直通している。\n地下6階へ降りる前に地上へ戻り備えるといい。」")
         , ("",
              talkReply (GameEventID 100802) picVal
                "'I know nothing of that.\nSpeak of the trial, the Pendulum, or Albert.'"
                "「そのことは知らぬ。\n試練、振り子、あるいは団長について問うがいい。」")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- B6F: Celestia's Memory Phantoms — IDs 101010..101012
-- --------------------------------------------------------------------------

phantomEvents :: [(GameEventID, Ev.Define)]
phantomEvents =
  [ -- Phantom #1 at B6F (0, 5)
    (GameEventID 101010,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picCelestia
         "A translucent figure of Celestia stands in white\nmist. A memory from ten years ago replays.\n\n'Fine, run to the surface! Ash is falling!'"
         "白い霧の中に、透き通ったセレスティアの幻影が\n佇んでいる。10年前の記憶が静かに再生される。\n\n「フィーネ、早く地上へ逃げて！灰が降るわ！」"
    <> say picCelestia
         "'If the Astral Bell can freeze this night,\nthe plague will stop... I will ring it alone!'\n\nThe phantom dissolves into pale snowflakes."
         "「星鐘でこの夜を止められれば、疫病も止まる…\n私ひとりで鐘を鳴らしてみせる！」\n\n幻影は白い雪片のように霧へ溶けて消えた。"
    <> Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.13<=0)*100")
           , Ev.ChangeEventFlag 13 (parse' "1")
           )
         , ( Ev.Otherwise, Ev.Events [] )
         ]
    <> Ev.PlayBGM Ambient
    <> Ev.Escape
    )
  , -- Phantom #2 at B6F (5, 0)
    (GameEventID 101011,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picCelestia
         "Another pale memory shimmers beside the pillars.\n\n'Brother! Don't stay outside the door!'\n'Ring the Bell, Celestia. I will hold them here.'"
         "石柱の傍らに、もうひとつの記憶が揺らめいている。\n\n「兄上！扉の外に残らないで！」\n「鐘を鳴らせ、セレスティア。ここは俺が食い止める。」"
    <> say picCelestia
         "A silver locket slips from an armored hand.\n'Live past this night... promise me...'\n\nThe voices fade into the endless white hush."
         "甲冑の手から銀のロケットがこぼれ落ちる。\n「この夜の先を生きてくれ…約束だ…」\n\n声は無辺の白い静寂へと吸い込まれて消えた。"
    <> Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.13<=1)*100")
           , Ev.ChangeEventFlag 13 (parse' "2")
           )
         , ( Ev.Otherwise, Ev.Events [] )
         ]
    <> Ev.PlayBGM Ambient
    <> Ev.Escape
    )
  , -- Phantom #3 at B6F (-4, 8)
    (GameEventID 101012,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picCelestia
         "A quiet phantom kneels, hugging her knees.\n\n'How long have I rung the Bell? Why can I no\nlonger remember Brother's last words...?'"
         "幻影の少女が膝を抱えてうずくまっている。\n\n「どれくらい鐘を鳴らし続けたのだろう…\nどうして、兄上の最期の言葉を思い出せないの…」"
    <> say picCelestia
         "'If I stop the Bell, he will never come back.\nSo I will wait... in this endless yesterday...'\n\nHer whisper lingers in the cold air."
         "「鐘を止めたら、兄上はもう帰ってこない。\nだから私は待ち続けるの…終わらない昨日の中で…」\n\n囁きだけが冷たい大気に残った。"
    <> Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.13<=2)*100")
           , Ev.ChangeEventFlag 13 (parse' "3")
           )
         , ( Ev.Otherwise, Ev.Events [] )
         ]
    <> Ev.PlayBGM Ambient
    <> Ev.Escape
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #10: Celestia the Stargazer (B7F 0,0) — IDs 101000..101009
--   101005: Normal Ending Battle (Full-Power Boss EnemyID 205 -> evf.16=1, Item 227)
--   101006: True Ending Battle   (Weakened Boss   EnemyID 206 -> evf.16=2, Item 228)
-- --------------------------------------------------------------------------

celestiaEvents :: [(GameEventID, Ev.Define)]
celestiaEvents =
  [ (GameEventID 101000,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.16>=2)*100")
           , say picCelestia
               "The Astral Bell hangs still in quiet starlight.\nA warm echo of Celestia's smile lingers here."
               "星鐘は穏やかな星明かりの中で静かに佇んでいる。\nセレスティアの温かな面影がほのかに残っている。"
             <> Ev.PlayBGM Ambient
             <> Ev.Escape
           )
         , ( Ev.FormulaCheckParty (parse' "(evf.15>=1)*100")
           , say picCelestia
               "Tears shine in Celestia's clear eyes.\n'The Bell's runaway shell is weakened.\nPlease... sever the last echo for me.'"
               "セレスティアの澄んだ瞳に涙が光っている。\n「星鐘の暴走の殻は弱まっています。\nどうか…最後の残滓を断ち切ってください。」"
             <> Ev.Reference (GameEventID 101001)
           )
         , ( Ev.Otherwise
           , say picCelestia
               "Beneath the frozen Astral Bell stands a maiden\nin white vestments. Her eyes look through you.\n'Did you come from Astoria? Has Brother returned?'"
               "凍てついた星鐘の下に、白衣の巫女が佇んでいる。\nその虚ろな瞳がこちらを見つめた。\n「地上から来たの？…兄上は、まだ帰らないの？」"
             <> Ev.Reference (GameEventID 101001)
           )
         ]
    )
  , (GameEventID 101001,
       npcMenu (EnJp "Stargazer Maiden" "星見の巫女") picCelestia
         (GameEventID 101002)
         (GameEventID 101003)
         (GameEventID 101004)
         (say picCelestia "'Please... do not wake the Bell yet...'" "「どうか…まだ鐘を起こさないで…」"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 101004,
       Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.15>=1)*100")
           , Ev.Reference (GameEventID 101006)
           )
         , ( Ev.Otherwise
           , Ev.Reference (GameEventID 101005)
           )
         ]
    )
  -- Normal Ending Route: Full-Power Boss (EnemyID 205)
  , (GameEventID 101005,
       say picBossFull
         "Golden light erupts from the Astral Bell!\n'No! Do not take yesterday away from me!'\nThe runaway Astral Bell Guardian manifests!"
         "星鐘から激しい金色の光が迸った。\n「いや…昨日を奪わないで…！」\n暴走せし星鐘の守護者が姿を現した。"
    <> Ev.StartBattle (read "205")
         ( -- Victory (Normal Ending)
           Ev.PlayBGM (EventBGM "themeOfSoleil")
           <> Ev.ChangeEventFlag 16 (parse' "1")
           <> say picCelestia
                "With a hollow chime, the golden armor shatters.\nThe Astral Bell falls silent at last.\nTime begins to flow once more through the ruins."
                "虚ろな響きを残し、金色の守護者は砕け散った。\n星鐘はついに沈黙し、迷宮の凍った時が動き出す。"
           <> say picCelestia
                "Celestia fades slowly into pale mist.\n'...Brother...? Was it... morning already...?'\nHer voice slips away before the answer arrives."
                "セレスティアの姿が淡い霧へと溶けていく。\n「…兄上？…もう、朝になったの…？」\n答えは届かぬまま、その声は静かに消えた。"
           <> Ev.GetItem Ev.All (read "227") True
                [ Ev.PlayBGM (EventBGMOnce "getItem")
                  <> Ev.Message
                       (EnJp "You picked up Dawn Crest."
                             "夜明けの証を拾った。")
                       Nothing
                  <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                , Ev.Message
                    (EnJp "The party's packs are full."
                          "荷物が一杯だ。")
                    Nothing
                ]
           <> say Nothing
                "The Astral Bell has fallen silent at last.\nCarry the Dawn Crest back to Astoria Castle."
                "星鐘(せいしょう)はついに沈黙した。\n『夜明けの証』をアストリア城へ持ち帰ろう。"
           <> Ev.PlayBGM Ambient
           <> Ev.Escape
         )
         ( -- Escaped
           Ev.PlayBGM (EventBGM "themeOfSoleil")
           <> say picCelestia
                "The Bell's glow subsides into cold stillness.\n'Leave me here... in yesterday...'"
                "星鐘の光が冷たい静寂へ戻っていく。\n「私をここに…昨日の中に置いていって…」"
           <> Ev.PlayBGM Ambient
           <> Ev.Escape
         )
    )
  -- True Ending Route: Weakened Boss (EnemyID 206) after delivering "tomorrow" + Silver Locket
  , (GameEventID 101006,
       say picBossWeak
         "Cracks spread across the Bell's frozen shell.\nA pale shadow tears free from the silver brass.\n'Sever this last echo... let tomorrow begin!'"
         "凍りついていた星鐘の殻に亀裂が走った。\n白い残滓が鐘から剥がれ落ち、空間が揺れる。\n「この最後の残滓を断って…あしたを始めて！」"
    <> Ev.StartBattle (read "206")
         ( -- Victory (True Ending!)
           Ev.PlayBGM (EventBGM "themeOfSoleil")
           <> Ev.ChangeEventFlag 16 (parse' "2")
           <> say picCelestia
                "The pale echo dissolves into gentle starlight.\nHigh above, the Astral Bell tolls once --\nclear, warm, and unburdened."
                "白い残滓は穏やかな星光へとほどけて消えた。\n頭上で星鐘が一度だけ、澄んだ音を響かせる。"
           <> say picCelestia
                "Celestia holds the silver locket to her chest\nand smiles through quiet tears.\n'Thank you. I finally heard my brother's voice.'"
                "セレスティアは銀のロケットを胸に抱き、\n涙を浮かべながら穏やかに微笑んだ。\n「ありがとう。やっと兄上の声が届いたわ。」"
           <> say picCelestia
                "'Tell Fine I am sorry for making her wait...\nand tell her to walk beneath the morning sky.\nI will walk into tomorrow, too.'"
                "「フィーネに伝えて。待たせてごめんね、と。\n朝の空の下を歩いて、と。\n私も、あしたへ進んでいくから。」"
           <> say Nothing
                "Through the seven floors, the bell note travels.\nIn B5F and B1F, Val and Gareth lower their swords.\nBy the B3F canal, Lily's hum fades with a smile."
                "星鐘の澄んだ響きが七つの階層を吹き抜ける。\nヴァルとガレスは剣を収め、静かに礼を捧げた。\n水路のほとりでは、リリィの歌が微笑みと共に消えた。"
           <> Ev.GetItem Ev.All (read "228") True
                [ Ev.PlayBGM (EventBGMOnce "getItem")
                  <> Ev.Message
                       (EnJp "You picked up Astral Chime."
                             "星鐘の響きを拾った。")
                       Nothing
                  <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                , Ev.Message
                    (EnJp "The party's packs are full."
                          "荷物が一杯だ。")
                    Nothing
                ]
           <> say Nothing
                "Warm starlight pours down the cathedral steps.\nCarry the Astral Chime back to Astoria Castle."
                "穏やかな星光が聖域の階段を照らしている。\n『星鐘の響き』をアストリア城へ持ち帰ろう。"
           <> Ev.PlayBGM Ambient
           <> Ev.Escape
         )
         ( -- Escaped
           Ev.PlayBGM (EventBGM "themeOfSoleil")
           <> say picCelestia
                "'Please... come back when you are ready.\nI will hold the shell back until then.'"
                "「どうか…整えてから戻ってきて。\nそれまで、この殻を抑えておくから。」"
           <> Ev.PlayBGM Ambient
           <> Ev.Escape
         )
    )
  -- Show Item to Celestia
  , (GameEventID 101003,
       Ev.SelectItem (EnJp "Celestia" "セレスティア") picCelestia
         [ ( Just (read "225")
           , say picCelestia
               "Celestia gasps, trembling at the silver locket.\n'That is... Brother's locket! Why does my\nheart ache so? What word did he leave for me?'"
               "セレスティアは銀のロケットを見て息を呑んだ。\n「それは…兄上のロケット！どうしてこんなに\n胸が痛いの…兄上は最期に何と言ったの？」"
             <> Ev.Reference (GameEventID 101001)
           )
         , ( Just (read "204")
           , say picCelestia
               "'Fine's handwriting... She pieced the star\nchart back together just to reach me...'"
               "「フィーネの字だわ…私のもとへ届くように、\n星図を繋ぎ合わせてくれたのね…」"
             <> Ev.Reference (GameEventID 101001)
           )
         , ( Just (read "226")
           , say picCelestia
               "'Val's pendulum... He guarded the gate all\nthese years, waiting for you.'"
               "「ヴァルの振り子…ずっと門を守り続けて、\nあなたたちを待っていてくれたのね。」"
             <> Ev.Reference (GameEventID 101001)
           )
         , ( Just (read "224")
           , say picCelestia
               "'A pressed flower from the canal...\nSo warm... like sunlight before the ash.'"
               "「水辺の押し花…なんて温かいの。\n灰の夜が来る前の日差しみたい…」"
             <> Ev.Reference (GameEventID 101001)
           )
         , ( Nothing
           , say picCelestia
               "'I do not recognize that...'"
               "「それは…思い出せないわ…」"
             <> Ev.Reference (GameEventID 101001)
           )
         ]
       <> Ev.Reference (GameEventID 101001)
    )
  -- Talk (Ask Keyword) with Celestia
  , (GameEventID 101002,
       Ev.Ask
         (EnJp "What do you say to Celestia?"
               "セレスティアに何を語りかけますか？")
         picCelestia
         [ (kwBye,
              say picCelestia "'Wait... don't leave me in the dark...'" "「待って…暗闇に一人にしないで…」"
              <> Ev.Reference (GameEventID 101001))
         , ("\n", Ev.Reference (GameEventID 101001))
         , (kwTomorrow,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 225) False
                  , Ev.Switch
                      [ ( Ev.FormulaCheckParty (parse' "(evf.15=0)*100")
                        , Ev.ChangeEventFlag 15 (parse' "1")
                          <> say picCelestia
                               "The silver locket gleams softly between you.\nCelestia freezes, then tears spill down.\n'Tomorrow... Yes! I remember now!'"
                               "銀のロケットが静かな光を帯びた。\nセレスティアは目を見開き、涙をこぼす。\n「あした…そう、思い出したわ！」"
                          <> say picCelestia
                               "'Brother fell protecting the door...\nHe told me not to redo yesterday, but to walk\ninto tomorrow! I had locked myself in grief...'"
                               "「兄上は扉を守って倒れたの…\n昨日をやり直すな、あしたへ進めと言ってくれた。\n私、悲しみに閉じこもっていたのね…」"
                          <> say picCelestia
                               "The golden chains around the Bell shatter!\n'The runaway power is breaking free, weakened.\nPlease... help me silence its last echo!'"
                               "星鐘を縛っていた金色の鎖が砕け散った。\n「暴走の殻が弱まって剥がれ落ちようとしてる。\nお願い…最後の残滓を鎮める力を貸して！」"
                          <> Ev.Reference (GameEventID 101006)
                        )
                      , ( Ev.Otherwise
                        , Ev.Select
                            (EnJp "'The Bell's shell is weakened now.\nShall we sever the last echo?'\n\n  ^Y)es   ^N)o"
                                  "「星鐘の殻はもう弱まっています。\n最後の残滓を断ち切りましょうか？」\n\n  ^Y)はい   ^N)いいえ")
                            picCelestia
                            [ ("y", Ev.Reference (GameEventID 101006))
                            , ("n", Ev.Reference (GameEventID 101001))
                            ]
                        )
                      ]
                  )
                , ( Ev.Otherwise
                  , talkReply (GameEventID 101002) picCelestia
                      "'Tomorrow...? That word rings deep inside me,\nyet slips away like mist. If only I could see\nsomething of my brother's to hold onto...'"
                      "「あした…？胸の奥でその言葉が響くのに、\n霧のように零れてしまうの…\n兄上の形見があれば、きっと思い出せるのに…」"
                  )
                ])
         , (kwFight,
              Ev.Select
                (EnJp "Challenge the Astral Bell now?\n\n  ^Y)es   ^N)o"
                      "星鐘に戦いを挑みますか？\n\n  ^Y)はい   ^N)いいえ")
                picCelestia
                [ ("y", Ev.Switch
                          [ ( Ev.FormulaCheckParty (parse' "(evf.15>=1)*100")
                            , Ev.Reference (GameEventID 101006)
                            )
                          , ( Ev.Otherwise
                            , Ev.Reference (GameEventID 101005)
                            )
                          ])
                , ("n", Ev.Reference (GameEventID 101002))
                ])
         , (kwHello,
              talkReply (GameEventID 101002) picCelestia
                "'Welcome to the Sanctum... It has been so\nquiet here for ten long years.'"
                "「聖域へようこそ…ここはずっと、\n10年ものあいだ静かなままだったわ。」")
         , (kwName,
              talkReply (GameEventID 101002) picCelestia
                "'Celestia... I was the Stargazer Maiden.\nI think... I was waiting for someone.'"
                "「セレスティア…星見の巫女だったはず。\nずっと、誰かを待っていた気がするの。」")
         , (kwHelp,
              talkReply (GameEventID 101002) picCelestia
                "'The Bell will not let go unless it is broken,\nor unless I remember my brother's final word.'"
                "「この星鐘は、力ずくで砕くか…私が兄上の\n最期の言葉を思い出さない限り、止まらないわ。」")
         , (kwBernard,
              talkReply (GameEventID 101002) picCelestia
                "'The castle's mapmaker? He drew the stars\nfor Fine and me when we were children.'"
                "「お城の地図師様？小さい頃、私とフィーネに\n星の絵を描いてくださったわ。」")
         , (kwGareth,
              talkReply (GameEventID 101002) picCelestia
                "'Sir Gareth served under my brother.\nHis armor always smelled of oil and rain.'"
                "「兄上の部下だったガレス様ね。\nいつも油と雨の匂いがする優しい騎士だった。」")
         , (kwFine,
              talkReply (GameEventID 101002) picCelestia
                "'...Fine? I left her behind that night.\nI am sorry... I could not keep my promise.'"
                "「…フィーネ？あの夜、置いていってしまって…\nごめんね。約束を守れなかったわ。」")
         , (kwMordo,
              talkReply (GameEventID 101002) picCelestia
                "'Mordo? A merchant from the lower bazaar?\nI do not think we ever met.'"
                "「モルド？下の市場の商人さんかしら。\nたぶん、会ったことはないと思うわ。」")
         , (kwLily,
              talkReply (GameEventID 101002) picCelestia
                "'A girl singing by the canal... Sometimes her\nlullaby drifts all the way down here.'"
                "「水路で歌っている女の子ね…ときどき、\nその綺麗な子守唄がここまで届いていたわ。」")
         , (kwPiccolo,
              talkReply (GameEventID 101002) picCelestia
                "'Piccolo! Brother repaired his springs before\nthe festival. Is he still telling riddles?'"
                "「ピッコロ！お祭りの前に兄上が直した人形ね。\n今もなぞなぞを出しているのかしら。」")
         , (kwOlga,
              talkReply (GameEventID 101002) picCelestia
                "'Elder Olga... I stole the Bell's silence\nwithout his blessing. Forgive me...'"
                "「オルガ様…お許しも得ずに鐘を止めてしまって。\nどうか、許してください…」")
         , (kwVal,
              talkReply (GameEventID 101002) picCelestia
                "'Sir Val fought beside my brother to the end.\nHe was always quiet, yet kind.'"
                "「ヴァル…最期まで兄上を守ってくれた人。\n寡黙だけれど、とても優しい騎士だったわ。」")
         , (kwNix,
              talkReply (GameEventID 101002) picCelestia
                "'A little creature who gathers paper?\nPerhaps he found pieces of my memories.'"
                "「紙を集める小さな生き物？\n私の記憶の欠片を拾ってくれたのかしら。」")
         , (kwCelestia,
              talkReply (GameEventID 101002) picCelestia
                "'...Yes, that is my name.\nIt feels strange to hear someone say it again.'"
                "「…そう、それが私の名前。\n誰かに呼ばれるのは、本当に久しぶりだわ。」")
         , (kwAlbert,
              talkReply (GameEventID 101002) picCelestia
                "'Brother... He stepped outside the door to\nprotect me. He hasn't come back yet...\nWhy is that memory all white?'"
                "「兄上…私を守るために扉の外へ出たのに、\nまだ帰ってこないの…\nどうして、その先の記憶が真っ白なの？」")
         , (kwBell,
              talkReply (GameEventID 101002) picCelestia
                "'The Astral Bell drinks memory to freeze time.\nI fed it everything I remembered, until only\nwaiting was left.'"
                "「星鐘は記憶を代償に時を止める遺物なの。\nたくさんの記憶を捧げるうちに、\n待つことしか残らなくなってしまったわ。」")
         , (kwAshes,
              talkReply (GameEventID 101002) picCelestia
                "'The Night of Ashes... Ash fell like snow,\nand everyone screamed. I only wanted to save\nthe city and my brother...'"
                "「灰の夜…雪のように灰が降って、街が燃えて。\n私はただ、みんなと兄上を救いたかっただけ…」")
         , (kwLocket ++ "\n" ++ kwMonument,
              talkReply (GameEventID 101002) picCelestia
                "'My brother's silver locket... and a monument\nin the white plain? Did he leave a word for me?'"
                "「兄上の銀のロケットと、白い平原の記憶の碑？\nそこに、兄上の言葉が遺されているの？」")
         , (kwEndless,
              talkReply (GameEventID 101002) picCelestia
                "'The Boundless Field is made of memories the\nBell took from me. White, quiet, and endless.'"
                "「無辺の記憶野は、星鐘が私から奪った記憶で\nできた場所。白くて、静かで、果てがないの。」")
         , (kwAstoria,
              talkReply (GameEventID 101002) picCelestia
                "'Astoria... Did the city survive that night?\nIf people still live there, then it was not\nall in vain...'"
                "「アストリア…街はあの夜を生き延びたのね。\n今でも人々が暮らしているなら、無駄ではなかった…」")
         , (kwPaper ++ "\n" ++ kwCodex ++ "\n" ++ kwMap ++ "\n" ++ kwSong ++ "\n" ++ kwEcho ++ "\n" ++ kwPendulum ++ "\n" ++ kwOathSecret ++ "\n" ++ kwOathTopic ++ "\n" ++ kwMeat ++ "\n" ++ kwRestore ++ "\n" ++ kwMaze ++ "\n" ++ kwArchive ++ "\n" ++ kwArmor ++ "\n" ++ kwSearch ++ "\n" ++ kwBuy ++ "\n" ++ kwFlower ++ "\n" ++ kwFork ++ "\n" ++ kwRiddle ++ "\n" ++ kwDark ++ "\n" ++ kwTrial ++ "\n" ++ kwSeal,
              talkReply (GameEventID 101002) picCelestia
                "'Everything outside this sanctum feels distant.\nOnly my brother's memory still pulls at me.'"
                "「この聖域の外のことは、もう遠く感じるの。\nただ、兄上の記憶だけが胸に残っているわ。」")
         , ("",
              talkReply (GameEventID 101002) picCelestia
                "'...I do not know that word.\nMy memories are fading into the Bell.'"
                "「…その言葉はわからないわ。\n私の記憶は、もう星鐘に溶けかけているから。」")
         ]
    )
  ]

-- ==========================================================================
-- Castle Return Ending Ceremony (FC Wizardry style!) — ID 101100
-- Triggered automatically by Engine.InCastle when returning to Astoria
-- carrying Dawn Crest (227, Normal) or Astral Chime (228, True).
-- Uses evf.40 (0 = unseen, 1 = Normal seen, 2 = True seen) so Normal clear
-- players can later earn & view the True Ending without looping!
-- ==========================================================================

castleMsg :: Maybe PictureInf -> String -> String -> Ev.Define
castleMsg pic en jp = Ev.Message (EnJp en jp) pic

castleReturnEndingEvents :: [(GameEventID, Ev.Define)]
castleReturnEndingEvents =
  [ (GameEventID 101100,
       Ev.Switch
         [ -- 1) TRUE ENDING: carrying Astral Chime (228) & evf.40 < 2
           ( Ev.And
               [ Ev.PartyHasItem (ItemID 228) False
               , Ev.FormulaCheckParty (parse' "(evf.40<2)*100")
               ]
           , Ev.ChangeEventFlag 40 (parse' "2")
             <> Ev.PlayBGM (EventBGMOnce "fanfare1")
             <> castleMsg Nothing
                  "The moment you step through Astoria's gates,\nthe Astral Chime rings softly in your hands.\nIts pure silver tone rises into the grey sky."
                  "アストリア城門をくぐった瞬間、\n手にした『星鐘の響き』が澄んだ音を奏でた。\n清らかな響きが灰色の空へと昇っていく。"
             <> castleMsg Nothing
                  "Ten years of ash-mist part like drawn curtains.\nGolden morning sunlight floods the square,\nand every tower bell in Astoria rings in reply."
                  "10年間街を覆っていた灰色の霧が晴れ渡る。\n黄金色の朝日が石畳の広場へ降り注ぎ、\n城下町のすべての鐘塔が歓喜の鐘を打ち鳴らした。"
             <> Ev.PlayBGM (EventBGM "openingTitle")
             <> castleMsg Nothing
                  "Trumpets sound from the high keep.\nBefore cheering townsfolk, the Lord Regent\nsummons your party into Astoria's Great Hall."
                  "城の高楼から荘厳なファンファーレが響き渡る。\n歓声に沸く市民に見送られ、あなたたちは\nアストリア城の謁見の間へと迎え入れられた。"
             <> castleMsg Nothing
                  "'Ten years ago, the Night of Ashes froze our\n city's heart. You braved the endless depths,\n uncovered the truth, and gave us tomorrow.'"
                  "「10年前の《灰の夜》以来、止まっていた時が\n　ついに動き出した。深淵の真実を解き明かし、\n　アストリアに明日を取り戻してくれたのだ。」"
             <> castleMsg Nothing
                  "'In the name of Astoria and all who waited\n for this dawn, we bestow upon each of you\n the title 'Liberator of the Bell', 10,000 G.P.,\n and the Starlight Laurel!'"
                  "「夜明けを待ち続けたすべての民の名において、\n　諸君らに称号『星鐘の解放者』と\n　報奨金 10,000 G.P.、そして最高位の栄誉\n　『星光の栄冠』を授けよう！」"
             <> Ev.GiveTitle Ev.All (EnJp "Liberator of the Bell" "星鐘の解放者")
             <> Ev.GetGold Ev.All (parse' "10000")
             <> Ev.Switch
                  [ ( Ev.PartyHasItem (ItemID 230) False
                    , Ev.Events []
                    )
                  , ( Ev.Otherwise
                    , Ev.GetItem Ev.All (read "230") True
                        [ Ev.PlayBGM (EventBGMOnce "getItem")
                          <> castleMsg Nothing
                               "Received Starlight Laurel.\nEach party member received 10,000 G.P."
                               "『星光の栄冠』を授かった。\nパーティ全員に 10,000 G.P. が贈られた。"
                        , castleMsg Nothing
                            "Packs were full for the Starlight Laurel.\nEach party member received 10,000 G.P."
                            "荷物が一杯で『星光の栄冠』を受け取れなかった。\nパーティ全員に 10,000 G.P. が贈られた。"
                        ]
                    )
                  ]
             <> Ev.PlayBGM (EventBGM "themeOfSoleil")
             <> castleMsg picFine
                  "Outside the archive steps, Fine blinks in the\nbright sun. Clutching a fresh blank journal,\nshe whispers Celestia's parting words and smiles."
                  "朝の光の中、フィーネが眩しそうに空を仰ぐ。\n新しい白紙の手帳を抱きしめながら、彼女は\nセレスティアの言葉を胸に涙ながらに微笑んだ。"
             <> castleMsg picBernard
                  "Old Bernard sets Lily's pressed flower beside\nhis finished charts of Astoria.\n'She waited for morning. That is enough for me.'"
                  "ベルナールは書き上げたアストリアの地図の傍らに\nリリィの押し花をそっと添えた。\n「朝を待っておったのだな。もう十分じゃよ。」"
             <> castleMsg picOlga
                  "On the temple steps, Elder Olga tolls the dawn\nbell for the first time in ten years.\nFar below, Gareth and Sir Val rest in peace."
                  "寺院の石段で、老僧オルガが10年ぶりに朝の鐘を\n打ち鳴らす。その響きに見送られるように、\nガレスとヴァルは静かな眠りへと就いた。"
             <> castleMsg picCelestia
                  "High above the spires, a single chime lingers--\nwarm, unhurried, and free. Beside her brother's\nmemory, Celestia walks forward into tomorrow."
                  "尖塔の彼方に、星水晶の余韻が温かく揺れる。\n兄の言葉を胸に抱いて、セレスティアもまた\n光あふれる『あした』へと歩み出していた。"
             <> Ev.PlayBGM (EventBGMOnce "fanfare2")
             <> castleMsg Nothing
                  "================================================\n      TRUE ENDING : ECHOES OF TOMORROW\n        真エンディング：あしたへの残響\n================================================\n\nCONGRATULATIONS!\nYou have mastered 'Echoes of the Endless'.\nAstoria's tomorrow has begun."
                  "================================================\n      TRUE ENDING : ECHOES OF TOMORROW\n        真エンディング：あしたへの残響\n================================================\n\nおめでとう！\nあなたは『忘却の星鐘』を完全に踏破した。\nアストリアに、新たな明日が始まる。"
             <> castleMsg Nothing
                  "Your heroes' deeds will be sung for generations.\nYou may continue exploring the labyrinth\nand completing your compendiums from the Castle."
                  "英雄たちの名は、この街の歴史に永く刻まれる。\n城から再び迷宮へ赴き、図鑑の完成や\nさらなる冒険を続けることもできる。"
             <> Ev.PlayBGM Ambient
             <> Ev.End
           )
           -- 2) NORMAL ENDING: carrying Dawn Crest (227) & evf.40 < 1
         , ( Ev.And
               [ Ev.PartyHasItem (ItemID 227) False
               , Ev.FormulaCheckParty (parse' "(evf.40<1)*100")
               ]
           , Ev.ChangeEventFlag 40 (parse' "1")
             <> Ev.PlayBGM (EventBGMOnce "fanfare1")
             <> castleMsg Nothing
                  "As you pass Astoria's gate carrying the Dawn\nCrest, the heavy stillness over the city breaks.\nAcross the battlements, the bells ring once more."
                  "『夜明けの証』を携えてアストリアの城門を\nくぐると、街を縛っていた静寂がほどけた。\n城壁の鐘楼から、10年ぶりの鐘の音が鳴り響く。"
             <> castleMsg Nothing
                  "Townsfolk rush into the square, gazing upward\nas pale morning sunlight filters through\nthe thinning ash clouds."
                  "広場へ駆け出した市民たちが空を見上げる。\n薄れゆく灰色の雲の隙間から、淡い朝の光が\nアストリアの街並みを照らし始めた。"
             <> Ev.PlayBGM (EventBGM "openingTitle")
             <> castleMsg Nothing
                  "Summoned before the Council in the Great Hall,\nyou present the Dawn Crest. A wave of relief\nand applause fills the vaulted chamber."
                  "アストリア城の謁見の間へ招かれたあなたたちは、\n議会の前で『夜明けの証』を掲げた。\n広間は安堵の吐息と盛大な拍手に包まれる。"
             <> castleMsg Nothing
                  "'You have silenced the runaway Astral Bell and\n saved Astoria from the white mist. Accept the\n title 'Dawn Guardian', 5,000 G.P. each,\n and the Dawn Medal!'"
                  "「暴走した星鐘を鎮め、白い霧の厄災から\n　アストリアを救ってくれたことに感謝する。\n　称号『夜明けの守護者』と 5,000 G.P.、\n　そして『夜明けの勲章』を授けよう！」"
             <> Ev.GiveTitle Ev.All (EnJp "Dawn Guardian" "夜明けの守護者")
             <> Ev.GetGold Ev.All (parse' "5000")
             <> Ev.Switch
                  [ ( Ev.PartyHasItem (ItemID 229) False
                    , Ev.Events []
                    )
                  , ( Ev.Otherwise
                    , Ev.GetItem Ev.All (read "229") True
                        [ Ev.PlayBGM (EventBGMOnce "getItem")
                          <> castleMsg Nothing
                               "Received Dawn Medal.\nEach party member received 5,000 G.P."
                               "『夜明けの勲章』を授かった。\nパーティ全員に 5,000 G.P. が贈られた。"
                        , castleMsg Nothing
                            "Packs were full for the Dawn Medal.\nEach party member received 5,000 G.P."
                            "荷物が一杯で『夜明けの勲章』を受け取れなかった。\nパーティ全員に 5,000 G.P. が贈られた。"
                        ]
                    )
                  ]
             <> Ev.PlayBGM (EventBGM "themeOfSoleil")
             <> castleMsg picFine
                  "Yet when Fine hears that Celestia faded into\nthe mist without her brother's final words,\nshe bows her head. 'If only it had reached her...'"
                  "だが、セレスティアが兄の言葉を知らぬまま\n霧へ消えたと聞き、フィーネは静かに俯いた。\n「あと一言だけ、あの子に届いていれば……。」"
             <> castleMsg picBernard
                  "Bernard gazes toward the mausoleum stairs.\n'Morning has returned. Still, if you seek the\ntruth asleep in the mist, the maze awaits.'"
                  "ベルナールは地下へ続く階段を見つめて呟く。\n「朝は戻った。だが、霧の奥に眠る真実を\n　見届ける気があるなら、迷宮はまだ待っておる。」"
             <> Ev.PlayBGM (EventBGMOnce "fanfare2")
             <> castleMsg Nothing
                  "================================================\n      NORMAL ENDING : SILENCE AT DAWN\n        通常エンディング：静かなる夜明け\n================================================\n\nCONGRATULATIONS!\nYou have cleared 'Echoes of the Endless'.\nYet one unspoken word still sleeps below..."
                  "================================================\n      NORMAL ENDING : SILENCE AT DAWN\n        通常エンディング：静かなる夜明け\n================================================\n\nおめでとう！\nあなたは『忘却の星鐘』をクリアした。\nだが、白い霧の奥にはまだ届かぬ言葉が眠っている。"
             <> Ev.PlayBGM Ambient
             <> Ev.End
           )
           -- 3) No new ending to display: exit silently without interrupting Castle menu!
         , ( Ev.Otherwise
           , Ev.Escape
           )
         ]
    )
  ]
