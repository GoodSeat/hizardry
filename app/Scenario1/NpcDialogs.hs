{-# LANGUAGE OverloadedStrings #-}
module Scenario1.NpcDialogs
  ( -- Shared keyword patterns (for cross-referencing across all 10 NPCs)
    kwHello, kwName, kwBye, kwHelp, kwFight
  , kwBernard, kwGareth, kwFine, kwMordo, kwLily, kwPiccolo
  , kwOlga, kwVal, kwNix, kwCelestia, kwAlbert
  , kwBell, kwAshes, kwPaper, kwCodex, kwMap, kwSong, kwEcho
  , kwLocket, kwPendulum, kwEndless, kwOathSecret, kwOathTopic
  , kwMeat, kwAstoria, kwTomorrow, kwRestore
  , kwMaze, kwArchive, kwArmor, kwSearch
  , kwBuy, kwFlower, kwFork, kwRiddle, kwDark
    -- Event builders & shared helpers
  , say, talkReply, npcMenu
  , npcEventsPhase1
    -- Pictures
  , picBernard, picGareth, picFine
  , picRestoredChart, picRestoredCodex
  ) where

import PreludeL
import qualified Data.Map as Map
import qualified Data.GameEvent as Ev
import Data.Primitive
import Data.Formula
import Data.PlayEvent

-- ==========================================================================
-- Portraits & Composite ASCII Art Pictures
-- ==========================================================================

picBernard, picGareth, picFine :: Maybe PictureInf
picBernard = Just $ Single $ PictureID 1184 -- High Wizard (elder cartographer)
picGareth  = Just $ Single $ PictureID 1306 -- Relics Knight (rusted guard)
picFine    = Just $ Single $ PictureID 1289 -- Priestess (archivist)

picRestoredChart :: Maybe PictureInf
picRestoredChart = Just $ List
  [ Single (PictureID 101)
  , Single (PictureID 102)
  , Single (PictureID 103)
  , Single (PictureID 51)
  ]

picRestoredCodex :: Maybe PictureInf
picRestoredCodex = Just $ List
  [ Single (PictureID 1144)
  , Single (PictureID 51)
  ]

-- ==========================================================================
-- Shared Cross-NPC Keyword Patterns
-- Note: GameAuto.addHiragana automatically normalizes romaji -> hiragana,
-- katakana -> hiragana, uppercase -> lowercase, and trims spaces/brackets.
-- IMPORTANT: Never end a keyword pattern with a trailing blank line ("\n\n"),
-- because `lines` would emit "" and hijack the unknown-word fallback!
-- ==========================================================================

kwHello :: String
kwHello = "hello\nhi\nhey\nこんにちは\nこんいちは\nこん\nはじめまして\n挨拶\nあいさつ\nやあ\nおはよう\nこんばんは"

kwName :: String
kwName = "name\nwho\nyou\n名前\nなまえ\nだれ\n誰\nおまえ\nお前\nあなた\nあんた\n何者\nなにもの\n自己紹介"

kwBye :: String
kwBye = "bye\ngoodbye\nexit\nleave\nquit\nさようなら\nさよなら\nさらば\nまたね\nおわり\n終わり\nやめる\n帰る\nかえる\n立ち去る\nたちさる"

kwHelp :: String
kwHelp = "help\nhint\nwhat\nwhy\ninfo\nrumor\njob\nヒント\nひんと\n話題\nわだい\nたすけて\n助けて\n助け\nたすけ\nなに\n何\nどうした\n噂\nうわさ\n情報\nじょうほう\n仕事\nしごと\n目的\nもくてき\n用\nよう"

kwFight :: String
kwFight = "fight\nbattle\nattack\nkill\nduel\n戦う\nたたかう\n戦闘\nせんとう\n勝負\nしょうぶ\n挑む\nいどむ\n斬る\nきる\n倒す\nたおす"

kwRestore :: String
kwRestore = "restore\ncombine\nmerge\nmend\nrepair\n合成\nごうせい\n復元\nふくげん\n修復\nしゅうふく\n重ねる\nかさねる\n繋ぐ\nつなぐ\n直す\nなおす"

-- 11 Character Keywords
kwBernard :: String
kwBernard = "bernard\nべるなーる\nべるなる\nベルナール\n地図師\nちずし\n老人\nろうじん\nじいさん\n先生\nせんせい\n師匠\nししょう"

kwGareth :: String
kwGareth = "gareth\nがれす\nガレス\n門番\nもんばん\n錆びた門番\nさびたもんばん\n関所\nせきしょ\n北東\nほくとう"

kwFine :: String
kwFine = "fine\nふぃーね\nふいーね\nフィーネ\n司書\nししょ\n修復師\nしゅうふくし\n古書修復師\nこしょしゅうふくし\n幼なじみ\nおさななじみ"

kwMordo :: String
kwMordo = "mordo\nもるど\nモルド\n商人\nしょうにん\n闇商人\nやみしょうにん\n市場\nいちば\n沈黙の市場\nちんもくのいちば"

kwLily :: String
kwLily = "lily\nりりぃ\nりりー\nりり\nリリィ\nリリー\n孫娘\nまごむすめ\n孫\nまご\n少女\nしょうじょ\n子供\nこども\n子ども"

kwPiccolo :: String
kwPiccolo = "piccolo\nぴっころ\nピッコロ\n人形\nにんぎょう\nからくり\nからくり人形\nからくりにんぎょう\n道化\nどうけ\nなぞなぞ\n謎々\nねじ\nネジ"

kwOlga :: String
kwOlga = "olga\nおるが\nオルガ\n鐘守\nかねもり\n老僧\nろうそう\n礼拝堂\nれいはいどう\n隠し礼拝堂\nかくしれいはいどう\n証人\nしょうにん"

kwVal :: String
kwVal = "val\nゔぁる\nばる\nばぁる\nヴァル\nバル\n副官\nふくかん\n戦友\nせんゆう\n灰の騎士\nはいのきし\n残留思念\nざんりゅうしねん"

kwNix :: String
kwNix = "nix\nにくす\nニクス\n小鬼\nこおに\nこぼると\nコボルト\n書記官\nしょきかん"

kwCelestia :: String
kwCelestia = "celestia\nせれすてぃあ\nせれすちあ\nセレスティア\n巫女\nみこ\n星見の巫女\nほしみのみこ\n妹\nいもうと"

kwAlbert :: String
kwAlbert = "albert\nあるべると\nアルベルト\n兄\nあに\n団長\nだんちょう"

-- Lore, Puzzle & Environment Keywords
kwBell :: String
kwBell = "bell\nastral\nastral bell\nyesterday\ntime\n星鐘\nほしがね\nほしかね\nせいしょう\n鐘\nかね\n遺物\nいぶつ\n星見\nほしみ\n昨日\nきのう\n時間\nじかん\n時\nとき\n時空\nじくう"

kwAshes :: String
kwAshes = "ashes\nash\nnight\nnight of ashes\ndisaster\nplague\nten years\n灰の夜\nはいのよる\n灰\nはい\n夜\nよる\nあの夜\nあのよる\n厄災\nやくさい\n疫病\nえきびょう\n10年前\n十年前\nじゅうねんまえ\n10年\n十年\nじゅうねん\n暴走\nぼうそう"

kwPaper :: String
kwPaper = "paper\nchart\nstar chart\nfragment\nparchment\nscrap\ngive\n星図\nせいず\n破れた星図\nやぶれたせいず\n破れた紙\nやぶれたかみ\n紙切れ\nかみきれ\n紙片\nしへん\n切れ端\nきれはし\n紙\nかみ\n欠片\nかけら\n断片\nだんぺん\n書き付け\nかきつけ\nくれ\nちょうだい\n頂戴\n渡す\nわたす\n譲る\nゆずる"

kwCodex :: String
kwCodex = "codex\nsketch\nbestiary\ngargoyle\nmonster\nashwing\nfire\nseal\n写本\nしゃほん\n魔物写本\nまものしゃほん\n焼け焦げた写本\nやけこげたしゃほん\n焦げた写本\nこげたしゃほん\nすけっち\nスケッチ\n魔物\nまもの\nがーごいる\nガーゴイル\n石翼\nいしつばさ\nあっしゅうぃんぐ\nアッシュウィング\n炎\nほのお\n火\nひ\n弱点\nじゃくてん\n真の名\nしんのな\n封印\nふういん\n石化\nせきか"

kwMap :: String
kwMap = "map\ndumapic\nsurvey\nshelf\nshelves\narrow\ncompass\ngear\n地図\nちず\n測量\nそくりょう\nでゅまぴっく\nデュマピック\n矢印\nやじるし\n書棚\nしょだな\n本棚\nほんだな\n羅針盤\nらしんばん\n隠し書庫\nかくししょこ\n隠し扉\nかくしとびら\n歯車\nはぐるま\n仕掛け\nしかけ"

kwSong :: String
kwSong = "song\nlullaby\nsing\nvoice\ncanal\ncanals\n歌\nうた\n歌声\nうたごえ\n子守唄\nこもりうた\n子守歌\n水路\nすいろ"

kwEcho :: String
kwEcho = "echo\nritual\nbelfry\n反響\nはんきょう\n反響の儀\nはんきょうのぎ\n儀式\nぎしき\n鐘楼\nしょうろう\n逆さの鐘楼\nさかさのしょうろう\n逆さまの鐘楼\nさかさまのしょうろう"

kwLocket :: String
kwLocket = "locket\nletter\nkeepsake\nろけっと\nロケット\n銀のロケット\nぎんのろけっと\n手紙\nてがみ\n遺品\nいひん\n最期\nさいご"

kwPendulum :: String
kwPendulum = "pendulum\n振り子\nふりこ\n星鐘の振り子\nほしがねのふりこ\n聖具\nせいぐ"

kwEndless :: String
kwEndless = "endless\nmemory\nfield\nmist\nfog\ncoordinates\n無限\nむげん\n無辺\nむへん\n無辺の記憶野\nむへんのきおくや\n記憶野\nきおくや\n記憶\nきおく\n霧\nきり\n白い霧\nしろいきり\n座標\nざひょう\n星鐘の門\nほしがねのもん\n記憶の碑\nきおくのひ\n代償\nだいしょう"

-- Actual secret phrase that unlocks Gareth's gate
kwOathSecret :: String
kwOathSecret = "swear by the stars\nshield the dawn\n星に誓う\nほしにちかう\n星に誓い\nほしにちかい\n星に誓い、夜明けを護る\n夜明けを護る\nよあけをまもる"

-- Talking about the oath, knights, monument, or crest (does NOT unlock Gareth alone)
kwOathTopic :: String
kwOathTopic = "oath\npassword\nstars\ndawn\nmonument\ntablet\ncrest\nknights\nknight\n合言葉\nあいことば\n誓い\nちかい\n碑文\nひぶん\n石碑\nせきひ\n北西\nほくせい\n小部屋\nこべや\n紋章\nもんしょう\n騎士の紋章\nきしのもんしょう\n騎士団\nきしだん\n騎士\nきし\n星\nほし\n夜明け\nよあけ\n任務\nにんむ\n誉れ\nほまれ"

kwMeat :: String
kwMeat = "meat\nfood\njerky\nration\nrations\nhungry\n干し肉\nほしにく\n肉\nにく\n食べ物\nたべもの\n食料\nしょくりょう\n腹\nはら"

kwAstoria :: String
kwAstoria = "astoria\ncastle\ntown\ncity\nhome\nあすとりあ\nアストリア\n城\nしろ\n地上\nちじょう\n街\nまち\n町\n故郷\nこきょう\n平和\nへいわ"

kwTomorrow :: String
kwTomorrow = "tomorrow\nashita\nあした\n明日\nあす"

kwMaze :: String
kwMaze = "maze\nlabyrinth\ndungeon\nmausoleum\nunderground\ndoor\nstairs\nbattlefield\nsanctum\nlift\ntreasury\nb1f\nb2f\nb3f\nb4f\nb5f\nb6f\nb7f\n迷宮\nめいきゅう\n地下\nちか\n霊廟\nれいびょう\n灰の霊廟\nはいのれいびょう\n戦場\nせんじょう\n忘れられた戦場\nわすれられたせんじょう\n聖域\nせいいき\n星鐘の聖域\nほしがねのせいいき\n昇降路\nしょうこうろ\n宝物庫\nほうもつこ\n備蓄\nびちく\n残滓\nざんし\n朝\nあさ\n歪み\nゆがみ\n空間\nくうかん\n階層\nかいそう\n階段\nかいだん\n扉\nとびら\n門\nもん\n悪夢\nあくむ\n魔力\nまりょく"

kwArchive :: String
kwArchive = "archive\nlibrary\nbook\nbooks\nclockwork\n書庫\nしょこ\n時計仕掛けの書庫\nとけいじかけのしょこ\n古書\nこしょ\n本\nほん\n書物\nしょもつ\n記録\nきろく\n針\nはり"

kwArmor :: String
kwArmor = "armor\nrust\nrusted\nsword\nweapon\n鎧\nよろい\n錆\nさび\n錆び\n剣\nけん\n刃\nやいば\n武器\nぶき"

kwSearch :: String
kwSearch = "search\nmissing\nlost\nfind\n探す\nさがす\n探し物\nさがしもの\n行方\nゆくえ\n行方不明\nゆくえふめい\n消えた\nきえた"

kwBuy :: String
kwBuy = "buy\nshop\ntrade\ndeal\ngoods\nsell\nitem\n買う\nかう\n買い物\nかいもの\n取引\nとりひき\n商売\nしょうばい\n品物\nしなもの\n売る\nうる\n掘り出し物\nほりだしもの"

kwFlower :: String
kwFlower = "flower\npressed flower\n花\nはな\n押し花\nおしばな\n記憶の押し花\nきおくのおしばな"

kwFork :: String
kwFork = "fork\ntuning fork\n音叉\nおんさ\n古い音叉\nふるいおんさ"

kwRiddle :: String
kwRiddle = "riddle\nquiz\npuzzle\nなぞなぞ\n謎々\n謎\nなぞ\n問題\nもんだい\nくいず\nクイズ"

kwDark :: String
kwDark = "dark\ndarkness\nlantern\nlomilwa\n闇\nやみ\n暗闇\nくらやみ\nだーくぞーん\nダークゾーン\nらんたん\nランタン\n光\nひかり"

-- ==========================================================================
-- Helpers
-- ==========================================================================

say :: Maybe PictureInf -> String -> String -> Ev.Define
say pic en jp = Ev.MessageT (-12) (EnJp en jp) pic

talkReply :: GameEventID -> Maybe PictureInf -> String -> String -> Ev.Define
talkReply loopId pic en jp = say pic en jp <> Ev.Reference loopId

-- | Unified encounter menu shared by ALL NPCs (Wizardry 5 style).
-- Never reveals NPC-specific functions (combat, shop, synthesis, etc.) upfront.
npcMenu :: LanguageSet String
        -> Maybe PictureInf
        -> GameEventID -- ^ T)alk
        -> GameEventID -- ^ G)ive / Show Item
        -> GameEventID -- ^ F)ight
        -> Ev.Define   -- ^ L)eave
        -> Ev.Define
npcMenu title pic talkId giveId fightId onLeave =
  Ev.SelectC title
    (EnJp "Party's Option\n\n  ^T)alk\n  ^G)ive / Show Item\n  ^F)ight\n  ^L)eave"
          "パーティの行動\n\n  ^T)話す\n  ^G)アイテムを見せる\n  ^F)攻撃する\n  ^L)立ち去る")
    pic
    [ ("t", Ev.Reference talkId)
    , ("g", Ev.Reference giveId)
    , ("f", Ev.Reference fightId)
    , ("l", onLeave)
    ]

-- ==========================================================================
-- Phase 1 NPC Events (Bernard #100100, Gareth #100200, Fine #100300)
-- All lines are wrapped to <= 54 half-width columns (<= 27 full-width JP chars)
-- so they never overflow the 61-column message box.
-- ==========================================================================

npcEventsPhase1 :: Ev.DB
npcEventsPhase1 = Map.fromList $
     bernardEvents
  ++ garethEvents
  ++ fineEvents

-- --------------------------------------------------------------------------
-- NPC #1: Bernard the Cartographer (B1F 2,2) — IDs 100100..100109
-- --------------------------------------------------------------------------

bernardEvents :: [(GameEventID, Ev.Define)]
bernardEvents =
  [ (GameEventID 100100,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picBernard
         "An old man sits by a broken pillar,\nscribbling on a scrap of parchment.\n'Still living folk down here, eh?'"
         "崩れた石柱の陰で、老人が\n古びた紙切れに何かを書き付けている。\n「ほう、まだ生きた者が降りてくるとはな。」"
    <> Ev.Reference (GameEventID 100101)
    )
  , (GameEventID 100101,
       npcMenu (EnJp "Old Man" "老人") picBernard
         (GameEventID 100102)
         (GameEventID 100103)
         (GameEventID 100104)
         (say picBernard "Watch your footing." "足元に気をつけて行け。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100104,
       say picBernard
         "Put that away. Cutting down an old man\nwill earn you nothing."
         "よせ。老いぼれを斬っても何も出んぞ。"
       <> Ev.Reference (GameEventID 100101)
    )
  , (GameEventID 100103,
       Ev.SelectItem (EnJp "Bernard" "ベルナール") picBernard
         [ ( Just (read "201")
           , say picBernard
               "The left edge of that star chart.\nIt means little on its own."
               "わしが渡した星図(せいず)の左端じゃな。\nそれ一枚だけでは読み解けまい。"
             <> Ev.Reference (GameEventID 100101)
           )
         , ( Just (read "204")
           , say picBernard
               "Coordinates in the Endless Field...\nEven a mapmaker shudders at such a place."
               "無辺(むへん)の記憶野(きおくや)の座標か……。\n地図師としては背筋が寒くなるわい。"
             <> Ev.Reference (GameEventID 100101)
           )
         , ( Just (read "224")
           , Ev.Switch
               [ ( Ev.PartyHasItem (ItemID 221) False
                 , say picBernard
                     "Keep this flower with care.\nI know now that Lily is at peace."
                     "その押し花は大切に持っておいてくれ。\nリリィが今も唄っておると知れただけで十分じゃ。"
                   <> Ev.Reference (GameEventID 100101)
                 )
               , ( Ev.Otherwise
                 , Ev.ChangeEventFlag 2 (parse' "1")
                   <> say picBernard
                        "Lily's pressed flower...\nSo she truly lingered by the B3F canals.\nThank you. Take my old brass compass."
                        "これはリリィの押し花……。\nやはりB3Fの水路に留まっておったのか。\n礼を言う。古い羅針盤(らしんばん)を持っていけ。"
                   <> Ev.GetItem Ev.All (read "221") True
                        [ Ev.PlayBGM (EventBGMOnce "getItem")
                          <> Ev.Message
                               (EnJp "Received Bernard's Compass."
                                     "ベルナールの羅針盤を受け取った。")
                               picBernard
                          <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                        , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picBernard
                        ]
                   <> Ev.Reference (GameEventID 100101)
                 )
               ]
           )
         , ( Nothing
           , say picBernard
               "My eyes are too dim for that.\nFine on B2F would know better."
               "老眼にはちと見えにくいな。\n珍しい書物ならB2Fのフィーネに聞け。"
             <> Ev.Reference (GameEventID 100101)
           )
         ]
       <> Ev.Reference (GameEventID 100101)
    )
  , (GameEventID 100102,
       Ev.Ask (EnJp "Ask about what?"
                    "何を尋ねる？")
              picBernard
         [ (kwHello,      talkReply (GameEventID 100102) picBernard
                            "Good day. A living voice is rare down here."
                            "やあ。生きた者の声は、ここでは珍しい。")
         , (kwName,       talkReply (GameEventID 100102) picBernard
                            "Bernard. Once cartographer to Astoria.\nNow I search for my granddaughter, Lily."
                            "ベルナールじゃ。かつてアストリア城に仕えた\n地図師よ。今は孫娘のリリィを探しておる。")
         , (kwHelp,       talkReply (GameEventID 100102) picBernard
                            "I was sketching this shifting mausoleum.\nI also picked up a torn piece of a star chart\nnearby, though my eyes can no longer read it."
                            "この歪んだ霊廟(れいびょう)を測量(そくりょう)\nしておったところじゃ。近くで古い星図(せいず)の\n紙切れを拾ったが、老眼にはもう読めん。")
         , (kwFight,      talkReply (GameEventID 100102) picBernard
                            "Spare an old man.\nSave your steel for the monsters or Gareth."
                            "老いぼれを斬っても仕方なかろう。\n刃は魔物か、ガレスの関所(せきしょ)に取っておけ。")
         , (kwRestore,    talkReply (GameEventID 100102) picBernard
                            "I only draw maps. For mending torn pages,\nask Fine in the B2F Archive."
                            "わしにできるのは測量(そくりょう)だけじゃ。\n破れた紙の修復ならB2F書庫(しょこ)の\nフィーネに聞け。")
         , (kwBernard,    talkReply (GameEventID 100102) picBernard
                            "My sight fades, yet I cannot leave B1F\nuntil I know what became of Lily."
                            "目も霞んできたが、リリィの行方が分かるまでは\nここを離れるわけにはいかんのじゃ。")
         , (kwGareth,     talkReply (GameEventID 100102) picBernard
                            "Gareth holds the northeast gate of this floor.\nStubborn knight. A monument in the northwest\nmay hold the oath he still answers to."
                            "ガレスはこの階の北東の関所(せきしょ)を守る\n門番じゃ。北西の小部屋にある碑文(ひぶん)を\n読めば刃を交えずに済むかもしれん。")
         , (kwFine,       talkReply (GameEventID 100102) picBernard
                            "Fine is the archivist on B2F.\nNo one matches her skill at mending torn pages."
                            "フィーネはB2F《時計仕掛けの書庫(しょこ)》の\n司書(ししょ)じゃ。破れた紙や写本(しゃほん)を\n繋ぐ腕は天下一品よ。")
         , (kwMordo,      talkReply (GameEventID 100102) picBernard
                            "Mordo the peddler down on B3F.\nGreedy, yet he knows everyone's secrets."
                            "B3Fに居座る闇商人モルドか。\n強欲じゃが、迷宮の噂には誰より詳しい。")
         , (kwLily,       talkReply (GameEventID 100102) picBernard
                            "My granddaughter. She vanished ten years ago\non the Night of Ashes... yet some swear\nthey hear her singing by the B3F canals."
                            "わしの孫娘じゃ。10年前の《灰の夜》に姿を消した。\nじゃがB3Fの水路で彼女の歌声を聞いたという者が\nおるのじゃ……。")
         , (kwPiccolo,    talkReply (GameEventID 100102) picBernard
                            "A clockwork jester from the castle festivals.\nThey say it still tells riddles on B3F."
                            "城の祝祭で使われたからくり道化(どうけ)人形じゃ。\n今でもB3Fでなぞなぞを出しているらしい。")
         , (kwOlga,       talkReply (GameEventID 100102) picBernard
                            "Elder Olga, the last Bellkeeper on B4F.\nHe alone witnessed the Night of Ashes below."
                            "B4F《逆さの鐘楼(しょうろう)》の老僧(ろうそう)\nオルガ殿じゃ。《灰の夜》の真相を知る\n最後の鐘守(かねもり)よ。")
         , (kwVal,        talkReply (GameEventID 100102) picBernard
                            "Sir Val was Commander Albert's vice-captain,\nand Gareth's closest comrade-in-arms."
                            "ヴァル殿はアルベルト団長の副官であり、\nガレスのかけがえのない戦友じゃった。")
         , (kwNix,        talkReply (GameEventID 100102) picBernard
                            "A kobold on B4F who hoards dropped papers\ninstead of fighting. Strange creature."
                            "戦わずに落とし物の紙ばかり集めるコボルトじゃ。\nB4Fの辺りに棲み着いておるらしい。")
         , (kwCelestia,   talkReply (GameEventID 100102) picBernard
                            "Lady Celestia, Stargazer Maiden of the Bell.\nNo one has seen her since the Night of Ashes."
                            "星鐘(せいしょう)を守っていた星見の巫女(みこ)\nセレスティア様じゃ。《灰の夜》以来、\n地上では誰も姿を見ておらん。")
         , (kwAlbert,     talkReply (GameEventID 100102) picBernard
                            "Commander Albert of the Astoria Knights.\nHe rushed underground to save his sister\non the Night of Ashes, and never returned."
                            "アストリア騎士団長アルベルト様じゃ。\n《灰の夜》に妹を追って地下へ駆け降りたきり、\n戻られることはなかった。")
         , (kwBell,       talkReply (GameEventID 100102) picBernard
                            "The Astral Bell once shielded Astoria.\nSince it fell silent, the maze warps without end."
                            "《星鐘(せいしょう)》はかつて厄災(やくさい)から\n街を守る遺物(いぶつ)じゃった。\nそれが止まってから、迷宮は歪み続けておる。")
         , (kwAshes,      talkReply (GameEventID 100102) picBernard
                            "Ten years ago, plague and monsters struck\nAstoria on the same night. We lost so many."
                            "10年前、疫病(えきびょう)と魔物が同時に\n街を襲った夜じゃ。\nリリィも、騎士団の多くも、あの夜に帰らなんだ。")
         , (kwPaper,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 201) False
                  , talkReply (GameEventID 100102) picBernard
                      "You already hold Torn Star Chart A.\nFine on B2F may know where the rest belong."
                      "破れた星図(せいず)の欠片Aはすでに渡した。\n残りの扱いはB2Fのフィーネに聞くとよい。"
                  )
                , ( Ev.PartyHasItem (ItemID 204) False
                  , talkReply (GameEventID 100102) picBernard
                      "That restored chart will serve you well\nin the mist below."
                      "復元された星図(せいず)があれば、\n下の霧の中でも道を見失わずに済むじゃろう。"
                  )
                , ( Ev.Otherwise
                  , say picBernard
                      "This? A torn edge of an old star chart\nI picked up nearby. Take it if you are\nheaded deeper. Fine on B2F knows old charts."
                      "これか。近くで拾った古い星図(せいず)の切れ端じゃ。\n下へ降りるなら持っていくがよい。\nB2Fのフィーネなら扱い方を知っておるかもしれん。"
                    <> Ev.GetItem Ev.All (read "201") True
                         [ Ev.PlayBGM (EventBGMOnce "getItem")
                           <> Ev.Message
                                (EnJp "Received Torn Star Chart A."
                                      "破れた星図の欠片Aを受け取った。")
                                (Just $ List [Single (PictureID 101), Single (PictureID 51)])
                           <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                         , Ev.Message (EnJp "Inventory is full." "荷物が一杯だ。") picBernard
                         ]
                    <> Ev.Reference (GameEventID 100102)
                  )
                ]
           )
         , (kwCodex,      talkReply (GameEventID 100102) picBernard
                            "Charred bestiary pages? Ask Fine in the B2F\nArchive. She knows every monster sketch."
                            "焦げた魔物写本(しゃほん)か。\nそれならB2F書庫(しょこ)のフィーネに聞くのが\n筋じゃろう。")
         , (kwMap,        Ev.Switch
                            [ ( Ev.Or [Ev.PartyHasItem (ItemID 201) False, Ev.PartyHasItem (ItemID 204) False]
                              , talkReply (GameEventID 100102) picBernard
                                  "A good explorer checks DUMAPIC.\nThey say the shelves on B2F form a shape\nwhen seen from above."
                                  "迷宮ではDUMAPICで地図を確かめることじゃ。\nB2Fの書棚は上から見ると何かの形になっておる\nという噂を聞いたことがある。"
                              )
                            , ( Ev.Otherwise
                              , talkReply (GameEventID 100102) picBernard
                                  "Since the Astral Bell stopped, these walls\ndefy survey. Still, I picked up a torn piece\nof an old star chart nearby."
                                  "星鐘(せいしょう)が止まってから測量が効かん。\nもっとも、近くで古い星図(せいず)の切れ端を\n拾いはしたのだがな。"
                              )
                            ])
         , (kwSong,       talkReply (GameEventID 100102) picBernard
                            "Lily used to hum an old lullaby\nabout the four winds and the bell."
                            "リリィは昔、四方の方角と鐘を歌う\n古い子守唄をよく口ずさんでおった。")
         , (kwEcho,       talkReply (GameEventID 100102) picBernard
                            "An echo ritual? Elder Olga on B4F\nwould know more than a cartographer."
                            "反響(はんきょう)の儀式か。それなら地図師よりも\nB4Fの鐘守(かねもり)オルガ殿が詳しいはずじゃ。")
         , (kwLocket,     talkReply (GameEventID 100102) picBernard
                            "Commander Albert always wore a silver locket\nbearing his sister's crest."
                            "アルベルト団長がいつも胸に下げていた\n銀のロケットのことかもしれんな。")
         , (kwPendulum,   talkReply (GameEventID 100102) picBernard
                            "Without the Bell's pendulum, no one can enter\nthe white mist beneath B5F."
                            "星鐘(せいしょう)の振り子(ふりこ)がなければ、\nB5Fより下の白い霧へは踏み入れぬと言われておる。")
         , (kwEndless,    talkReply (GameEventID 100102) picBernard
                            "A floor with no walls and no border...\nOnly coordinates can guide you there."
                            "壁も果てもない無限の階層……。\nそこでは座標だけが頼りになるじゃろう。")
         , (kwOathSecret, talkReply (GameEventID 100102) picBernard
                            "That is the Knights' Oath.\nSpeak it to Gareth at the northeast gate."
                            "それこそアストリア騎士団の誓いじゃ。\n北東の関所にいるガレスに伝えてみよ。")
         , (kwOathTopic,  talkReply (GameEventID 100102) picBernard
                            "Gareth yields to the Knights' Oath.\nThe old monument in the northwest chamber\nof this floor still bears it."
                            "ガレスは騎士団の誓いにしか耳を貸さん。\nこの階の北西の小部屋にある古い碑文(ひぶん)に\n刻まれておるはずじゃ。")
         , (kwMeat,       talkReply (GameEventID 100102) picBernard
                            "Dried meat? Mordo on B3F sells rations."
                            "干し肉なら、B3Fのモルドが扱っておるかもしれん。")
         , (kwAstoria,    talkReply (GameEventID 100102) picBernard
                            "Astoria is our home. If the Bell is not calmed,\nthe white mist will swallow the city."
                            "アストリアはわしらの故郷じゃ。\n星鐘(せいしょう)を止めねば、\nいずれ街ごと霧に呑まれる。")
         , (kwTomorrow,   talkReply (GameEventID 100102) picBernard
                            "'Tomorrow'... A word too bright for those\ntrapped in yesterday."
                            "『あした』か……。\n昨日に囚われた者には、眩しすぎる言葉じゃな。")
         , (kwMaze,       talkReply (GameEventID 100102) picBernard
                            "This first floor is the Ashen Mausoleum.\nBeyond Gareth's gate lie the stairs to B2F."
                            "ここはB1F《灰の霊廟(れいびょう)》じゃ。\n北東のガレスの関所の先にB2Fへの階段がある。")
         , (kwArchive,    talkReply (GameEventID 100102) picBernard
                            "The Clockwork Archive lies on B2F.\nFine still keeps watch over its old books."
                            "B2Fは《時計仕掛けの書庫(しょこ)》じゃ。\n司書(ししょ)のフィーネが今も古い書物を守っておる。")
         , (kwArmor,      talkReply (GameEventID 100102) picBernard
                            "Ten years underground will rust any blade.\nEven Gareth's armor is eaten through."
                            "地下で10年も過ごせば、どんな鋼も錆(さ)びる。\nガレスの鎧(よろい)もすっかり朽ちておった。")
         , (kwSearch,     talkReply (GameEventID 100102) picBernard
                            "I am searching for my granddaughter Lily.\nShe vanished on the Night of Ashes."
                            "探しておるのは孫娘のリリィじゃ。\n10年前の《灰の夜》に姿を消したきりでの。")
         , (kwBuy,        talkReply (GameEventID 100102) picBernard
                            "I am a mapmaker, not a peddler.\nIf you want wares, see Mordo on B3F."
                            "わしは地図師であって商人ではない。\n品物が要るならB3Fのモルドに当たれ。")
         , (kwFlower,     Ev.Switch
                            [ ( Ev.PartyHasItem (ItemID 224) False
                              , talkReply (GameEventID 100102) picBernard
                                  "You have a pressed flower from Lily?\nShow it to me."
                                  "リリィの押し花を持っておるのか。\nぜひ見せてくれんか。"
                              )
                            , ( Ev.Otherwise
                              , talkReply (GameEventID 100102) picBernard
                                  "Lily loved pressing wildflowers between pages\nof my old atlases."
                                  "リリィはよくわしの古い地図帳に\n野の花を挟んで押し花にしておったよ。"
                              )
                            ])
         , (kwFork,       talkReply (GameEventID 100102) picBernard
                            "A tuning fork? Bellkeepers used them\nto pitch the Belfry's echoes."
                            "音叉(おんさ)か。鐘守(かねもり)たちが\n鐘楼(しょうろう)の響きを確かめるのに\n使っておった道具じゃ。")
         , (kwRiddle,     talkReply (GameEventID 100102) picBernard
                            "Piccolo on B3F loves riddles.\nHe knows the laws of coordinate surveying."
                            "B3Fのピッコロはなぞなぞ好きでの。\n座標の法則も覚えておるらしい。")
         , (kwDark,       talkReply (GameEventID 100102) picBernard
                            "The Belfry on B4F holds pitch-black halls.\nKeep LOMILWA ready before descending."
                            "B4Fの鐘楼(しょうろう)には真っ暗な\n回廊(かいろう)がある。\n降りるならLOMILWAの備えを忘れるな。")
         , (kwBye,        say picBernard "Watch your step." "足元に気をつけよ。"
                          <> Ev.Reference (GameEventID 100101))
         , ("\n",         Ev.Reference (GameEventID 100101))
         , ("",           talkReply (GameEventID 100102) picBernard
                            "Hmm... I know nothing of that."
                            "うむ……それは知らんな。")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #2: Gareth the Rusted Guard (B1F 12,11) — IDs 100200..100209
-- --------------------------------------------------------------------------

garethEvents :: [(GameEventID, Ev.Define)]
garethEvents =
  [ (GameEventID 100200,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.1=0)*100")
           , say picGareth
               "A knight in rusted armor blocks the door.\n'Halt. None pass without the Knights' Oath.'"
               "錆(さ)びた鎧(よろい)の騎士が扉の前に立ちはだかる。\n「止まれ。合言葉なき者は通さぬ。」"
           )
         , ( Ev.FormulaCheckParty (parse' "(evf.1=2)*100")
           , say picGareth
               "The rusted knight steps aside.\n'The north door is open.'"
               "錆びた鎧の騎士が道を開けている。\n「北の扉は開けてある。」"
           )
         , ( Ev.Otherwise
           , say picGareth
               "The rusted knight lowers his blade.\n'Pass north if you will.'"
               "錆びた鎧の騎士が剣先を下げている。\n「先へ行くがよい。」"
           )
         ]
    <> Ev.Reference (GameEventID 100201)
    )
  , (GameEventID 100201,
       npcMenu (EnJp "Rusted Knight" "錆びた鎧の騎士") picGareth
         (GameEventID 100202)
         (GameEventID 100203)
         (GameEventID 100204)
         (say picGareth "Keep your guard up." "油断するなよ。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100204,
       Ev.Switch
         [ ( Ev.FormulaCheckParty (parse' "(evf.1>=1)*100")
           , say picGareth
               "Our steel is already settled.\nSave your strength for the depths below."
               "勝負はすでについている。\nその力は下の階層に取っておけ。"
             <> Ev.Reference (GameEventID 100201)
           )
         , ( Ev.Otherwise
           , say picGareth
               "You choose the blade over words?\nThen test your steel against Astoria's guard."
               "言葉ではなく刃で通るというのか。\nならばアストリア騎士団の剣、受けてみよ。"
             <> Ev.StartBattle (read "201")
                  ( Ev.ChangeEventFlag 1 (parse' "1")
                    <> Ev.PlayBGM TurnOff
                    <> say picGareth
                         "Ugh... Such strength.\nPerhaps you can calm the Astral Bell.\nThe north gate is unlocked."
                         "ぐっ……見事な剣筋だ。\nお前たちなら星鐘(せいしょう)を鎮められるかも。\n北の扉を開く。先へ進むがよい。"
                    <> Ev.PlayBGM Ambient
                    <> Ev.Escape
                  )
                  ( Ev.PlayBGM TurnOff
                    <> say picGareth
                         "You retreat. Return with courage or the Oath."
                         "退くか。覚悟か合言葉を用意して出直せ。"
                    <> Ev.PlayBGM (EventBGM "themeOfSoleil")
                    <> Ev.Reference (GameEventID 100201)
                  )
           )
         ]
    )
  , (GameEventID 100203,
       Ev.SelectItem (EnJp "Gareth" "ガレス") picGareth
         [ ( Just (read "220")
           , Ev.ChangeEventFlag 1 (parse' "2")
             <> say picGareth
                  "Commander Albert's Knights' Crest...\nForgive this old guard's blindness.\nThe north door is open."
                  "アルベルト団長の『騎士の紋章(もんしょう)』……。\n無礼を許せ。北の扉を開いた。\nどうか、巫女(みこ)様をお救いしてくれ。"
             <> Ev.PlayBGM Ambient <> Ev.Escape
           )
         , ( Nothing
           , say picGareth
               "That is not the Knights' Crest."
               "それは騎士団の証ではない。"
             <> Ev.Reference (GameEventID 100201)
           )
         ]
       <> Ev.Reference (GameEventID 100201)
    )
  , (GameEventID 100202,
       Ev.Ask (EnJp "Speak to Gareth."
                    "何を伝える？")
              picGareth
         [ (kwOathSecret,
              Ev.Switch
                [ ( Ev.FormulaCheckParty (parse' "(evf.1=0)*100")
                  , Ev.ChangeEventFlag 1 (parse' "2")
                    <> say picGareth
                         "'Swear by the stars, shield the dawn'...\nThat is Commander Albert's true oath."
                         "『星に誓い、夜明けを護る』……。\nまさしく我らアストリア騎士団の誓いだ。"
                    <> say picGareth
                         "Wait... why is my armor so rusted?\nHow long have I stood here...?\nNo matter. The north door is open. Go."
                         "待て、俺の鎧はなぜこれほど錆びている。\nあの夜から何年経ったのだ……。\nいや、よい。北の扉を開いた。先へ進め。"
                    <> Ev.PlayBGM Ambient <> Ev.Escape
                  )
                , ( Ev.Otherwise
                  , talkReply (GameEventID 100202) picGareth
                      "The north door is already open.\nThe stairs to B2F lie just beyond."
                      "北の扉はすでに開いている。\nすぐ先がB2Fへの階段だ。"
                  )
                ]
           )
         , (kwOathTopic,  talkReply (GameEventID 100202) picGareth
                            "Speak the Knights' Oath or show the Crest.\nOur oath is carved in stone somewhere on B1F."
                            "騎士団の合言葉を唱えるか、\n紋章(もんしょう)を見せよ。\n我らの誓いは、この階のどこかに刻まれている。")
         , (kwHello,      talkReply (GameEventID 100202) picGareth
                            "State your business.\nOnly those who know the Oath may pass."
                            "名乗れ。騎士団の合言葉を知る者しか通せぬ。")
         , (kwName,       talkReply (GameEventID 100202) picGareth
                            "Gareth, Third Guard of the Astoria Knights.\nI have not left this post since that night."
                            "アストリア騎士団・第三番隊のガレスだ。\nあの夜から一度も持ち場を離れてはおらぬ。")
         , (kwHelp,       talkReply (GameEventID 100202) picGareth
                            "I do not hand out our Oath.\nA true soldier remembers what is carved in stone."
                            "合言葉は教えられぬ。\n騎士団の誓いは、この階のどこかに刻まれている。")
         , (kwFight,      Ev.Reference (GameEventID 100204))
         , (kwRestore,    talkReply (GameEventID 100202) picGareth
                            "Bookbinding is Lady Fine's craft on B2F.\nNot a soldier's."
                            "古書の修復ならB2Fのフィーネ殿の領分だ。\n俺の役目ではない。")
         , (kwBernard,    talkReply (GameEventID 100202) picGareth
                            "Old Bernard the mapmaker.\nTell him not to wander past this checkpoint."
                            "地図師のベルナール殿か。\n危険ゆえ関所の先へは来るなと伝えてくれ。")
         , (kwGareth,     talkReply (GameEventID 100202) picGareth
                            "My sword arm feels strangely cold...\nYet duty does not end."
                            "近ごろ剣を握る手が妙に冷たいのだが……\n任務を捨てるわけにはいかぬ。")
         , (kwFine,       talkReply (GameEventID 100202) picGareth
                            "Lady Fine went down to the B2F Archive\nright after the disaster. Is she unharmed?"
                            "書庫(しょこ)のフィーネ殿は厄災(やくさい)の直後に\nB2Fへ降りたきりだ。ご無事だろうか。")
         , (kwMordo,      talkReply (GameEventID 100202) picGareth
                            "A merchant skulking on B3F?\nHe may have picked up lost knight gear."
                            "B3Fに闇商人が住み着いているだと。\n騎士団の遺失物(いしつぶつ)を拾っているかもな。")
         , (kwLily,       talkReply (GameEventID 100202) picGareth
                            "A child? None passed this gate.\nI pray she reached safety."
                            "少女だと。この門を通った覚えはない。\n無事に逃げ延びていてほしいものだ。")
         , (kwPiccolo,    talkReply (GameEventID 100202) picGareth
                            "That clockwork jester from the castle square.\nCommander Albert often wound its spring."
                            "城の広場のからくり人形か。\nアルベルト団長がよくネジを巻いておられた。")
         , (kwOlga,       talkReply (GameEventID 100202) picGareth
                            "Bellkeeper Olga watches the B4F Belfry.\nA man of unshakable faith."
                            "鐘守(かねもり)オルガ殿はB4Fの鐘楼(しょうろう)を\n預かる老僧(ろうそう)だ。揺るぎない信仰のお方よ。")
         , (kwVal,        talkReply (GameEventID 100202) picGareth
                            "Sir Val... my sworn brother.\nHe followed Commander Albert down to B5F.\nIs he still fighting?"
                            "ヴァル殿……俺の無二の戦友だ。\nアルベルト団長を追ってB5Fへ向かったのだが、\n今も戦っているのか。")
         , (kwNix,        talkReply (GameEventID 100202) picGareth
                            "A kobold scribe? Never trust monsters,\nthough Val always spared the harmless ones."
                            "書記官コボルトだと。魔物に油断は禁物だが、\nヴァル殿は害のない者は斬らぬ主義だったな。")
         , (kwCelestia,   talkReply (GameEventID 100202) picGareth
                            "Lady Celestia is the Stargazer Maiden.\nProtecting her and the Bell is our honor."
                            "セレスティア様は星見の巫女(みこ)様だ。\nあの方と星鐘(せいしょう)をお守りするのが務めよ。")
         , (kwAlbert,     talkReply (GameEventID 100202) picGareth
                            "Commander Albert led us into the dark.\nStrange... my memory after the bell rang\nis clouded in ash."
                            "アルベルト団長は先頭を切って地下へ進まれた。\n奇妙だ……鐘が鳴った後の記憶が\n灰のように霞んで思い出せぬ。")
         , (kwBell,       talkReply (GameEventID 100202) picGareth
                            "When the Astral Bell stopped,\neverything froze in silence."
                            "星鐘(せいしょう)が鳴り止んだ瞬間、\n辺りが灰のように静まり返ったのだ。")
         , (kwAshes,      talkReply (GameEventID 100202) picGareth
                            "The Night of Ashes... was that not yesterday?\nTen years ago? Impossible."
                            "《灰の夜》……あれは昨日のことではないのか。\n10年前だと。そんなはずがあるものか。")
         , (kwPaper,      talkReply (GameEventID 100202) picGareth
                            "Star charts belong to the B2F Archive.\nAsk Fine once you pass this gate."
                            "星図(せいず)の紙ならB2F書庫(しょこ)の管轄だ。\nこの門を抜けてフィーネ殿に尋ねるがよい。")
         , (kwCodex,      talkReply (GameEventID 100202) picGareth
                            "A charred bestiary? The monsters below\nhave grown far fiercer since the Bell fell silent."
                            "焦げた魔物写本(しゃほん)か。\n星鐘が止まって以来、魔物の気配も強くなっている。")
         , (kwMap,        talkReply (GameEventID 100202) picGareth
                            "Ask Bernard about maps. I hold this line."
                            "地図のことならベルナール殿に聞け。\n俺の役目はここを守ることだけだ。")
         , (kwSong,       talkReply (GameEventID 100202) picGareth
                            "A lullaby? No gentle songs reach this post."
                            "子守唄か。この関所には届かぬ響きだな。")
         , (kwEcho,       talkReply (GameEventID 100202) picGareth
                            "Rituals of the Bell belong to Elder Olga."
                            "鐘の儀式のことなら鐘守(かねもり)オルガ殿に聞け。")
         , (kwLocket,     talkReply (GameEventID 100202) picGareth
                            "Commander Albert's silver locket...\nHe treasured it more than his own sword."
                            "アルベルト団長の銀のロケットか。\nご自身の剣より大切にされていた品だ。")
         , (kwPendulum,   talkReply (GameEventID 100202) picGareth
                            "Only the highest guardians ever touched\nthe Bell's pendulum."
                            "星鐘(せいしょう)の振り子(ふりこ)か。\n限られた守護者しか触れられぬ聖具(せいぐ)だと聞く。")
         , (kwEndless,    talkReply (GameEventID 100202) picGareth
                            "An endless floor? A nightmare born of\nrunaway magic, no doubt."
                            "果てのない階層だと。\n暴走した魔力が生んだ悪夢に違いない。")
         , (kwMeat,       talkReply (GameEventID 100202) picGareth
                            "Rations? Funny... I have not felt hunger\nin a very long time."
                            "干し肉か。妙だな、\nずいぶん長いこと腹が減った覚えがない。")
         , (kwAstoria,    talkReply (GameEventID 100202) picGareth
                            "For the peace of Astoria. That is our honor."
                            "すべてはアストリアの平和のために。\nそれが騎士団の誉れだ。")
         , (kwTomorrow,   talkReply (GameEventID 100202) picGareth
                            "Tomorrow... Yes, we fought so Astoria\nwould see another morning."
                            "『あした』……そうだ。\n街に明日を残すため、俺たちは剣を振るった。")
         , (kwMaze,       talkReply (GameEventID 100202) picGareth
                            "Beyond this door lie the stairs to B2F.\nNone pass without the Oath or Crest."
                            "この扉の先にB2Fへの階段がある。\n合言葉か紋章がなければ通さぬ。")
         , (kwArchive,    talkReply (GameEventID 100202) picGareth
                            "The Clockwork Archive is just below.\nLady Fine went down there to guard the records."
                            "時計仕掛けの書庫はこの下の階だ。\nフィーネ殿が記録を守りに降りておられる。")
         , (kwArmor,      talkReply (GameEventID 100202) picGareth
                            "My armor... strange. I polished it only\nyesterday, yet rust covers every plate."
                            "俺の鎧……妙だな。\n昨日磨いたはずなのに、一面に錆が浮いている。")
         , (kwSearch,     talkReply (GameEventID 100202) picGareth
                            "Many vanished on that night.\nCommander Albert himself led the search below."
                            "あの夜、多くの者が行方を絶った。\nアルベルト団長も自ら地下へ捜索に向かわれたのだ。")
         , (kwBuy,        talkReply (GameEventID 100202) picGareth
                            "I have nothing to sell.\nGo to Boltac's in Astoria or Mordo on B3F."
                            "売るものなどない。\n城下町の商店か、B3Fの闇商人に当たれ。")
         , (kwFlower,     talkReply (GameEventID 100202) picGareth
                            "Flowers do not bloom in this ashen mausoleum."
                            "この灰の霊廟(れいびょう)に花など咲かぬ。")
         , (kwFork,       talkReply (GameEventID 100202) picGareth
                            "A bellkeeper's tuning fork? Ask Elder Olga."
                            "鐘守(かねもり)の音叉(おんさ)か。\nオルガ殿の持ち物であろう。")
         , (kwRiddle,     talkReply (GameEventID 100202) picGareth
                            "A soldier has no time for jester's riddles."
                            "道化(どうけ)のなぞなぞに付き合う暇はない。")
         , (kwDark,       talkReply (GameEventID 100202) picGareth
                            "Darkness hides ambushes in the B4F Belfry.\nCarry light."
                            "B4Fの鐘楼(しょうろう)には光を呑む暗闇がある。\n明かりの備えを怠るな。")
         , (kwBye,        say picGareth "Go with honor." "武運を祈る。" <> Ev.Reference (GameEventID 100201))
         , ("\n",         Ev.Reference (GameEventID 100201))
         , ("",           talkReply (GameEventID 100202) picGareth
                            "I know nothing of that."
                            "それは知らぬ。")
         ]
    )
  ]

-- --------------------------------------------------------------------------
-- NPC #3: Fine the Archivist (B2F 8,6) — IDs 100300..100309
-- --------------------------------------------------------------------------

fineEvents :: [(GameEventID, Ev.Define)]
fineEvents =
  [ (GameEventID 100300,
       Ev.PlayBGM (EventBGM "themeOfSoleil")
    <> say picFine
         "A woman arranges torn books by lamplight.\n'Living visitors... I am Fine, the archivist.'"
         "灯りの下で、若い女が傷んだ本を整えている。\n「生きた方がここまで……。\n　司書(ししょ)のフィーネです。」"
    <> Ev.Reference (GameEventID 100301)
    )
  , (GameEventID 100301,
       npcMenu (EnJp "Fine the Archivist" "司書 フィーネ") picFine
         (GameEventID 100302)
         (GameEventID 100303)
         (GameEventID 100307)
         (say picFine "May the stars watch over you." "どうかお気をつけて。"
          <> Ev.PlayBGM Ambient <> Ev.Escape)
    )
  , (GameEventID 100307,
       say picFine
         "Please keep weapons sheathed in the archive.\nThe old books are fragile."
         "書庫で武器を抜かないでください。\n古い本が傷んでしまいます。"
       <> Ev.Reference (GameEventID 100301)
    )
  , (GameEventID 100304,
       Ev.Select (EnJp "Which fragments should I restore?\n\n  ^1) Torn Star Chart (A+B+C)\n  ^2) Charred Bestiary Codex (1+2+3)\n  ^L)eave"
                       "どちらの断片を合成しますか？\n\n  ^1) 破れた星図の欠片 (A+B+C)\n  ^2) 焼け焦げた魔物写本 (1+2+3)\n  ^L)やめる")
                 picFine
         [ ("1", Ev.Reference (GameEventID 100305))
         , ("2", Ev.Reference (GameEventID 100306))
         , ("l", Ev.Reference (GameEventID 100301))
         ]
    )
  -- Restore Torn Star Chart A(201) + B(202) + C(203) -> Restored Star Chart (204)
  , (GameEventID 100305,
       Ev.Switch
         [ ( Ev.And [ Ev.PartyHasItem (ItemID 201) False
                    , Ev.PartyHasItem (ItemID 202) False
                    , Ev.PartyHasItem (ItemID 203) False
                    ]
           , Ev.ChangeEventFlag 4 (parse' "1")
             <> say picFine
                  "All three star chart fragments are here.\nLet me align the torn edges..."
                  "星図の欠片が3枚揃っていますね。\n破れた縁を重ね合わせます……。"
             <> Ev.PlayBGM (EventBGMOnce "getItem")
             <> Ev.Message
                  (EnJp "The three fragments form a complete star chart.\nBell Gate: 12 east, 7 south.\nMemory Monument: 8 west, 15 north."
                        "3枚の破れた紙が重なり、星図が完成した。\n星鐘の門：入口から東へ12歩・南へ7歩\n記憶の碑：入口から西へ8歩・北へ15歩")
                  picRestoredChart
             <> Ev.PlayBGM (EventBGM "themeOfSoleil")
             <> Ev.Switch
                  [ ( Ev.PartyHasItem (ItemID 204) False
                    , say picFine
                        "You already carry the Restored Star Chart."
                        "復元された星図はすでに持っていますね。"
                    )
                  , ( Ev.Otherwise
                    , Ev.GetItem Ev.All (read "204") True
                        [ Ev.Message
                            (EnJp "Received Restored Star Chart."
                                  "復元された星図を受け取った。")
                            picRestoredChart
                        , Ev.Message
                            (EnJp "Inventory is full."
                                  "荷物が一杯だ。")
                            picFine
                        ]
                    )
                  ]
             <> Ev.Reference (GameEventID 100301)
           )
         , ( Ev.Otherwise
           , say picFine
               "Three fragments are required.\nA is with Bernard on B1F, B is hidden on B2F,\nand C is held by Nix the kobold on B4F."
               "3枚すべてが必要です。\nAはB1Fのベルナール先生、BはこのB2Fの奥、\nCはB4Fのコボルト・ニクスが持っているはずです。"
             <> Ev.Reference (GameEventID 100301)
           )
         ]
    )
  -- Restore Charred Codex 1(211) + 2(212) + 3(213) -> Enemy Identified AA (PictureID 1144) + Item 214
  , (GameEventID 100306,
       Ev.Switch
         [ ( Ev.And [ Ev.PartyHasItem (ItemID 211) False
                    , Ev.PartyHasItem (ItemID 212) False
                    , Ev.PartyHasItem (ItemID 213) False
                    ]
           , Ev.ChangeEventFlag 17 (parse' "1")
             <> say picFine
                  "All three charred pages are here.\nLet me align the diagonal tears..."
                  "焼け焦げた写本が3枚揃っていますね。\n斜めの千切れ跡を合わせます……。"
             <> Ev.PlayBGM (EventBGMOnce "getItem")
             <> Ev.Message
                  (EnJp "The monster's true form emerges.\nNote: Weak to fire; its true name opens B5F's Seal."
                        "3枚の写本が重なり、魔物の姿が浮かび上がった。\n余白: 炎に弱い石翼の魔物。真の名がB5F封印の鍵。")
                  picRestoredCodex
             <> Ev.PlayBGM (EventBGM "themeOfSoleil")
             <> Ev.Switch
                  [ ( Ev.PartyHasItem (ItemID 214) False
                    , say picFine
                        "You already carry the Restored Bestiary."
                        "復元された魔物写本はすでに持っていますね。"
                    )
                  , ( Ev.Otherwise
                    , Ev.GetItem Ev.All (read "214") True
                        [ Ev.Message
                            (EnJp "Received Restored Bestiary."
                                  "復元された魔物写本を受け取った。")
                            picRestoredCodex
                        , Ev.Message
                            (EnJp "Inventory is full."
                                  "荷物が一杯だ。")
                            picFine
                        ]
                    )
                  ]
             <> Ev.Reference (GameEventID 100301)
           )
         , ( Ev.Otherwise
           , say picFine
               "Three charred pages are required.\nPage 1 is hidden on B2F, Page 2 is on B3F\nwith Piccolo, and Page 3 is on B4F with Nix."
               "3枚すべてが必要です。\n1はこのB2Fの隠し書庫、2はB3Fのピッコロ、\n3はB4Fのニクスが持っています。"
             <> Ev.Reference (GameEventID 100301)
           )
         ]
    )
  , (GameEventID 100303,
       Ev.SelectItem (EnJp "Fine" "フィーネ") picFine
         [ ( Just (read "201")
           , Ev.Switch
               [ ( Ev.And [ Ev.PartyHasItem (ItemID 201) False
                          , Ev.PartyHasItem (ItemID 202) False
                          , Ev.PartyHasItem (ItemID 203) False
                          ]
                 , Ev.Reference (GameEventID 100305)
                 )
               , ( Ev.Otherwise
                 , say picFine
                     "Torn Star Chart A.\nBring B and C as well to restore it."
                     "破れた星図の欠片Aですね。\nBとCが揃ったら復元できます。"
                   <> Ev.Reference (GameEventID 100301)
                 )
               ]
           )
         , ( Just (read "202")
           , Ev.Switch
               [ ( Ev.And [ Ev.PartyHasItem (ItemID 201) False
                          , Ev.PartyHasItem (ItemID 202) False
                          , Ev.PartyHasItem (ItemID 203) False
                          ]
                 , Ev.Reference (GameEventID 100305)
                 )
               , ( Ev.Otherwise
                 , say picFine
                     "Torn Star Chart B, from the east vault.\nBring A and C to complete the chart."
                     "東の隠し書庫にあった欠片Bですね。\nAとCと合わせて復元できます。"
                   <> Ev.Reference (GameEventID 100301)
                 )
               ]
           )
         , ( Just (read "203")
           , Ev.Switch
               [ ( Ev.And [ Ev.PartyHasItem (ItemID 201) False
                          , Ev.PartyHasItem (ItemID 202) False
                          , Ev.PartyHasItem (ItemID 203) False
                          ]
                 , Ev.Reference (GameEventID 100305)
                 )
               , ( Ev.Otherwise
                 , say picFine
                     "Torn Star Chart C.\nBring A and B as well to restore it."
                     "破れた星図の欠片Cですね。\nAとBが揃ったら復元できます。"
                   <> Ev.Reference (GameEventID 100301)
                 )
               ]
           )
         , ( Just (read "211")
           , Ev.Switch
               [ ( Ev.And [ Ev.PartyHasItem (ItemID 211) False
                          , Ev.PartyHasItem (ItemID 212) False
                          , Ev.PartyHasItem (ItemID 213) False
                          ]
                 , Ev.Reference (GameEventID 100306)
                 )
               , ( Ev.Otherwise
                 , say picFine
                     "Charred Codex 1. A third of a monster's sketch.\nBring pages 2 and 3 to reveal the full form."
                     "焼け焦げた写本1ですね。魔物の姿の一部です。\n2と3が揃えば全体が浮かび上がります。"
                   <> Ev.Reference (GameEventID 100301)
                 )
               ]
           )
         , ( Just (read "212")
           , Ev.Switch
               [ ( Ev.And [ Ev.PartyHasItem (ItemID 211) False
                          , Ev.PartyHasItem (ItemID 212) False
                          , Ev.PartyHasItem (ItemID 213) False
                          ]
                 , Ev.Reference (GameEventID 100306)
                 )
               , ( Ev.Otherwise
                 , say picFine
                     "Charred Codex 2.\nBring pages 1 and 3 to reveal the full form."
                     "焼け焦げた写本2ですね。\n1と3が揃えば全体が浮かび上がります。"
                   <> Ev.Reference (GameEventID 100301)
                 )
               ]
           )
         , ( Just (read "213")
           , Ev.Switch
               [ ( Ev.And [ Ev.PartyHasItem (ItemID 211) False
                          , Ev.PartyHasItem (ItemID 212) False
                          , Ev.PartyHasItem (ItemID 213) False
                          ]
                 , Ev.Reference (GameEventID 100306)
                 )
               , ( Ev.Otherwise
                 , say picFine
                     "Charred Codex 3.\nBring pages 1 and 2 to reveal the full form."
                     "焼け焦げた写本3ですね。\n1と2が揃えば全体が浮かび上がります。"
                   <> Ev.Reference (GameEventID 100301)
                 )
               ]
           )
         , ( Just (read "224")
           , say picFine
               "Lily's pressed flower...\nMaster Bernard on B1F would cherish this."
               "リリィちゃんの押し花ですね……。\nB1Fのベルナール先生に見せてあげてください。"
             <> Ev.Reference (GameEventID 100301)
           )
         , ( Nothing
           , say picFine
               "That does not seem to be a chart or codex page."
               "星図や写本の断片ではなさそうです。"
             <> Ev.Reference (GameEventID 100301)
           )
         ]
       <> Ev.Reference (GameEventID 100301)
    )
  , (GameEventID 100302,
       Ev.Ask (EnJp "Ask Fine about what?"
                    "何を尋ねる？")
              picFine
         [ (kwRestore,    Ev.Reference (GameEventID 100304))
         , (kwHello,      talkReply (GameEventID 100302) picFine
                            "Welcome to the Clockwork Archive.\nPlease speak softly around the old books."
                            "《時計仕掛けの書庫(しょこ)》へようこそ。\n古い紙が傷むので、静かに話しましょう。")
         , (kwName,       talkReply (GameEventID 100302) picFine
                            "Fine, archivist of Astoria...\nand Celestia's childhood friend."
                            "フィーネです。アストリアの古書修復師で、\nセレスティアの幼なじみです。")
         , (kwHelp,       talkReply (GameEventID 100302) picFine
                            "I mend torn charts and charred codex pages.\nIf you collect all three fragments of either,\nI can join them together."
                            "破れた星図(せいず)や焼け焦げた写本(しゃほん)の\n修復をしています。断片を3枚揃えてくだされば、\n重ね合わせて復元(ふくげん)できます。")
         , (kwFight,      talkReply (GameEventID 100302) picFine
                            "I only hold a bookbinder's needle.\nPlease keep weapons sheathed in the archive."
                            "私が握れるのは製本用の針だけです。\n書庫で刃物は抜かないでください。")
         , (kwBernard,    talkReply (GameEventID 100302) picFine
                            "Master Bernard taught me surveying.\nIt aches to hear he still searches for Lily."
                            "ベルナール先生は測量(そくりょう)の師匠です。\n今でもリリィちゃんを探しているのですね……。")
         , (kwGareth,     talkReply (GameEventID 100302) picFine
                            "Sir Gareth still guards B1F?\nOur records say he fell on the Night of Ashes."
                            "ガレス様がまだB1Fの門番を……。\n記録では《灰の夜》に命を落とされたはずです。")
         , (kwFine,       talkReply (GameEventID 100302) picFine
                            "I stayed here searching for a way to calm\nthe Astral Bell without harming Celestia."
                            "セレスティアを傷つけずに星鐘(せいしょう)を\n止める方法を探して、この書庫に留まっています。")
         , (kwMordo,      talkReply (GameEventID 100302) picFine
                            "Mordo on B3F drives a hard bargain,\nbut the relics he sells are genuine."
                            "B3Fのモルドさんは商魂たくましいですが、\n扱う品は本物です。")
         , (kwLily,       talkReply (GameEventID 100302) picFine
                            "Lily often visited this library with Bernard.\nShe vanished on the Night of Ashes."
                            "リリィちゃんはベルナール先生とよくここへ\n遊びに来ていました。《灰の夜》に消えたのです。")
         , (kwPiccolo,    talkReply (GameEventID 100302) picFine
                            "Piccolo used to cheer Celestia up.\nHe still remembers the old coordinate riddles."
                            "ピッコロはよくセレスティアを笑わせていました。\n今でも古い座標のなぞなぞを覚えているはずです。")
         , (kwOlga,       talkReply (GameEventID 100302) picFine
                            "Elder Olga on B4F witnessed Albert's final\nmoment. Seek his hidden chapel in the Belfry."
                            "B4Fのオルガ様はアルベルト様の最期を看取った\n唯一の証人です。鐘楼(しょうろう)の\n隠し礼拝堂(れいはいどう)を探してください。")
         , (kwVal,        talkReply (GameEventID 100302) picFine
                            "Sir Val was Albert's vice-captain.\nEven as a spirit on B5F, he tests all who pass."
                            "ヴァル様はアルベルト様の副官でした。\nB5Fに残留思念(ざんりゅうしねん)となっても、\n覚悟を試すでしょう。")
         , (kwNix,        talkReply (GameEventID 100302) picFine
                            "A kobold named Nix picked up pages that blew\ndown to B4F. Food may earn his trust."
                            "B4Fへ飛ばされた紙を、ニクスというコボルトが\n拾ったそうです。食べ物に目がないとか。")
         , (kwCelestia,   talkReply (GameEventID 100302) picFine
                            "Celestia forced the Astral Bell to start\nto save Albert, paying with her own memories."
                            "セレスティアはアルベルト様を救おうとして\n禁じられた星鐘(せいしょう)を動かし、\n記憶を代償に捧げました。")
         , (kwAlbert,     talkReply (GameEventID 100302) picFine
                            "Albert died shielding Celestia from the Bell.\nYet she forgot his death and froze time."
                            "アルベルト様は星鐘の暴走からセレスティアを\n庇(かば)って亡くなりました。彼女はその死すら\n忘れ、時を止め続けているのです。")
         , (kwBell,       talkReply (GameEventID 100302) picFine
                            "The Astral Bell rewinds disaster at the price\nof memory. Stopping its pendulum broke space."
                            "星鐘(せいしょう)は記憶を代償に時を巻き戻す\n遺物(いぶつ)です。振り子(ふりこ)を無理やり\n止めたせいで空間が歪みました。")
         , (kwAshes,      talkReply (GameEventID 100302) picFine
                            "Ten years ago, plague and monsters struck\ntogether. Celestia descended that very night."
                            "10年前、疫病(えきびょう)と魔物が同時に街を\n襲いました。あの日、セレスティアは\n地下へ降りたのです。")
         , (kwPaper,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 204) False
                  , talkReply (GameEventID 100302) picFine
                      "The restored star chart marks two landmarks\nin the Endless Field: 12 east, 7 south,\nand 8 west, 15 north from the entrance."
                      "復元した星図(せいず)には無辺(むへん)の\n記憶野(きおくや)の道標が記されています。\n入口から東12・南7、西8・北15の先です。"
                  )
                , ( Ev.And [ Ev.PartyHasItem (ItemID 201) False
                           , Ev.PartyHasItem (ItemID 202) False
                           , Ev.PartyHasItem (ItemID 203) False
                           ]
                  , Ev.Reference (GameEventID 100305)
                  )
                , ( Ev.Otherwise
                  , talkReply (GameEventID 100302) picFine
                      "The Star Chart was torn into A, B, and C.\nB is hidden on this floor. Check the shape\nof the west bookshelves on your map."
                      "星図(せいず)はA・B・Cの3枚に分かれました。\nBはこの階に隠されています。\n西側の書棚の形を地図で見てみてください。"
                  )
                ]
           )
         , (kwCodex,
              Ev.Switch
                [ ( Ev.PartyHasItem (ItemID 214) False
                  , talkReply (GameEventID 100302) picFine
                      "The restored bestiary reveals the Ashwing\nGargoyle. Its true name opens B5F's seal."
                      "復元した写本(しゃほん)に浮かんだのは\n石翼(いしつばさ)の魔物です。\nその真の名がB5Fの封印を開くはずです。"
                  )
                , ( Ev.And [ Ev.PartyHasItem (ItemID 211) False
                           , Ev.PartyHasItem (ItemID 212) False
                           , Ev.PartyHasItem (ItemID 213) False
                           ]
                  , Ev.Reference (GameEventID 100306)
                  )
                , ( Ev.Otherwise
                  , talkReply (GameEventID 100302) picFine
                      "Three charred pages depict a monster tied to\nB5F's seal. One lies in this floor's vault."
                      "焼け焦げた写本(しゃほん)は3枚で1体の魔物を\n表します。1枚はこの階の隠し書庫にあります。"
                  )
                ]
           )
         , (kwMap,        talkReply (GameEventID 100302) picFine
                            "Walk around the west shelves and view the map.\nThe stone shelves point straight East\ntoward a hidden wall on the sixth row."
                            "西側の書棚の周りを歩いて地図を見ると、\n石棚が東を指す矢印になっています。\nその延長上の東端の壁に仕掛けがあるはずです。")
         , (kwSong,       talkReply (GameEventID 100302) picFine
                            "Lily's lullaby encodes the directions\nfor the Echo Ritual on B4F."
                            "リリィちゃんの子守唄には、B4Fの\n『反響(はんきょう)の儀』の方角が\n織り込まれているそうです。")
         , (kwEcho,       talkReply (GameEventID 100302) picFine
                            "The Echo Ritual in the B4F Belfry opens\nElder Olga's hidden chapel."
                            "B4F鐘楼(しょうろう)の『反響(はんきょう)の儀』を\n果たせば、オルガ様の隠し礼拝堂が開くはずです。")
         , (kwLocket,     talkReply (GameEventID 100302) picFine
                            "Albert's silver locket holds his last words.\nElder Olga on B4F kept it safe."
                            "アルベルト様の銀のロケットには最期の言葉が\n刻まれているそうです。オルガ様が預かっています。")
         , (kwPendulum,   talkReply (GameEventID 100302) picFine
                            "Sir Val guards the Bell's Pendulum on B5F.\nWithout it, none can enter B6F's white mist."
                            "星鐘の振り子(ふりこ)はB5Fのヴァル様が\n守っています。あれがなければB6Fの白い霧へは\n進めません。")
         , (kwEndless,    talkReply (GameEventID 100302) picFine
                            "B6F has no walls and no borders.\nOnly the restored Star Chart's coordinates\ncan guide you across it."
                            "B6F《無辺(むへん)の記憶野(きおくや)》には\n壁も果てもありません。\n復元した星図の座標だけが頼りになります。")
         , (kwOathSecret, talkReply (GameEventID 100302) picFine
                            "'Swear by the stars, shield the dawn.'\nThat oath still binds Astoria's knights."
                            "『星に誓い、夜明けを護る』……。\nその誓いは今も騎士団の誇りです。")
         , (kwOathTopic,  talkReply (GameEventID 100302) picFine
                            "'Swear by the stars, shield the dawn.'\nThat was the oath of Astoria's knights."
                            "『星に誓い、夜明けを護る』。\nそれがアストリア騎士団の誓いでした。")
         , (kwMeat,       talkReply (GameEventID 100302) picFine
                            "Dried meat is Nix's favorite.\nMordo on B3F might carry some."
                            "干し肉はニクスの大好物だそうです。\nB3Fのモルドさんが持っているかもしれません。")
         , (kwAstoria,    talkReply (GameEventID 100302) picFine
                            "Unless Celestia wakes from her frozen memory,\nAstoria will fade into white fog."
                            "凍りついた記憶からセレスティアが目覚めねば、\nアストリアの街も白い霧に消えてしまいます。")
         , (kwTomorrow,   talkReply (GameEventID 100302) picFine
                            "'Tomorrow'... Perhaps that is the one word\nCelestia feared for ten long years."
                            "『あした』……それがセレスティアが\n10年間ずっと恐れていた言葉なのかもしれません。")
         , (kwMaze,       talkReply (GameEventID 100302) picFine
                            "Below this archive lie the Silent Bazaar,\nthe Inverted Belfry, and the white mist."
                            "この書庫の下には、沈黙の市場と水路、\n逆さの鐘楼、そして白い霧が待っています。")
         , (kwArchive,    talkReply (GameEventID 100302) picFine
                            "This archive holds Astoria's oldest records.\nA hidden vault lies behind the eastern wall."
                            "ここはアストリアの古文書を収める書庫です。\n東の壁の奥に隠し書庫が設けられています。")
         , (kwArmor,      talkReply (GameEventID 100302) picFine
                            "Rusted armor... Sir Gareth has stood watch\nfor ten years without knowing he fell."
                            "錆びた鎧……ガレス様は命を落としたことにも\n気づかぬまま、10年も門を守っておられるのですね。")
         , (kwSearch,     talkReply (GameEventID 100302) picFine
                            "Everyone down here is looking for something\nlost on the Night of Ashes."
                            "この地下にいる誰もが、《灰の夜》に失われた\n何かを探し続けています。")
         , (kwBuy,        talkReply (GameEventID 100302) picFine
                            "I do not sell books or supplies.\nMordo on B3F runs a bazaar stall."
                            "ここは書庫ですので売買はしていません。\n物資ならB3Fのモルドさんが扱っています。")
         , (kwFlower,     talkReply (GameEventID 100302) picFine
                            "A pressed flower... Lily used to leave them\nin the archive's old star books."
                            "押し花……リリィちゃんがよくこの書庫の\n古い星図帳に挟んでいました。")
         , (kwFork,       talkReply (GameEventID 100302) picFine
                            "A silver tuning fork resonates with the Bell.\nElder Olga used to carry one."
                            "銀の音叉(おんさ)は星鐘と共鳴します。\nかつてオルガ様が持ち歩いていました。")
         , (kwRiddle,     talkReply (GameEventID 100302) picFine
                            "Piccolo's riddles on B3F guard an old codex\npage and the coordinate rules for B6F."
                            "B3Fのピッコロのなぞなぞを解くと、\n古い写本やB6Fの座標の法則を教えてくれます。")
         , (kwDark,       talkReply (GameEventID 100302) picFine
                            "B4F has dark corridors that blind the eye.\nLOMILWA or a lantern will help."
                            "B4Fには視界を奪う暗闇の回廊(かいろう)が\nあります。LOMILWAかランタンがあると安心です。")
         , (kwBye,        say picFine "May the stars guide you." "星の導きがありますように。"
                          <> Ev.Reference (GameEventID 100301))
         , ("\n",         Ev.Reference (GameEventID 100301))
         , ("",           talkReply (GameEventID 100302) picFine
                            "I find no record of that."
                            "それは存じません……。")
         ]
    )
  ]
