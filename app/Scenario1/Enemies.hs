{-# LANGUAGE OverloadedStrings #-}
module Scenario1.Enemies where

import PreludeL
import qualified Data.Map as Map
import qualified Data.Enemies as Enemy
import Data.Primitive
import Data.Formula

enemies :: Enemy.DB
enemies = Map.fromList [
    -- Enemy.lv 1-4 (B1F: Ashen Mausoleum)
    (EnemyID 1, Enemy.emptyDefine {
          Enemy.name = EnJp "Bubbly Slime" "バブリースライム", Enemy.nameUndetermined = EnJp "SLIME?" "うごめく物体?", Enemy.pic = Single (PictureID 1170), Enemy.picUndetermined = Single (PictureID 2131)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d4+1", Enemy.ac = 12, Enemy.exp = 115, Enemy.numOfOccurrences = read "1d5"
        , Enemy.actions = [Enemy.Fight 1 (read "1d2") (read "1d3") []], Enemy.dropGold = read "2d6", Enemy.dropItem = [(4, read "304")], Enemy.attrLabels = [EnemyLabel "slime"]
    })
    , (EnemyID 2, Enemy.emptyDefine {
          Enemy.name = EnJp "Orc" "オーク", Enemy.nameUndetermined = EnJp "HUMANOID?" "人型の影?", Enemy.pic = Single (PictureID 1281), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d8", Enemy.ac = 10, Enemy.exp = 165, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []], Enemy.withBackProb = 35, Enemy.backEnemyID = read "3", Enemy.dropGold = read "3d6", Enemy.dropItem = [(7, read "303")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 3, Enemy.emptyDefine {
          Enemy.name = EnJp "Kobold" "コボルト", Enemy.nameUndetermined = EnJp "HUMANOID?" "小さな人影?", Enemy.pic = Single (PictureID 1206), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d4+1", Enemy.ac = 10, Enemy.exp = 130, Enemy.numOfOccurrences = read "2d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d4") (read "1d3") []], Enemy.dropGold = read "2d8", Enemy.dropItem = [(6, read "303")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 4, Enemy.emptyDefine {
          Enemy.name = EnJp "Skeleton" "スケルトン", Enemy.nameUndetermined = EnJp "UNDEAD?" "不気味な骸?", Enemy.pic = Single (PictureID 1332), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 2, Enemy.hpFormula = read "1d6+2", Enemy.ac = 9, Enemy.exp = 230, Enemy.numOfOccurrences = read "1d5"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []], Enemy.withBackProb = 40, Enemy.backEnemyID = read "5", Enemy.dropGold = read "2d6", Enemy.dropItem = [(7, read "301")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 5, Enemy.emptyDefine {
          Enemy.name = EnJp "Zombie" "ゾンビ", Enemy.nameUndetermined = EnJp "UNDEAD?" "蠢く屍?", Enemy.pic = Single (PictureID 1429), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 2, Enemy.hpFormula = read "2d4+2", Enemy.ac = 10, Enemy.exp = 290, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") [(read "10", Paralysis, [])]], Enemy.dropGold = read "2d8", Enemy.dropItem = [(6, read "301")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 6, Enemy.emptyDefine {
          Enemy.name = EnJp "Huge Rat" "大ネズミ", Enemy.nameUndetermined = EnJp "ANIMAL?" "獣?", Enemy.pic = Single (PictureID 1069), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d6", Enemy.ac = 10, Enemy.exp = 140, Enemy.numOfOccurrences = read "2d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d4") (read "1d3") [(read "5", Poison 1, [])]], Enemy.dropGold = read "1d6", Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 7, Enemy.emptyDefine {
          Enemy.name = EnJp "Creeping Coin" "クリーピングコイン", Enemy.nameUndetermined = EnJp "GLITTERING OBJECT?" "光る塊?", Enemy.pic = Single (PictureID 1071), Enemy.picUndetermined = Single (PictureID 2016)
        , Enemy.lv = 2, Enemy.hpFormula = read "1", Enemy.ac = 10, Enemy.exp = 340, Enemy.numOfOccurrences = read "1d6"
        , Enemy.actions = [Enemy.Breath (read "1") []], Enemy.dropGold = read "12d10", Enemy.dropItem = [(5, read "304")], Enemy.attrLabels = [EnemyLabel "slime"]
    })
    , (EnemyID 8, Enemy.emptyDefine {
          Enemy.name = EnJp "Rogue" "ローグ", Enemy.nameUndetermined = EnJp "MAN IN CLOTHES?" "怪しい人影?", Enemy.pic = Single (PictureID 1311), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 2, Enemy.hpFormula = read "2d6", Enemy.ac = 10, Enemy.exp = 360, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []], Enemy.withBackProb = 35, Enemy.backEnemyID = read "9", Enemy.dropGold = read "6d10", Enemy.dropItem = [(6, read "302")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 9, Enemy.emptyDefine {
          Enemy.name = EnJp "Bushwacker" "ブッシュワッカー", Enemy.nameUndetermined = EnJp "MAN IN CLOTHES?" "潜む人影?", Enemy.pic = Single (PictureID 1373), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 2, Enemy.hpFormula = read "1d8+2", Enemy.ac = 8, Enemy.exp = 320, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") []], Enemy.dropGold = read "4d10", Enemy.dropItem = [(6, read "302")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 10, Enemy.emptyDefine {
          Enemy.name = EnJp "Highwayman" "追い剥ぎ", Enemy.nameUndetermined = EnJp "MAN IN CLOTHES?" "武装した男?", Enemy.pic = Single (PictureID 1311), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 3, Enemy.hpFormula = read "2d8", Enemy.ac = 7, Enemy.exp = 480, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "1d10") (read "1d3") []], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+7", Enemy.dropGold = read "10d10", Enemy.dropItem = [(5, read "303")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 11, Enemy.emptyDefine {
          Enemy.name = EnJp "Orc Leader" "オークリーダー", Enemy.nameUndetermined = EnJp "HUMANOID?" "大柄な人影?", Enemy.pic = Single (PictureID 1280), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 3, Enemy.hpFormula = read "2d8+4", Enemy.ac = 8, Enemy.exp = 540, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d4") (read "1d3") []], Enemy.withBackProb = 50, Enemy.backEnemyID = read "2", Enemy.dropGold = read "8d10", Enemy.dropItem = [(7, read "302")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 12, Enemy.emptyDefine {
          Enemy.name = EnJp "Kobold Prince" "コボルトプリンス", Enemy.nameUndetermined = EnJp "HUMANOID?" "人型の影?", Enemy.pic = Single (PictureID 1205), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 2, Enemy.hpFormula = read "2d4+4", Enemy.ac = 9, Enemy.exp = 130, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") []], Enemy.dropGold = read "8d10", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 13, Enemy.emptyDefine {
          Enemy.name = EnJp "Bat" "コウモリ", Enemy.nameUndetermined = EnJp "ANIMAL?" "獣?", Enemy.pic = Single (PictureID 1302), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d4", Enemy.ac = 10, Enemy.exp = 20, Enemy.numOfOccurrences = read "2d6"
        , Enemy.actions = [Enemy.Fight 1 (read "1d2") (read "1d3") []], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 14, Enemy.emptyDefine {
          Enemy.name = EnJp "Spider" "クモ", Enemy.nameUndetermined = EnJp "ANIMAL?" "蟲?", Enemy.pic = Single (PictureID 1362), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d6", Enemy.ac = 10, Enemy.exp = 50, Enemy.numOfOccurrences = read "1d6"
        , Enemy.actions = [Enemy.Fight 1 (read "1d4") (read "1d3") [(read "10", Poison 1, [])]], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 15, Enemy.emptyDefine {
          Enemy.name = EnJp "Goblin" "ゴブリン", Enemy.nameUndetermined = EnJp "HUMANOID?" "小さな人影?", Enemy.pic = Single (PictureID 1206), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d6", Enemy.ac = 10, Enemy.exp = 45, Enemy.numOfOccurrences = read "2d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []], Enemy.dropGold = read "2d5", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 16, Enemy.emptyDefine {
          Enemy.name = EnJp "Gas Cloud" "ガスクラウド", Enemy.nameUndetermined = EnJp "CLOUD?" "怪しい霧?", Enemy.pic = Single (PictureID 1145), Enemy.picUndetermined = Single (PictureID 2022)
        , Enemy.lv = 2, Enemy.hpFormula = read "1d8", Enemy.ac = 10, Enemy.exp = 100, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Breath (read "lv*2") [EffectLabel "poison"]], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 17, Enemy.emptyDefine {
          Enemy.name = EnJp "Undead Kobold" "アンデッドコボルト", Enemy.nameUndetermined = EnJp "UNDEAD?" "不気味な骸?", Enemy.pic = Single (PictureID 1332), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 2, Enemy.hpFormula = read "2d4", Enemy.ac = 10, Enemy.exp = 80, Enemy.numOfOccurrences = read "2d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 18, Enemy.emptyDefine {
          Enemy.name = EnJp "Small Slime" "スモールスライム", Enemy.nameUndetermined = EnJp "SLIME?" "うごめく物体?", Enemy.pic = Single (PictureID 1170), Enemy.picUndetermined = Single (PictureID 2131)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d2", Enemy.ac = 12, Enemy.exp = 5, Enemy.numOfOccurrences = read "3d6"
        , Enemy.actions = [Enemy.Fight 1 (read "1") (read "1d3") []], Enemy.dropGold = read "1", Enemy.attrLabels = [EnemyLabel "slime"]
    })
    , (EnemyID 19, Enemy.emptyDefine {
          Enemy.name = EnJp "Toad" "大ガエル", Enemy.nameUndetermined = EnJp "ANIMAL?" "獣?", Enemy.pic = Single (PictureID 1102), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 1, Enemy.hpFormula = read "1d6", Enemy.ac = 10, Enemy.exp = 30, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d4") (read "1d3") []], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 20, Enemy.emptyDefine {
          Enemy.name = EnJp "Crawler" "クローラー", Enemy.nameUndetermined = EnJp "ANIMAL?" "這う蟲?", Enemy.pic = Single (PictureID 1069), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 2, Enemy.hpFormula = read "2d6", Enemy.ac = 9, Enemy.exp = 90, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") [(read "15", Paralysis, [])]], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "animal"]
    })

    -- Enemy.lv 4-7 (B2F: Clockwork Archive)
    , (EnemyID 21, Enemy.emptyDefine {
          Enemy.name = EnJp "Man at Arms" "書庫の衛兵", Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "鎧の男?", Enemy.pic = Single (PictureID 1243), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d8+4", Enemy.ac = 5, Enemy.exp = 720, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d10") (read "1d3") []], Enemy.withBackProb = 45, Enemy.backEnemyID = read "1d2+21", Enemy.dropGold = read "12d10", Enemy.dropItem = [(6, read "311")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 22, Enemy.emptyDefine {
          Enemy.name = EnJp "Archive Priest" "古書院の僧侶", Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "法衣の人?", Enemy.pic = Single (PictureID 1138), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d6+4", Enemy.ac = 7, Enemy.exp = 780, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") [], Enemy.Spelling (read "113")], Enemy.withBackProb = 25, Enemy.backEnemyID = read "23", Enemy.dropGold = read "8d10", Enemy.dropItem = [(6, read "312")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 23, Enemy.emptyDefine {
          Enemy.name = EnJp "Archive Mage" "古書院の魔術師", Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "ローブの人?", Enemy.pic = Single (PictureID 1240), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d4+4", Enemy.ac = 8, Enemy.exp = 870, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "1d4") (read "1d3") [], Enemy.Spelling (read "11")], Enemy.dropGold = read "8d10", Enemy.dropItem = [(6, read "313")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 24, Enemy.emptyDefine {
          Enemy.name = EnJp "Shadow Assassin" "影の暗殺者", Enemy.nameUndetermined = EnJp "MAN IN BLACK?" "黒装束?", Enemy.pic = Single (PictureID 1274), Enemy.picUndetermined = Single (PictureID 2106)
        , Enemy.lv = 5, Enemy.hpFormula = read "4d8", Enemy.ac = 4, Enemy.exp = 1250, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "1d8") (read "1d3") [(read "5", Dead, [])]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "23", Enemy.dropGold = read "20d10", Enemy.dropItem = [(5, read "311")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 25, Enemy.emptyDefine {
          Enemy.name = EnJp "Clockwork Samurai" "からくり侍", Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "武者?", Enemy.pic = Single (PictureID 1021), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 5, Enemy.hpFormula = read "4d10", Enemy.ac = 3, Enemy.exp = 1300, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "1d10") (read "1d3") []], Enemy.withBackProb = 40, Enemy.backEnemyID = read "24", Enemy.dropGold = read "18d10", Enemy.dropItem = [(7, read "311")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 26, Enemy.emptyDefine {
          Enemy.name = EnJp "Creeper" "クリーパー", Enemy.nameUndetermined = EnJp "HUMANOID?" "這う影?", Enemy.pic = Single (PictureID 1069), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d8", Enemy.ac = 6, Enemy.exp = 690, Enemy.numOfOccurrences = read "1d5"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") [(read "15", Paralysis, [])]], Enemy.dropGold = read "3d10", Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 27, Enemy.emptyDefine {
          Enemy.name = EnJp "Carrion Crawler" "キャリオンクローラー", Enemy.nameUndetermined = EnJp "ANIMAL?" "巨大な蟲?", Enemy.pic = Single (PictureID 1069), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d10", Enemy.ac = 5, Enemy.exp = 810, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 4 (read "1d2") (read "1d3") [(read "20", Paralysis, [])]], Enemy.dropGold = read "4d10", Enemy.dropItem = [(5, read "314")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 28, Enemy.emptyDefine {
          Enemy.name = EnJp "Giant Spider" "大蜘蛛", Enemy.nameUndetermined = EnJp "ANIMAL?" "巨大な蟲?", Enemy.pic = Single (PictureID 1362), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d8", Enemy.ac = 6, Enemy.exp = 780, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "2d5") (read "1d3") [(read "25", Poison 2, [])]], Enemy.dropGold = read "3d10", Enemy.dropItem = [(7, read "314")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 29, Enemy.emptyDefine {
          Enemy.name = EnJp "Ghoul" "グール", Enemy.nameUndetermined = EnJp "UNDEAD?" "不死の怪物?", Enemy.pic = Single (PictureID 1149), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 4, Enemy.hpFormula = read "3d6+4", Enemy.ac = 6, Enemy.exp = 750, Enemy.numOfOccurrences = read "1d5"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") [(read "25", Paralysis, [])]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "30", Enemy.dropGold = read "4d10", Enemy.dropItem = [(6, read "314")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 30, Enemy.emptyDefine {
          Enemy.name = EnJp "Shadow" "シャドウ", Enemy.nameUndetermined = EnJp "UNDEAD?" "黒い影?", Enemy.pic = Single (PictureID 1344), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 5, Enemy.hpFormula = read "3d6", Enemy.ac = 4, Enemy.exp = 1020, Enemy.numOfOccurrences = read "1d5"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") [(read "8", Drain 1, [])]], Enemy.dropGold = read "5d10", Enemy.dropItem = [(5, read "312")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 31, Enemy.emptyDefine {
          Enemy.name = EnJp "Mummy" "マミー", Enemy.nameUndetermined = EnJp "UNDEAD?" "包帯の屍?", Enemy.pic = Single (PictureID 1264), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 5, Enemy.hpFormula = read "4d8", Enemy.ac = 5, Enemy.exp = 1170, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "2d6") (read "1d3") [(read "20", Fear 3, [])]], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+28", Enemy.dropGold = read "8d10", Enemy.dropItem = [(7, read "312")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 32, Enemy.emptyDefine {
          Enemy.name = EnJp "Gargoyle" "ガーゴイル", Enemy.nameUndetermined = EnJp "STATUE?" "動く石像?", Enemy.pic = Single (PictureID 1144), Enemy.picUndetermined = Single (PictureID 2073)
        , Enemy.lv = 5, Enemy.hpFormula = read "4d8+6", Enemy.ac = 4, Enemy.exp = 1380, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 2 (read "2d4") (read "1d3") []], Enemy.withBackProb = 35, Enemy.backEnemyID = read "1d2+21", Enemy.dropGold = read "10d10", Enemy.dropItem = [(7, read "313")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    -- B3F: Silent Bazaar & Canals (Lv 7-11, rare drops 321-324)
    , (EnemyID 33, Enemy.emptyDefine {
          Enemy.name = EnJp "Harpy" "ハーピー", Enemy.nameUndetermined = EnJp "WINGED BEAST?" "翼のある獣?", Enemy.pic = Single (PictureID 1355), Enemy.picUndetermined = Single (PictureID 2011)
        , Enemy.lv = 6, Enemy.hpFormula = read "6d6", Enemy.ac = 5, Enemy.exp = 3150, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 2 (read "1d8+1") (read "1d3") []], Enemy.withBackProb = 35, Enemy.backEnemyID = read "36", Enemy.dropGold = read "12d10", Enemy.dropItem = [(6, read "323")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 34, Enemy.emptyDefine {
          Enemy.name = EnJp "Werewolf" "ワーウルフ", Enemy.nameUndetermined = EnJp "BEAST?" "毛深い獣?", Enemy.pic = Single (PictureID 1416), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 7, Enemy.hpFormula = read "7d8", Enemy.ac = 4, Enemy.exp = 4050, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 2 (read "2d6") (read "1d3") [(read "12", Poison 1, [])]], Enemy.withBackProb = 40, Enemy.backEnemyID = read "35", Enemy.dropGold = read "10d10", Enemy.dropItem = [(6, read "321")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 35, Enemy.emptyDefine {
          Enemy.name = EnJp "Were Rat" "ワーラット", Enemy.nameUndetermined = EnJp "MAN IN RAGS?" "ぼろ布の人影?", Enemy.pic = Single (PictureID 1311), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 6, Enemy.hpFormula = read "6d6", Enemy.ac = 5, Enemy.exp = 2950, Enemy.numOfOccurrences = read "2d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d5") (read "1d3") [(read "12", Poison 1, [])]], Enemy.withBackProb = 25, Enemy.backEnemyID = read "40", Enemy.dropGold = read "14d10", Enemy.dropItem = [(6, read "322")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 36, Enemy.emptyDefine {
          Enemy.name = EnJp "Canal Bat" "水路コウモリ", Enemy.nameUndetermined = EnJp "ANIMAL?" "羽音?", Enemy.pic = Single (PictureID 1302), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 5, Enemy.hpFormula = read "5d6", Enemy.ac = 6, Enemy.exp = 2600, Enemy.numOfOccurrences = read "2d4"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") []], Enemy.dropGold = read "6d10", Enemy.dropItem = [(5, read "323")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 37, Enemy.emptyDefine {
          Enemy.name = EnJp "Cockatrice" "コカトリス", Enemy.nameUndetermined = EnJp "BIRD?" "怪鳥?", Enemy.pic = Single (PictureID 1066), Enemy.picUndetermined = Single (PictureID 2132)
        , Enemy.lv = 7, Enemy.hpFormula = read "6d8", Enemy.ac = 4, Enemy.exp = 4650, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "1d8") (read "1d3") [(read "15", Stoned, [])]], Enemy.dropGold = read "12d10", Enemy.dropItem = [(6, read "324")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 38, Enemy.emptyDefine {
          Enemy.name = EnJp "Medusa Lizard" "メデューサリザード", Enemy.nameUndetermined = EnJp "LIZARD?" "大トカゲ?", Enemy.pic = Single (PictureID 1030), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 7, Enemy.hpFormula = read "7d8", Enemy.ac = 4, Enemy.exp = 4950, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d6") (read "1d3") [(read "15", Stoned, [])]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "37", Enemy.dropGold = read "15d10", Enemy.dropItem = [(7, read "321")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 39, Enemy.emptyDefine {
          Enemy.name = EnJp "Minor Demon" "マイナーデーモン", Enemy.nameUndetermined = EnJp "DEMON?" "悪魔の影?", Enemy.pic = Single (PictureID 1214), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 8, Enemy.hpFormula = read "7d10", Enemy.ac = 3, Enemy.exp = 5550, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d6") (read "1d3") [], Enemy.Spelling (read "31")], Enemy.withBackProb = 45, Enemy.backEnemyID = read "1d2+40", Enemy.dropGold = read "20d10", Enemy.dropItem = [(7, read "324")], Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 40, Enemy.emptyDefine {
          Enemy.name = EnJp "Canal Viper" "水路の毒蛇", Enemy.nameUndetermined = EnJp "SERPENT?" "蛇?", Enemy.pic = Single (PictureID 1067), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 6, Enemy.hpFormula = read "5d6", Enemy.ac = 6, Enemy.exp = 3050, Enemy.numOfOccurrences = read "1d5"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6+1") (read "1d3") [(read "35", Poison 2, [])]], Enemy.dropGold = read "8d10", Enemy.dropItem = [(5, read "322")], Enemy.attrLabels = [EnemyLabel "animal"]
    })

    -- B3F/B4F Humanoid & Undead
    , (EnemyID 41, Enemy.emptyDefine {
          Enemy.name = EnJp "High Mage" "ハイメイジ", Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "法衣の魔術師?", Enemy.pic = Single (PictureID 1184), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 8, Enemy.hpFormula = read "7d6", Enemy.ac = 5, Enemy.exp = 5850, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Spelling (read "31"), Enemy.Spelling (read "42")], Enemy.dropGold = read "25d10", Enemy.dropItem = [(7, read "322")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 42, Enemy.emptyDefine {
          Enemy.name = EnJp "High Priest" "ハイプリースト", Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "法衣の僧侶?", Enemy.pic = Single (PictureID 1180), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 8, Enemy.hpFormula = read "7d8", Enemy.ac = 4, Enemy.exp = 5700, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Spelling (read "142"), Enemy.Spelling (read "124")], Enemy.withBackProb = 25, Enemy.backEnemyID = read "41", Enemy.dropGold = read "25d10", Enemy.dropItem = [(7, read "324")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 43, Enemy.emptyDefine {
          Enemy.name = EnJp "Shadow Ninja" "シャドウニンジャ", Enemy.nameUndetermined = EnJp "MAN IN BLACK?" "黒装束?", Enemy.pic = Single (PictureID 1249), Enemy.picUndetermined = Single (PictureID 2106)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d8", Enemy.ac = 0, Enemy.exp = 7800, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d6") (read "1d3") [(read "12", Dead, [])]], Enemy.dropGold = read "40d10", Enemy.dropItem = [(6, read "334")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 44, Enemy.emptyDefine {
          Enemy.name = EnJp "Belfry Samurai" "鐘楼の侍", Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "武装した男?", Enemy.pic = Single (PictureID 1267), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d10", Enemy.ac = -1, Enemy.exp = 7500, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d8") (read "1d3") [], Enemy.Spelling (read "31")], Enemy.withBackProb = 45, Enemy.backEnemyID = read "43", Enemy.dropGold = read "40d10", Enemy.dropItem = [(7, read "333")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    -- B4F: Inverted Belfry (Lv 11-14, rare drops 331-334)
    , (EnemyID 45, Enemy.emptyDefine {
          Enemy.name = EnJp "Wight" "ワイト", Enemy.nameUndetermined = EnJp "UNDEAD?" "蒼白い屍?", Enemy.pic = Single (PictureID 1412), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 9, Enemy.hpFormula = read "8d8", Enemy.ac = 3, Enemy.exp = 5800, Enemy.numOfOccurrences = read "1d4"
        , Enemy.actions = [Enemy.Fight 1 (read "2d6") (read "1d3") [(read "10", Drain 1, [])]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "55", Enemy.dropGold = read "18d10", Enemy.dropItem = [(6, read "331")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 46, Enemy.emptyDefine {
          Enemy.name = EnJp "Wraith" "レイス", Enemy.nameUndetermined = EnJp "UNDEAD?" "漂う亡霊?", Enemy.pic = Single (PictureID 1419), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d8", Enemy.ac = 2, Enemy.exp = 7200, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d8") (read "1d3") [(read "12", Drain 1, [])]], Enemy.withBackProb = 45, Enemy.backEnemyID = read "45", Enemy.dropGold = read "22d10", Enemy.dropItem = [(7, read "332")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 47, Enemy.emptyDefine {
          Enemy.name = EnJp "Ogre" "オーガ", Enemy.nameUndetermined = EnJp "GIANT?" "巨人?", Enemy.pic = Single (PictureID 1278), Enemy.picUndetermined = Single (PictureID 2069)
        , Enemy.lv = 8, Enemy.hpFormula = read "8d10", Enemy.ac = 4, Enemy.exp = 6300, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 2 (read "2d8") (read "1d3") []], Enemy.withBackProb = 45, Enemy.backEnemyID = read "1d2+40", Enemy.dropGold = read "20d10", Enemy.dropItem = [(6, read "321")], Enemy.attrLabels = [EnemyLabel "giant"]
    })
    , (EnemyID 48, Enemy.emptyDefine {
          Enemy.name = EnJp "Ogre Lord" "オーガロード", Enemy.nameUndetermined = EnJp "GIANT?" "鎧の巨人?", Enemy.pic = Single (PictureID 1112), Enemy.picUndetermined = Single (PictureID 2069)
        , Enemy.lv = 11, Enemy.hpFormula = read "10d12", Enemy.ac = 1, Enemy.exp = 8500, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d10") (read "1d3") []], Enemy.withBackProb = 45, Enemy.backEnemyID = read "49", Enemy.dropGold = read "35d10", Enemy.dropItem = [(7, read "333")], Enemy.attrLabels = [EnemyLabel "giant"]
    })
    , (EnemyID 49, Enemy.emptyDefine {
          Enemy.name = EnJp "Troll" "トロール", Enemy.nameUndetermined = EnJp "GIANT?" "醜い巨人?", Enemy.pic = Single (PictureID 1384), Enemy.picUndetermined = Single (PictureID 2069)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d10", Enemy.ac = 3, Enemy.exp = 7000, Enemy.healPerTurn = 5, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 2 (read "2d8") (read "1d3") []], Enemy.withBackProb = 30, Enemy.backEnemyID = read "56", Enemy.dropGold = read "20d10", Enemy.dropItem = [(6, read "331")], Enemy.attrLabels = [EnemyLabel "giant"]
    })
    , (EnemyID 50, Enemy.emptyDefine {
          Enemy.name = EnJp "Wyvern" "ワイバーン", Enemy.nameUndetermined = EnJp "DRAGON?" "翼竜?", Enemy.pic = Single (PictureID 1420), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d10", Enemy.ac = 2, Enemy.exp = 7800, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d8") (read "1d3") [(read "20", Poison 2, [])], Enemy.Breath (read "lv*2") [EffectLabel "poison"]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "56", Enemy.dropGold = read "25d10", Enemy.dropItem = [(7, read "334")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 51, Enemy.emptyDefine {
          Enemy.name = EnJp "Basilisk" "バジリスク", Enemy.nameUndetermined = EnJp "REPTILE?" "怪獣?", Enemy.pic = Single (PictureID 1030), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d8", Enemy.ac = 3, Enemy.exp = 7200, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d8") (read "1d3") [(read "20", Stoned, [])]], Enemy.dropGold = read "20d10", Enemy.dropItem = [(6, read "333")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 52, Enemy.emptyDefine {
          Enemy.name = EnJp "Manticore" "マンティコア", Enemy.nameUndetermined = EnJp "BEAST?" "有翼の獣?", Enemy.pic = Single (PictureID 1246), Enemy.picUndetermined = Single (PictureID 2011)
        , Enemy.lv = 10, Enemy.hpFormula = read "9d8+8", Enemy.ac = 2, Enemy.exp = 8000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d6") (read "1d3") [(read "15", Poison 2, [])]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "56", Enemy.dropGold = read "25d10", Enemy.dropItem = [(6, read "331")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 53, Enemy.emptyDefine {
          Enemy.name = EnJp "Chimera" "キメラ", Enemy.nameUndetermined = EnJp "BEAST?" "合成獣?", Enemy.pic = Single (PictureID 1058), Enemy.picUndetermined = Single (PictureID 2011)
        , Enemy.lv = 11, Enemy.hpFormula = read "10d8+10", Enemy.ac = 1, Enemy.exp = 9000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d8") (read "1d3") [], Enemy.Breath (read "lv*3") [EffectLabel "fire"]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "52", Enemy.dropGold = read "30d10", Enemy.dropItem = [(7, read "334")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 54, Enemy.emptyDefine {
          Enemy.name = EnJp "Medusa" "メデューサ", Enemy.nameUndetermined = EnJp "WOMAN?" "蛇髪の女?", Enemy.pic = Single (PictureID 1109), Enemy.picUndetermined = Single (PictureID 2044)
        , Enemy.lv = 11, Enemy.hpFormula = read "9d8", Enemy.ac = 3, Enemy.exp = 8200, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 1 (read "2d6") (read "1d3") [(read "30", Stoned, [])], Enemy.Spelling (read "41")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+49", Enemy.dropGold = read "30d10", Enemy.dropItem = [(7, read "332")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 55, Enemy.emptyDefine {
          Enemy.name = EnJp "Vampire Bat" "吸血コウモリ", Enemy.nameUndetermined = EnJp "BAT?" "黒い羽影?", Enemy.pic = Single (PictureID 1302), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 9, Enemy.hpFormula = read "8d6", Enemy.ac = 4, Enemy.exp = 5200, Enemy.numOfOccurrences = read "2d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d5") (read "1d3") [(read "8", Drain 1, [])]], Enemy.dropGold = read "15d10", Enemy.dropItem = [(6, read "332")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 56, Enemy.emptyDefine {
          Enemy.name = EnJp "Hell Hound" "ヘルハウンド", Enemy.nameUndetermined = EnJp "HOUND?" "黒い猟犬?", Enemy.pic = Single (PictureID 1176), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 9, Enemy.hpFormula = read "8d8", Enemy.ac = 3, Enemy.exp = 6200, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d8") (read "1d3") [], Enemy.Breath (read "lv*2") [EffectLabel "fire"]], Enemy.dropGold = read "18d10", Enemy.dropItem = [(6, read "331")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    -- B5F (Lv 14-18: Forgotten Battlefield)
    , (EnemyID 57, Enemy.emptyDefine {
          Enemy.name = EnJp "Fire Giant" "ファイアジャイアント", Enemy.nameUndetermined = EnJp "GIANT?" "炎の巨人?", Enemy.pic = Single (PictureID 1241), Enemy.picUndetermined = Single (PictureID 2069)
        , Enemy.lv = 13, Enemy.hpFormula = read "11d10+20", Enemy.ac = 0, Enemy.exp = 9500, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d10+4") (read "1d3") []], Enemy.vsEffectLabels = [(EffectLabel "fire", read "0"), (EffectLabel "ice", read "value*2")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "56", Enemy.dropGold = read "45d10", Enemy.dropItem = [(6, read "342")], Enemy.attrLabels = [EnemyLabel "giant"]
    })
    , (EnemyID 58, Enemy.emptyDefine {
          Enemy.name = EnJp "Frost Giant" "フロストジャイアント", Enemy.nameUndetermined = EnJp "GIANT?" "氷の巨人?", Enemy.pic = Single (PictureID 1139), Enemy.picUndetermined = Single (PictureID 2069)
        , Enemy.lv = 13, Enemy.hpFormula = read "11d10+20", Enemy.ac = 0, Enemy.exp = 9500, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d10+4") (read "1d3") []], Enemy.vsEffectLabels = [(EffectLabel "ice", read "0"), (EffectLabel "fire", read "value*2")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "77", Enemy.dropGold = read "45d10", Enemy.dropItem = [(6, read "343")], Enemy.attrLabels = [EnemyLabel "giant"]
    })
    , (EnemyID 59, Enemy.emptyDefine {
          Enemy.name = EnJp "Stone Giant" "ストーンジャイアント", Enemy.nameUndetermined = EnJp "GIANT?" "岩の巨人?", Enemy.pic = Single (PictureID 1185), Enemy.picUndetermined = Single (PictureID 2069)
        , Enemy.lv = 14, Enemy.hpFormula = read "12d10+25", Enemy.ac = -1, Enemy.exp = 11000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "3d8+4") (read "1d3") []], Enemy.withBackProb = 35, Enemy.backEnemyID = read "60", Enemy.dropGold = read "50d10", Enemy.dropItem = [(6, read "343")], Enemy.attrLabels = [EnemyLabel "giant"]
    })
    , (EnemyID 60, Enemy.emptyDefine {
          Enemy.name = EnJp "Earth Elemental" "アースエレメンタル", Enemy.nameUndetermined = EnJp "ELEMENTAL?" "土の精霊?", Enemy.pic = Single (PictureID 1262), Enemy.picUndetermined = Single (PictureID 2047)
        , Enemy.lv = 13, Enemy.hpFormula = read "11d10+20", Enemy.ac = 0, Enemy.exp = 9000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d10") (read "1d3") []], Enemy.resistError = [(Dead, read "100")], Enemy.dropGold = read "30d10", Enemy.dropItem = [(5, read "342")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 61, Enemy.emptyDefine {
          Enemy.name = EnJp "Lich" "リッチ", Enemy.nameUndetermined = EnJp "UNDEAD?" "魔導の死霊?", Enemy.pic = Single (PictureID 1216), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 15, Enemy.hpFormula = read "12d8+20", Enemy.ac = -1, Enemy.exp = 16000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Spelling (read "53"), Enemy.Spelling (read "43"), Enemy.Fight 1 (read "2d8") (read "1d3") [(read "25", Paralysis, [])]], Enemy.resistError = [(Dead, read "100")], Enemy.withBackProb = 45, Enemy.backEnemyID = read "62", Enemy.dropGold = read "90d10", Enemy.dropItem = [(6, read "343")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 62, Enemy.emptyDefine {
          Enemy.name = EnJp "Vampire" "ヴァンパイア", Enemy.nameUndetermined = EnJp "MAN IN CAPE?" "黒衣の貴族?", Enemy.pic = Single (PictureID 1397), Enemy.picUndetermined = Single (PictureID 2122)
        , Enemy.lv = 14, Enemy.hpFormula = read "12d8+15", Enemy.ac = -1, Enemy.exp = 14000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d8+2") (read "1d3") [(read "18", Drain 1, [])]], Enemy.healPerTurn = 6, Enemy.withBackProb = 45, Enemy.backEnemyID = read "1d2+44", Enemy.dropGold = read "60d10", Enemy.dropItem = [(6, read "341")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 63, Enemy.emptyDefine {
          Enemy.name = EnJp "Dragon Zombie" "ドラゴンゾンビ", Enemy.nameUndetermined = EnJp "UNDEAD?" "腐竜?", Enemy.pic = Single (PictureID 1019), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 15, Enemy.hpFormula = read "13d10+20", Enemy.ac = -2, Enemy.exp = 17500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "3d8") (read "1d3") [], Enemy.Breath (read "lv*3") [EffectLabel "poison"]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "46", Enemy.dropGold = read "50d10", Enemy.dropItem = [(7, read "342")], Enemy.attrLabels = [EnemyLabel "undead", EnemyLabel "dragon"]
    })
    , (EnemyID 64, Enemy.emptyDefine {
          Enemy.name = EnJp "Will o' Wisp" "ウィルオウィスプ", Enemy.nameUndetermined = EnJp "GLOWING LIGHT?" "怪しい光?", Enemy.pic = Single (PictureID 1413), Enemy.picUndetermined = Single (PictureID 2015)
        , Enemy.lv = 14, Enemy.hpFormula = read "10d6", Enemy.ac = -8, Enemy.exp = 19500, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 1 (read "2d6") (read "1d3") []], Enemy.resistError = [(Dead, read "100")], Enemy.vsEffectLabels = [(EffectLabel "mage", read "0"), (EffectLabel "priest", read "0")], Enemy.dropGold = read "20d10", Enemy.dropItem = [(5, read "344")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 65, Enemy.emptyDefine {
          Enemy.name = EnJp "Lesser Demon" "レッサーデーモン", Enemy.nameUndetermined = EnJp "DEMON?" "下級悪魔?", Enemy.pic = Single (PictureID 1214), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 13, Enemy.hpFormula = read "11d8+10", Enemy.ac = 0, Enemy.exp = 10500, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Fight 2 (read "2d8") (read "1d3") [], Enemy.Spelling (read "31"), Enemy.CallBakup (read "40")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "77", Enemy.dropGold = read "35d10", Enemy.dropItem = [(5, read "341")], Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 66, Enemy.emptyDefine {
          Enemy.name = EnJp "Xorn" "ゾーン", Enemy.nameUndetermined = EnJp "BEAST?" "三腕の怪物?", Enemy.pic = Single (PictureID 1312), Enemy.picUndetermined = Single (PictureID 2011)
        , Enemy.lv = 14, Enemy.hpFormula = read "12d8+15", Enemy.ac = -2, Enemy.exp = 12500, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d6+2") (read "1d3") []], Enemy.vsEffectLabels = [(EffectLabel "fire", read "value/2"), (EffectLabel "ice", read "value/2")], Enemy.dropGold = read "80d10", Enemy.dropItem = [(6, read "343")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 67, Enemy.emptyDefine {
          Enemy.name = EnJp "Beholder" "ビホルダー", Enemy.nameUndetermined = EnJp "EYE BALL?" "浮遊する目玉?", Enemy.pic = Single (PictureID 1175), Enemy.picUndetermined = Single (PictureID 2143)
        , Enemy.lv = 15, Enemy.hpFormula = read "12d8+15", Enemy.ac = -1, Enemy.exp = 16500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 1 (read "2d6") (read "1d3") [(read "20", Stoned, [])], Enemy.Spelling (read "53"), Enemy.Spelling (read "161")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "77", Enemy.dropGold = read "65d10", Enemy.dropItem = [(6, read "344")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 68, Enemy.emptyDefine {
          Enemy.name = EnJp "Iron Golem" "アイアンゴーレム", Enemy.nameUndetermined = EnJp "STATUE?" "鉄の巨像?", Enemy.pic = Single (PictureID 1196), Enemy.picUndetermined = Single (PictureID 2073)
        , Enemy.lv = 16, Enemy.hpFormula = read "14d10+30", Enemy.ac = -4, Enemy.exp = 20000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "3d8+4") (read "1d3") []], Enemy.resistError = [(Dead, read "100"), (Paralysis, read "100"), (Stoned, read "100")], Enemy.dropGold = read "60d10", Enemy.dropItem = [(7, read "342")], Enemy.attrLabels = [EnemyLabel "beast"]
    })

    -- B6F (Lv 18-21: Boundless Field of Memory)
    , (EnemyID 69, Enemy.emptyDefine {
          Enemy.name = EnJp "Red Dragon" "レッドドラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "紅蓮の竜?", Enemy.pic = Single (PictureID 1124), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 18, Enemy.hpFormula = read "16d10+40", Enemy.ac = -4, Enemy.exp = 21000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "4d6+4") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "fire"]], Enemy.vsEffectLabels = [(EffectLabel "fire", read "0")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+73", Enemy.dropGold = read "180d10", Enemy.dropItem = [(5, read "353")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 70, Enemy.emptyDefine {
          Enemy.name = EnJp "Blue Dragon" "ブルードラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "蒼雷の竜?", Enemy.pic = Single (PictureID 1374), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 18, Enemy.hpFormula = read "16d10+40", Enemy.ac = -4, Enemy.exp = 21000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "4d6+4") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "lightning"]], Enemy.vsEffectLabels = [(EffectLabel "lightning", read "0")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+73", Enemy.dropGold = read "180d10", Enemy.dropItem = [(5, read "351")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 71, Enemy.emptyDefine {
          Enemy.name = EnJp "Green Dragon" "グリーンドラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "翠毒の竜?", Enemy.pic = Single (PictureID 1002), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 17, Enemy.hpFormula = read "15d10+35", Enemy.ac = -3, Enemy.exp = 18500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "3d8+4") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "poison"]], Enemy.vsEffectLabels = [(EffectLabel "poison", read "0")], Enemy.withBackProb = 35, Enemy.backEnemyID = read "75", Enemy.dropGold = read "160d10", Enemy.dropItem = [(5, read "352")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 72, Enemy.emptyDefine {
          Enemy.name = EnJp "White Dragon" "ホワイトドラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "白銀の竜?", Enemy.pic = Single (PictureID 1190), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 17, Enemy.hpFormula = read "15d10+30", Enemy.ac = -3, Enemy.exp = 17500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "3d8+2") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "ice"]], Enemy.vsEffectLabels = [(EffectLabel "ice", read "0")], Enemy.withBackProb = 35, Enemy.backEnemyID = read "74", Enemy.dropGold = read "160d10", Enemy.dropItem = [(5, read "352")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 73, Enemy.emptyDefine {
          Enemy.name = EnJp "Black Dragon" "ブラックドラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "漆黒の竜?", Enemy.pic = Single (PictureID 1037), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 19, Enemy.hpFormula = read "17d10+45", Enemy.ac = -5, Enemy.exp = 23500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "4d8+4") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "acid"]], Enemy.vsEffectLabels = [(EffectLabel "acid", read "0")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+73", Enemy.dropGold = read "200d10", Enemy.dropItem = [(5, read "354")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 74, Enemy.emptyDefine {
          Enemy.name = EnJp "Arch Mage" "アークメイジ", Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "大魔導師?", Enemy.pic = Single (PictureID 1166), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 19, Enemy.hpFormula = read "16d6+30", Enemy.ac = 2, Enemy.exp = 25000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Spelling (read "73"), Enemy.Spelling (read "53"), Enemy.Spelling (read "43")], Enemy.dropGold = read "260d10", Enemy.dropItem = [(6, read "351")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 75, Enemy.emptyDefine {
          Enemy.name = EnJp "High Cleric" "ハイクレリック", Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "高位の僧侶?", Enemy.pic = Single (PictureID 1180), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 18, Enemy.hpFormula = read "16d8+25", Enemy.ac = 0, Enemy.exp = 22000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Spelling (read "171"), Enemy.Spelling (read "161"), Enemy.Spelling (read "156")], Enemy.withBackProb = 25, Enemy.backEnemyID = read "74", Enemy.dropGold = read "240d10", Enemy.dropItem = [(6, read "352")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 76, Enemy.emptyDefine {
          Enemy.name = EnJp "Master Thief" "マスターシーフ", Enemy.nameUndetermined = EnJp "MAN IN CLOTHES?" "黒衣の盗賊?", Enemy.pic = Single (PictureID 1251), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 17, Enemy.hpFormula = read "15d8+20", Enemy.ac = -3, Enemy.exp = 18000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 4 (read "2d8+2") (read "1d3") []], Enemy.withBackProb = 40, Enemy.backEnemyID = read "94", Enemy.dropGold = read "400d10", Enemy.dropItem = [(5, read "353")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 77, Enemy.emptyDefine {
          Enemy.name = EnJp "Evil Eye" "イービルアイ", Enemy.nameUndetermined = EnJp "EYE BALL?" "呪いの目玉?", Enemy.pic = Single (PictureID 1129), Enemy.picUndetermined = Single (PictureID 2143)
        , Enemy.lv = 13, Enemy.hpFormula = read "11d8", Enemy.ac = 1, Enemy.exp = 11200, Enemy.numOfOccurrences = read "1d3"
        , Enemy.actions = [Enemy.Spelling (read "21"), Enemy.Spelling (read "42")], Enemy.dropGold = read "30d10", Enemy.dropItem = [(5, read "343")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 78, Enemy.emptyDefine {
          Enemy.name = EnJp "Hydra" "ヒドラ", Enemy.nameUndetermined = EnJp "ANIMAL?" "多頭の蛇?", Enemy.pic = Single (PictureID 1189), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 14, Enemy.hpFormula = read "12d10+15", Enemy.ac = 1, Enemy.exp = 14500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 5 (read "2d6") (read "1d3") []], Enemy.dropGold = read "40d10", Enemy.dropItem = [(6, read "341")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 79, Enemy.emptyDefine {
          Enemy.name = EnJp "Kraken" "クラーケン", Enemy.nameUndetermined = EnJp "ANIMAL?" "巨大な触手?", Enemy.pic = Single (PictureID 1335), Enemy.picUndetermined = Single (PictureID 2006)
        , Enemy.lv = 15, Enemy.hpFormula = read "13d10+20", Enemy.ac = 0, Enemy.exp = 17000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 6 (read "2d6") (read "1d3") [(read "18", Paralysis, [])]], Enemy.dropGold = read "45d10", Enemy.dropItem = [(6, read "342")], Enemy.attrLabels = [EnemyLabel "animal"]
    })
    , (EnemyID 80, Enemy.emptyDefine {
          Enemy.name = EnJp "Chimera Lord" "キメラロード", Enemy.nameUndetermined = EnJp "BEAST?" "強大な合成獣?", Enemy.pic = Single (PictureID 1058), Enemy.picUndetermined = Single (PictureID 2011)
        , Enemy.lv = 15, Enemy.hpFormula = read "13d10+20", Enemy.ac = -2, Enemy.exp = 19200, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 4 (read "2d8+2") (read "1d3") [], Enemy.Breath (read "lv*4") [EffectLabel "fire"]], Enemy.withBackProb = 40, Enemy.backEnemyID = read "53", Enemy.dropGold = read "90d10", Enemy.dropItem = [(7, read "344")], Enemy.attrLabels = [EnemyLabel "beast"]
    })

    -- B6F-B7F High-tier Enemies (Lv 18-24)
    , (EnemyID 81, Enemy.emptyDefine {
          Enemy.name = EnJp "Greater Demon" "グレーターデーモン", Enemy.nameUndetermined = EnJp "DEMON?" "上級悪魔?", Enemy.pic = Single (PictureID 1168), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 19, Enemy.hpFormula = read "17d10+40", Enemy.ac = -5, Enemy.exp = 28000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 2 (read "3d8+4") (read "1d3") [(read "20", Paralysis, [])], Enemy.Spelling (read "53"), Enemy.CallBakup (read "45")], Enemy.withBackProb = 45, Enemy.backEnemyID = read "65", Enemy.dropGold = read "300d10", Enemy.dropItem = [(5, read "353")], Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 82, Enemy.emptyDefine {
          Enemy.name = EnJp "Arch Demon" "アークデーモン", Enemy.nameUndetermined = EnJp "DEMON?" "大悪魔?", Enemy.pic = Single (PictureID 1015), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 22, Enemy.hpFormula = read "20d12+60", Enemy.ac = -7, Enemy.exp = 46000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 3 (read "4d8+6") (read "1d3") [(read "20", Dead, [])], Enemy.Spelling (read "73"), Enemy.Breath (read "hp/3") [EffectLabel "fire"]], Enemy.withBackProb = 45, Enemy.backEnemyID = read "81", Enemy.dropGold = read "500d10", Enemy.dropItem = [(4, read "361")], Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 83, Enemy.emptyDefine {
          Enemy.name = EnJp "Pit Fiend" "ピットフィーンド", Enemy.nameUndetermined = EnJp "DEMON?" "深淵の悪魔?", Enemy.pic = Single (PictureID 1025), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 20, Enemy.hpFormula = read "18d10+45", Enemy.ac = -6, Enemy.exp = 32000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "4d8+4") (read "1d3") [(read "25", Poison 4, [])], Enemy.Spelling (read "53")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "65", Enemy.dropGold = read "380d10", Enemy.dropItem = [(5, read "354")], Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 84, Enemy.emptyDefine {
          Enemy.name = EnJp "Balrog" "バルログ", Enemy.nameUndetermined = EnJp "DEMON?" "炎の魔神?", Enemy.pic = Single (PictureID 1025), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 22, Enemy.hpFormula = read "20d12+70", Enemy.ac = -8, Enemy.exp = 52000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 4 (read "3d10+4") (read "1d3") [(read "15", Drain 2, [])], Enemy.Breath (read "hp/3") [EffectLabel "fire"]], Enemy.withBackProb = 45, Enemy.backEnemyID = read "83", Enemy.dropGold = read "600d10", Enemy.dropItem = [(4, read "362")], Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 85, Enemy.emptyDefine {
          Enemy.name = EnJp "Vampire Lord" "ヴァンパイアロード", Enemy.nameUndetermined = EnJp "MAN IN CAPE?" "真紅の貴族?", Enemy.pic = Single (PictureID 1397), Enemy.picUndetermined = Single (PictureID 2122)
        , Enemy.lv = 20, Enemy.hpFormula = read "18d10+40", Enemy.ac = -6, Enemy.exp = 34000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "4d8+4") (read "1d3") [(read "25", Drain 2, [])], Enemy.Spelling (read "61")], Enemy.healPerTurn = 12, Enemy.withBackProb = 45, Enemy.backEnemyID = read "62", Enemy.dropGold = read "420d10", Enemy.dropItem = [(5, read "352")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 86, Enemy.emptyDefine {
          Enemy.name = EnJp "Ancient Dragon" "エンシェントドラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "古の巨竜?", Enemy.pic = Single (PictureID 1160), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 23, Enemy.hpFormula = read "22d14+80", Enemy.ac = -8, Enemy.exp = 64000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 3 (read "5d8+6") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "fire"]], Enemy.withBackProb = 40, Enemy.backEnemyID = read "1d2+73", Enemy.dropGold = read "900d10", Enemy.dropItem = [(4, read "362")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 87, Enemy.emptyDefine {
          Enemy.name = EnJp "Gold Dragon" "ゴールドドラゴン", Enemy.nameUndetermined = EnJp "DRAGON?" "黄金の竜?", Enemy.pic = Single (PictureID 1160), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 21, Enemy.hpFormula = read "20d12+60", Enemy.ac = -7, Enemy.exp = 48000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "5d8+4") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "lightning"]], Enemy.withBackProb = 40, Enemy.backEnemyID = read "75", Enemy.dropGold = read "1200d10", Enemy.dropItem = [(4, read "363")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 88, Enemy.emptyDefine {
          Enemy.name = EnJp "Tiamat" "ティアマト", Enemy.nameUndetermined = EnJp "DRAGON?" "五頭の竜神?", Enemy.pic = Single (PictureID 1385), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 24, Enemy.hpFormula = read "23d14+90", Enemy.ac = -9, Enemy.exp = 74000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 4 (read "4d10+6") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "fire", EffectLabel "ice", EffectLabel "lightning"]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "81", Enemy.dropGold = read "800d10", Enemy.dropItem = [(4, read "364")], Enemy.attrLabels = [EnemyLabel "dragon", EnemyLabel "demon"]
    })
    , (EnemyID 89, Enemy.emptyDefine {
          Enemy.name = EnJp "Bahamut" "バハムート", Enemy.nameUndetermined = EnJp "DRAGON?" "白銀の竜王?", Enemy.pic = Single (PictureID 1093), Enemy.picUndetermined = Single (PictureID 2038)
        , Enemy.lv = 24, Enemy.hpFormula = read "23d14+90", Enemy.ac = -9, Enemy.exp = 74000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 4 (read "4d10+6") (read "1d3") [], Enemy.Breath (read "hp/3") [EffectLabel "holy"]], Enemy.withBackProb = 35, Enemy.backEnemyID = read "93", Enemy.dropGold = read "800d10", Enemy.dropItem = [(4, read "361")], Enemy.attrLabels = [EnemyLabel "dragon"]
    })
    , (EnemyID 90, Enemy.emptyDefine {
          Enemy.name = EnJp "Flack" "フラック", Enemy.nameUndetermined = EnJp "???" "異形の怪?", Enemy.pic = Single (PictureID 1127), Enemy.picUndetermined = Single (PictureID 2159)
        , Enemy.lv = 18, Enemy.hpFormula = read "16d10+30", Enemy.ac = -3, Enemy.exp = 24000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 3 (read "2d10+2") (read "1d3") [(read "18", Dead, [])], Enemy.Breath (read "lv*4") [EffectLabel "poison"]], Enemy.dropGold = read "250d10", Enemy.dropItem = [(5, read "353")], Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 91, Enemy.emptyDefine {
          Enemy.name = EnJp "Maelific" "マイルフィック", Enemy.nameUndetermined = EnJp "UNDEAD?" "呪われし死霊?", Enemy.pic = Single (PictureID 1231), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 19, Enemy.hpFormula = read "17d10+35", Enemy.ac = -4, Enemy.exp = 27000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "3d10+2") (read "1d3") [(read "25", Drain 2, [])], Enemy.Spelling (read "53")], Enemy.withBackProb = 40, Enemy.backEnemyID = read "61", Enemy.dropGold = read "280d10", Enemy.dropItem = [(5, read "351")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 92, Enemy.emptyDefine {
          Enemy.name = EnJp "Hatamoto" "旗本", Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "東方の武者?", Enemy.pic = Single (PictureID 1267), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 15, Enemy.hpFormula = read "13d10+20", Enemy.ac = -3, Enemy.exp = 17800, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d10+2") (read "1d3") []], Enemy.withBackProb = 45, Enemy.backEnemyID = read "1d2+42", Enemy.dropGold = read "120d10", Enemy.dropItem = [(7, read "344")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 93, Enemy.emptyDefine {
          Enemy.name = EnJp "Shogun" "将軍", Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "大鎧の武者?", Enemy.pic = Single (PictureID 1146), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 19, Enemy.hpFormula = read "17d10+45", Enemy.ac = -5, Enemy.exp = 29000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 4 (read "3d8+4") (read "1d3") []], Enemy.withBackProb = 50, Enemy.backEnemyID = read "92", Enemy.dropGold = read "320d10", Enemy.dropItem = [(5, read "364")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 94, Enemy.emptyDefine {
          Enemy.name = EnJp "High Ninja" "ハイニンジャ", Enemy.nameUndetermined = EnJp "MAN IN BLACK?" "黒装束の影?", Enemy.pic = Single (PictureID 1249), Enemy.picUndetermined = Single (PictureID 2106)
        , Enemy.lv = 20, Enemy.hpFormula = read "17d8+35", Enemy.ac = -7, Enemy.exp = 33000, Enemy.numOfOccurrences = read "1d2"
        , Enemy.actions = [Enemy.Fight 4 (read "2d10+4") (read "1d3") [(read "25", Dead, [])]], Enemy.dropGold = read "350d10", Enemy.dropItem = [(6, read "354")], Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 95, Enemy.emptyDefine {
          Enemy.name = EnJp "Murphy's Ghost" "マーフィーズゴースト", Enemy.nameUndetermined = EnJp "UNDEAD?" "古戦場の亡霊?", Enemy.pic = Single (PictureID 1266), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 14, Enemy.hpFormula = read "12d8+120", Enemy.ac = -2, Enemy.exp = 13500, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []], Enemy.resistError = [(Dead, read "100")], Enemy.vsEffectLabels = [(EffectLabel "mage", read "0")], Enemy.dropGold = read "0", Enemy.dropItem = [(5, read "341")], Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 96, Enemy.emptyDefine {
          Enemy.name = EnJp "Werdna" "ワードナ", Enemy.nameUndetermined = EnJp "WIZARD?" "大魔術師?", Enemy.pic = Single (PictureID 1166), Enemy.picUndetermined = Single (PictureID 2105)
        , Enemy.lv = 20, Enemy.hpFormula = read "20d4+100", Enemy.ac = -5, Enemy.exp = 100000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Spelling (read "73"), Enemy.Spelling (read "61"), Enemy.CallBakup (read "100")], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 97, Enemy.emptyDefine {
          Enemy.name = EnJp "Trebor" "トレボー", Enemy.nameUndetermined = EnJp "GHOST?" "亡霊?", Enemy.pic = Single (PictureID 1371), Enemy.picUndetermined = Single (PictureID 2122)
        , Enemy.lv = 20, Enemy.hpFormula = read "20d10+100", Enemy.ac = -5, Enemy.exp = 100000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 3 (read "3d10") (read "1d3") [(read "20", Fear 5, [])]], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 98, Enemy.emptyDefine {
          Enemy.name = EnJp "Great Overlord" "グレートオーバーロード", Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "黒鎧の覇王?", Enemy.pic = Single (PictureID 1372), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 18, Enemy.hpFormula = read "18d12+100", Enemy.ac = -10, Enemy.exp = 120000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 5 (read "4d10") (read "1d3") []], Enemy.dropGold = read "5000d10", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 99, Enemy.emptyDefine {
          Enemy.name = EnJp "Demon Lord" "デーモンロード", Enemy.nameUndetermined = EnJp "DEMON?" "魔王?", Enemy.pic = Single (PictureID 1015), Enemy.picUndetermined = Single (PictureID 2031)
        , Enemy.lv = 25, Enemy.hpFormula = read "25d12+200", Enemy.ac = -15, Enemy.exp = 500000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 4 (read "5d12") (read "1d3") [(read "30", Dead, [])], Enemy.Spelling (read "73"), Enemy.Breath (read "hp/1") [EffectLabel "fire", EffectLabel "ice", EffectLabel "poison"]], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 100, Enemy.emptyDefine {
          Enemy.name = EnJp "The One" "唯一なる者", Enemy.nameUndetermined = EnJp "???" "正体不明?", Enemy.pic = Single (PictureID 1010), Enemy.picUndetermined = Single (PictureID 2159)
        , Enemy.lv = 30, Enemy.hpFormula = read "30d30+1000", Enemy.ac = -20, Enemy.exp = 1000000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 10 (read "10d10") (read "1d6") [(read "100", Dead, [])], Enemy.Spelling (read "73"), Enemy.Breath (read "hp/1") [EffectLabel "holy"]], Enemy.dropGold = read "0", Enemy.attrLabels = [EnemyLabel "beast"]
    })

    -- =========================================================================
    -- Scenario1 Unique Enemies / Bosses (201+) & Boss Retainers (211-221)
    -- =========================================================================
    -- B1F Boss Formation: Gareth (L1) + Mausoleum Skeleton x2 (L2) + Fallen Field Priest (L3)
    , (EnemyID 201, Enemy.emptyDefine {
          Enemy.name = EnJp "Rusted Guard Gareth" "錆びた門番ガレス"
        , Enemy.nameUndetermined = EnJp "RUSTED KNIGHT?" "錆びた騎士?"
        , Enemy.pic = Single (PictureID 1306), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 4, Enemy.hpFormula = read "4d8+14", Enemy.ac = 4, Enemy.exp = 1200, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "1d8+2") (read "1d3") []]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "211"
        , Enemy.dropGold = read "20d10", Enemy.dropItem = [(100, read "304")]
        , Enemy.enableRun = True, Enemy.attrLabels = [EnemyLabel "undead", EnemyLabel "humanoid"]
    })
    , (EnemyID 211, Enemy.emptyDefine {
          Enemy.name = EnJp "Mausoleum Guard" "霊廟の骸兵"
        , Enemy.nameUndetermined = EnJp "UNDEAD?" "武装した骸?"
        , Enemy.pic = Single (PictureID 1332), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 2, Enemy.hpFormula = read "2d6+4", Enemy.ac = 8, Enemy.exp = 240, Enemy.numOfOccurrences = read "2"
        , Enemy.actions = [Enemy.Fight 1 (read "1d6") (read "1d3") []]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "212"
        , Enemy.dropGold = read "3d6", Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 212, Enemy.emptyDefine {
          Enemy.name = EnJp "Fallen Field Priest" "朽ちた従軍司祭"
        , Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "朽ちた法衣?"
        , Enemy.pic = Single (PictureID 1138), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 3, Enemy.hpFormula = read "3d6+6", Enemy.ac = 7, Enemy.exp = 360, Enemy.numOfOccurrences = read "1"
        , Enemy.actions =
            [ Enemy.Spelling (read "111") -- kalki
            , Enemy.Spelling (read "112") -- dios
            , Enemy.Spelling (read "113") -- badios
            , Enemy.Fight 1 (read "1d4") (read "1d3") []
            ]
        , Enemy.dropGold = read "5d6", Enemy.attrLabels = [EnemyLabel "undead", EnemyLabel "humanoid"]
    })

    -- B4F Belfry Guardian Formation: Ashwing Gargoyle (L1) + Belfry Gargoyle x2 (L2)
    , (EnemyID 202, Enemy.emptyDefine {
          Enemy.name = EnJp "Ashwing Gargoyle" "灰翼のガーゴイル"
        , Enemy.nameUndetermined = EnJp "ASHEN STATUE?" "灰の石像?"
        , Enemy.pic = Single (PictureID 1144), Enemy.picUndetermined = Single (PictureID 2073)
        , Enemy.lv = 12, Enemy.hpFormula = read "11d8+36", Enemy.ac = 0, Enemy.exp = 10000, Enemy.numOfOccurrences = read "1"
        , Enemy.actions = [Enemy.Fight 2 (read "3d6") (read "1d3") [(read "20", Stoned, [])], Enemy.Breath (read "3d6") [EffectLabel "ice"]]
        , Enemy.vsEffectLabels = [(EffectLabel "fire", read "value*2")]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "216"
        , Enemy.dropGold = read "40d10", Enemy.dropItem = [(12, read "332")]
        , Enemy.attrLabels = [EnemyLabel "beast"]
    })
    , (EnemyID 216, Enemy.emptyDefine {
          Enemy.name = EnJp "Belfry Gargoyle" "鐘楼の石像鬼"
        , Enemy.nameUndetermined = EnJp "STATUE?" "羽根のある石像?"
        , Enemy.pic = Single (PictureID 1144), Enemy.picUndetermined = Single (PictureID 2073)
        , Enemy.lv = 9, Enemy.hpFormula = read "7d8+16", Enemy.ac = 2, Enemy.exp = 3800, Enemy.numOfOccurrences = read "2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d6") (read "1d3") [], Enemy.CallBakup (read "30")]
        , Enemy.vsEffectLabels = [(EffectLabel "fire", read "value*2")]
        , Enemy.dropGold = read "15d10", Enemy.attrLabels = [EnemyLabel "beast"]
    })

    -- B3F Rival Party Formation (4 groups!): Mordo's Guard x2 (L1) + Cutthroat x2 (L2) + Arcanist (L3) + Corrupt Priest (L4)
    , (EnemyID 203, Enemy.emptyDefine {
          Enemy.name = EnJp "Mordo's Guard" "モルドの用心棒"
        , Enemy.nameUndetermined = EnJp "ARMED THUG?" "武装した男?"
        , Enemy.pic = Single (PictureID 1311), Enemy.picUndetermined = Single (PictureID 2085)
        , Enemy.lv = 8, Enemy.hpFormula = read "7d8+16", Enemy.ac = 2, Enemy.exp = 4500, Enemy.numOfOccurrences = read "2"
        , Enemy.actions = [Enemy.Fight 2 (read "2d6+2") (read "1d3") []]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "213"
        , Enemy.dropGold = read "30d10", Enemy.dropItem = [(10, read "322")]
        , Enemy.enableRun = True, Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 213, Enemy.emptyDefine {
          Enemy.name = EnJp "Black-Market Cutthroat" "闇市の暗殺者"
        , Enemy.nameUndetermined = EnJp "MAN IN BLACK?" "黒装束の影?"
        , Enemy.pic = Single (PictureID 1274), Enemy.picUndetermined = Single (PictureID 2106)
        , Enemy.lv = 7, Enemy.hpFormula = read "6d6+12", Enemy.ac = 3, Enemy.exp = 3200, Enemy.numOfOccurrences = read "2"
        , Enemy.actions = [Enemy.Fight 2 (read "1d8+2") (read "1d3") [(read "15", Poison 2, []), (read "10", Paralysis, [])]]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "214"
        , Enemy.dropGold = read "20d10", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 214, Enemy.emptyDefine {
          Enemy.name = EnJp "Hired Arcanist" "雇われ魔導士"
        , Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "怪しい魔術師?"
        , Enemy.pic = Single (PictureID 1240), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 8, Enemy.hpFormula = read "6d4+16", Enemy.ac = 6, Enemy.exp = 3800, Enemy.numOfOccurrences = read "1"
        , Enemy.actions =
            [ Enemy.Spelling (read "31") -- mahalito
            , Enemy.Spelling (read "21") -- dilto
            , Enemy.Spelling (read "13") -- katino
            , Enemy.Fight 1 (read "1d4") (read "1d3") []
            ]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "215"
        , Enemy.dropGold = read "25d10", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })
    , (EnemyID 215, Enemy.emptyDefine {
          Enemy.name = EnJp "Corrupt Street Priest" "闇市の堕ちた司祭"
        , Enemy.nameUndetermined = EnJp "MAN IN ROBES?" "黒い法衣の男?"
        , Enemy.pic = Single (PictureID 1138), Enemy.picUndetermined = Single (PictureID 2099)
        , Enemy.lv = 8, Enemy.hpFormula = read "6d6+18", Enemy.ac = 5, Enemy.exp = 3800, Enemy.numOfOccurrences = read "1"
        , Enemy.actions =
            [ Enemy.Spelling (read "121") -- matu
            , Enemy.Spelling (read "141") -- dial
            , Enemy.Spelling (read "124") -- montino
            , Enemy.Fight 1 (read "1d6") (read "1d3") []
            ]
        , Enemy.dropGold = read "25d10", Enemy.attrLabels = [EnemyLabel "humanoid"]
    })

    -- B5F Boss (Solo Duel!): Sir Val the Ashen Knight (1 group, honorable 1-vs-party knightly trial)
    , (EnemyID 204, Enemy.emptyDefine {
          Enemy.name = EnJp "Sir Val the Ashen Knight" "灰の騎士ヴァル"
        , Enemy.nameUndetermined = EnJp "ASHEN KNIGHT?" "灰色の騎士?"
        , Enemy.pic = Single (PictureID 1326), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 16, Enemy.hpFormula = read "18d12+180", Enemy.ac = -4, Enemy.exp = 42000, Enemy.numOfOccurrences = read "1"
        , Enemy.healPerTurn = 10
        , Enemy.actions = [Enemy.Fight 4 (read "3d8+4") (read "1d3") [(read "15", Fear 3, [])]]
        , Enemy.vsEffectLabels = [(EffectLabel "fire", read "value/2"), (EffectLabel "ice", read "value/2")]
        , Enemy.resistError = [(Dead, read "100"), (Sleep, read "100"), (Paralysis, read "100"), (Stoned, read "100")]
        , Enemy.dropGold = read "150d10", Enemy.dropItem = [(25, read "341")]
        , Enemy.enableRun = True, Enemy.attrLabels = [EnemyLabel "undead", EnemyLabel "humanoid"]
    })

    -- B7F Normal Ending Boss Formation: Astral Bell Guardian (L1) + Astral Steelwing x2 (L2) + Resonance Choir x2 (L3)
    , (EnemyID 205, Enemy.emptyDefine {
          Enemy.name = EnJp "Astral Bell Guardian" "暴走せし星鐘の守護者"
        , Enemy.nameUndetermined = EnJp "ASTRAL ENTITY?" "星鐘の化身?"
        , Enemy.pic = Single (PictureID 1009), Enemy.picUndetermined = Single (PictureID 2159)
        , Enemy.lv = 24, Enemy.hpFormula = read "18d14+240", Enemy.ac = -6, Enemy.exp = 120000, Enemy.numOfOccurrences = read "1"
        , Enemy.healPerTurn = 15
        , Enemy.actions =
            [ Enemy.Fight 4 (read "3d10+4") (read "1d3") [(read "15", Stoned, [])]
            , Enemy.Spelling (read "73")
            , Enemy.Spelling (read "53")
            , Enemy.Breath (read "10d6") [EffectLabel "ice", EffectLabel "lightning"]
            ]
        , Enemy.resistError = [(Dead, read "100"), (Paralysis, read "100"), (Stoned, read "100"), (Sleep, read "100"), (Silence, read "100")]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "219"
        , Enemy.dropGold = read "0", Enemy.dropItem = [(100, read "363")]
        , Enemy.enableRun = True, Enemy.attrLabels = [EnemyLabel "demon"]
    })
    , (EnemyID 219, Enemy.emptyDefine {
          Enemy.name = EnJp "Astral Steelwing" "星鐘の鋼翼兵"
        , Enemy.nameUndetermined = EnJp "MAN IN ARMOR?" "銀翼の衛士?"
        , Enemy.pic = Single (PictureID 1372), Enemy.picUndetermined = Single (PictureID 2096)
        , Enemy.lv = 18, Enemy.hpFormula = read "12d10+45", Enemy.ac = -4, Enemy.exp = 22000, Enemy.numOfOccurrences = read "2"
        , Enemy.actions = [Enemy.Fight 3 (read "2d8+4") (read "1d3") [(read "12", Stoned, [])]]
        , Enemy.resistError = [(Dead, read "100"), (Sleep, read "100")]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "220"
        , Enemy.dropGold = read "80d10", Enemy.attrLabels = [EnemyLabel "demon", EnemyLabel "humanoid"]
    })
    , (EnemyID 220, Enemy.emptyDefine {
          Enemy.name = EnJp "Astral Resonance Choir" "星鐘の響律霊"
        , Enemy.nameUndetermined = EnJp "WIZARD?" "光を纏う詠唱者?"
        , Enemy.pic = Single (PictureID 1231), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 17, Enemy.hpFormula = read "11d8+40", Enemy.ac = -2, Enemy.exp = 20000, Enemy.numOfOccurrences = read "2"
        , Enemy.actions =
            [ Enemy.Spelling (read "63")  -- masopic
            , Enemy.Spelling (read "51")  -- mamorlis
            , Enemy.Spelling (read "53")  -- madalto
            , Enemy.Spelling (read "171") -- malikto
            ]
        , Enemy.resistError = [(Dead, read "80")]
        , Enemy.dropGold = read "80d10", Enemy.attrLabels = [EnemyLabel "undead"]
    })

    -- B7F True Ending Boss Formation: Echo of the Astral Bell (L1) + Frozen Memory Shade x2 (L2)
    , (EnemyID 206, Enemy.emptyDefine {
          Enemy.name = EnJp "Echo of the Astral Bell" "星鐘の残滓"
        , Enemy.nameUndetermined = EnJp "PALE ECHO?" "白い残滓?"
        , Enemy.pic = Single (PictureID 1148), Enemy.picUndetermined = Single (PictureID 2122)
        , Enemy.lv = 20, Enemy.hpFormula = read "14d12+170", Enemy.ac = -4, Enemy.exp = 95000, Enemy.numOfOccurrences = read "1"
        , Enemy.healPerTurn = 0
        , Enemy.actions =
            [ Enemy.Fight 3 (read "3d8+2") (read "1d3") []
            , Enemy.Spelling (read "53")
            , Enemy.Breath (read "6d6") [EffectLabel "ice"]
            ]
        , Enemy.resistError = [(Dead, read "100"), (Paralysis, read "100"), (Stoned, read "100"), (Sleep, read "100")]
        , Enemy.withBackProb = 100, Enemy.backEnemyID = read "221"
        , Enemy.dropGold = read "0", Enemy.dropItem = [(100, read "361")]
        , Enemy.enableRun = True, Enemy.attrLabels = [EnemyLabel "undead"]
    })
    , (EnemyID 221, Enemy.emptyDefine {
          Enemy.name = EnJp "Frozen Memory Shade" "凍てつく記憶の影"
        , Enemy.nameUndetermined = EnJp "UNDEAD?" "凍てつく影?"
        , Enemy.pic = Single (PictureID 1344), Enemy.picUndetermined = Single (PictureID 2129)
        , Enemy.lv = 15, Enemy.hpFormula = read "9d8+30", Enemy.ac = -1, Enemy.exp = 15000, Enemy.numOfOccurrences = read "2"
        , Enemy.actions =
            [ Enemy.Spelling (read "42")  -- dalto
            , Enemy.Spelling (read "21")  -- dilto
            , Enemy.Spelling (read "124") -- montino
            , Enemy.Fight 2 (read "2d6") (read "1d3") []
            ]
        , Enemy.resistError = [(Dead, read "100")]
        , Enemy.dropGold = read "50d10", Enemy.attrLabels = [EnemyLabel "undead"]
    })
    ]
