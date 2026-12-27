{-# LANGUAGE OverloadedStrings #-}
module Scenario1.Items where

import PreludeL
import qualified Data.Items as Item
import qualified Data.Map as Map

import Data.Primitive

amPatternSword, amPatternMace, amPatternBow, amPatternWhip, amPatternThrow :: LanguageSet [String]
amPatternSword    = EnJp ["attempts to slice", "thrusts violently at", "tries to slash"] ["切りつけた", "激しく突いた", "斬りつけた"]
amPatternMace     = EnJp ["tries to bash"] ["殴りつけた"]
amPatternBow      = EnJp ["aimed and shot"] ["狙いを定めて撃った"]
amPatternWhip     = EnJp ["whipped"] ["打ちつけた"]
amPatternThrow    = EnJp ["throws a weapon at"] ["投げつけた"]

items :: Item.DB
items = Map.fromList [
    (ItemID 0, Item.Define {
          Item.name             = EnJp "BROKEN ITEM" "壊れたアイテム"
        , Item.nameUndetermined = EnJp "BROKEN ITEM?" "ガラクタ?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 0
        , Item.itemInformation  = (EnJp "Junk. Completely useless." "ガラクタ。何の役にも立たない。", Null)
    })
    -- Misc Items
    , (ItemID 1, Item.Define {
          Item.name             = EnJp "POTION OF DIOS" "傷薬"
        , Item.nameUndetermined = EnJp "POTION?" "薬?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 112, (100, Item.Lost))
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 100
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A potion that heals wounds." "傷を癒やす薬。", Null)
    })
    , (ItemID 2, Item.Define {
          Item.name             = EnJp "POTION OF LATUMOFIS" "毒消し薬"
        , Item.nameUndetermined = EnJp "POTION?" "薬?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 143, (100, Item.Lost))
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 300
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A potion that neutralizes poison." "毒を中和する薬。", Null)
    })
    , (ItemID 3, Item.Define {
          Item.name             = EnJp "SCROLL OF KATINO" "カティノの巻物"
        , Item.nameUndetermined = EnJp "SCROLL?" "巻物?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 13, (100, Item.Lost)) -- KATINO
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 200
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A scroll inscribed with the sleep spell." "眠りの呪文が記された巻物。", Null)
    })
    -- Weapons
    , (ItemID 10, Item.Define {
          Item.name             = EnJp "DAGGER" "ダガー"
        , Item.nameUndetermined = EnJp "KNIFE?" "短剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d4", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 10
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A light dagger for self-defense." "護身用の短剣。", Null)
    })
    , (ItemID 11, Item.Define {
          Item.name             = EnJp "STAFF" "杖"
        , Item.nameUndetermined = EnJp "STICK?" "棒?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d4", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternMace, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 10
        , Item.enableToEquip    = Item.Only ["Fighter", "Mage", "Priest", "Bishop", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A wooden staff." "木製の杖。", Null)
    })
    , (ItemID 12, Item.Define {
          Item.name             = EnJp "SHORT SWORD" "ショートソード"
        , Item.nameUndetermined = EnJp "SWORD?" "剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d6", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 25
        , Item.enableToEquip    = Item.Only ["Fighter", "Thief", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A compact short sword." "小ぶりな剣。", Null)
    })
    , (ItemID 13, Item.Define {
          Item.name             = EnJp "LONG SWORD" "ロングソード"
        , Item.nameUndetermined = EnJp "SWORD?" "剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d8", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 50
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A standard long sword." "一般的な長剣。", Null)
    })
    , (ItemID 14, Item.Define {
          Item.name             = EnJp "MACE" "メイス"
        , Item.nameUndetermined = EnJp "MACE?" "槌?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d6", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternMace, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 30
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Bishop", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A metal mace." "金属製の槌。", Null)
    })
    , (ItemID 15, Item.Define {
          Item.name             = EnJp "FLAIL" "フレイル"
        , Item.nameUndetermined = EnJp "MACE?" "槌?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d10", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternMace, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 150
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Bishop", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A weighted weapon on a chain." "鎖の先に重りがついた武器。", Null)
    })
    , (ItemID 18, Item.Define {
          Item.name             = EnJp "KATANA" "刀"
        , Item.nameUndetermined = EnJp "SWORD?" "剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d10", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 200
        , Item.enableToEquip    = Item.Only ["Samurai"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "A fine blade forged in the eastern lands." "東方の異国で作られた名刀。", Null)
    })
    , (ItemID 20, Item.Define {
          Item.name             = EnJp "SWORD OF SLICING" "切り裂きの剣"
        , Item.nameUndetermined = EnJp "SWORD?" "剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "2d4+2", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 1500
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "A finely honed sword with a keen edge." "鋭い切れ味を持つ上質な剣。", Null)
    })
    , (ItemID 30, Item.Define {
          Item.name             = EnJp "MURAMASA BLADE!" "村正"
        , Item.nameUndetermined = EnJp "SWORD?" "剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "10d5+10", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 1000000
        , Item.enableToEquip    = Item.Only ["Samurai"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "A legendary blade of peerless power.\nSamurai only." "究極の力を秘めた伝説の刀。\n侍にしか扱えない。", Null)
    })
    -- Armor
    , (ItemID 50, Item.Define {
          Item.name             = EnJp "ROBES" "ローブ"
        , Item.nameUndetermined = EnJp "CLOTH?" "服?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 15
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "Light cloth robes easy to move in." "動きやすい布の服。", Null)
    })
    , (ItemID 51, Item.Define {
          Item.name             = EnJp "LEATHER ARMOR" "革の鎧"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 50
        , Item.enableToEquip    = Item.Only ["Fighter", "Thief", "Priest", "Bishop", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "Armor made of tanned leather." "なめし革で作られた鎧。", Null)
    })
    , (ItemID 52, Item.Define {
          Item.name             = EnJp "CHAIN MAIL" "鎖帷子"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-4", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 90
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Bishop", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "Armor woven from interlocking metal rings." "鎖を編んで作られた鎧。", Null)
    })
    , (ItemID 54, Item.Define {
          Item.name             = EnJp "PLATE MAIL" "プレートメイル"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-6", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 250
        , Item.enableToEquip    = Item.Only ["Fighter", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "Sturdy armor built from steel plates." "金属の板を組み合わせた堅牢な鎧。", Null)
    })
    , (ItemID 60, Item.Define {
          Item.name             = EnJp "PLATE MAIL +1" "プレートメイル+1"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-7", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 1500
        , Item.enableToEquip    = Item.Only ["Fighter", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 5
        , Item.itemInformation  = (EnJp "Enchanted plate mail imbued with magic." "魔力が込められたプレートメイル。", Null)
    })
    , (ItemID 65, Item.Define {
          Item.name             = EnJp "GARB OF LORDS" "君主の聖衣"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 162, (0, Item.Lost)) -- MADI
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.Heal 1 True]
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-10", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 500000
        , Item.enableToEquip    = Item.Only ["Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "Sacred armor usable only by Lords.\nHeals its wearer and casts MADI." "君主のみが装備できる神聖な鎧。\n傷を癒やし、使うとMADIを発動する。", Null)
    })
    -- Shields
    , (ItemID 70, Item.Define {
          Item.name             = EnJp "SMALL SHIELD" "小さな盾"
        , Item.nameUndetermined = EnJp "SHIELD?" "盾?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Shield
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 20
        , Item.enableToEquip    = Item.Only ["Fighter", "Thief", "Priest", "Bishop", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A small buckler." "小型の盾。", Null)
    })
    , (ItemID 71, Item.Define {
          Item.name             = EnJp "LARGE SHIELD" "大きな盾"
        , Item.nameUndetermined = EnJp "SHIELD?" "盾?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Shield
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 40
        , Item.enableToEquip    = Item.Only ["Fighter", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A large iron shield." "大型の盾。", Null)
    })
    -- Helmets
    , (ItemID 80, Item.Define {
          Item.name             = EnJp "HELM" "兜"
        , Item.nameUndetermined = EnJp "HELMET?" "兜?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Helmet
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 100
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A metal helmet." "金属製の兜。", Null)
    })
    -- Gauntlets
    , (ItemID 90, Item.Define {
          Item.name             = EnJp "GLOVES" "鉄の小手"
        , Item.nameUndetermined = EnJp "GLOVES?" "小手?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Gauntlet
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 60
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "Metal gauntlets." "金属製の小手。", Null)
    })

    -- =========================================================================
    -- Key / Quest Items (201-299)
    -- =========================================================================
    , (ItemID 201, Item.Define {
          Item.name             = EnJp "TORN STAR CHART A" "破れた星図の欠片A"
        , Item.nameUndetermined = EnJp "TORN PAPER?" "破れた紙?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "Left fragment of an old star chart.\nCut-off marks and numbers remain."
                                        "古い星図の左端の欠片。\n文字や数字が途中で千切れている。"
                                  , List [Single (PictureID 101), Single (PictureID 51)])
    })
    , (ItemID 202, Item.Define {
          Item.name             = EnJp "TORN STAR CHART B" "破れた星図の欠片B"
        , Item.nameUndetermined = EnJp "TORN PAPER?" "破れた紙?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "Center fragment of an old star chart.\nA star crest and partial numbers remain."
                                        "古い星図の中央の欠片。\n星の紋様と座標の一部がある。"
                                  , List [Single (PictureID 102), Single (PictureID 51)])
    })
    , (ItemID 203, Item.Define {
          Item.name             = EnJp "TORN STAR CHART C" "破れた星図の欠片C"
        , Item.nameUndetermined = EnJp "TORN PAPER?" "破れた紙?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "Right fragment of an old star chart.\nPartial coordinates and letters remain."
                                        "古い星図の右端の欠片。\n座標と途切れた文字がある。"
                                  , List [Single (PictureID 103), Single (PictureID 51)])
    })
    , (ItemID 204, Item.Define {
          Item.name             = EnJp "RESTORED STAR CHART" "復元された星図"
        , Item.nameUndetermined = EnJp "STAR CHART?" "星図?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "Three fragments joined into one star chart.\nBell Gate (12,-7) / Monument (-8,15)"
                                        "復元された星図。無辺の記憶野の座標がある。\n星鐘の門 (12,-7) / 記憶の碑 (-8,15)"
                                  , List [Single (PictureID 101), Single (PictureID 102), Single (PictureID 103), Single (PictureID 51)])
    })
    , (ItemID 211, Item.Define {
          Item.name             = EnJp "CHARRED CODEX 1" "焼け焦げた写本1"
        , Item.nameUndetermined = EnJp "BURNT PAGE?" "焦げた紙?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "Upper-left piece of a charred bestiary page."
                                        "焼け焦げた魔物写本の左上断片。\n翼か角のような輪郭の一部がある。"
                                  , List [Clip (Single (PictureID 1144)) (Single (PictureID 111)), Single (PictureID 51)])
    })
    , (ItemID 212, Item.Define {
          Item.name             = EnJp "CHARRED CODEX 2" "焼け焦げた写本2"
        , Item.nameUndetermined = EnJp "BURNT PAGE?" "焦げた紙?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "Middle piece of a charred bestiary page.\nClaws and stone-like wings are sketched."
                                        "焼け焦げた魔物写本の中央断片。\n鋭い爪と石の翼の一部がある。"
                                  , List [Clip (Single (PictureID 1144)) (Single (PictureID 112)), Single (PictureID 51)])
    })
    , (ItemID 213, Item.Define {
          Item.name             = EnJp "CHARRED CODEX 3" "焼け焦げた写本3"
        , Item.nameUndetermined = EnJp "BURNT PAGE?" "焦げた紙?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "Lower-right piece of a charred bestiary page.\nMargin note: 'Weak to fire; stone claws.'"
                                        "焼け焦げた魔物写本の右下断片。\n余白に『炎に弱く、石化の爪を持つ』とある。"
                                  , List [Clip (Single (PictureID 1144)) (Single (PictureID 113)), Single (PictureID 51)])
    })
    , (ItemID 214, Item.Define {
          Item.name             = EnJp "RESTORED BESTIARY" "復元された魔物写本"
        , Item.nameUndetermined = EnJp "BESTIARY?" "写本?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "Three charred pages joined as one.\nAshwing Gargoyle. Weak to fire.\nMargin: 'Its true name opens the B5F seal.'"
                                        "3枚の写本が重なり、魔物の姿が表れている。\n余白『炎に弱い石翼の魔物。\n真の名がB5F封印扉の鍵となる』"
                                  , List [Single (PictureID 1144), Single (PictureID 51)])
    })
    , (ItemID 220, Item.Define {
          Item.name             = EnJp "KNIGHT'S CREST" "騎士の紋章"
        , Item.nameUndetermined = EnJp "BADGE?" "紋章?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A tarnished crest of Astoria's Knights.\nEngraved: 'With Commander Albert.'"
                                        "アストリア騎士団の古びた紋章。\n『団長アルベルトと共に』と刻まれている。"
                                  , Null)
    })
    , (ItemID 221, Item.Define {
          Item.name             = EnJp "BERNARD'S COMPASS" "ベルナールの羅針盤"
        , Item.nameUndetermined = EnJp "COMPASS?" "羅針盤?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 14, (0, Item.Lost)) -- DUMAPIC
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 500
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "Bernard's brass compass.\nCasts DUMAPIC when used."
                                        "ベルナールの真鍮の羅針盤。\n使うとDUMAPICを発動する。"
                                  , Null)
    })

    -- =========================================================================
    -- B1F Rare Drops (301-304)
    -- =========================================================================
    , (ItemID 301, Item.Define {
          Item.name             = EnJp "SILVER DAGGER" "銀の短剣"
        , Item.nameUndetermined = EnJp "KNIFE?" "短剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "1", Item.at = read "1", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d6+1", Item.doubleLabels = [EnemyLabel "undead"], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 800
        , Item.enableToEquip    = Item.Only ["Fighter", "Mage", "Thief", "Bishop", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A silver-forged dagger.\nDeals double damage to the undead."
                                        "銀で鍛えられた短剣。\nアンデッドに2倍のダメージを与える。"
                                  , Null)
    })
    , (ItemID 302, Item.Define {
          Item.name             = EnJp "APPRENTICE FIRE WAND" "見習いの火杖"
        , Item.nameUndetermined = EnJp "WAND?" "杖?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 11, (0, Item.Lost)) -- HALITO
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d5", Item.doubleLabels = [], Item.attrLabels = [EffectLabel "fire"], Item.addStatusErrors = [], Item.atackMessages = amPatternMace, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 1200
        , Item.enableToEquip    = Item.Only ["Mage", "Priest", "Bishop"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = (EnJp "A warm wooden wand.\nCasts HALITO when used in battle."
                                        "微かな熱を帯びた杖。\n戦闘中に使うとHALITOを発動する。"
                                  , Null)
    })
    , (ItemID 303, Item.Define {
          Item.name             = EnJp "TRAVELER'S CLOAK" "旅人のマント"
        , Item.nameUndetermined = EnJp "CLOAK?" "マント?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 600
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = (EnJp "A sturdy cloak wearable by any class.\nLowers AC by 1."
                                        "どの職業でも装備できる丈夫なマント。\nACを1下げる。"
                                  , Null)
    })
    , (ItemID 304, Item.Define {
          Item.name             = EnJp "SILVER GUARD RING" "守護の銀指輪"
        , Item.nameUndetermined = EnJp "RING?" "指輪?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.Heal 1 True]
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 2000
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "A blessed silver ring.\nLowers AC by 1 and slowly restores HP."
                                        "アストリアの祝福を受けた銀の指輪。\nACを1下げ、少しずつHPを回復する。"
                                  , Null)
    })

    -- =========================================================================
    -- B2F Rare Drops (311-314)
    -- =========================================================================
    , (ItemID 311, Item.Define {
          Item.name             = EnJp "ARCHIVIST'S RAPIER" "書庫守の細剣"
        , Item.nameUndetermined = EnJp "SWORD?" "剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "1", Item.at = read "2", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d8+2", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 2400
        , Item.enableToEquip    = Item.Only ["Fighter", "Thief", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "A balanced rapier of the archive guards.\nHigh accuracy; usable by Thieves."
                                        "書庫の衛兵が帯びていた細剣。\n命中が高く、盗賊にも装備できる。"
                                  , Null)
    })
    , (ItemID 312, Item.Define {
          Item.name             = EnJp "HELM OF QUIET" "静寂の兜"
        , Item.nameUndetermined = EnJp "HELMET?" "兜?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Helmet
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Silence, read "100")], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 2200
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Bishop", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "A resonant archive helm.\nLowers AC by 2 and blocks Silence."
                                        "書庫の静けさを宿す兜。\nACを2下げ、沈黙を完全に防ぐ。"
                                  , Null)
    })
    , (ItemID 313, Item.Define {
          Item.name             = EnJp "STARGAZER'S MONOCLE" "星見の片眼鏡"
        , Item.nameUndetermined = EnJp "GLASS?" "眼鏡?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 14, (0, Item.Lost)) -- DUMAPIC
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 2800
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "A crystal lens of the star-readers.\nLowers AC by 1; casts DUMAPIC."
                                        "星見の術師が用いた片眼鏡。\nACを1下げ、使うとDUMAPICを発動する。"
                                  , Null)
    })
    , (ItemID 314, Item.Define {
          Item.name             = EnJp "AMULET OF ANTIDOTE" "解毒の護符"
        , Item.nameUndetermined = EnJp "AMULET?" "護符?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 143, (0, Item.Lost)) -- LATUMOFIS
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Poison n, read "100") | n <- [0..5]], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 2600
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "An herbal talisman.\nBlocks poison and casts LATUMOFIS."
                                        "毒を完全に防ぐ護符。\n使うとLATUMOFISを発動する。"
                                  , Null)
    })

    -- =========================================================================
    -- Phase 2 Quest Items (222-225)
    -- =========================================================================
    , (ItemID 222, Item.Define {
          Item.name             = EnJp "DRIED MEAT" "干し肉"
        , Item.nameUndetermined = EnJp "RATION?" "食料?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 500
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "Seasoned dried meat bought from Mordo.\nSmells savory."
                                        "モルドから買った味付けの干し肉。\n香ばしい匂いがする。"
                                  , Null)
    })
    , (ItemID 223, Item.Define {
          Item.name             = EnJp "OLD TUNING FORK" "古い音叉"
        , Item.nameUndetermined = EnJp "METAL?" "金属片?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 400
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "A silver tuning fork used by bellkeepers.\nHums softly when struck."
                                        "かつて鐘守が用いていた銀の音叉。\n軽く叩くと澄んだ音が響く。"
                                  , Null)
    })
    , (ItemID 224, Item.Define {
          Item.name             = EnJp "PRESSED FLOWER" "記憶の押し花"
        , Item.nameUndetermined = EnJp "FLOWER?" "花?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 3
        , Item.itemInformation  = (EnJp "A pale pressed flower entrusted by Lily.\nStill faintly warm."
                                        "リリィから預かった淡い色の押し花。\nほのかな温もりが残っている。"
                                  , Null)
    })
    , (ItemID 225, Item.Define {
          Item.name             = EnJp "SILVER LOCKET" "銀のロケット"
        , Item.nameUndetermined = EnJp "LOCKET?" "首飾り?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 5
        , Item.itemInformation  = (EnJp "Commander Albert's silver locket.\nEngraved inside: 'For Celestia.'"
                                        "アルベルト団長の銀のロケット。\n内側に『セレスティアへ』と刻まれている。"
                                  , Null)
    })

    -- =========================================================================
    -- B3F Rare Drops (321-324)
    -- =========================================================================
    , (ItemID 321, Item.Define {
          Item.name             = EnJp "MIRRORWATER SHIELD" "水鏡の盾"
        , Item.nameUndetermined = EnJp "SHIELD?" "盾?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Shield
                                         Item.EquipBaseAttr { Item.ac = read "-3", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [(EffectLabel "fire", read "value/2"), (EffectLabel "ice", read "value/2")] }
        , Item.valueInShop      = 5500
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Bishop", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 5
        , Item.itemInformation  = (EnJp "A mirror-polished shield from the canals.\nAC -3; halves fire and ice damage."
                                        "水鏡のように磨かれた盾。\nACを3下げ、炎と冷気のダメージを半減する。"
                                  , Null)
    })
    , (ItemID 322, Item.Define {
          Item.name             = EnJp "GILDED MERCHANT KNIFE" "商人の黄金短剣"
        , Item.nameUndetermined = EnJp "KNIFE?" "短剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "1", Item.at = read "3", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "1d8+3", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 6000
        , Item.enableToEquip    = Item.Only ["Fighter", "Mage", "Thief", "Bishop", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 5
        , Item.itemInformation  = (EnJp "An ornate gold-inlaid knife.\nHigh accuracy and high resale value."
                                        "金細工の施された短剣。\n命中が高く、商店でも高値で売れる。"
                                  , Null)
    })
    , (ItemID 323, Item.Define {
          Item.name             = EnJp "SHADOWSTEP BOOTS" "忍びの革靴"
        , Item.nameUndetermined = EnJp "BOOTS?" "靴?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "1", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 4200
        , Item.enableToEquip    = Item.Only ["Thief", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 5
        , Item.itemInformation  = (EnJp "Soft black leather boots.\nAC -2; usable by Thieves and Ninjas."
                                        "足音を消す黒革の靴。\nACを2下げる。盗賊と忍者のみ装備可能。"
                                  , Null)
    })
    , (ItemID 324, Item.Define {
          Item.name             = EnJp "SIGIL OF MENDING" "癒やしの聖印"
        , Item.nameUndetermined = EnJp "SIGIL?" "聖印?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 141, (0, Item.Lost)) -- DIAL
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 6500
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 6
        , Item.itemInformation  = (EnJp "A worn silver holy sigil.\nAC -1; casts DIAL when used."
                                        "古びた銀の聖印。\nACを1下げ、使うとDIALを発動する。"
                                  , Null)
    })

    -- =========================================================================
    -- B4F Rare Drops (331-334)
    -- =========================================================================
    , (ItemID 331, Item.Define {
          Item.name             = EnJp "BELFRY HOLY MACE" "鐘楼の聖鎚"
        , Item.nameUndetermined = EnJp "MACE?" "メイス?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "2", Item.at = read "2", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "2d6+2", Item.doubleLabels = [EnemyLabel "undead", EnemyLabel "demon"], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternMace, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 9500
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Bishop", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 6
        , Item.itemInformation  = (EnJp "A bronze mace blessed in the Belfry.\nDeals double damage to undead and demons."
                                        "鐘楼で清められた青銅の戦鎚。\nアンデッドと悪魔に2倍のダメージを与える。"
                                  , Null)
    })
    , (ItemID 332, Item.Define {
          Item.name             = EnJp "EVERLIGHT LANTERN" "常夜のランタン"
        , Item.nameUndetermined = EnJp "LANTERN?" "ランタン?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 131, (0, Item.Lost)) -- LOMILWA
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 8000
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 6
        , Item.itemInformation  = (EnJp "A lantern holding pale starlight.\nAC -1; casts LOMILWA when used."
                                        "淡い星明かりを灯すランタン。\nACを1下げ、使うとLOMILWAを発動する。"
                                  , Null)
    })
    , (ItemID 333, Item.Define {
          Item.name             = EnJp "ECHOING BREASTPLATE" "反響の胸当て"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-5", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Paralysis, read "100"), (Sleep, read "100")], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 9000
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 6
        , Item.itemInformation  = (EnJp "Resonant steel breastplate from B4F.\nAC -5; blocks Paralysis and Sleep."
                                        "鐘の響きを宿す鋼の胸当て。\nACを5下げ、麻痺と睡眠を防ぐ。"
                                  , Null)
    })
    , (ItemID 334, Item.Define {
          Item.name             = EnJp "SPELLWARD GAUNTLETS" "封魔の小手"
        , Item.nameUndetermined = EnJp "GLOVES?" "小手?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Gauntlet
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "1", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [(EffectLabel "fire", read "value/2"), (EffectLabel "ice", read "value/2")] }
        , Item.valueInShop      = 8500
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 6
        , Item.itemInformation  = (EnJp "Engraved gauntlets that dampen spells.\nAC -2; halves fire and ice damage."
                                        "魔除けの紋が刻まれた小手。\nACを2下げ、炎と冷気のダメージを半減する。"
                                  , Null)
    })

    -- =========================================================================
    -- Phase 3 Quest & Clear Items (226-228)
    -- =========================================================================
    , (ItemID 226, Item.Define {
          Item.name             = EnJp "BELL'S PENDULUM" "星鐘の振り子"
        , Item.nameUndetermined = EnJp "PENDULUM?" "振り子?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 7
        , Item.itemInformation  = (EnJp "A silver pendulum entrusted by Sir Val.\nOpens the north gate on B5F."
                                        "灰の騎士ヴァルから託された銀の振り子。\n地下5階北の門を開く。"
                                  , Null)
    })
    , (ItemID 227, Item.Define {
          Item.name             = EnJp "DAWN CREST" "夜明けの証"
        , Item.nameUndetermined = EnJp "CREST?" "紋章?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "Proof that the Astral Bell was silenced.\nAC -1. The bells of Astoria ring again."
                                        "暴走した星鐘を鎮めた証。\nACを1下げる。アストリアに再び鐘が鳴る。"
                                  , Null)
    })
    , (ItemID 228, Item.Define {
          Item.name             = EnJp "ASTRAL CHIME" "星鐘の響き"
        , Item.nameUndetermined = EnJp "CHIME?" "星鈴?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop, Item.Heal 2 True]
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "A crystal chime born of Celestia's farewell.\nAC -2; restores HP each step and turn."
                                        "セレスティアの旅立ちが残した星水晶の鈴。\nACを2下げ、少しずつHPを回復する。"
                                  , Null)
    })
    , (ItemID 229, Item.Define {
          Item.name             = EnJp "DAWN MEDAL" "夜明けの勲章"
        , Item.nameUndetermined = EnJp "MEDAL?" "勲章?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop]
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-2", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "Bestowed by Astoria Castle upon silencing\nthe Astral Bell. AC -2."
                                        "星鐘を鎮めた英雄へアストリア城から授けられた\n銀の勲章。ACを2下げる。"
                                  , Null)
    })
    , (ItemID 230, Item.Define {
          Item.name             = EnJp "STARLIGHT LAUREL" "星光の栄冠"
        , Item.nameUndetermined = EnJp "LAUREL?" "栄冠?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.CantDrop, Item.Heal 2 True]
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-3", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Silence, read "100"), (Fear 0, read "100")], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "Astoria's highest honor for bringing tomorrow\nback to the city. AC -3; heals HP; wards fear."
                                        "アストリアに明日を取り戻した英雄へ贈られた\n最高位の栄冠。ACを3下げ、HPを自動回復する。"
                                  , Null)
    })

    -- =========================================================================
    -- B5F Rare Drops (341-344)
    -- =========================================================================
    , (ItemID 341, Item.Define {
          Item.name             = EnJp "ASHEN GREATSWORD" "灰騎士の大剣"
        , Item.nameUndetermined = EnJp "SWORD?" "大剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "2", Item.at = read "3", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "3d6+4", Item.doubleLabels = [EnemyLabel "undead"], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 18000
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 7
        , Item.itemInformation  = (EnJp "A heavy grey greatsword of Astoria's vanguard.\nDeals double damage to the undead."
                                        "アストリア騎士団前衛の大剣。\nアンデッドに2倍のダメージを与える。"
                                  , Null)
    })
    , (ItemID 342, Item.Define {
          Item.name             = EnJp "STARSTEEL PLATE" "星鋼の鎧"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-7", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [(EffectLabel "fire", read "value/2"), (EffectLabel "ice", read "value/2")] }
        , Item.valueInShop      = 22000
        , Item.enableToEquip    = Item.Only ["Fighter", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 7
        , Item.itemInformation  = (EnJp "Star-forged plate mail from the battlefield.\nAC -7; halves fire and ice damage."
                                        "星鋼で鍛えられた重鎧。\nACを7下げ、炎と冷気のダメージを半減する。"
                                  , Null)
    })
    , (ItemID 343, Item.Define {
          Item.name             = EnJp "STEADFAST WARHELM" "不動の戦兜"
        , Item.nameUndetermined = EnJp "HELMET?" "兜?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Helmet
                                         Item.EquipBaseAttr { Item.ac = read "-3", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Paralysis, read "100"), (Stoned, read "100")], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 19000
        , Item.enableToEquip    = Item.Only ["Fighter", "Priest", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 7
        , Item.itemInformation  = (EnJp "A battle-scarred helm of unyielding steel.\nAC -3; blocks Paralysis and Petrification."
                                        "歴戦の傷を刻む鋼の戦兜。\nACを3下げ、麻痺と石化を完全に防ぐ。"
                                  , Null)
    })
    , (ItemID 344, Item.Define {
          Item.name             = EnJp "ZANGETSU KATANA" "名刀・残月"
        , Item.nameUndetermined = EnJp "SWORD?" "刀?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "2", Item.at = read "4", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "3d8+4", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 26000
        , Item.enableToEquip    = Item.Only ["Samurai"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 8
        , Item.itemInformation  = (EnJp "A crescent-tempered eastern blade.\nSamurai only. High accuracy and power."
                                        "残月のごとき刃紋を持つ名刀。\n侍専用。高い命中と威力を備える。"
                                  , Null)
    })

    -- =========================================================================
    -- B6F Rare Drops (351-354)
    -- =========================================================================
    , (ItemID 351, Item.Define {
          Item.name             = EnJp "MEMORYWEAVER STAFF" "記憶紡ぎの杖"
        , Item.nameUndetermined = EnJp "STAFF?" "杖?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 53, (0, Item.Lost)) -- MADALTO
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "0", Item.at = read "1", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "2d6+1", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternMace, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 32000
        , Item.enableToEquip    = Item.Only ["Mage", "Bishop"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 8
        , Item.itemInformation  = (EnJp "A crystal staff woven from memory.\nAC -1; casts MADALTO in battle."
                                        "記憶の糸を紡いだ白水晶の杖。\nACを1下げ、戦闘中にMADALTOを発動する。"
                                  , Null)
    })
    , (ItemID 352, Item.Define {
          Item.name             = EnJp "ROBE OF THE ENDLESS" "無辺の法衣"
        , Item.nameUndetermined = EnJp "ROBE?" "法衣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-5", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Silence, read "100"), (Paralysis, read "100"), (Sleep, read "100"), (Stoned, read "100")] ++ [(Poison n, read "100") | n <- [0..5]], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 36000
        , Item.enableToEquip    = Item.Only ["Mage", "Priest", "Bishop", "Thief"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 8
        , Item.itemInformation  = (EnJp "Weightless white vestments from B6F.\nAC -5; wards against status ailments."
                                        "無辺の記憶野に漂う純白の法衣。\nACを5下げ、様々な状態異常を防ぐ。"
                                  , Null)
    })
    , (ItemID 353, Item.Define {
          Item.name             = EnJp "STARDUST BRACERS" "星屑の篭手"
        , Item.nameUndetermined = EnJp "GLOVES?" "篭手?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Gauntlet
                                         Item.EquipBaseAttr { Item.ac = read "-3", Item.st = read "1", Item.at = read "2", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 30000
        , Item.enableToEquip    = Item.Only ["Fighter", "Thief", "Samurai", "Lord", "Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 8
        , Item.itemInformation  = (EnJp "Silver bracers dusted with starlight.\nAC -3; raises accuracy and strike power."
                                        "星屑の輝きを帯びた銀の篭手。\nACを3下げ、命中と攻撃力を高める。"
                                  , Null)
    })
    , (ItemID 354, Item.Define {
          Item.name             = EnJp "MIST SHURIKEN" "白霧の手裏剣"
        , Item.nameUndetermined = EnJp "STAR?" "暗器?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "2", Item.at = read "3", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2, L3, L4], Item.targetB = [L1, L2, L3, L4], Item.damage = read "3d6+5", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [(read "15", Dead, [])], Item.atackMessages = amPatternThrow, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 48000
        , Item.enableToEquip    = Item.Only ["Ninja"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 9
        , Item.itemInformation  = (EnJp "A phantom throwing star for Ninjas.\nStrikes any enemy row from front or back."
                                        "白霧のごとく舞う忍者専用の手裏剣。\n後列からでも敵の前列・後列を攻撃できる。"
                                  , Null)
    })

    -- =========================================================================
    -- B7F Rare Drops (361-364)
    -- =========================================================================
    , (ItemID 361, Item.Define {
          Item.name             = EnJp "ASTRAL BELLBLADE" "星鐘の聖剣"
        , Item.nameUndetermined = EnJp "SWORD?" "聖剣?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "3", Item.at = read "4", Item.resistLabels = [], Item.resistError = [(Paralysis, read "100"), (Stoned, read "100"), (Dead, read "100")], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "4d8+6", Item.doubleLabels = [EnemyLabel "undead", EnemyLabel "demon"], Item.attrLabels = [], Item.addStatusErrors = [], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 120000
        , Item.enableToEquip    = Item.Only ["Fighter", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "A sacred blade tuned to the Astral Bell.\nDouble vs undead/demons; wards death & stone."
                                        "星鐘の響きを宿す聖剣。\n不死・悪魔に倍打。即死と石化を防ぐ。"
                                  , Null)
    })
    , (ItemID 362, Item.Define {
          Item.name             = EnJp "ASTRAL MAIL" "アストラル・メイル"
        , Item.nameUndetermined = EnJp "ARMOR?" "鎧?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.Heal 2 True]
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-9", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [(EffectLabel "fire", read "value/2"), (EffectLabel "ice", read "value/2"), (EffectLabel "lightning", read "value/2")] }
        , Item.valueInShop      = 140000
        , Item.enableToEquip    = Item.Only ["Fighter", "Samurai", "Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "Radiant starlight mail from the Sanctum.\nAC -9; halves elemental damage; heals HP."
                                        "聖域の星光を織り込んだ神聖な鎧。\nACを9下げ、属性半減とHP自動回復を備える。"
                                  , Null)
    })
    , (ItemID 363, Item.Define {
          Item.name             = EnJp "RING OF TIME" "時の指輪"
        , Item.nameUndetermined = EnJp "RING?" "指輪?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.Heal 2 True]
        , Item.equipType        = Just $ Item.Accessory
                                         Item.EquipBaseAttr { Item.ac = read "-3", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Dead, read "100"), (Stoned, read "100")] ++ [(Drain n, read "100") | n <- [0..4]], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 100000
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "A band holding a sliver of stopped time.\nAC -3; heals HP; wards death and drain."
                                        "止まった時のかけらを封じた指輪。\nACを3下げ、HP回復と即死・ドレイン耐性。"
                                  , Null)
    })
    , (ItemID 364, Item.Define {
          Item.name             = EnJp "STARCLEAVER MURAMASA" "妖刀・星斬り"
        , Item.nameUndetermined = EnJp "SWORD?" "刀?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Just $ Item.Weapon
                                         Item.EquipBaseAttr { Item.ac = read "-1", Item.st = read "4", Item.at = read "5", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
                                         Item.WeaponAttr { Item.targetF = [L1, L2], Item.targetB = [], Item.damage = read "6d6+10", Item.doubleLabels = [], Item.attrLabels = [], Item.addStatusErrors = [(read "10", Dead, [])], Item.atackMessages = amPatternSword, Item.targetRange = Item.ToSingle }
        , Item.valueInShop      = 180000
        , Item.enableToEquip    = Item.Only ["Samurai"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = (EnJp "A legendary blade said to cleave starlight.\nSamurai only. Peerless power and accuracy."
                                        "星をも断つと伝わる伝説の妖刀。\n侍専用。比類なき威力と命中を誇る。"
                                  , Null)
    })
    ]
