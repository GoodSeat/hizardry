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
amPatternThrow    = EnJp ["throw weapon to"] ["投げつけた"]

items :: Item.DB
items = Map.fromList [
    (ItemID 0, Item.Define {
          Item.name             = "BROKEN ITEM"
        , Item.nameUndetermined = "BROKEN ITEM?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Nothing
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 0
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 0
        , Item.itemInformation  = ("ガラクタ。何の役にも立たない。", Null)
    })
    -- Misc Items
    , (ItemID 1, Item.Define {
          Item.name             = "POTION OF DIOS"
        , Item.nameUndetermined = "POTION?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 112, (100, Item.Lost))
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 100
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = ("傷を癒やす薬。", Null)
    })
    , (ItemID 2, Item.Define {
          Item.name             = "POTION OF LATUMOFIS"
        , Item.nameUndetermined = "POTION?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 143, (100, Item.Lost))
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 300
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 2
        , Item.itemInformation  = ("毒を中和する薬。", Null)
    })
    , (ItemID 3, Item.Define {
          Item.name             = "SCROLL OF KATINO"
        , Item.nameUndetermined = "SCROLL?"
        , Item.itemType         = Item.Misc
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 14, (100, Item.Lost))
        , Item.spEffect         = Nothing
        , Item.attributes       = []
        , Item.equipType        = Nothing
        , Item.valueInShop      = 200
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 1
        , Item.itemInformation  = ("眠りの呪文が記された巻物。", Null)
    })
    -- Weapons
    , (ItemID 10, Item.Define {
          Item.name             = "DAGGER"
        , Item.nameUndetermined = "KNIFE?"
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
        , Item.itemInformation  = ("護身用の短剣。", Null)
    })
    , (ItemID 11, Item.Define {
          Item.name             = "STAFF"
        , Item.nameUndetermined = "STICK?"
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
        , Item.itemInformation  = ("木製の杖。", Null)
    })
    , (ItemID 12, Item.Define {
          Item.name             = "SHORT SWORD"
        , Item.nameUndetermined = "SWORD?"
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
        , Item.itemInformation  = ("小ぶりな剣。", Null)
    })
    , (ItemID 13, Item.Define {
          Item.name             = "LONG SWORD"
        , Item.nameUndetermined = "SWORD?"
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
        , Item.itemInformation  = ("一般的な長剣。", Null)
    })
    , (ItemID 14, Item.Define {
          Item.name             = "MACE"
        , Item.nameUndetermined = "MACE?"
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
        , Item.itemInformation  = ("金属製の槌。", Null)
    })
    , (ItemID 15, Item.Define {
          Item.name             = "FLAIL"
        , Item.nameUndetermined = "MACE?"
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
        , Item.itemInformation  = ("鎖の先に重りがついた武器。", Null)
    })
    , (ItemID 18, Item.Define {
          Item.name             = "KATANA"
        , Item.nameUndetermined = "SWORD?"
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
        , Item.itemInformation  = ("東方の異国で作られた名刀。", Null)
    })
    , (ItemID 20, Item.Define {
          Item.name             = "SWORD OF SLICING"
        , Item.nameUndetermined = "SWORD?"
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
        , Item.itemInformation  = ("鋭い切れ味を持つ上質な剣。", Null)
    })
    , (ItemID 30, Item.Define {
          Item.name             = "MURAMASA BLADE!"
        , Item.nameUndetermined = "SWORD?"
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
        , Item.itemInformation  = ("究極の力を秘めた伝説の刀。サムライにしか扱えない。", Null)
    })
    -- Armor
    , (ItemID 50, Item.Define {
          Item.name             = "ROBES"
        , Item.nameUndetermined = "CLOTH?"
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
        , Item.itemInformation  = ("動きやすい布の服。", Null)
    })
    , (ItemID 51, Item.Define {
          Item.name             = "LEATHER ARMOR"
        , Item.nameUndetermined = "ARMOR?"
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
        , Item.itemInformation  = ("なめし革で作られた鎧。", Null)
    })
    , (ItemID 52, Item.Define {
          Item.name             = "CHAIN MAIL"
        , Item.nameUndetermined = "ARMOR?"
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
        , Item.itemInformation  = ("鎖を編んで作られた鎧。", Null)
    })
    , (ItemID 54, Item.Define {
          Item.name             = "PLATE MAIL"
        , Item.nameUndetermined = "ARMOR?"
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
        , Item.itemInformation  = ("金属の板を組み合わせた堅牢な鎧。", Null)
    })
    , (ItemID 60, Item.Define {
          Item.name             = "PLATE MAIL +1"
        , Item.nameUndetermined = "ARMOR?"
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
        , Item.itemInformation  = ("魔力が込められたプレートメイル。", Null)
    })
    , (ItemID 65, Item.Define {
          Item.name             = "GARB OF LORDS"
        , Item.nameUndetermined = "ARMOR?"
        , Item.itemType         = Item.Equip
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 152, (0, Item.Lost)) -- MADI
        , Item.spEffect         = Nothing
        , Item.attributes       = [Item.Heal 1 True]
        , Item.equipType        = Just $ Item.Armour
                                         Item.EquipBaseAttr { Item.ac = read "-10", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 500000
        , Item.enableToEquip    = Item.Only ["Lord"]
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 10
        , Item.itemInformation  = ("君主のみが装備できる神聖な鎧。\n身につける者の傷を癒やす。", Null)
    })
    -- Shields
    , (ItemID 70, Item.Define {
          Item.name             = "SMALL SHIELD"
        , Item.nameUndetermined = "SHIELD?"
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
        , Item.itemInformation  = ("小型の盾。", Null)
    })
    , (ItemID 71, Item.Define {
          Item.name             = "LARGE SHIELD"
        , Item.nameUndetermined = "SHIELD?"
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
        , Item.itemInformation  = ("大型の盾。", Null)
    })
    -- Helmets
    , (ItemID 80, Item.Define {
          Item.name             = "HELM"
        , Item.nameUndetermined = "HELMET?"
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
        , Item.itemInformation  = ("金属製の兜。", Null)
    })
    -- Gauntlets
    , (ItemID 90, Item.Define {
          Item.name             = "GLOVES"
        , Item.nameUndetermined = "GLOVES?"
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
        , Item.itemInformation  = ("金属製の籠手。", Null)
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
                                         Item.EquipBaseAttr { Item.ac = read "0", Item.st = read "0", Item.at = read "0", Item.resistLabels = [], Item.resistError = [(Poison 0, read "100")], Item.vsEffectLabels = [] }
        , Item.valueInShop      = 2600
        , Item.enableToEquip    = Item.All
        , Item.enableToUse      = Item.All
        , Item.itemLv           = 4
        , Item.itemInformation  = (EnJp "An herbal talisman.\nBlocks poison and casts LATUMOFIS."
                                        "毒を完全に防ぐ護符。\n使うとLATUMOFISを発動する。"
                                  , Null)
    })
    ]
