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
        , Item.usingEffect      = Just (Item.EqSpell $ SpellID 122, (100, Item.Lost))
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
        , Item.itemInformation  = ("君主のみが装備できる神聖な鎧。身につける者の傷を癒やす。", Null)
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
    ]
