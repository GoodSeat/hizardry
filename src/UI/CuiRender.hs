module UI.CuiRender (
      cuiRender
    , cuiRenderWithCursor
    , highlightCursorInText
    , renderWithCache
    , render
    ) where

import PreludeL
import Control.Monad
import Control.Monad.Except (throwError)
import Data.Char (toLower)
import Data.List (delete, isPrefixOf, intersperse, intercalate)
import Data.String (IsString(..))

import Control.CUI
import Engine.GameAuto
import Engine.Utils
import Data.Primitive
import Data.Characters as Character
import Data.World
import Data.Maze
import Data.Maybe (catMaybes, fromJust, isJust, isNothing)
import qualified Data.Map as Map
import qualified Data.Enemies as Enemy
import qualified Data.Items as Item
import UI.CuiRender.DungeonView (dungeonView)
import UI.CuiRender.MapView (MazeInf, mapView, miniMapView, miniMapViewN)

-- ========================================================================

windowW = 75
windowH = 40

debugWindowH = 10

type RenderMethod = Bool    -- ^ visible of debug window.
                 -> Craphic -- ^ target craphic.
                 -> IO ()

render :: RenderMethod
render showDebugWindow = if showDebugWindow then draw (windowW + 2, windowH + 2 + (debugWindowH + 3))
                                            else draw (windowW + 2, windowH + 2)

renderWithCache :: DrawCache -> RenderMethod
renderWithCache cache showDebugWindow = if showDebugWindow then drawWithCache (windowW + 2, windowH + 2 + (debugWindowH + 3)) cache
                                                           else drawWithCache (windowW + 2, windowH + 2) cache

-- ========================================================================

cuiRender :: RenderMethod -> (Maybe PictureInf -> Craphic) -> Scenario -> DisplayIO
cuiRender rm picOf s = cuiRenderWithCursor rm picOf s Nothing

cuiRenderWithCursor :: RenderMethod -> (Maybe PictureInf -> Craphic) -> Scenario -> Maybe MenuOption -> DisplayIO
cuiRenderWithCursor rm picOf s mCur (General d) w =
  let mTxt = applyCursor mCur (toT (messageBox d))
      cTxt = applyCursor mCur (toT (commandBox d))
      fTxt = appendCursorHint mCur (toT (flashBox d)) (toT (messageBox d) ++ toT (commandBox d))
  in rendering rm picOf s mTxt fTxt cTxt Nothing (picture d) (visualEffect d) (hideScene d) w
cuiRenderWithCursor rm picOf s mCur (ShowStatus cid his d) w =
  let mTxt = applyCursor mCur (toT (messageBox d))
      cTxt = applyCursor mCur (toT (commandBox d))
      fTxt = appendCursorHint mCur (toT (flashBox d)) (toT (messageBox d) ++ toT (commandBox d))
  in rendering rm picOf s mTxt fTxt cTxt (Just (cid, his)) (picture d) (visualEffect d) (hideScene d) w
cuiRenderWithCursor rm picOf s _ None w = cuiRender rm picOf s (wait 0 Nothing) w
cuiRenderWithCursor rm _ s _ (ShowMap m trans z mark) w = rm (debugMode w) (mapView (translate (0, -4) (msgBox m) <> frame) (place w) z trans mark (visitHistory w) $ mazeInfZ z s w)
cuiRenderWithCursor rm _ _ _ (SaveGame _ _) w = rm (debugMode w) (flashMsgBox $ choiceLang w $ EnJp "  ** NOW SAVING ... **  " "  ** セーブ中 ... **  ")
cuiRenderWithCursor rm _ _ _ (LoadGame _  ) w = rm (debugMode w) (flashMsgBox $ choiceLang w $ EnJp "  ** NOW LOADING... **  " "  ** ロード中 ... **  ")
cuiRenderWithCursor rm picOf s _ (RequestAiNpc req) w =
  let thinkTxt = choiceLang w $ EnJp (airNpcName req ++ " is thinking...") (airNpcName req ++ "は考えている...")
  in rendering rm picOf s thinkTxt "" "" Nothing (airPic req) noVisualEffect False w
cuiRenderWithCursor _  _ _ _ Exit       _ = return ()
cuiRenderWithCursor rm _ _ _ (Resume _) w = rm (debugMode w) mempty

applyCursor :: Maybe MenuOption -> String -> String
applyCursor Nothing    txt = txt
applyCursor (Just opt) txt = highlightCursorInText (optKey opt) txt

-- | Mark the currently cursor-selected "^K)" or "(^Y/^N)" option in CUI text with a leading ">".
--   Skips numeric range end markers like "~^6)" so party target #6 never jumps into "(^1~^6)".
highlightCursorInText :: String -> String -> String
highlightCursorInText [k] = go
  where
    lk = toLower k
    go [] = []
    go ('~':'^':c:')':rs)     = '~':'^':c:')' : go rs
    go (' ':'^':c:'`':')':rs) | toLower c == lk = '`':'>':'^':c:'`':')':rs
    go ('^':c:'`':')':rs)     | toLower c == lk = '`':'>':'^':c:'`':')':rs
    go (' ':'^':c:')':rs)     | toLower c == lk = '`':'>':'^':c:')':rs
    go ('^':c:')':rs)         | toLower c == lk = '`':'>':'^':c:')':rs
    go ('^':c:'/':rs)         | toLower c == lk = '`':'>':'^':c:'/':rs
    go (x:xs) = x : go xs
highlightCursorInText _ = id

appendCursorHint :: Maybe MenuOption -> String -> String -> String
appendCursorHint Nothing    fTxt _      = fTxt
appendCursorHint (Just opt) fTxt allTxt
  | not (null fTxt) = fTxt
  | hasInlineToken (optKey opt) allTxt = fTxt
  | otherwise = " > [" ++ optKey opt ++ "] " ++ optLabel opt
  where
    hasInlineToken [k] = go (toLower k)
    hasInlineToken _   = const False
    go _ [] = False
    go lk ('~':'^':_:rs) = go lk rs
    go lk ('^':c:'`':')':_) | toLower c == lk = True
    go lk ('^':c:')':_)     | toLower c == lk = True
    go lk ('^':c:'/':_)     | toLower c == lk = True
    go lk (_:xs) = go lk xs

mazeInf :: Scenario -> World -> MazeInf
mazeInf s w = case runGameState s w mazeInf' of (Right m, w') -> m
                                                (Left  _, w') -> ("", Nothing, nihil)
  where
    mazeInf' = do
      z <- thd3 . coordOf <$> currentPosition
      exist <- existMazeInfAt z
      if exist then mazeInfAt z
               else throwError $ "no maze at Z" ++ show z

mazeInfZ :: Int -> Scenario -> World -> MazeInf
mazeInfZ z s w = case runGameState s w mazeInf' of (Right m, w') -> m
                                                   (Left  _, w') -> ("", Nothing, nihil)
  where
    mazeInf' = do
      exist <- existMazeInfAt z
      if exist then mazeInfAt z
               else throwError $ "no maze at Z" ++ show z

nihil :: Maze
nihil = const (Grid (Passage, Passage, Passage, Passage) [])

toT :: Maybe String -> String
toT (Just s) = s
toT Nothing  = ""

-- --------------------------------------------------------------------------

rendering :: RenderMethod
          -> (Maybe PictureInf -> Craphic)
          -> Scenario
          -> String -- ^ message on MessageBox
          -> String -- ^ message on FlashMessageBox
          -> String -- ^ message on CommandBox
          -> Maybe (CharacterID, Maybe [ItemPos]) -- ^ inspection view target, valid item indecies.
          -> Maybe PictureInf
          -> VisualEffect
          -> Bool -- ^ hide background scene (e.g. compendium art view)
          -> World
          -> IO()
rendering rm picOf s mMsg fMsg cMsg cid' picInf ve hideBg w = rm (debugMode w) $
       t1 (if null locationText         then mempty else location locationText)
    <> t1 (if null fMsg                 then mempty else flashMsgBox fMsg)
    <> t1 (if null mMsg' || isJust cid' then mempty else (msgTrans . msgBox') mMsg')
    <> t1 (if null cMsg  || isJust cid' then mempty else cmdBox cMsg )
    <> t1 (if visibleStatusWindow w && not hideStatus then status s w (catMaybes ps) else mempty)
    <> t1 (if visibleGuideWindow w && null mMsg then guide w else mempty)
    <>    (if null cMsg && null mMsg && isNothing picInf then minimapScreen else mempty)
--  <> t1 location (show $ (take 5 . eventFlags) w) -- MEMO:forDebug
    <> t1 (debugWindow $ debugMessage w) -- MEMO:forDebug
    <> t1 (picOf picInf)
    <> t1 statusScene
    <> t1 (applyOff (veFrameOffset ve) frame)
    <> t1 (applyOff (veEnemyOffset ve) (enemyScene picOf s (place w)))
    <> t1 treasureScene
    <> (if hideBg then mempty else t1 (applyOff (veSceneOffset ve) (scene picOf sp (place w) w (partyLight w > 0) (partyLight' w > 0) (thd3 $ mazeInf s w))))
  where
    applyOff (0, 0) = id
    applyOff off    = translate off
    t1    = translate (1, 1)
    sp    = scenarioPictures (scenarioOption s)
    ps    = flip Map.lookup (allCharacters w) <$> party w
    cs    = allCharacters w
    ess   = case place w of InBattle _ ess' -> ess'
                            _               -> []
    isInBattle   = case place w of InBattle _ _ -> True
                                   _            -> False
    isChestOpend = case place w of FindTreasureChest _ True  -> True
                                   _                         -> False
    isOnTreasure = case place w of FindTreasureChest {} -> True
                                   _                    -> False
    treasureScene = case place w of FindTreasureChest _ False -> picOf (Just (Single (picTreasureChestClosed sp)))
                                    FindTreasureChest _ True  -> picOf (Just (Single (picTreasureChestOpened sp)))
                                    _                         -> mempty
    statusScene   = case cid' of Nothing         -> mempty
                                 Just (cid, his) -> statusView s w mMsg cMsg his itemDefOf (cs Map.! cid)
    msgBox' = case place w of Camping _ _ -> msgBoxCamp
                              _           -> msgBox
    mMsg' | not (null mMsg) = mMsg
          | not (null ess)  = unlines $ take 4 $ fmap txtEnemy (zip [1..] ess) ++ repeat "\n"
          | isOnTreasure    = choiceLang w $ EnJp "you found a treasure chest." "宝箱を見つけた。"
          | otherwise       = mMsg
    hideStatus = ((not . null) ess && null cMsg && isNothing cid')
              || (isOnTreasure && (not . null) cMsg || isChestOpend)
              || (isInBattle && null ess)
    txtEnemy (l, es) = let
         e          = head es
         edef       = enemies s Map.! Enemy.id e
         determined = Enemy.determined e
         ename      = choiceLang w $ if determined then Enemy.name edef else Enemy.nameUndetermined edef
         nAll       = show $ length es
         nActive    = show $ length . filter (null . Enemy.statusErrors) $ es
      in show l ++ ") " ++ nAll ++ " " ++ ename ++ replicate (max 1 (43 - len ename)) ' '  ++ " (" ++ nActive ++ ")"
    itemDefOf = (Map.!) (Engine.GameAuto.items s)
    locationText = if isJust cid' then "" else
                   maybe "" id (placeDisplayName (scenarioTownNames (scenarioOption s)) (language (worldOption w)) (place w))
    msgTrans = if null locationText then id else translate (0, 1)

    minimapScreen = case minimapType (worldOption w) of
                      Disable -> mempty
                      Normal  -> miniMapView  (place w) (visitHistory w) (6, 6) True (mazeInf s w)
                      AlwaysN -> miniMapViewN (place w) (visitHistory w) (6, 6) True (mazeInf s w)
                            

enemyScene :: (Maybe PictureInf -> Craphic) -> Scenario -> Place -> Craphic
enemyScene picOf s (InBattle _ (es:_)) =
    let e    = head es
        edef = enemies s Map.! Enemy.id e
    in if Enemy.determined e then picOf (Just $ Enemy.pic edef)
                             else changeSGR 'B' $ picOf (Just $ Enemy.picUndetermined edef)
enemyScene _ _ _ = mempty


visibleStatusWindow :: World -> Bool
visibleStatusWindow w = (statusOn w && inMaze) || showStatusAlways
  where
    inMaze = case place w of InMaze _ -> True
                             _        -> False
    showStatusAlways = case place w of InMaze _          -> False
                                       TrainingGrounds   -> False
                                       TotalAnnihilation -> False
                                       _                 -> True

visibleGuideWindow :: World -> Bool
visibleGuideWindow w = let inMaze = case place w of InMaze _ -> True
                                                    _        -> False
    in guideOn w && inMaze

-- ========================================================================

msgBox :: String -> Craphic
msgBox m = foldl1 (<>) (fmap toText (zip [1..] ls))
        <> rect (8, 5) (61, length ls + 2) (Draw ' ')
  where
    ls = lines m
    toText (n, t) = textSGR (9, 5 + n) (toTextMessage t) (toTextSGR t)

msgBoxCamp :: String -> Craphic
msgBoxCamp m = foldl1 (<>) (fmap toText (zip [1..] ls))
             <> rect (x, y) (lg + 6, length ls + 2) (Draw ' ')
  where
    ls = lines m
    lg = maximum $ len . toTextMessage <$> ls
    x  = (windowW - lg) `div` 2 - 3
    y  = 9
    toText (n, t) = textSGR (x + 1, y + n) (toTextMessage t) (toTextSGR t)


flashMsgBox :: String -> Craphic
flashMsgBox m = foldl1 (<>) (fmap toText (zip [1..] ls))
             <> rect (x, y) (lg + 2, length ls + 2) (Draw ' ')
  where
    ls = lines m
    lg = maximum $ len . toTextMessage <$> ls
    x  = (windowW - lg) `div` 2
    y  = 14
    toText (n, t) = textSGR (x, y + n) (toTextMessage t) (toTextSGR t)

cmdBox :: String -> Craphic
cmdBox m = foldl1 (<>) (fmap toText (zip [1..] ls))
        <> rect (45, 15) (26, h) (Draw ' ')
  where
    ls = lines m
    h  = max 10 $ length ls + 2
    toText (n, t) = textSGR (46, 15 + n) (toTextMessage t) (toTextSGR t)

debugWindow :: [String] -> Craphic
debugWindow ls = if null ls then mempty else
                 addSGR 'y' $ text (2, windowH + 3) "<< Debug Window >>"
                           <> foldl (<>) mempty (fmap toText (zip [1..] $ take h ls))
                           <> rect (1, windowH + 3) (windowW, h + 2) (Draw ' ')
  where
    h = debugWindowH
    toText (n, t) = text (2, windowH + 3 + n) t



toTextMessage :: String -> String
toTextMessage = filter (/= '^') . filter (/= '`')

toTextSGR :: String -> String
toTextSGR = reverse . foldl (\acc t -> if      t == '^' || t == '`'              then t : acc
                                       else if not (null acc) && head acc == '^' then 'W' : tail acc
                                       else if not (null acc) && head acc == '`' then 'B' : tail acc
                                       else                                           replicate (len [t]) '_' ++ acc) []



partyStatus :: String -> Craphic
partyStatus m = foldl1 (<>) (fmap toText (zip [1..] ls))
        <> rect (30, 17) (17, 6) (Draw ' ')
  where
    ls = lines m
    toText (n, t) = text (31, 18 + n) t


status :: Scenario -> World -> [Character] -> Craphic
status s w p = foldl1 (<>) $ fmap toStatusLine (zip [1..] p) ++
                             [text (6, windowH - 6) headerPlaceHolder
                             ,rect (5, windowH - 6) (67, 8) (Draw ' ')]
  where
    headerPlaceHolder =  "#--CHARACTER NAME-------------CLASS-----AC----HITS---STATUS--"
    statusPlaceHolder =  "#  [NAME]                     [CLASS]  [AC]  [HP]  / [STAT]     @"
    toStatusLine (n, c) = let (ac', _) = runGameState s w (acOf $ Left c);
                              ac = case ac' of Right v -> v
                                               _       -> 99
                              sgr | Ash       `elem` statusErrors c = 'w'
                                  | Dead      `elem` statusErrors c = 'r'
                                  | Paralysis `elem` statusErrors c = 'm'
                                  | Sleep     `elem` statusErrors c = 'y'
                                  | hasStatusError c (Poison 0)     = 'g'
                                  | hasStatusError c (Fear 0)       = 'B'
                                  | otherwise                       = ' '
                              sgrs = replicate windowW sgr
                              stxt = choiceLang w $ EnJp (toStatusTextEN $ statusErrorsOf c) (toStatusText $ statusErrorsOf c)
                        in textSGR (6,  windowH - 6 + n)
                                   ( replaceLine "[NAME]"  (name c) (Left 26)
                                   . replaceLine "#"       (show n) (Left 1)
                                   . replaceLine "[CLASS]" (show (alignment c) ++ "-" ++ take 3 (jobID $ job c)) (Left 7)
                                   . replaceLine "[AC]"    (show ac) (Right 4)
                                   . replaceLine "[HP]"    (show $ hp c) (Right 5)
                                   . (if null stxt then replaceLine "[STAT]"  (show $ maxhp c) (Right 6)
                                                   else replaceLine "[STAT]"  stxt             (Left 10))
                                   . replaceLine "@"       (if isLvUp c then "@" else "|") (Left 1)
                                   $ statusPlaceHolder ) sgrs
    isLvUp c = Character.exp c >= Character.totalExpToLv (Character.job c) (Character.lv c + 1)

choiceLang :: World -> LanguageSet a -> a
choiceLang w = switchL' (language $ worldOption w)

statusView :: Scenario -> World -> String -> String -> Maybe [ItemPos] -> (ItemID -> Item.Define)  -> Character -> Craphic
statusView s w msg altContent his itemDefOf c = foldl1 (<>) (fmap toText (zip [1..] $ lines msg))
                                             <> rect (8, 24) (61, 7) (Draw ' ')
                                             <> if null altContent then statusDetailView else spellListView
  where
    his' = case his of Nothing -> toEnum <$> [0..9]
                       Just hs -> hs
    toText (n, t) = textSGR (11, 25 + n) (toTextMessage t) (toTextSGR t)
    spellListView = foldl (<>) mempty (fmap toText' (zip [1..] $ lines altContent)) <> rect (6, 4) (65, 22) (Draw ' ')
      where toText' (n, t) = textSGR (8, 4 + n) (toTextMessage t) (toTextSGR t)
    statusDetailView = translate (5, 4) (fromTextsSGR ' ' (toTextMessage <$> statusDetailText) (toTextSGR <$> statusDetailText))
                    <> rect (6, 4) (65, 22) (Draw ' ')
    stxt = let ss = statusErrorsOf $ removeStatusError (Command "") c
           in choiceLang w $ EnJp (toStatusTextEN ss) (toStatusText ss)
    statusDetailText = replaceText "[Name]"   (lenCut 24 $ name c) (Left 24)
                     . replaceText "[Title]"  (lenCut 58 titleStr) (Left 58)
                     . replaceText "[KAJ]"    (lenCut 22 kaj)      (Left 22)
                     . replaceText "[Item1]"  (itemN 0) (Left inMax)
                     . replaceText "[Item2]"  (itemN 1) (Left inMax)
                     . replaceText "[Item3]"  (itemN 2) (Left inMax)
                     . replaceText "[Item4]"  (itemN 3) (Left inMax)
                     . replaceText "[Item5]"  (itemN 4) (Left inMax)
                     . replaceText "[Item6]"  (itemN 5) (Left inMax)
                     . replaceText "[Item7]"  (itemN 6) (Left inMax)
                     . replaceText "[Item8]"  (itemN 7) (Left inMax)
                     . replaceText "[Item9]"  (itemN 8) (Left inMax)
                     . replaceText "[Item0]"  (itemN 9) (Left inMax)
                     . replaceText "A)#" ((if ItemA `elem` his' then "A)" else "  ") ++ equipMarks !! 0) (Left 3)
                     . replaceText "B)#" ((if ItemB `elem` his' then "B)" else "  ") ++ equipMarks !! 1) (Left 3)
                     . replaceText "C)#" ((if ItemC `elem` his' then "C)" else "  ") ++ equipMarks !! 2) (Left 3)
                     . replaceText "D)#" ((if ItemD `elem` his' then "D)" else "  ") ++ equipMarks !! 3) (Left 3)
                     . replaceText "E)#" ((if ItemE `elem` his' then "E)" else "  ") ++ equipMarks !! 4) (Left 3)
                     . replaceText "F)#" ((if ItemF `elem` his' then "F)" else "  ") ++ equipMarks !! 5) (Left 3)
                     . replaceText "G)#" ((if ItemG `elem` his' then "G)" else "  ") ++ equipMarks !! 6) (Left 3)
                     . replaceText "H)#" ((if ItemH `elem` his' then "H)" else "  ") ++ equipMarks !! 7) (Left 3)
                     . replaceText "I)#" ((if ItemI `elem` his' then "I)" else "  ") ++ equipMarks !! 8) (Left 3)
                     . replaceText "J)#" ((if ItemJ `elem` his' then "J)" else "  ") ++ equipMarks !! 9) (Left 3)
                     . replaceText "[Lv]"    (show $ lvOf c)          (Right 4)
                     . replaceText "[STR]"   (show $ strength st)     (Right 3)
                     . replaceText "[IQ]"    (show $ iq       st)     (Right 3)
                     . replaceText "[PIE]"   (show $ piety    st)     (Right 3)
                     . replaceText "[VIT]"   (show $ vitality st)     (Right 3)
                     . replaceText "[AGI]"   (show $ agility  st)     (Right 3)
                     . replaceText "[LUK]"   (show $ luck     st)     (Right 3)
                     . replaceText "[HP]"    (show $ hp c)            (Right 4)
                     . replaceText "[MxHP]"  (show $ maxhp c)         (Right 4)
                     . replaceText "[Exp]"   (show $ Character.exp c) (Right 8)
                     . replaceText "[Next]"  (show nextExp)           (Right 8)
                     . replaceText "[Gold]"  (show $ gold c)          (Right 8)
                     . replaceText "[Age]"   (show $ age c)           (Right 4)
                     . replaceText "[AC]"    (show $ ac)              (Right 4)
                     . replaceText "[Marks]" (show $ marks c)         (Right 4)
                     . replaceText "[RIPs]"  (show $ rips c)          (Right 4)
                     . replaceText "[Status]" (if null stxt then choiceLang w (EnJp "OK" "正常") else stxt) (Left 11)
                     . replaceText "[MPM]"   (fmtMp (fst $ mp c) (fst $ maxmp c)) (Left 31)
                     . replaceText "[MPP]"   (fmtMp (snd $ mp c) (snd $ maxmp c)) (Left 31)
                     $ statusViewPlaceHolder w
      where
        titleStr = if null (Character.titles c)
                     then ""
                     else choiceLang w (EnJp "Title: " "称号: ") ++ intercalate " / " (Character.titles c)
        nextExp = max 0 (Character.totalExpToLv (Character.job c) (Character.lv c + 1) - Character.exp c)
        alignStr = case alignment c of
                     Character.G -> choiceLang w (EnJp "G" "善")
                     Character.N -> choiceLang w (EnJp "N" "中")
                     Character.E -> choiceLang w (EnJp "E" "悪")
        kaj = choiceLang w (raceName $ race c) ++ " " ++ alignStr ++ "-" ++ choiceLang w (jobName $ job c)
        fmtMp cur mx =
          let c7 = take 7 (cur ++ repeat 0)
              m7 = take 7 (mx  ++ repeat 0)
          in intercalate "/" (show <$> c7) ++ " (" ++ intercalate "/" (show <$> m7) ++ ")"
        (ac', _) = runGameState s w (acOf $ Left c)
        ac = case ac' of Right v -> v
                         _       -> 99
        (st', _) = runGameState s w (paramOf $ Left c)
        st = case st' of Right v -> v
                         _       -> emptyParam
        inMax = 24 -- maximum length of item name
        items' = ((\(ItemInf id identified) -> if identified then Item.name (itemDefOf id) else Item.nameUndetermined (itemDefOf id))
                  <$> Character.items c) ++ repeat (fromString "")
        itemN n = let nam = lenCut inMax $ choiceLang w (items' !! n)
                  in if toEnum n `elem` his' then nam else '`' : intersperse '`' (nam ++ replicate (inMax - len nam) ' ')
        equipMarks = me (Character.items c) (Character.equips c)
          where me (i@(ItemInf id identified):is) eqs
                    | i `elem` eqs                                            = "*" : me is (delete i eqs)
                    | identified && not (c `Character.canEquip` itemDefOf id) = "#" : me is eqs
                    | otherwise                                               = " " : me is eqs
                me [] _ = repeat " "


replaceText :: String -> String -> Either Int Int -> [String] -> [String]
replaceText src dst align ls = replaceLine src dst align <$> ls

replaceLine :: String -> String -> Either Int Int -> String -> String
replaceLine src dst align = rep src' dst''
  where
    dstT   = toTextMessage dst
    alignR = case align of Left  _ -> False
                           Right _ -> True
    tl     = case align of Left  i -> i
                           Right i -> i
    dstT'  = fill (tl - len dstT) dstT alignR
    dst'   = fill (tl - len dstT) dst  alignR
    n'     = max (len src) (len dstT')
    dst''  = fill (n' - len dstT') dst' False
    src'   = fill (n' - len src  ) src   False
    fill n s toL
      | n <= 0    = s
      | otherwise = if toL then ' ' : fill (n - 1) s toL else fill (n - 1) s toL ++ " "

rep :: String -> String -> String -> String
rep _   _  [] = []
rep src dst s = if src `isPrefixOf` s then dst ++ rep src dst (drop (len src) s) else head s : rep src dst (tail s)


statusViewPlaceHolder w = choiceLang w $ EnJp statusViewPlaceHolderENG statusViewPlaceHolderJPN

statusViewPlaceHolderENG =
  ["                                                                 "  --   1
  ,"    [Name]                    Lv [Lv]   [KAJ]                    "  --   2
  ,"    [Title]                                                      "  --   3
  ,"                         HP : [HP]/[MxHP]   Status : [Status]    "  --   4
  ,"      STR :[STR]                                                 "  --   5
  ,"       IQ :[IQ]         Exp : [Exp]            Age : [Age]       "  --   6
  ,"      PIE :[PIE]       Next : [Next]            AC : [AC]        "  --   7
  ,"      VIT :[VIT]       Gold : [Gold]         Marks : [Marks]     "  --   8
  ,"      AGI :[AGI]                              RIPs : [RIPs]      "  --   9
  ,"      LUK :[LUK]                                                 "  --   10
  ,"                         Spell M:[MPM]                           "  --   11
  ,"                               P:[MPP]                           "  --   12
  ,"                                                                 "  --   13
  ,"    A)#[Item1]                    F)#[Item6]                     "  --   14
  ,"    B)#[Item2]                    G)#[Item7]                     "  --   15
  ,"    C)#[Item3]                    H)#[Item8]                     "  --   16
  ,"    D)#[Item4]                    I)#[Item9]                     "  --   17
  ,"    E)#[Item5]                    J)#[Item0]                     "  --   18
  ]
--  12345678901234567890123456789012345678901234567890123456789012345
--           1         2         3         4         5         6      

statusViewPlaceHolderJPN =
  ["                                                                 "  --   1
  ,"    [Name]                    Lv [Lv]   [KAJ]                    "  --   2
  ,"    [Title]                                                      "  --   3
  ,"                         HP : [HP]/[MxHP]     状態 : [Status]    "  --   4
  ,"         力:[STR]                                                "  --   5
  ,"       知恵:[IQ]       経験値 : [Exp]         年齢 : [Age]       "  --   6
  ,"     信仰心:[PIE]  次のLvまで : [Next]          AC : [AC]        "  --   7
  ,"       体力:[VIT]      所持金 : [Gold]      討伐数 : [Marks]     "  --   8
  ,"     素早さ:[AGI]                           死亡数 : [RIPs]      "  --   9
  ,"   運の良さ:[LUK]                                                "  --   10
  ,"                         呪文 魔:[MPM]                           "  --   11
  ,"                              僧:[MPP]                           "  --   12
  ,"                                                                 "  --   13
  ,"    A)#[Item1]                    F)#[Item6]                     "  --   14
  ,"    B)#[Item2]                    G)#[Item7]                     "  --   15
  ,"    C)#[Item3]                    H)#[Item8]                     "  --   16
  ,"    D)#[Item4]                    I)#[Item9]                     "  --   17
  ,"    E)#[Item5]                    J)#[Item0]                     "  --   18
  ]
--  12345678901234567890123456789012345678901234567890123456789012345
--           1         2         3         4         5         6      


scene :: (Maybe PictureInf -> Craphic)
      -> ScenarioPictures
      -> Place
      -> World
      -> Bool       -- ^ light effect.
      -> Bool       -- ^ super light effect.
      -> Maze
      -> Craphic
scene _     _  (InMaze p)              w onLight superLight = dungeonView p w onLight superLight True
scene _     _  (InBattle p _)          w onLight superLight = dungeonView p w onLight superLight False
scene _     _  (FindTreasureChest p _) w onLight superLight = dungeonView p w onLight superLight False
scene _     _  (Camping p _)           w onLight superLight = do
          let txtL = choiceLang w $ EnJp "    Light" "    明かり"
          msg <- const $ if onLight || superLight then partyStatus txtL else mempty
          d   <- dungeonView p w onLight superLight False
          return $ msg <> d
scene picOf sp InCastle                _ _       _          = const $ translate (0, 2) (picOf (Just (Single (picCastle sp))))
scene picOf sp Tavern                  _ _       _          = const $ translate (1, 2) (picOf (Just (Single (picTavern sp))))
scene picOf sp Inn                     _ _       _          = const $ translate (1, 2) (picOf (Just (Single (picInn sp))))
scene picOf sp TradingPost             _ _       _          = const $ translate (1, 2) (picOf (Just (Single (picTradingPost sp))))
scene picOf sp Temple                  _ _       _          = const $ translate (1, 2) (picOf (Just (Single (picTemple sp))))
scene picOf sp InEdgeOfTown            _ _       _          = const $ translate (1, 2) (picOf (Just (Single (picEdgeOfTown sp))))
scene picOf sp EnteringMaze            w onLight superLight = scene picOf sp InEdgeOfTown w onLight superLight
scene picOf sp TrainingGrounds         _ _       _          = const $ translate (1, 4) (picOf (Just (Single (picTrainingGrounds sp))))
scene picOf sp TotalAnnihilation       _ _       _          = const $ translate (1, 4) (picOf (Just (Single (picAnnihilation sp))))

-- ========================================================================

frame :: Craphic
frame = fromTexts '*' $
  ["                                                                             "  --   1
  ," +-----------------------------------------------------------------------+   "  --   2
  ," |***********************************************************************|   "  --   3
  ," |***********************************************************************|   "  --   4
  ," |***********************************************************************|   "  --   5
  ," |***********************************************************************|   "  --   6
  ," |***********************************************************************|   "  --   7
  ," |***********************************************************************|   "  --   8
  ," |***********************************************************************|   "  --   9
  ," |***********************************************************************|   "  --  10
  ," |***********************************************************************|   "  --  11
  ," |***********************************************************************|   "  --  12
  ," |***********************************************************************|   "  --  13
  ," |***********************************************************************|   "  --  14
  ," |***********************************************************************|   "  --  15
  ," |***********************************************************************|   "  --  16
  ," |***********************************************************************|   "  --  17
  ," |***********************************************************************|   "  --  18
  ," |***********************************************************************|   "  --  19
  ," |***********************************************************************|   "  --  20
  ," |***********************************************************************|   "  --  21
  ," |***********************************************************************|   "  --  22
  ," |***********************************************************************|   "  --  23
  ," |***********************************************************************|   "  --  24
  ," |***********************************************************************|   "  --  25
  ," |***********************************************************************|   "  --  26
  ," |***********************************************************************|   "  --  27
  ," |***********************************************************************|   "  --  28
  ," |***********************************************************************|   "  --  29
  ," |***********************************************************************|   "  --  30
  ," |***********************************************************************|   "  --  31
  ," |***********************************************************************|   "  --  32
  ," |***********************************************************************|   "  --  33
  ," |***********************************************************************|   "  --  34
  ," |***********************************************************************|   "  --  35
  ," |***********************************************************************|   "  --  36
  ," |***********************************************************************|   "  --  37
  ," |***********************************************************************|   "  --  38
  ," +-----------------------------------------------------------------------+   "  --  39
  ,"                                                                             "  --  40
  ,"                                                                             "  --  41
  ,"                                                                             "] --  42
  ++
  replicate 20 "                                                                             "

guide :: World -> Craphic
guide w = choiceLang w $ EnJp guideENG guideJPN

guideENG = fromTextsSGR '*'
  ["*********+-------------------------------------------------------+********"  --  1
  ,"*********|   C)AMP  S)TATUS  I)NSPECT  Q)UIT  O)FF   A-W-D   K   |********"  --  2
  ,"*********+-------------------------------------------------------+********"] --  3
--------------------------------------------------------------------------------
  ["                                                                          "  --  1
  ,"             W      W        W         W      W      W W W   W            "  --  2
  ,"                                                                          "] --  3
guideJPN = fromTextsSGR '*'
  ["********+---------------------------------------------------------+*******"  --  1
  ,"********| C)キャンプ S)ステータス I)調査 Q)中断 O)非表示  A-W-D K |*******"  --  2
  ,"********+---------------------------------------------------------+*******"] --  3
--------------------------------------------------------------------------------
  ["                                                                          "  --  1
  ,"             W      W        W         W      W      W W W   W            "  --  2
  ,"                                                                          "] --  3

location :: String -> Craphic
location l = text (16 + (43 - len l ) `div` 2, 4) l <> fromTexts '*'
  ["**************************************************************************"  --  1
  ,"**************************************************************************"  --  2
  ,"***************+-------------------------------------------+**************"  --  3
  ,"***************|                                           |**************"  --  4
  ,"***************+-------------------------------------------+**************"] --  5
