{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import PreludeL
import Data.Version (showVersion, versionBranch)
import Paths_hizardry (version)

import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (getChar, hSetBuffering, stdin, stdout, BufferMode(..), hReady, hFlush, hGetEncoding, hSetEncoding, mkTextEncoding, TextEncoding, hIsTerminalDevice)
import System.Directory (doesFileExist, removeFile, createDirectoryIfMissing, listDirectory)
import System.Console.ANSI (clearScreen, clearLine, hideCursor, showCursor, setCursorPosition, cursorUp)
import System.Random (randomIO)
import Control.Exception (try, SomeException(..), AsyncException(UserInterrupt), throwIO, bracket_, finally)
#ifdef mingw32_HOST_OS
import Foreign.C.Types (CInt(..), CUShort(..))
#endif
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Monad (void, when, forM)
import qualified Data.Map as Map
import Data.Maybe (maybe)
import Data.List (isSuffixOf, intersperse, isInfixOf, findIndex)
import Data.Char (ord, chr, toLower)
import Data.IORef (IORef, newIORef, readIORef, modifyIORef, writeIORef)
import Text.Read (readMaybe)
import qualified Data.Bits as Bits

import Engine.GameAuto
import Engine.InCastle (inCastle)
import Engine.InEdgeOfTown (inEdgeOfTown)
import Data.World (World(..), Place(..), UIMode(..), InputMode(..), WorldOption(..), place, initWorld, Seed, switchBGM)
import Data.SaveData (saveWorldJson, loadWorldJson)
import Data.Manifest (emptyAssetManifest, defaultAudioManifest, resolveAudioBgm, resolveAudioSe)
import Data.ScenarioPack (defaultPackKey, packDirectoryToHizpack)
import Data.ScenarioLoader (LoadedScenario(..), loadScenarioFromPath, resolveScenarioPic)
import Data.ScenarioExporter (exportScenarioToDirectory)
import Data.PlayEvent

import Control.CUI
import Control.Sound (playBGM, stopBGM)
import UI.Bridge (BridgeConfig(..), BridgeScenarioData(..), runUiBridge)
import UI.CuiRender (cuiRender, cuiRenderWithCursor, renderWithCache)
import UI.SoundControl

import qualified Scenario1.Home as Scenario

-- note
-- * classic secret door
-- * other spells
-- * other events
-- * make backup data / load backup data
-- * reset data(=delete auto save data, and reload).
--
-- * item encyclopedia
-- * enemy encyclopedia

-- * scenario parser, save data parser.
-- *   hashable-1.4.1.0 [Data.Hashable] hash:: a -> Int
-- *   zip compression with secret keyword. using another exe? deflate?

inputLogPath = "rtsd.iks" -- path of "real time save data(input keys)"
backupDirectory = "savedata"

crypt :: IORef Int -> String -> String -> IO String
crypt indx key text = if null key then return text else do
    n <- readIORef indx
    modifyIORef indx (+ length text)
    return $ crypt' (drop n $ cycle key) text

crypt' :: String -> String -> String
crypt' key text = zipWith (\c k -> chr $ ord c `Bits.xor` ord k) text (cycle key)

-- | Enable safe transliteration fallback when running under CP932 (Shift-JIS)
-- so unencodable Unicode characters never crash stdout, while keeping both
-- Shift-JIS (cmd.exe) and UTF-8 (chcp 65001 / Windows Terminal) working cleanly.
initConsoleEncoding :: IO ()
initConsoleEncoding = do
    menc <- hGetEncoding stdout
    case menc of
      Just enc -> do
        let name = show enc
            low  = map toLower name
        when (not ("utf" `isInfixOf` low) && not ("65001" `isInfixOf` low) && not ("//" `isInfixOf` low)) $ do
          res <- try (mkTextEncoding (name ++ "//TRANSLIT")) :: IO (Either SomeException TextEncoding)
          case res of
            Right enc' -> hSetEncoding stdout enc'
            Left  _    -> return ()
      Nothing -> return ()

main :: IO ()
main = do
  initConsoleEncoding
  args <- getArgs
  case args of
    ["--pack", srcDir, dstPath] -> do
      res <- packDirectoryToHizpack defaultPackKey srcDir dstPath
      case res of
        Left err -> putStrLn ("Pack failed: " ++ err) >> exitFailure
        Right n  -> putStrLn ("Packed " ++ show n ++ " files into " ++ dstPath) >> exitSuccess
    ["--pack", srcDir, dstPath, key] -> do
      res <- packDirectoryToHizpack key srcDir dstPath
      case res of
        Left err -> putStrLn ("Pack failed: " ++ err) >> exitFailure
        Right n  -> putStrLn ("Packed " ++ show n ++ " files into " ++ dstPath) >> exitSuccess
    ["--validate", scPath] -> do
      res <- loadScenarioFromPath inCastle defaultPackKey scPath
      case res of
        Left err -> putStrLn ("Validation failed: " ++ err) >> exitFailure
        Right ls -> do
          putStrLn ("Loaded scenario: " ++ scenarioName (loadedScenario ls))
          if null (loadedWarnings ls)
            then putStrLn "Validation OK (0 warnings)." >> exitSuccess
            else mapM_ (\w -> putStrLn ("  WARNING: " ++ w)) (loadedWarnings ls) >> exitSuccess
    ["--export-scenario1", outDir] -> do
      (is, iw) <- Scenario.initScenario
      exportScenarioToDirectory outDir is iw
        (Scenario.scenario1ExportMazeSpecs is)
        Scenario.scenario1AssetManifest
        Scenario.scenario1AudioManifest
      putStrLn ("Exported EchoesOfTheEndless to " ++ outDir) >> exitSuccess
    _ | "--ui-bridge" `elem` args -> runBridgeMode args
      | otherwise                 -> runApp args

runBridgeMode :: [String] -> IO ()
runBridgeMode args = do
  let mScPath = parseScenarioArg args
      packKey = parseKeyArg args
  runUiBridge BridgeConfig
    { bcInitScenario = case mScPath of
        Nothing -> do
          (is, iw) <- Scenario.initScenario
          let s' = initScenario is inCastle
              s0 = Scenario.modScenario s'
          return BridgeScenarioData
            { bsdScenario      = s0
            , bsdInitWorld     = iw
            , bsdAssetManifest = Scenario.scenario1AssetManifest
            , bsdAudioManifest = Scenario.scenario1AudioManifest
            , bsdPackStore     = Nothing
            , bsdPictureAAs    = Map.empty
            }
        Just scPath -> do
          res <- loadScenarioFromPath inCastle packKey scPath
          case res of
            Left err -> error ("Failed to load external scenario: " ++ err)
            Right ls -> return BridgeScenarioData
              { bsdScenario      = loadedScenario ls
              , bsdInitWorld     = loadedInitWorld ls
              , bsdAssetManifest = loadedAssetManifest ls
              , bsdAudioManifest = loadedAudioManifest ls
              , bsdPackStore     = Just (loadedPackStore ls)
              , bsdPictureAAs    = loadedPictureAAs ls
              }
    , bcPicOf        = Scenario.pic
    , bcScenarioPath = mScPath
    , bcSaveDir      = backupDirectory
    , bcServerVer    = showVersion version
    }

parseScenarioArg :: [String] -> Maybe FilePath
parseScenarioArg ("--scenario" : p : _) = Just p
parseScenarioArg (_ : rest)             = parseScenarioArg rest
parseScenarioArg []                     = Nothing

parseKeyArg :: [String] -> String
parseKeyArg ("--key" : k : _) = k
parseKeyArg (_ : rest)        = parseKeyArg rest
parseKeyArg []                = defaultPackKey

runApp :: [String] -> IO ()
runApp args =
  bracket_ initSound quitSound $ do
--  let seed0 = 0
    seed0 <- randomIO

    (s, iw, picFn, seFn, bgmFn) <- case parseScenarioArg args of
      Nothing -> do
        (is, iw0) <- Scenario.initScenario
        let s' = initScenario is inCastle
            s0 = Scenario.modScenario s'
        return (s0, iw0, maybe mempty Scenario.pic, Scenario.seOf, Scenario.bgmOf)
      Just scPath -> do
        res <- loadScenarioFromPath inCastle (parseKeyArg args) scPath
        case res of
          Left err -> putStrLn ("Failed to load external scenario: " ++ err) >> exitFailure
          Right ls -> return
            ( loadedScenario ls
            , loadedInitWorld ls
            , resolveScenarioPic (loadedPictureAAs ls) Scenario.pic
            , resolveAudioSe  (loadedAudioManifest ls) defaultAudioManifest
            , resolveAudioBgm (loadedAudioManifest ls) defaultAudioManifest
            )
    let w0 = initWorld iw seed0 True

    let currentVersion  = versionBranch version -- if isn't match with major/minor/build version, invalid save data.
        currentVersionS = scenarioVersion s     -- if isn't match with major/minor/build version, invalid save data.

    -- restore from save data.
    infData0 <- findData s 0
    (wOrg, seedOrg, canLoad) <- case infData0 of
        Nothing        -> return (w0, seed0, False)
        Just (path, _) -> do
            res <- loadWorldJson (saveContextOf s) path
            case res of Right ws -> return (fst ws, snd ws, True)
                        Left  _  -> return (w0, seed0, False)

    -- restore from input log.
    existInputLog <- doesFileExist inputLogPath
    indx <- newIORef 0
--  let ekey = encKey s
    let ekey = ""
    
    (runOrg, canResume) <- if not existInputLog then return (runGame, True) else do
        c  <- readFile inputLogPath
        ls <- lines <$> crypt indx ekey c
        if length ls > 3 &&
           (take 3 <$> (readMaybe (ls !! 0) :: Maybe [Int])) == Just (take 3 currentVersion)  &&  -- 1:check app version.
           (take 3 <$> (readMaybe (ls !! 1) :: Maybe [Int])) == Just (take 3 currentVersionS) &&  -- 2:check scenario version.
           (readMaybe (ls !! 2) :: Maybe Int) == Just seedOrg                                     -- 3:check if seed is match.
        then do
          let is  = read <$> filter (not . null) (drop 3 ls)
              is' = foldl (\acc i -> if i == Abort then tail acc else i:acc) [] is
          return (loadGame (reverse is'), True)
        else
          return (runGame, False)

    -- show title
    when (switchBGM $ worldOption wOrg) $ playBGM "res/openingTitle.mp3"
    startOp <- title (scenarioName s) canLoad canResume
    stopBGM
    case startOp of
      Nothing -> return ()
      Just op -> do
        let resetInputLog sd = writeIORef indx 0 >> (writeFile inputLogPath =<< crypt indx ekey (
                                show currentVersion  ++ "\n"    -- 1:save app version.
                             ++ show currentVersionS ++ "\n"    -- 2:save scenario version.
                             ++ show sd ++ "\n"                 -- 3:save seed for check data.
                            ))
        
        let (w, seed) | op == NewGame = (w0  , seed0  )
                      | otherwise     = (wOrg, seedOrg)
        let run | op == ResumeGame = runOrg
                | otherwise        = runGame

        when (op /= ResumeGame) (resetInputLog seed)

        let start | place w == InEdgeOfTown = inEdgeOfTown
                  | otherwise               = inCastle
                 
        -- setting for CUI
        cacheSound <- newIORef (EnteringMaze, "")
        lastFrameRef <- newIORef (Nothing :: Maybe (Event, World))
        let picOf = picFn
            seOf  = seFn
            bgmOf = bgmFn
        drawCache <- newDrawCache
        let renderMethod = renderWithCache drawCache
            displayWith  = cuiRenderWithCursor renderMethod picOf s
            display' e w = do
              writeIORef lastFrameRef (Just (e, w))
              playSound cacheSound seOf bgmOf e w
              setCursorPosition 0 0
              let mInitCur = initialCursorOpt s e w
              displayWith mInitCur e w
        let cmd = getKey indx ekey (clearCache drawCache) s lastFrameRef (\mOpt e w -> setCursorPosition 0 0 >> displayWith mOpt e w >> hFlush stdout)

        clearScreen
        hideCursor
        w' <- run display' cmd updateBackUpList (savingGame resetInputLog) (loadingGame resetInputLog) s w start
        showCursor

        appendFile inputLogPath =<< crypt indx ekey (show Abort ++ "\n")

-- ==========================================================================

nameOfData :: String -> Scenario -> Int -> String
nameOfData tag s slot = tag ++ "_" ++ scenarioName s ++ "." ++ show slot

pathOfData :: String -> Scenario -> Int -> FilePath
pathOfData tag s slot = backupDirectory ++ "/" ++ nameOfData tag s slot

findData :: Scenario -> Int -> IO (Maybe (FilePath, String))
findData s slot = do
    createDirectoryIfMissing True backupDirectory
    ls <- listDirectory backupDirectory
    let ns = filter (isSuffixOf $ nameOfData "" s slot) ls
    return $ if null ns then Nothing else let n = head ns in
        Just ( backupDirectory ++ "/" ++ n, take (length n - length (nameOfData "" s slot)) n)

updateBackUpList :: UpdateBackUpList
updateBackUpList s = do
    createDirectoryIfMissing True backupDirectory
    forM [1..9] $ \slot -> do
        dat <- findData s slot
        return $ case dat of Nothing     -> ""
                             Just (_, n) -> n

savingGame :: (Seed -> IO ()) -> SavingGame
savingGame resetInputLog slot tag s w = do
    dat <- findData s slot
    case dat of Nothing        -> return ()
                Just (path, _) -> removeFile path
    (w', sed) <- saveWorldJson (saveContextOf s) w (pathOfData tag s slot)
    resetInputLog sed
    return (Just w')
  where tag' = if null tag then "data" ++ show slot else tag

loadingGame :: (Seed -> IO ()) -> LoadingGame
loadingGame resetInputLog slot s = do
    dat <- findData s slot
    case dat of
      Nothing -> return Nothing
      Just (path, _) -> do
        res <- loadWorldJson (saveContextOf s) path
        case res of Right (w, sed) -> resetInputLog sed >> return (Just w)
                    Left  _        -> return Nothing

-- ==========================================================================
-- Cross-Platform Console Key Reader (Windows _getwch FFI + ANSI fallback)
-- ==========================================================================

data ConsoleKey
  = KeyUp
  | KeyDown
  | KeyLeft
  | KeyRight
  | KeyEnter
  | KeyEsc
  | KeyChar !Char
  deriving (Eq, Show)

#ifdef mingw32_HOST_OS
foreign import ccall safe   "_getwch" c_getwch :: IO CUShort
foreign import ccall unsafe "_kbhit"  c_kbhit  :: IO CInt

readWinConsoleKey :: IO ConsoleKey
readWinConsoleKey = do
  w <- c_getwch
  let code = fromIntegral w :: Int
  case code of
    0   -> readWinExt
    224 -> readWinExt
    3   -> throwIO UserInterrupt
    13  -> return KeyEnter
    10  -> return KeyEnter
    27  -> return KeyEsc
    _   -> return (KeyChar (chr code))
  where
    readWinExt = do
      w2 <- c_getwch
      case (fromIntegral w2 :: Int) of
        72 -> return KeyUp     -- 0x48 ('H')
        80 -> return KeyDown   -- 0x50 ('P')
        75 -> return KeyLeft   -- 0x4B ('K')
        77 -> return KeyRight  -- 0x4D ('M')
        _  -> readWinConsoleKey
#endif

readAnsiKey :: IO ConsoleKey
readAnsiKey = do
  x <- getChar
  case x of
    '\r' -> return KeyEnter
    '\n' -> return KeyEnter
    '\ESC' -> do
      hasNext <- hReady stdin
      if not hasNext
        then return KeyEsc
        else do
          c1 <- getChar
          if c1 == '[' || c1 == 'O'
            then do
              c2 <- getChar
              case c2 of
                'A' -> return KeyUp
                'B' -> return KeyDown
                'D' -> return KeyLeft
                'C' -> return KeyRight
                _   -> readAnsiKey
            else return KeyEsc
    '\224' -> do
      hasNext <- hReady stdin
      if not hasNext
        then readAnsiKey
        else do
          c2 <- getChar
          case c2 of
            'H' -> return KeyUp
            'P' -> return KeyDown
            'K' -> return KeyLeft
            'M' -> return KeyRight
            _   -> readAnsiKey
    _ -> return (KeyChar x)

readConsoleKey :: IO ConsoleKey
readConsoleKey = do
#ifdef mingw32_HOST_OS
  isTty <- hIsTerminalDevice stdin
  if isTty
    then readWinConsoleKey
    else readAnsiKey
#else
  readAnsiKey
#endif

-- ==========================================================================

activeMenuOptions :: Scenario -> Event -> World -> [MenuOption]
activeMenuOptions s e w =
  let caps = scenarioCapabilities (scenarioOption s)
      mode = resolveInputMode caps [DirectKey, CursorMenu] (preferredInput (worldOption w))
  in if mode /= CursorMenu then []
     else case eventDisplay e of
            Just d
              | not (needPhrase d)
              , promptMode d == PromptMenu
                  || (promptMode d == PromptWait && maybe False (< 0) (waitTime d)) ->
                  filter optEnabled (menuOptions d)
            _ -> []

initialCursorIndex :: [MenuOption] -> Int
initialCursorIndex opts = fromMaybe 0 (findIndex optDefault opts)
  where fromMaybe def = maybe def id

initialCursorOpt :: Scenario -> Event -> World -> Maybe MenuOption
initialCursorOpt s e w =
  case activeMenuOptions s e w of
    []   -> Nothing
    opts -> Just (opts !! initialCursorIndex opts)

getKey :: IORef Int
       -> String
       -> IO ()
       -> Scenario
       -> IORef (Maybe (Event, World))
       -> (Maybe MenuOption -> Event -> World -> IO ())
       -> InputIO
getKey indx encKey refresh s lastFrameRef redrawWithCursor itype = do
    i <- getKey' itype
    appendFile inputLogPath =<< crypt indx encKey (show i ++ "\n")
    return i
  where
    getKey' SingleKey = do
        hSetBuffering stdin NoBuffering
        mFrame <- readIORef lastFrameRef
        case mFrame of
          Just (ev, w) ->
            let opts = activeMenuOptions s ev w
            in if null opts
                 then readRawSingle
                 else cursorLoop ev w opts (initialCursorIndex opts)
          Nothing -> readRawSingle
    getKey' SequenceKey = do
        hSetBuffering stdin LineBuffering
        showCursor
        let mod s' = let s'' = filter (/= '\n') . filter (/= '\r') $ s' in if s'' == "" then "\n" else s''
        (Key . mod <$> getLine) <* (cursorUp 1 >> clearLine >> hideCursor >> refresh)
    getKey' (WaitClock n)
      | n > 0     = race (threadDelay $ n * 1000) ignoreKey >> return Clock
      | otherwise = do
          x <- race (threadDelay $ n * (-1000)) waitKey
          case x of
            Left  _ -> return Clock
            Right c
              | c == '\r' || c == '\n' -> do
                  mFrame <- readIORef lastFrameRef
                  case mFrame >>= \(ev, w) -> case activeMenuOptions s ev w of
                                                []   -> Nothing
                                                opts -> Just (optKey (opts !! initialCursorIndex opts)) of
                    Just k  -> return (Key k)
                    Nothing -> return (Key [c])
              | otherwise -> return (Key [c])

    readRawSingle = do
        ck <- readConsoleKey
        case ck of
          KeyEsc    -> refresh >> return (Key "\ESC")
          KeyEnter  -> return (Key "\n")
          KeyUp     -> return (Key "w")
          KeyDown   -> return (Key "s")
          KeyLeft   -> return (Key "a")
          KeyRight  -> return (Key "d")
          KeyChar c -> return (Key [c])

    -- Cursor selection loop: Up/Down/Left/Right moves cursor, Enter confirms
    -- selected optKey, while any direct shortcut key still works immediately!
    cursorLoop ev w opts idx = do
        ck <- readConsoleKey
        let n = length opts
        case ck of
          KeyEnter  -> return $ Key (optKey (opts !! idx))
          KeyEsc    -> refresh >> return (Key "\ESC")
          KeyUp     -> stepCursor ev w opts ((idx - 1 + n) `mod` n)
          KeyLeft   -> stepCursor ev w opts ((idx - 1 + n) `mod` n)
          KeyDown   -> stepCursor ev w opts ((idx + 1) `mod` n)
          KeyRight  -> stepCursor ev w opts ((idx + 1) `mod` n)
          KeyChar c -> return $ Key [c]

    stepCursor ev w opts newIdx = do
        redrawWithCursor (Just (opts !! newIdx)) ev w
        cursorLoop ev w opts newIdx

waitKey :: IO Char
waitKey = do
#ifdef mingw32_HOST_OS
    isTty <- hIsTerminalDevice stdin
    if isTty
      then waitWinKey
      else waitStdKey
#else
    waitStdKey
#endif
  where
    waitStdKey = do
      hSetBuffering stdin NoBuffering
      buf <- hReady stdin
      if buf then getChar
             else threadDelay 50000 >> waitStdKey
#ifdef mingw32_HOST_OS
    waitWinKey = do
      hit <- c_kbhit
      if hit /= 0
        then do
          w <- c_getwch
          let code = fromIntegral w :: Int
          when (code == 0 || code == 224) (void c_getwch)
          if code == 3
            then throwIO UserInterrupt
            else return (if code == 0 || code == 224 then ' ' else chr code)
        else threadDelay 50000 >> waitWinKey
#endif

ignoreKey :: IO ()
ignoreKey = do
#ifdef mingw32_HOST_OS
    isTty <- hIsTerminalDevice stdin
    if isTty
      then ignoreWinKey
      else ignoreStdKey
#else
    ignoreStdKey
#endif
  where
    ignoreStdKey = do
      hSetBuffering stdin NoBuffering
      buf <- hReady stdin
      when buf $ void getChar
      threadDelay 50000 >> ignoreStdKey
#ifdef mingw32_HOST_OS
    ignoreWinKey = do
      hit <- c_kbhit
      when (hit /= 0) $ do
        w <- c_getwch
        let code = fromIntegral w :: Int
        when (code == 0 || code == 224) (void c_getwch)
        when (code == 3) (throwIO UserInterrupt)
      threadDelay 50000 >> ignoreWinKey
#endif

-- ==========================================================================

data GameStart = NewGame | Loading | ResumeGame deriving Eq

title :: String -> Bool -> Bool -> IO (Maybe GameStart) -- ^ resume or not
title name canLoad canResume = do
    clearScreen
    hideCursor
    setCursorPosition 0 0
    draw (90, 40) (title' name canLoad canResume)
    hSetBuffering stdin NoBuffering
    ask
  where
    ask = do
      ck <- readConsoleKey
      case ck of
        KeyChar c | toLower c == 'r' && canResume -> showCursor >> return (Just ResumeGame)
        KeyChar c | toLower c == 'l' && canLoad   -> checkLoad name canLoad canResume
        KeyChar c | toLower c == 'n'              -> checkNew  name canLoad canResume
        KeyChar c | toLower c == 'q'              -> showCursor >> return Nothing
        _                                         -> ask

checkLoad :: String -> Bool -> Bool -> IO (Maybe GameStart)
checkLoad name canLoad canResume =
    if not canResume then showCursor >> return (Just Loading)
    else do
      setCursorPosition 0 0
      draw (90, 40) (inform <> title' name canLoad canResume)
      ask
  where
    inform =  text (17,31) "オートセーブのデータを読み込むと、継続データは失われます。"
           <> text (17,32) "           よろしいですか？  ( Y / N )                    "
           <> rect (15,29) (63,  6) (Draw ' ')
    ask = do
      ck <- readConsoleKey
      case ck of
        KeyChar c | toLower c == 'y' -> showCursor >> return (Just Loading)
        KeyChar c | toLower c == 'n' -> title name canLoad canResume
        KeyEsc                       -> title name canLoad canResume
        _                            -> ask
    
checkNew :: String -> Bool -> Bool -> IO (Maybe GameStart)
checkNew name canLoad canResume =
    if not canLoad then showCursor >> return (Just NewGame)
    else do
      setCursorPosition 0 0
      draw (90, 40) (inform <> title' name canLoad canResume)
      ask
  where
    inform =  text (17,31) "新規ゲームを開始すると、オートセーブのデータは失われます。"
           <> text (17,32) "  (スロット1～9にバックアップしているデータは残ります)    "
           <> text (17,33) "             よろしいですか？  ( Y / N )                  "
           <> rect (15,29) (63,  7) (Draw ' ')
    ask = do
      ck <- readConsoleKey
      case ck of
        KeyChar c | toLower c == 'y' -> showCursor >> return (Just NewGame)
        KeyChar c | toLower c == 'n' -> title name canLoad canResume
        KeyEsc                       -> title name canLoad canResume
        _                            -> ask
    

title' :: String -> Bool -> Bool -> Craphic
title' name canLoad canResume = translate (2, 5) (fromTexts ' ' (lines logo))
                             <> text ((90 - len name) `div` 2,15) name
                             <> (if canResume then text (33,34) "R) e s u m e   G a m e" else mempty)
                             <> (if canLoad   then text (33,35) "L) o a d       G a m e" else mempty)
                             <> text (33,36 - dlt) "N) e w         G a m e"
                             <> text (33,37 - dlt) "Q) u i t       G a m e"
                             <> text (14,32) (intersperse ' ' "Welcome to the world of Hizardry")
                             <> rect (11,31) (71,  8) (Draw ' ')
                             <> rect ( 1, 1) (89, 40) (Draw ' ')
  where dlt = if canLoad then 0 else 1


logo :: String
logo = "Hb      dM                                                                ...         \n"
    ++ "@b      dM .Qmk XQQQmp  .mp   QkQa,  QkQQJ, .mQQa, .NNNp,WQQ&    .gQQ%    dMF         \n"
    ++ "Hb      dM  ,N    .dY  .H%H[  M) .M` M)  .M[.@_ .#   TMMN,4HHh. .HH#'     dMF         \n"
    ++ "Hb .+QQ dM  ,N >.JY`,C dNQdM, MYTM,  M).=.H%.HYTN,(QQm?MMMe/M@MH@@Y.Qkkk) dMMNNNNNNNN \n"
    ++ "@b  ?77 dM .UMk.MMWWWSJ@   (N.M|  TN,MHWWY^ .M~ .Th.?77 MMMb.MH@M^ ?????! dM#!!!!!!!! \n"
    ++ "Mb      dM                                            .dMM@(dH@P(d@ggggg[ dMF         \n"
    ++ "Mb      dM                                           .MMMt.MHM^           ?'t         \n"
    ++ "                                                   .jMM#_dHH@`                        "

-- ==========================================================================
