{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module UI.CuiApp (runCuiCli) where

import PreludeL
import Data.Version (showVersion, versionBranch)
import Paths_hizardry (version)

import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (getChar, hSetBuffering, stdin, stdout, BufferMode(..), hReady, hFlush, hGetEncoding, hSetEncoding, mkTextEncoding, TextEncoding, hIsTerminalDevice)
import System.Console.ANSI (clearScreen, clearLine, hideCursor, showCursor, setCursorPosition, cursorUp)
import System.Random (randomIO)
import Control.Exception (try, SomeException(..), AsyncException(UserInterrupt), throwIO, bracket_)
#ifdef mingw32_HOST_OS
import Foreign.C.Types (CInt(..), CUShort(..))
#endif
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Monad (void, when)
import qualified Data.Map as Map
import Data.Maybe (maybe)
import Data.List (isInfixOf, isPrefixOf, intersperse, findIndex)
import Data.Char (chr, toLower, digitToInt, isDigit)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)

import Engine.AiClient (askAiNpc, listAvailableModels, loadAiConfig, isAiEnabled, resolveApiKey, AiConfig(..))
import Engine.GameAuto
import Engine.InCastle (inCastle)
import Engine.InEdgeOfTown (inEdgeOfTown)
import Data.World (World(..), Place(..), InputMode(..), WorldOption(..), worldOption, place, initWorld, Seed, switchBGM)
import Data.SaveSlot
  ( SaveStatus(..)
  , ScenarioEntry(..)
  , appendRtsdInput
  , defaultSaveDir
  , discoverScenarios
  , inspectSaveStatus
  , loadSlotData
  , resetRtsdLog
  , saveSlotData
  , updateBackUpList
  )
import Data.Manifest (defaultAudioManifest, lookupScenarioTitleBgm, resolveAudioBgm, resolveAudioSe, resolveTitleBgm)
import Data.ScenarioPack (defaultPackKey)
import Data.ScenarioBundler (PackOptions(..), PackReport(..), defaultPackOptions, packScenarioToHizpack)
import Data.ScenarioLoader (LoadedScenario(..), defaultScenarioPath, loadScenarioFromPath, resolveScenarioPic)
import Data.PlayEvent

import Control.CUI
import Control.Sound (playBGM, stopBGM)
import UI.Bridge (BridgeConfig(..), BridgeScenarioData(..), runUiBridge)
import UI.CuiRender (cuiRenderWithCursor, renderWithCache)
import UI.SoundControl

import qualified BuiltinPictures

backupDirectory :: FilePath
backupDirectory = defaultSaveDir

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

runCuiCli :: [String] -> IO ()
runCuiCli args = do
  initConsoleEncoding
  case args of
    ("--pack" : srcDir : dstPath : rest) -> do
      let incSc  = "--include-unused-scenario" `elem` rest
          incRtp = "--include-unused-rtp" `elem` rest
          posArgs = filter (not . ("--" `isPrefixOf`)) rest
          key = case posArgs of
            (k : _) -> k
            []      -> defaultPackKey
          opts = defaultPackOptions
            { poIncludeUnusedScenario = incSc
            , poIncludeUnusedRtp      = incRtp
            }
      res <- packScenarioToHizpack key srcDir dstPath opts
      case res of
        Left err -> putStrLn ("Pack failed: " ++ err) >> exitFailure
        Right r  -> do
          putStrLn $ "Packed " ++ show (prTotalFiles r) ++ " files ("
                  ++ show (prOutputSizeBytes r) ++ " bytes) into " ++ dstPath
                  ++ " [scenario=" ++ show (prScenarioFiles r)
                  ++ ", rtp=" ++ show (prRtpSupplemented r)
                  ++ ", skippedUnused=" ++ show (length (prSkippedScenario r)) ++ "]"
          when (not (null (prMissingPictureIds r))) $
            putStrLn ("  WARNING: missing PictureIDs: " ++ show (prMissingPictureIds r))
          when (not (null (prMissingAssetPaths r))) $
            putStrLn ("  WARNING: missing asset paths: " ++ show (prMissingAssetPaths r))
          exitSuccess
    ["--validate", scPath] -> do
      res <- loadScenarioFromPath inCastle defaultPackKey scPath
      case res of
        Left err -> putStrLn ("Validation failed: " ++ err) >> exitFailure
        Right ls -> do
          putStrLn ("Loaded scenario: " ++ scenarioName (loadedScenario ls))
          if null (loadedWarnings ls)
            then putStrLn "Validation OK (0 warnings)." >> exitSuccess
            else mapM_ (\w -> putStrLn ("  WARNING: " ++ w)) (loadedWarnings ls) >> exitSuccess
    ["--list-models"] -> do
      res <- listAvailableModels
      case res of
        Left err -> putStrLn ("Failed to list models: " ++ err) >> exitFailure
        Right ms -> do
          putStrLn ("Available models (" ++ show (length ms) ++ "):")
          mapM_ (\m -> putStrLn ("  - " ++ m)) ms
          exitSuccess
    ("--test-ai" : rest) -> do
      let utterance = case rest of (u:_) -> u; [] -> "星鐘について教えて"
          sampleReq = AiNpcRequest
            { airNpcId         = "bernard"
            , airNpcName       = "ベルナール"
            , airPersona       = "老地図師。一人称は『わし』、語尾は『〜じゃ』。"
            , airBackground    = "B1F『灰の霊廟』で地図を描いている。"
            , airForbidden     = "B7Fの秘密は知らない。"
            , airWorldFacts    = []
            , airMemorySummary = ""
            , airRecentTurns   = []
            , airActions       = [("give_chart_a", "星図や手がかりを求められたら渡す")]
            , airLanguage      = "JPN"
            , airPlayerText    = utterance
            , airPic           = Nothing
            }
      cfg <- loadAiConfig
      key <- resolveApiKey cfg
      if not (isAiEnabled cfg key)
        then do
          putStrLn "AI is not enabled. Set GEMINI_API_KEY (or set \"apiKey\" in ai_config.json)."
          exitFailure
        else do
          putStrLn ("Provider: " ++ acProvider cfg ++ " | Model: " ++ acModel cfg)
          resp <- askAiNpc sampleReq
          putStrLn ("reply: " ++ aipReply resp)
          putStrLn ("action: " ++ show (aipAction resp))
          putStrLn ("memoryNote: " ++ aipMemoryNote resp)
          putStrLn ("endConversation: " ++ show (aipEndConversation resp))
          putStrLn ("fallback: " ++ show (aipFallback resp))
          exitSuccess
    _ | "--ui-bridge" `elem` args -> runBridgeMode args
      | otherwise                 -> runApp args

runBridgeMode :: [String] -> IO ()
runBridgeMode args = do
  let scPath  = maybe defaultScenarioPath id (parseScenarioArg args)
      packKey = parseKeyArg args
  runUiBridge BridgeConfig
    { bcInitScenario = do
        res <- loadScenarioFromPath inCastle packKey scPath
        case res of
          Left err -> error ("Failed to load scenario '" ++ scPath ++ "': " ++ err)
          Right ls -> do
            builtinAAs <- BuiltinPictures.loadBuiltinPictureMap BuiltinPictures.defaultBuiltinPictureDir
            return BridgeScenarioData
              { bsdScenario      = loadedScenario ls
              , bsdInitWorld     = loadedInitWorld ls
              , bsdAssetManifest = loadedAssetManifest ls
              , bsdAudioManifest = loadedAudioManifest ls
              , bsdPackStore     = Just (loadedPackStore ls)
              , bsdPictureAAs    = Map.union (loadedPictureAAs ls) builtinAAs
              }
    , bcPicOf        = BuiltinPictures.pic
    , bcScenarioPath = Just scPath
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
    let packKey        = parseKeyArg args
        currentVersion = versionBranch version
        initScPath     = maybe defaultScenarioPath id (parseScenarioArg args)
    titleLoop packKey currentVersion initScPath
  where
    loadScenarioBundle packKey scPath = do
      res <- loadScenarioFromPath inCastle packKey scPath
      case res of
        Left err -> return (Left err)
        Right ls -> do
          builtinPicFn <- BuiltinPictures.loadBuiltinPicFn BuiltinPictures.defaultBuiltinPictureDir
          return $ Right
            ( loadedScenario ls
            , loadedInitWorld ls
            , resolveScenarioPic (loadedPictureAAs ls) builtinPicFn
            , resolveAudioSe  (loadedAudioManifest ls) defaultAudioManifest
            , resolveAudioBgm (loadedAudioManifest ls) defaultAudioManifest
            , loadedAudioManifest ls
            , loadedPackStore ls
            )

    titleLoop packKey currentVersion scPath = do
      eBundle <- loadScenarioBundle packKey scPath
      case eBundle of
        Left err -> putStrLn ("Failed to load scenario '" ++ scPath ++ "': " ++ err) >> exitFailure
        Right (s, iw, picFn, seFn, bgmFn, scAudio, packStore) -> do
          audioResolver <- makeAudioResolver (Just packStore)
          seed0 <- randomIO
          let w0 = initWorld iw seed0 True
          st <- inspectSaveStatus backupDirectory currentVersion s
          let canLoad   = ssCanLoad st
              canResume = ssCanResume st
              (wOrg, seedOrg) = maybe (w0, seed0) id (ssSlot0 st)
              resumeInputs    = maybe [] id (ssResumeInputs st)

          when (switchBGM $ worldOption wOrg) $ do
            mTitleBgm <- resolveTitleAudioFile (Just packStore)
                           (lookupScenarioTitleBgm scAudio)
                           (resolveTitleBgm scAudio defaultAudioManifest)
                           audioResolver
            maybe (return ()) playBGM mTitleBgm
          action <- title (scenarioName s) canLoad canResume
          case action of
            TitleQuit -> stopBGM
            TitleSelectScenario -> do
              entries <- discoverScenarios "scenarios"
              let curIdx = maybe 0 id (findIndex (\e -> sePath e == scPath) entries)
              mPicked <- selectScenarioMenu entries curIdx
              case mPicked of
                Nothing    -> titleLoop packKey currentVersion scPath
                Just nextP -> stopBGM >> titleLoop packKey currentVersion nextP
            _ -> do
              stopBGM
              let resetLog sd = resetRtsdLog backupDirectory currentVersion s sd
                  (w, seed) = case action of
                    TitleNew -> (w0, seed0)
                    _        -> (wOrg, seedOrg)
                  aiLogHook = appendRtsdInput backupDirectory s
                  run = case action of
                    TitleResume -> loadGameWithAi askAiNpc aiLogHook resumeInputs
                    _           -> runGameWithAi  askAiNpc aiLogHook

              when (action /= TitleResume) (resetLog seed)

              let start | place w == InEdgeOfTown = inEdgeOfTown
                        | otherwise               = inCastle

              cacheSound   <- newIORef (EnteringMaze, "")
              lastFrameRef <- newIORef (Nothing :: Maybe (Event, World))
              drawCache    <- newDrawCache
              let renderMethod = renderWithCache drawCache
                  displayWith  = cuiRenderWithCursor renderMethod picFn s
                  display' e wCur = do
                    writeIORef lastFrameRef (Just (e, wCur))
                    playSoundWithResolver audioResolver cacheSound seFn bgmFn e wCur
                    setCursorPosition 0 0
                    let mInitCur = initialCursorOpt s e wCur
                    displayWith mInitCur e wCur
                    hFlush stdout
                  cmd = getKey (clearCache drawCache) s lastFrameRef (\mOpt e wCur -> setCursorPosition 0 0 >> displayWith mOpt e wCur >> hFlush stdout)

              clearScreen
              hideCursor
              _ <- run display' cmd (updateBackUpList backupDirectory) (savingGame resetLog) (loadingGame resetLog) s w start
              showCursor

              appendRtsdInput backupDirectory s Abort

-- ==========================================================================

savingGame :: (Seed -> IO ()) -> SavingGame
savingGame resetLog slot tag s w = do
    mRes <- saveSlotData backupDirectory slot tag s w
    case mRes of
      Nothing        -> return Nothing
      Just (w', sed) -> resetLog sed >> return (Just w')

loadingGame :: (Seed -> IO ()) -> LoadingGame
loadingGame resetLog slot s = do
    mRes <- loadSlotData backupDirectory slot s
    case mRes of
      Nothing        -> return Nothing
      Just (w', sed) -> resetLog sed >> return (Just w')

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

resolvedInputMode :: Scenario -> World -> InputMode
resolvedInputMode s w =
  resolveInputMode (scenarioCapabilities (scenarioOption s))
                   [DirectKey, CursorMenu]
                   (preferredInput (worldOption w))

activeMenuOptions :: Scenario -> Event -> World -> [MenuOption]
activeMenuOptions s e w =
  if resolvedInputMode s w /= CursorMenu then []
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

getKey :: IO ()
       -> Scenario
       -> IORef (Maybe (Event, World))
       -> (Maybe MenuOption -> Event -> World -> IO ())
       -> InputIO
getKey refresh s lastFrameRef redrawWithCursor itype = do
    i <- getKey' itype
    appendRtsdInput backupDirectory s i
    return i
  where
    getKey' SingleKey = do
        hSetBuffering stdin NoBuffering
        mFrame <- readIORef lastFrameRef
        case mFrame of
          Just (ev, w) ->
            let opts     = activeMenuOptions s ev w
                isDirect = resolvedInputMode s w == DirectKey
            in if null opts
                 then readRawSingle isDirect
                 else cursorLoop ev w opts (initialCursorIndex opts)
          Nothing -> readRawSingle False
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
                  case mFrame of
                    Just (ev, w) ->
                      case activeMenuOptions s ev w of
                        opts@(_:_) -> return (Key (optKey (opts !! initialCursorIndex opts)))
                        []         -> return (Key (if resolvedInputMode s w == DirectKey then " " else "\n"))
                    Nothing -> return (Key "\n")
              | otherwise -> return (Key [c])

    readRawSingle isDirect = do
        ck <- readConsoleKey
        case ck of
          KeyEsc    -> refresh >> return (Key "\ESC")
          KeyEnter  -> return (Key (if isDirect then " " else "\n"))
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

data TitleAction = TitleNew | TitleLoad | TitleResume | TitleSelectScenario | TitleQuit deriving Eq

title :: String -> Bool -> Bool -> IO TitleAction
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
        KeyChar c | toLower c == 'r' && canResume -> showCursor >> return TitleResume
        KeyChar c | toLower c == 'l' && canLoad   -> checkLoad name canLoad canResume
        KeyChar c | toLower c == 'n'              -> checkNew  name canLoad canResume
        KeyChar c | toLower c == 's'              -> showCursor >> return TitleSelectScenario
        KeyChar c | toLower c == 'q'              -> showCursor >> return TitleQuit
        _                                         -> ask

checkLoad :: String -> Bool -> Bool -> IO TitleAction
checkLoad name canLoad canResume =
    if not canResume then showCursor >> return TitleLoad
    else do
      setCursorPosition 0 0
      draw (90, 40) (inform <> title' name canLoad canResume)
      ask
  where
    inform =  text (17,30) "オートセーブのデータを読み込むと、継続データは失われます。"
           <> text (17,31) "           よろしいですか？  ( Y / N )                    "
           <> rect (15,28) (63,  6) (Draw ' ')
    ask = do
      ck <- readConsoleKey
      case ck of
        KeyChar c | toLower c == 'y' -> showCursor >> return TitleLoad
        KeyChar c | toLower c == 'n' -> title name canLoad canResume
        KeyEsc                       -> title name canLoad canResume
        _                            -> ask
    
checkNew :: String -> Bool -> Bool -> IO TitleAction
checkNew name canLoad canResume =
    if not canLoad then showCursor >> return TitleNew
    else do
      setCursorPosition 0 0
      draw (90, 40) (inform <> title' name canLoad canResume)
      ask
  where
    inform =  text (17,30) "新規ゲームを開始すると、オートセーブのデータは失われます。"
           <> text (17,31) "  (スロット1～9にバックアップしているデータは残ります)    "
           <> text (17,32) "             よろしいですか？  ( Y / N )                  "
           <> rect (15,28) (63,  7) (Draw ' ')
    ask = do
      ck <- readConsoleKey
      case ck of
        KeyChar c | toLower c == 'y' -> showCursor >> return TitleNew
        KeyChar c | toLower c == 'n' -> title name canLoad canResume
        KeyEsc                       -> title name canLoad canResume
        _                            -> ask

selectScenarioMenu :: [ScenarioEntry] -> Int -> IO (Maybe FilePath)
selectScenarioMenu [] _ = return Nothing
selectScenarioMenu entries initIdx = do
    clearScreen
    hideCursor
    hSetBuffering stdin NoBuffering
    loop (max 0 (min (length entries - 1) initIdx))
  where
    n = length entries
    loop cur = do
      setCursorPosition 0 0
      draw (90, 40) (renderMenu cur)
      ck <- readConsoleKey
      case ck of
        KeyEsc   -> showCursor >> return Nothing
        KeyUp    -> loop ((cur - 1 + n) `mod` n)
        KeyDown  -> loop ((cur + 1) `mod` n)
        KeyEnter -> showCursor >> return (Just (sePath (entries !! cur)))
        KeyChar c
          | isDigit c ->
              let i = digitToInt c - 1
              in if i >= 0 && i < n
                   then showCursor >> return (Just (sePath (entries !! i)))
                   else loop cur
          | toLower c == 'q' -> showCursor >> return Nothing
          | otherwise        -> loop cur
        _ -> loop cur

    renderMenu cur =
      let rows = foldl (<>) mempty
            [ let marker = if i == cur then "> " else "  "
                  lbl    = marker ++ show (i + 1) ++ ") " ++ take 58 (seLabel e)
              in text (16, 17 + i) lbl
            | (i, e) <- zip [0..] (take 14 entries)
            ]
      in translate (2, 3) (fromTexts ' ' (lines logo))
      <> text (28, 13) "=== Select Scenario (シナリオ選択) ==="
      <> rows
      <> text (20, 34) "[Up/Down] Select   [Enter / 1-9] Confirm   [ESC] Cancel"
      <> rect (11, 15) (70, 22) (Draw ' ')
      <> rect ( 1, 1) (89, 40) (Draw ' ')
    

title' :: String -> Bool -> Bool -> Craphic
title' name canLoad canResume = translate (2, 5) (fromTexts ' ' (lines logo))
                             <> text ((90 - len name) `div` 2, 15) name
                             <> foldl (<>) mempty [ text (31, 32 + i) lbl | (i, lbl) <- zip [0..] items ]
                             <> text (14, 30) (intersperse ' ' "Welcome to the world of Hizardry")
                             <> rect (11, 29) (71, 10) (Draw ' ')
                             <> rect ( 1, 1) (89, 40) (Draw ' ')
  where
    items = [ "R) e s u m e   G a m e"   | canResume ]
         ++ [ "L) o a d       G a m e"   | canLoad   ]
         ++ [ "N) e w         G a m e"
            , "S) e l e c t   S c e n a r i o"
            , "Q) u i t       G a m e"
            ]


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
