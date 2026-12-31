{-# LANGUAGE OverloadedStrings #-}
module Engine.GameAutoSpec (spec) where

import Prelude
import Test.Hspec
import Control.Monad.Except (throwError)
import Control.Monad.State (modify)
import Data.IORef (newIORef, readIORef, modifyIORef')
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.IntMap.Strict as IntMap
import System.Random (mkStdGen)

import Engine.GameAuto
import Data.World

homeMachine :: GameMachine
homeMachine = GameAuto $ return (message "Home Menu", const homeMachine)

testScenario :: Scenario
testScenario = initScenario InitScenario
  { initScenarioName        = "RecoveryTest"
  , initScenarioVersion     = [1, 0, 0, 0]
  , initScenarioOption      = ScenarioOption [] [] True True defaultCapabilities defaultTownNames defaultScenarioPictures
  , initEnteringMazeMessage = ""
  , initRaces               = []
  , initJobs                = []
  , initMazes               = []
  , initEncountMap          = Map.empty
  , initRoomBattleMap       = Map.empty
  , initRoomDefine          = []
  , initEventMap            = Map.empty
  , initEventMapDir         = Map.empty
  , initEventInspect        = Map.empty
  , initCastleReturnEvent   = Nothing
  , initMazeEvents          = Map.empty
  , initEnemies             = Map.empty
  , initSpells              = Map.empty
  , initItems               = Map.empty
  , initScenarioFormulas    = defaultFormulas
  , initEncKey              = ""
  } homeMachine

mkWorld :: Language -> World
mkWorld lang = World
  { randomGen       = mkStdGen 42
  , guideOn         = False
  , statusOn        = False
  , worldOption     = defaultWorldOption { language = lang }
  , allCharacters   = Map.empty
  , party           = []
  , place           = InCastle
  , roomBattled     = []
  , partyLight      = 0
  , partyLight'     = 0
  , partyParamDelta = []
  , visitHistory    = Map.empty
  , inTavernMember  = []
  , inMazeMember    = []
  , shopItems       = Map.empty
  , eventFlags      = IntMap.empty
  , npcMemories     = Map.empty
  , debugMode       = False
  , debugMessage    = []
  , globalTime      = 10
  , itemCompendium  = Map.empty
  , enemyCompendium = Map.empty
  , backUpSlotInfo  = []
  }

eventMsg :: Event -> String
eventMsg ev = case eventDisplay ev >>= messageBox of
  Just s  -> s
  Nothing -> ""

spec :: Spec
spec = describe "Engine.GameAuto runtime error recovery" $ do
  describe "stepGameRecover" $ do
    it "rolls back World, displays the error without Exit, and restores the previous interactive state" $ do
      let menuMachine :: GameMachine
          menuMachine = select (message "Main Menu")
            [ (Key "b", brokenMachine)
            , (Key "g", goodMachine)
            ]
          brokenMachine :: GameMachine
          brokenMachine = GameAuto $ do
            modify (\w -> w { globalTime = 999 })
            throwError "division by zero"
          goodMachine :: GameMachine
          goodMachine = GameAuto $ do
            modify (\w -> w { globalTime = 20 })
            return (message "Success!", const (GameAuto $ return (Exit, const menuMachine)))

          w0 = mkWorld ENG
          (ev0, w1, next0, err0) = stepGameRecover testScenario w0 menuMachine Nothing
          rec0 = RecoveryState ev0 w1 next0
      err0 `shouldBe` False
      eventMsg ev0 `shouldBe` "Main Menu"

      -- Trigger broken branch
      let (evErr, wErr, nextErr, err1) = stepGameRecover testScenario w1 (next0 (Key "b")) (Just rec0)
      err1 `shouldBe` True
      case evErr of
        Exit -> expectationFailure "should not emit Exit on runtime error"
        _    -> return ()
      eventMsg evErr `shouldSatisfy` ("division by zero" `isInfixOf`)
      globalTime wErr `shouldBe` 10  -- partial mutation (999) rolled back
      debugMessage wErr `shouldSatisfy` any ("division by zero" `isInfixOf`)

      -- Dismiss error with any key -> restored to Main Menu (NOT Exit!)
      let (evRestored, wRestored, nextRestored, err2) = stepGameRecover testScenario wErr (nextErr (Key " ")) (Just rec0)
      err2 `shouldBe` False
      eventMsg evRestored `shouldBe` "Main Menu"
      globalTime wRestored `shouldBe` 10

      -- Choose valid option after recovery
      let (evGood, wGood, _, err3) = stepGameRecover testScenario wRestored (nextRestored (Key "g")) (Just rec0)
      err3 `shouldBe` False
      eventMsg evGood `shouldBe` "Success!"
      globalTime wGood `shouldBe` 20

    it "formats Japanese error messages when language is JPN" $ do
      let w0 = mkWorld JPN
          failing = GameAuto (throwError "not defined value of foo")
          (evErr, _, _, err1) = stepGameRecover testScenario w0 failing Nothing
      err1 `shouldBe` True
      eventMsg evErr `shouldSatisfy` ("実行時エラー" `isInfixOf`)
      eventMsg evErr `shouldSatisfy` ("not defined value of foo" `isInfixOf`)

    it "falls back to scenarioHome instead of Exit when failing with no prior RecoveryState" $ do
      let w0 = mkWorld ENG
          failing = GameAuto $ do
            modify (\w -> w { globalTime = 777 })
            throwError "initial boom"
          (evErr, wErr, nextErr, err1) = stepGameRecover testScenario w0 failing Nothing
      err1 `shouldBe` True
      globalTime wErr `shouldBe` 10
      eventMsg evErr `shouldSatisfy` ("initial boom" `isInfixOf`)

      let (evHome, _, _, err2) = stepGameRecover testScenario wErr (nextErr (Key " ")) Nothing
      err2 `shouldBe` False
      eventMsg evHome `shouldBe` "Home Menu"

  describe "runGame end-to-end recovery across WaitClock sequences" $ do
    it "recovers back to the interactive menu even when an error occurs after a WaitClock step" $ do
      let menuMachine :: GameMachine
          menuMachine = select (message "Battle Menu")
            [ (Key "a", animThenFail)
            , (Key "q", GameAuto $ return (Exit, const menuMachine))
            ]
          animThenFail :: GameMachine
          animThenFail = GameAuto $ do
            modify (\w -> w { globalTime = 500 })
            return ( messageTime 100 "Casting..." Nothing
                   , const (GameAuto $ throwError "invalid dice faces: 0")
                   )

      renderedRef <- newIORef ([] :: [String])
      inputsRef   <- newIORef [Key "a", Clock, Key " ", Key "q"]
      let renderFn ev _ = modifyIORef' renderedRef (++ [eventMsg ev])
          inputFn _ = do
            inps <- readIORef inputsRef
            case inps of
              (x:xs) -> do
                modifyIORef' inputsRef (const xs)
                return x
              [] -> return (Key "q")
          noBackups _ = return []
          noSave _ _ _ _ = return Nothing
          noLoad _ _ = return Nothing

      wFinal <- runGame renderFn inputFn noBackups noSave noLoad testScenario (mkWorld ENG) menuMachine
      rendered <- readIORef renderedRef

      -- Expect: Battle Menu -> Casting... -> Runtime error -> Battle Menu (restored!) -> Exit on 'q'
      length rendered `shouldBe` 4
      rendered !! 0 `shouldBe` "Battle Menu"
      rendered !! 1 `shouldBe` "Casting..."
      rendered !! 2 `shouldSatisfy` ("invalid dice faces: 0" `isInfixOf`)
      rendered !! 3 `shouldBe` "Battle Menu"
      -- World rolled back to pre-animation globalTime = 10
      globalTime wFinal `shouldBe` 10

  describe "GameAuto Functor and Applicative instances" $ do
    it "maps outputs across transitions via Functor and zips step-by-step via Applicative" $ do
      let counter :: Int -> GameAuto Int Int
          counter n = GameAuto $ return (n, \delta -> counter (n + delta))
          stepA :: World -> GameAuto Int a -> [Int] -> [a]
          stepA _ _ [] = []
          stepA w g (x:xs) = case runGameState testScenario w (run g) of
            (Right (o, nxt), w') -> o : stepA w' (nxt x) xs
            (Left err, _)        -> error err
          w0 = mkWorld ENG
          doubled = fmap (* 2) (counter 1)
          summed  = (+) <$> counter 10 <*> pure 5
      stepA w0 doubled [1, 2, 3] `shouldBe` [2, 4, 8]
      stepA w0 summed  [1, 2, 3] `shouldBe` [15, 16, 18]

  describe "EventBGM tracking across Resume replay" $ do
    it "tracks EventBGM lock across Ambient frames and clears on TurnOff / EventBGMOnce" $ do
      let w0 = mkWorld ENG
          s1 = trackActiveEventBgm (withBGM (EventBGM "event_calm") (message "Hi")) w0 Nothing
          s2 = trackActiveEventBgm (message "Menu") w0 s1
          s3 = trackActiveEventBgm (withBGM (EventBGMOnce "getItem") (message "Got item")) w0 s2
          s4 = trackActiveEventBgm (withBGM (EventBGM "event_calm") (message "Back")) w0 s3
          s5 = trackActiveEventBgm (withBGM TurnOff (message "Bye")) w0 s4
      s1 `shouldBe` Just "event_calm"
      s2 `shouldBe` Just "event_calm"
      s3 `shouldBe` Nothing
      s4 `shouldBe` Just "event_calm"
      s5 `shouldBe` Nothing

    it "restores active EventBGM on the first rendered frame after loadGame replay" $ do
      let convMachine :: GameMachine
          convMachine =
            events [withBGM (EventBGM "event_calm") (message "Greeting")] $
              select (message "Talk Menu")
                [ (Key "t", events [message "Talking..."] (GameAuto $ return (Exit, const convMachine)))
                , (Key "q", GameAuto $ return (Exit, const convMachine))
                ]
          eventBgmOf ev = case ev of
            General d        -> typeBGM d
            ShowStatus _ _ d -> typeBGM d
            _                -> Ambient

      renderedBgms <- newIORef ([] :: [BGMType])
      inputsRef    <- newIORef [Key "q"]
      let renderFn ev _ = modifyIORef' renderedBgms (++ [eventBgmOf ev])
          inputFn _ = do
            inps <- readIORef inputsRef
            case inps of
              (x:xs) -> modifyIORef' inputsRef (const xs) >> return x
              []     -> return (Key "q")
          noBackups _ = return []
          noSave _ _ _ _ = return Nothing
          noLoad _ _ = return Nothing

      -- Replay the first key dismissing "Greeting" (which carried EventBGM "event_calm"),
      -- landing on "Talk Menu" (whose own Event has Ambient).
      _ <- loadGame [Key " "] renderFn inputFn noBackups noSave noLoad testScenario (mkWorld ENG) convMachine
      bgms <- readIORef renderedBgms
      bgms `shouldBe` [EventBGM "event_calm"]
