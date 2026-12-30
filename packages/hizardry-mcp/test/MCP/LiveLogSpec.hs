{-# LANGUAGE OverloadedStrings #-}
module MCP.LiveLogSpec (spec) where

import PreludeL
import qualified Data.ByteString.Char8 as BS8
import Data.List (isSuffixOf, sort)
import System.Directory (doesDirectoryExist, listDirectory, removePathForcibly)
import Test.Hspec

import MCP.Json (JValue(..), (.=))
import MCP.LiveLog

spec :: Spec
spec = describe "MCP.LiveLog (Multi-Session Archiving & Protected Rotation)" $ do
  it "archives previous sessions on reset and never auto-deletes pinned sessions during rotation" $ do
    let tmpDir = ".hizardry-live/spec_livelog_tmp"
    ex0 <- doesDirectoryExist tmpDir
    if ex0 then removePathForcibly tmpDir else return ()

    -- Keep at most 2 unpinned sessions
    ll <- initLiveLogWithLimit 2 (Just tmpDir)

    -- Session 1 (will be pinned!)
    emitLiveReset ll "start_game:MiniCrypt"
    emitLiveFrame ll (JObj ["place" .= JStr "InCastle", "input" .= JStr "START"])

    -- Trigger archive of Session 1 by starting Session 2
    emitLiveReset ll "start_game:Echoes"
    emitLiveFrame ll (JObj ["place" .= JStr "InMaze", "input" .= JStr "w"])

    let sesDir = tmpDir ++ "/sessions"
    files1 <- filter (".jsonl" `isSuffixOf`) <$> listDirectory sesDir
    length files1 `shouldBe` 1
    let pinnedFile = head files1

    -- Pin Session 1 in sessions/meta.json
    BS8.writeFile (sesDir ++ "/meta.json")
      (BS8.pack ("{\"pinned\":[\"" ++ pinnedFile ++ "\"],\"labels\":{}}"))

    -- Start Sessions 3, 4, 5 (archiving 2, 3, 4 -> 3 unpinned + 1 pinned -> oldest unpinned pruned!)
    emitLiveReset ll "start_game:Run3"
    emitLiveFrame ll (JObj ["place" .= JStr "InBattle", "input" .= JStr "f"])
    emitLiveReset ll "start_game:Run4"
    emitLiveFrame ll (JObj ["place" .= JStr "InCastle", "input" .= JStr "g"])
    emitLiveReset ll "start_game:Run5"
    emitLiveFrame ll (JObj ["place" .= JStr "InMaze", "input" .= JStr "a"])

    filesAfter <- sort . filter (".jsonl" `isSuffixOf`) <$> listDirectory sesDir
    -- Expected: 1 pinned + 2 newest unpinned = 3 files total, and pinnedFile MUST still exist!
    length filesAfter `shouldBe` 3
    (pinnedFile `elem` filesAfter) `shouldBe` True

    removePathForcibly tmpDir
