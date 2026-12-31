{-# LANGUAGE OverloadedStrings #-}
module MCP.ResourcesSpec (spec) where

import PreludeL
import Test.Hspec

import MCP.Json (JValue (..), encodeJson)
import MCP.Resources
  ( eventsAndTrapsGuideText
  , getPromptContent
  , mcpInstructions
  , promptDefinitions
  , readResourceContent
  , readResourceContentIO
  , resourceDefinitions
  )
import MCP.ToolDefs (toolDefinitions)

spec :: Spec
spec = describe "MCP Resources, Prompts & Tool Definitions" $ do
  it "exposes MCP authoring resources (dungeon-design & scenario-spec) and initialize instructions" $ do
    mcpInstructions `shouldContain` "hizardry://docs/dungeon-design"
    mcpInstructions `shouldContain` "validate_scenario"
    case readResourceContent "hizardry://docs/dungeon-design" of
      Just ("text/markdown", body) -> do
        body `shouldContain` "roomBattles"
        body `shouldContain` "B /= Passage"
      other -> expectationFailure ("Unexpected dungeon-design resource: " ++ show other)
    case readResourceContent "hizardry://docs/scenario-spec" of
      Just ("text/markdown", body) -> do
        body `shouldContain` "luk"
        body `shouldContain` "townNames"
      other -> expectationFailure ("Unexpected scenario-spec resource: " ++ show other)
    readResourceContent "hizardry://docs/nonexistent" `shouldBe` Nothing
    show resourceDefinitions `shouldContain` "hizardry://docs/dungeon-design"
    show resourceDefinitions `shouldContain` "hizardry://docs/events-and-traps"
    show resourceDefinitions `shouldContain` "hizardry://examples/mini-crypt"
    case readResourceContent "hizardry://docs/events-and-traps" of
      Just ("text/markdown", body) -> do
        body `shouldContain` "FormulaCheckParty"
        body `shouldContain` "ChangeEventFlag"
        body `shouldContain` "PoisonNeedle"
      other -> expectationFailure ("Unexpected events-and-traps resource: " ++ show other)
    exRes <- readResourceContentIO "hizardry://examples/mini-crypt"
    case exRes of
      Just ("text/markdown", body) -> do
        body `shouldContain` "## `scenario.json`"
        body `shouldContain` "## `events.json`"
        body `shouldContain` "## `mazes/b1f.json`"
        body `shouldContain` "\"roomBattles\""
        body `shouldContain` "\"rooms\""
      other -> expectationFailure ("Unexpected mini-crypt example resource: " ++ show other)

  it "exposes MCP prompts (prompts/list & prompts/get) and tool annotations" $ do
    let pList = encodeJson promptDefinitions
        tList = encodeJson toolDefinitions
    pList `shouldContain` "create_scenario"
    pList `shouldContain` "design_maze_floor"
    pList `shouldContain` "playtest_scenario"
    case getPromptContent "create_scenario" (JObj [("scenarioName", JStr "test_crypt")]) of
      Just j -> do
        let s = encodeJson j
        s `shouldContain` "scenarios/test_crypt/"
        s `shouldContain` "validate_scenario"
      Nothing -> expectationFailure "Expected create_scenario prompt"
    getPromptContent "nonexistent_prompt" (JObj []) `shouldBe` Nothing
    tList `shouldContain` "\"annotations\":"
    tList `shouldContain` "\"readOnlyHint\":true"
    tList `shouldContain` "\"destructiveHint\":true"

  it "documents AiTalk and AiReact in MCP events-and-traps resource guide" $ do
    eventsAndTrapsGuideText `shouldContain` "`AiTalk`"
    eventsAndTrapsGuideText `shouldContain` "`AiReact`"
    eventsAndTrapsGuideText `shouldContain` "{item}"
    eventsAndTrapsGuideText `shouldContain` "contextRules"
    eventsAndTrapsGuideText `shouldContain` "fallback"
