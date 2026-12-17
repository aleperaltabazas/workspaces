module Workspaces.TerminalSpec (spec) where

import Test.Hspec
import Workspaces.Picker
import Workspaces.TextInput
import Workspaces.Terminal

spec :: Spec
spec = do
  describe "frame" $ do
    it "shows the prompt alone when not searchable, with a marker on the cursor row" $
      frame "Template:" (newPicker False 5 ["none", "rust"])
        `shouldBe` [Line Plain "Template:", Line Highlight "❯ none", Line Plain "  rust"]

    it "shows what was typed when searchable" $
      frame "Mount:" (newPicker True 5 ["a"]) {query = "x"}
        `shouldBe` [Line Plain "Mount: x▏", Line Muted "  (no matches)"]

    it "shows the cursor position only when the list does not fit" $ do
      last (frame "T:" (newPicker False 2 ["a", "b", "c"])) `shouldBe` Line Muted "  1/3"
      last (frame "T:" (newPicker False 3 ["a", "b", "c"])) `shouldBe` Line Plain "  c"

  describe "textFrame" $ do
    it "shows the prompt with what was typed" $
      textFrame "Name:" (TextInput "my-pro" Nothing) `shouldBe` [Line Plain "Name: my-pro▏"]

    it "shows why Enter was rejected below the prompt" $
      textFrame "Name:" (TextInput "" (Just "cannot be empty"))
        `shouldBe` [Line Plain "Name: ▏", Line Danger "  cannot be empty"]
