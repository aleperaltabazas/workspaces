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
      frame "Mount:" (newPicker True 5 ["a"]) {query = "x", caret = 1}
        `shouldBe` [Line Plain "Mount: x▏", Line Muted "  (no matches)"]

    it "shows the cursor position only when the list does not fit" $ do
      last (frame "T:" (newPicker False 2 ["a", "b", "c"])) `shouldBe` Line Muted "  1/3"
      last (frame "T:" (newPicker False 3 ["a", "b", "c"])) `shouldBe` Line Plain "  c"

  describe "textFrame" $ do
    it "shows the prompt with what was typed" $
      textFrame "Name:" (TextInput "my-pro" 6 Nothing) `shouldBe` [Line Plain "Name: my-pro▏"]

    it "shows why Enter was rejected below the prompt" $
      textFrame "Name:" (TextInput "" 0 (Just "cannot be empty"))
        `shouldBe` [Line Plain "Name: ▏", Line Danger "  cannot be empty"]

    it "draws the cursor where it is, not only at the end" $
      textFrame "Name:" (TextInput "my-pro" 3 Nothing) `shouldBe` [Line Plain "Name: my-▏pro"]

  describe "frame (search cursor)" $
    it "draws the filter with the cursor in the middle" $
      frame "Mount:" (newPicker True 5 ["a"]) {query = "abc", caret = 1}
        `shouldBe` [Line Plain "Mount: a▏bc", Line Muted "  (no matches)"]

  describe "csiKey" $ do
    it "reads the arrows from their final letter" $
      map (csiKey "") "ABCD" `shouldBe` [Just KUp, Just KDown, Just KRight, Just KLeft]

    it "reads Home and End in both of their forms" $ do
      map (csiKey "") "HF" `shouldBe` [Just KHome, Just KEnd]
      map (\p -> csiKey p '~') ["1", "7"] `shouldBe` [Just KHome, Just KHome]
      map (\p -> csiKey p '~') ["4", "8"] `shouldBe` [Just KEnd, Just KEnd]

    it "reads Delete" $
      csiKey "3" '~' `shouldBe` Just KDelete

    it "ignores modifiers" $ do
      csiKey "1;5" 'C' `shouldBe` Just KRight
      csiKey "3;5" '~' `shouldBe` Just KDelete

    it "gives nothing for keys the pickers do not use" $ do
      csiKey "5" '~' `shouldBe` Nothing -- Page Up
      csiKey "15" '~' `shouldBe` Nothing -- F5
      csiKey "" 'Z' `shouldBe` Nothing
