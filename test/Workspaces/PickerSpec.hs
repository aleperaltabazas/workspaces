module Workspaces.PickerSpec (spec) where

import Test.Hspec
import Workspaces.Picker

-- | Aplica las teclas en orden; se detiene en cuanto el picker termina.
feed :: [Key] -> Picker -> Step
feed [] p = Continue p
feed (k : ks) p = case step k p of
  Continue p' -> feed ks p'
  done -> done

-- | Las opciones visibles después de las teclas (Nothing si el picker terminó).
visibleAfter :: [Key] -> Picker -> Maybe [String]
visibleAfter keys p = case feed keys p of
  Continue q -> Just (visible q)
  _ -> Nothing

typed :: String -> [Key]
typed = map KChar

paths :: [String]
paths =
  [ "my-workspace/",
    "my-workspace/project-1/",
    "my-workspace/project-2/",
    "my-workspace/project-2/subfolder/"
  ]

spec :: Spec
spec = do
  describe "select (not searchable)" $ do
    let p = newPicker False 5 ["none", "rust", "node"]

    it "chooses the first option on Enter" $
      feed [KEnter] p `shouldBe` Chosen "none"

    it "moves down and up" $ do
      feed [KDown, KEnter] p `shouldBe` Chosen "rust"
      feed [KDown, KDown, KUp, KEnter] p `shouldBe` Chosen "rust"

    it "wraps around at both ends" $ do
      feed [KUp, KEnter] p `shouldBe` Chosen "node"
      feed [KDown, KDown, KDown, KEnter] p `shouldBe` Chosen "none"

    it "ignores typed characters" $
      visibleAfter (typed "ru") p `shouldBe` Just ["none", "rust", "node"]

    it "cancels" $
      feed [KDown, KCancel] p `shouldBe` Cancelled

  describe "search" $ do
    let p = newPicker True 5 paths

    it "keeps everything while nothing is typed" $
      visibleAfter [] p `shouldBe` Just paths

    it "filters by substring, not only by prefix" $
      visibleAfter (typed "project-2") p
        `shouldBe` Just ["my-workspace/project-2/", "my-workspace/project-2/subfolder/"]

    it "ignores case" $
      visibleAfter (typed "PROJECT-1") p `shouldBe` Just ["my-workspace/project-1/"]

    it "widens the list again on Backspace" $
      visibleAfter (typed "sub" ++ [KBackspace, KBackspace, KBackspace]) p `shouldBe` Just paths

    it "chooses from the filtered list" $
      feed (typed "project-2" ++ [KDown, KEnter]) p `shouldBe` Chosen "my-workspace/project-2/subfolder/"

    it "puts the cursor back on the first match when the filter changes" $
      feed (KDown : KDown : typed "project" ++ [KEnter]) p `shouldBe` Chosen "my-workspace/project-1/"

    it "does nothing on Enter when nothing matches" $
      feed (typed "zzz" ++ [KEnter]) p `shouldBe` Continue p {query = "zzz"}

    it "does not move when nothing matches" $
      feed (typed "zzz" ++ [KDown, KUp]) p `shouldBe` Continue p {query = "zzz"}

  describe "setItems" $ do
    it "replaces the options and keeps what was typed" $ do
      let p = newPicker True 5 ["a", "b"]
      case feed (typed "x") p of
        Continue q -> do
          let q' = setItems ["x1", "x2", "y"] q
          q'.query `shouldBe` "x"
          visible q' `shouldBe` ["x1", "x2"]
        _ -> expectationFailure "expected the picker to continue"

    it "puts the cursor back on the first option" $ do
      let p = newPicker False 5 ["a", "b", "c"]
      case feed [KDown, KDown] p of
        Continue q -> feed [KEnter] (setItems ["x", "y", "z"] q) `shouldBe` Chosen "x"
        _ -> expectationFailure "expected the picker to continue"

  describe "window" $ do
    let p = newPicker False 2 ["a", "b", "c", "d", "e"]
        windowAfter keys = case feed keys p of
          Continue q -> Just (window q)
          _ -> Nothing

    it "shows only as many rows as the height" $
      windowAfter [] `shouldBe` Just [(True, "a"), (False, "b")]

    it "scrolls down when the cursor leaves the window" $
      windowAfter [KDown, KDown, KDown] `shouldBe` Just [(False, "c"), (True, "d")]

    it "scrolls back up" $
      windowAfter [KDown, KDown, KDown, KUp, KUp, KUp] `shouldBe` Just [(True, "a"), (False, "b")]

    it "jumps to the end when wrapping upwards" $
      windowAfter [KUp] `shouldBe` Just [(False, "d"), (True, "e")]

    it "jumps back to the start when wrapping downwards" $
      windowAfter [KUp, KDown] `shouldBe` Just [(True, "a"), (False, "b")]
