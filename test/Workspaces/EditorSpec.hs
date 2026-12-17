module Workspaces.EditorSpec (spec) where

import Test.Hspec
import Workspaces.Editor
import Workspaces.Key

spec :: Spec
spec = describe "editText" $ do
  it "inserts at the cursor, not only at the end" $ do
    editText (KChar 'x') "abc" 3 `shouldBe` Just ("abcx", 4)
    editText (KChar 'x') "abc" 1 `shouldBe` Just ("axbc", 2)
    editText (KChar 'x') "abc" 0 `shouldBe` Just ("xabc", 1)

  it "deletes the character before the cursor on Backspace" $ do
    editText KBackspace "abc" 3 `shouldBe` Just ("ab", 2)
    editText KBackspace "abc" 2 `shouldBe` Just ("ac", 1)
    editText KBackspace "abc" 0 `shouldBe` Just ("abc", 0)

  it "deletes the character under the cursor on Delete" $ do
    editText KDelete "abc" 1 `shouldBe` Just ("ac", 1)
    editText KDelete "abc" 3 `shouldBe` Just ("abc", 3)

  it "moves left and right without leaving the text" $ do
    editText KLeft "abc" 2 `shouldBe` Just ("abc", 1)
    editText KLeft "abc" 0 `shouldBe` Just ("abc", 0)
    editText KRight "abc" 2 `shouldBe` Just ("abc", 3)
    editText KRight "abc" 3 `shouldBe` Just ("abc", 3)

  it "jumps to the start and to the end" $ do
    editText KHome "abc" 2 `shouldBe` Just ("abc", 0)
    editText KEnd "abc" 1 `shouldBe` Just ("abc", 3)

  it "works with an empty text" $ do
    editText KBackspace "" 0 `shouldBe` Just ("", 0)
    editText KDelete "" 0 `shouldBe` Just ("", 0)
    editText KRight "" 0 `shouldBe` Just ("", 0)

  it "pulls an out-of-range cursor back into the text" $ do
    editText (KChar 'x') "ab" 9 `shouldBe` Just ("abx", 3)
    editText (KChar 'x') "ab" (-4) `shouldBe` Just ("xab", 1)

  it "ignores keys that do not edit" $
    map (\k -> editText k "abc" 1) [KUp, KDown, KEnter, KCancel] `shouldBe` replicate 4 Nothing
