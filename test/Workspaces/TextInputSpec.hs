module Workspaces.TextInputSpec (spec) where

import Test.Hspec
import Workspaces.Picker (Key (..))
import Workspaces.TextInput

-- | Acepta cualquier texto no vacío y devuelve su largo.
validate :: String -> Either String Int
validate s
  | null s = Left "cannot be empty"
  | otherwise = Right (length s)

-- | Aplica las teclas en orden; se detiene en cuanto el campo termina.
feed :: [Key] -> TextInput -> TextStep Int
feed [] t = Editing t
feed (k : ks) t = case textStep validate k t of
  Editing t' -> feed ks t'
  done -> done

typed :: String -> [Key]
typed = map KChar

spec :: Spec
spec = describe "textStep" $ do
  it "accumulates typed characters" $
    feed (typed "abc") newTextInput `shouldBe` Editing (TextInput "abc" Nothing)

  it "deletes with Backspace, and does nothing on an empty value" $ do
    feed (typed "abc" ++ [KBackspace]) newTextInput `shouldBe` Editing (TextInput "ab" Nothing)
    feed [KBackspace] newTextInput `shouldBe` Editing newTextInput

  it "submits the validated value on Enter" $
    feed (typed "abc" ++ [KEnter]) newTextInput `shouldBe` Submitted 3

  it "keeps editing and reports why when validation fails" $
    feed [KEnter] newTextInput `shouldBe` Editing (TextInput "" (Just "cannot be empty"))

  it "clears the problem as soon as the text changes" $
    feed [KEnter, KChar 'a'] newTextInput `shouldBe` Editing (TextInput "a" Nothing)

  it "ignores keys that do not edit the text" $
    feed (typed "a" ++ [KUp, KDown]) newTextInput `shouldBe` Editing (TextInput "a" Nothing)

  it "cancels" $
    feed (typed "a" ++ [KCancel]) newTextInput `shouldBe` Aborted
