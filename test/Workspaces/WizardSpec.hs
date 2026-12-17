module Workspaces.WizardSpec (spec) where

import Data.Either (isLeft)
import qualified Data.Text as T
import Test.Hspec
import Workspaces.Types
import Workspaces.Wizard

spec :: Spec
spec = do
  describe "validName" $ do
    it "accepts a free, valid name" $
      fmap unWorkspaceName (validName (const False) "my-game") `shouldBe` Right "my-game"

    it "gives the same reason as ws new NAME for an invalid name" $
      validName (const False) "My_Game"
        `shouldBe` Left "workspace name may only contain lowercase letters, digits and hyphens: My_Game"

    it "rejects a name that is taken" $
      validName (\n -> unWorkspaceName n == "my-game") "my-game"
        `shouldBe` Left "a workspace named my-game already exists"

    it "rejects an empty name" $
      validName (const False) "" `shouldSatisfy` isLeft

  describe "mountSpec" $
    it "appends the mode" $
      mountSpec "src/" "ro" `shouldBe` "src/:ro"

  describe "renderCommand" $ do
    let answers = Answers {chosenName = "my-game", chosenTemplate = Nothing, chosenMounts = []}

    it "is just the name when nothing else was chosen" $
      renderCommand answers `shouldBe` "ws new my-game"

    it "adds the template and the mounts" $
      renderCommand answers {chosenTemplate = Just (T.pack "java-21"), chosenMounts = ["./:rw", "~/docs/:ro"]}
        `shouldBe` "ws new my-game -t java-21 ./:rw ~/docs/:ro"

    it "quotes paths with spaces or quotes" $
      renderCommand answers {chosenMounts = ["my dir/:rw", "it's/:ro"]}
        `shouldBe` "ws new my-game 'my dir/:rw' 'it'\\''s/:ro'"
