module Workspaces.TypesSpec (spec) where

import Data.Aeson (decode, encode)
import Data.Either (isLeft, isRight)
import qualified Data.Text as T
import Test.Hspec
import Workspaces.Types

spec :: Spec
spec = do
  describe "workspaceName" $ do
    it "accepts lowercase letters, digits and hyphens" $ do
      workspaceName "my-game" `shouldSatisfy` isRight
      workspaceName "a" `shouldSatisfy` isRight
      workspaceName "java21" `shouldSatisfy` isRight

    it "accepts exactly 63 characters" $
      workspaceName (T.replicate 63 "a") `shouldSatisfy` isRight

    it "rejects an empty name" $
      workspaceName "" `shouldSatisfy` isLeft

    it "rejects more than 63 characters" $
      workspaceName (T.replicate 64 "a") `shouldSatisfy` isLeft

    it "rejects uppercase letters" $
      workspaceName "My-Game" `shouldSatisfy` isLeft

    it "rejects underscores" $
      workspaceName "my_game" `shouldSatisfy` isLeft

    it "rejects non-ASCII characters" $
      workspaceName "gäme" `shouldSatisfy` isLeft

    it "rejects a leading hyphen" $
      workspaceName "-game" `shouldSatisfy` isLeft

    it "rejects a trailing hyphen" $
      workspaceName "game-" `shouldSatisfy` isLeft

    it "keeps the name it was given" $
      fmap unWorkspaceName (workspaceName "my-game") `shouldBe` Right "my-game"

  describe "WorkspaceName JSON" $ do
    it "round-trips a valid name" $
      decode (encode (mkName "my-game")) `shouldBe` Just (mkName "my-game")

    it "fails to parse an invalid name" $
      (decode "\"My_Game\"" :: Maybe WorkspaceName) `shouldBe` Nothing

-- Only for tests: the names used here are known to be valid.
mkName :: T.Text -> WorkspaceName
mkName t = either (error . T.unpack) id (workspaceName t)
