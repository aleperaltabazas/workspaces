module Workspaces.ImageSpec (spec) where

import Data.List (isInfixOf)
import Test.Hspec
import Workspaces.Image

spec :: Spec
spec = do
  describe "baseImageTag" $
    it "depends on both the UID and the GID" $ do
      baseImageTag 1000 1000 `shouldBe` "ws-base:uid1000-gid1000"
      baseImageTag 1001 1000 `shouldBe` "ws-base:uid1001-gid1000"

  describe "baseDockerfile" $
    it "is embedded from support/Dockerfile.base" $ do
      "FROM ubuntu:24.04" `isInfixOf` baseDockerfile `shouldBe` True
      "USER dev" `isInfixOf` baseDockerfile `shouldBe` True
