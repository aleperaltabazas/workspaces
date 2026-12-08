module Workspaces.ImageSpec (spec) where

import Data.List (isInfixOf)
import Test.Hspec
import Workspaces.Image

spec :: Spec
spec = do
  describe "containerUser" $ do
    it "keeps a valid host username" $ do
      containerUser "alice" `shouldBe` "alice"
      containerUser "_svc-user2" `shouldBe` "_svc-user2"

    it "falls back to dev for names useradd would reject" $
      map containerUser ["", "Alice", "john.doe", "corp\\alice", "my user", "1user", replicate 33 'a']
        `shouldBe` replicate 7 "dev"

    it "falls back to dev for names already taken in the image" $
      map containerUser ["root", "mail", "sudo"] `shouldBe` replicate 3 "dev"

  describe "baseImageTag" $
    it "depends on the UID, the GID and the username" $ do
      baseImageTag 1000 1000 "alice" `shouldBe` "ws-base:uid1000-gid1000-alice"
      baseImageTag 1001 1000 "root" `shouldBe` "ws-base:uid1001-gid1000-dev"

  describe "baseDockerfile" $
    it "is embedded from support/Dockerfile.base" $ do
      "FROM ubuntu:24.04" `isInfixOf` baseDockerfile `shouldBe` True
      "USER ${HOST_USER}" `isInfixOf` baseDockerfile `shouldBe` True
