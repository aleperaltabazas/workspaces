module Workspaces.ImageSpec (spec) where

import Data.List (isInfixOf)
import qualified Data.Text as T
import Test.Hspec
import Workspaces.Image
import Workspaces.Types (workspaceName)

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

  describe "contentHash" $ do
    it "matches the FNV-1a reference values" $ do
      contentHash "" `shouldBe` "cbf29ce484222325"
      contentHash "a" `shouldBe` "af63dc4c8601ec8c"

    it "changes when the content changes" $
      contentHash "FROM ubuntu:24.04" `shouldNotBe` contentHash "FROM ubuntu:26.04"

  describe "baseImageTag" $
    it "depends on the UID, the GID, the username and the Dockerfile" $ do
      let hash = T.pack (contentHash baseDockerfile)
      baseImageTag 1000 1000 "alice" `shouldBe` "ws-base:uid1000-gid1000-alice-" <> hash
      baseImageTag 1001 1000 "root" `shouldBe` "ws-base:uid1001-gid1000-dev-" <> hash

  describe "nextWorkspaceImage" $
    it "numbers the images of a workspace" $ do
      let name = either (error . show) id (workspaceName "my-game")
      nextWorkspaceImage name "ws-base:uid1000" `shouldBe` "ws-workspace:my-game.1"
      nextWorkspaceImage name "ws-workspace:my-game.1" `shouldBe` "ws-workspace:my-game.2"

  describe "isWorkspaceImage" $
    it "does not match the shared base image" $ do
      isWorkspaceImage "ws-workspace:my-game.1" `shouldBe` True
      isWorkspaceImage "ws-base:uid1000-gid1000" `shouldBe` False

  describe "baseDockerfile" $
    it "is embedded from support/Dockerfile.base" $ do
      "FROM ubuntu:24.04" `isInfixOf` baseDockerfile `shouldBe` True
      "USER ${HOST_USER}" `isInfixOf` baseDockerfile `shouldBe` True
