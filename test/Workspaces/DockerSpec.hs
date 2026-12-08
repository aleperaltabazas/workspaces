module Workspaces.DockerSpec (spec) where

import qualified Data.Text as T
import Test.Hspec
import Workspaces.Docker
import Workspaces.Types

spec :: Spec
spec = do
  describe "createArgs" $ do
    it "builds the create command for a workspace without mounts" $
      createArgs (mkWs "my-game" [])
        `shouldBe` [ "create", "--init",
                     "--name", "my-game",
                     "--hostname", "my-game",
                     "ubuntu:24.04", "sleep", "infinity"
                   ]

    it "adds one --mount per mount, in order" $
      createArgs (mkWs "my-game" [code, assets])
        `shouldBe` [ "create", "--init",
                     "--name", "my-game",
                     "--hostname", "my-game",
                     "--mount", "type=bind,source=/home/me/code,target=/workspace/code",
                     "--mount", "type=bind,source=/home/me/assets,target=/workspace/assets,readonly",
                     "ubuntu:24.04", "sleep", "infinity"
                   ]

  describe "mountArg" $ do
    it "marks read-write mounts without readonly" $
      mountArg code `shouldBe` "type=bind,source=/home/me/code,target=/workspace/code"

    it "marks read-only mounts with readonly" $
      mountArg assets `shouldBe` "type=bind,source=/home/me/assets,target=/workspace/assets,readonly"

  describe "execArgs" $ do
    it "asks for a TTY when attached to a terminal" $
      execArgs True (mkWs "my-game" []).name ["bash"]
        `shouldBe` ["exec", "-i", "-t", "my-game", "bash"]

    it "only keeps stdin open without a terminal" $
      execArgs False (mkWs "my-game" []).name ["bash", "-lc", "ls -la"]
        `shouldBe` ["exec", "-i", "my-game", "bash", "-lc", "ls -la"]

  describe "parseRunning" $ do
    it "reads true as running" $
      parseRunning "true\n" `shouldBe` Running

    it "reads false as not running" $
      parseRunning "false\n" `shouldBe` NotRunning

code, assets :: Mount
code = Mount {hostPath = "/home/me/code", containerPath = "/workspace/code", accessMode = ReadWrite}
assets = Mount {hostPath = "/home/me/assets", containerPath = "/workspace/assets", accessMode = ReadOnly}

mkWs :: T.Text -> [Mount] -> Workspace
mkWs t ms = Workspace {name = either (error . show) id (workspaceName t), image = "ubuntu:24.04", mounts = ms}
