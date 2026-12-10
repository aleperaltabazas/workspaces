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

    it "adds one --mount per mount, sorted by destination" $
      createArgs (mkWs "my-game" [code, assets])
        `shouldBe` [ "create", "--init",
                     "--name", "my-game",
                     "--hostname", "my-game",
                     "--mount", "type=bind,source=/home/me/assets,target=/workspace/assets,readonly",
                     "--mount", "type=bind,source=/home/me/code,target=/workspace/code",
                     "ubuntu:24.04", "sleep", "infinity"
                   ]

    it "leaves copy mounts out: they are not bind mounts" $
      createArgs (mkWs "my-game" [notes])
        `shouldBe` [ "create", "--init",
                     "--name", "my-game",
                     "--hostname", "my-game",
                     "ubuntu:24.04", "sleep", "infinity"
                   ]

  describe "mountArg" $ do
    it "has no argument for copy mounts" $
      mountArg notes `shouldBe` Nothing

    it "marks read-write mounts without readonly" $
      mountArg code `shouldBe` Just "type=bind,source=/home/me/code,target=/workspace/code"

    it "marks read-only mounts with readonly" $
      mountArg assets `shouldBe` Just "type=bind,source=/home/me/assets,target=/workspace/assets,readonly"

  describe "execArgs" $ do
    it "asks for a TTY with colors when attached to a terminal" $
      execArgs True (Just "truecolor") (mkWs "my-game" []).name ["bash"]
        `shouldBe` ["exec", "-i", "-t", "-e", "TERM=xterm-256color", "-e", "COLORTERM=truecolor", "my-game", "bash"]

    it "omits COLORTERM when the host does not define it" $
      execArgs True Nothing (mkWs "my-game" []).name ["bash"]
        `shouldBe` ["exec", "-i", "-t", "-e", "TERM=xterm-256color", "my-game", "bash"]

    it "only keeps stdin open without a terminal" $
      execArgs False (Just "truecolor") (mkWs "my-game" []).name ["bash", "-lc", "ls -la"]
        `shouldBe` ["exec", "-i", "my-game", "bash", "-lc", "ls -la"]

  describe "parseRunning" $ do
    it "reads true as running" $
      parseRunning "true\n" `shouldBe` Running

    it "reads false as not running" $
      parseRunning "false\n" `shouldBe` NotRunning

code, assets, notes :: Mount
code = Mount {hostPath = "/home/me/code", containerPath = "/workspace/code", accessMode = ReadWrite}
notes = Mount {hostPath = "/home/me/.gitconfig", containerPath = "/home/me/.gitconfig", accessMode = Copy}
assets = Mount {hostPath = "/home/me/assets", containerPath = "/workspace/assets", accessMode = ReadOnly}

mkWs :: T.Text -> [Mount] -> Workspace
mkWs t ms = Workspace {name = either (error . show) id (workspaceName t), image = "ubuntu:24.04", mounts = ms, globals = []}
