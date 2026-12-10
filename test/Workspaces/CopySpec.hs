module Workspaces.CopySpec (spec) where

import Test.Hspec
import Workspaces.Copy
import Workspaces.Types

spec :: Spec
spec = describe "copySteps" $ do
  let workspace = either (error . show) id (workspaceName "my-game")

  it "copies a file after creating its parent directory" $
    copySteps workspace (Mount "/host/.gitconfig" "/home/me/.gitconfig" Copy) False
      `shouldBe` [ ["exec", "my-game", "mkdir", "-p", "/home/me"],
                   ["cp", "/host/.gitconfig", "my-game:/home/me/.gitconfig"]
                 ]

  it "copies the contents of a directory into the destination" $
    copySteps workspace (Mount "/host/scripts" "/home/me/scripts" Copy) True
      `shouldBe` [ ["exec", "my-game", "mkdir", "-p", "/home/me/scripts"],
                   ["cp", "/host/scripts/.", "my-game:/home/me/scripts"]
                 ]
