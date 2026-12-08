{-# LANGUAGE LambdaCase #-}

module Workspaces.ConfigSpec (spec) where

import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Workspaces.Config
import Workspaces.Error (WorkspaceError (..))

spec :: Spec
spec = describe "loadConfigFrom" $ do
  it "is empty when the file does not exist or has nothing" $ do
    withSystemTempDirectory "ws" $ \dir ->
      loadConfigFrom (dir </> "config.yaml") `shouldReturn` Right emptyConfig
    loading "" `shouldReturn` Right emptyConfig

  it "reads the global mounts" $
    loading "mounts:\n  - ~/.gitconfig:~/.gitconfig:ro\n"
      `shouldReturn` Right (Config ["~/.gitconfig:~/.gitconfig:ro"])

  it "reports an invalid file" $ do
    result <- loading "mounts: 3\n"
    result `shouldSatisfy` \case
      Left (ConfigInvalid _ _) -> True
      _ -> False

loading :: String -> IO (Either WorkspaceError Config)
loading contents =
  withSystemTempDirectory "ws" $ \dir -> do
    let path = dir </> "config.yaml"
    writeFile path contents
    loadConfigFrom path
