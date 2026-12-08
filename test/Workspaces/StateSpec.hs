module Workspaces.StateSpec (spec) where

import qualified Data.Text as T
import Test.Hspec
import Workspaces.Error (WorkspaceError (..))
import Workspaces.State
import Workspaces.Types

spec :: Spec
spec = do
  describe "addWorkspace" $ do
    it "adds a workspace to an empty state" $
      fmap (findWorkspace (mkName "my-game")) (addWorkspace (mkWs "my-game") emptyState)
        `shouldBe` Right (Right (mkWs "my-game"))

    it "rejects a workspace whose name already exists" $
      addWorkspace (mkWs "my-game") (addOk (mkWs "my-game"))
        `shouldBe` Left (WorkspaceAlreadyExists "my-game")

  describe "findWorkspace" $ do
    it "returns WorkspaceNotFound when the name is missing" $
      findWorkspace (mkName "missing") emptyState
        `shouldBe` Left (WorkspaceNotFound "missing")

    it "returns the stored workspace" $
      findWorkspace (mkName "my-game") (addOk (mkWs "my-game"))
        `shouldBe` Right (mkWs "my-game")

  describe "removeWorkspace" $ do
    it "removes an existing workspace" $
      fmap (findWorkspace (mkName "my-game")) (removeWorkspace (mkName "my-game") (addOk (mkWs "my-game")))
        `shouldBe` Right (Left (WorkspaceNotFound "my-game"))

    it "returns WorkspaceNotFound when the name is missing" $
      removeWorkspace (mkName "missing") emptyState
        `shouldBe` Left (WorkspaceNotFound "missing")

    it "keeps the other workspaces" $
      fmap (findWorkspace (mkName "api")) (removeWorkspace (mkName "game") (addWs (mkWs "api") (addOk (mkWs "game"))))
        `shouldBe` Right (Right (mkWs "api"))

-- Only for tests: the inputs are known to be valid.
mkName :: T.Text -> WorkspaceName
mkName t = either (error . show) id (workspaceName t)

mkWs :: T.Text -> Workspace
mkWs t = Workspace {name = mkName t, image = "ubuntu:24.04", mounts = [], globals = []}

addOk :: Workspace -> State
addOk ws = addWs ws emptyState

addWs :: Workspace -> State -> State
addWs ws st = either (error . show) id (addWorkspace ws st)
