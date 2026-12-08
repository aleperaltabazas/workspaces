module Workspaces.StoreSpec (spec) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Workspaces.Error (WorkspaceError (..))
import Workspaces.State
import Workspaces.Store
import Workspaces.Types

spec :: Spec
spec = do
  describe "loadStateFrom" $ do
    it "returns an empty state when the file does not exist" $
      withSystemTempDirectory "ws" $ \d ->
        loadStateFrom (d </> "workspaces.json") `shouldReturn` Right emptyState

    it "fails with StateCorrupt on invalid JSON" $
      withSystemTempDirectory "ws" $ \d -> do
        let p = d </> "workspaces.json"
        writeFile p "{not json"
        r <- loadStateFrom p
        r `shouldSatisfy` isCorrupt

    it "fails with StateCorrupt when two workspaces share a name" $
      withSystemTempDirectory "ws" $ \d -> do
        let p = d </> "workspaces.json"
        BL.writeFile p (encode [mkWs "my-game", mkWs "my-game"])
        r <- loadStateFrom p
        r `shouldSatisfy` isCorrupt

  describe "saveStateTo and loadStateFrom" $
    it "round-trips a saved state, creating missing directories" $
      withSystemTempDirectory "ws" $ \d -> do
        let p = d </> "nested" </> "workspaces.json"
            st = addWs (mkWs "api") (addWs (mkWs "my-game") emptyState)
        saveStateTo p st
        loadStateFrom p `shouldReturn` Right st

isCorrupt :: Either WorkspaceError State -> Bool
isCorrupt (Left (StateCorrupt _ _)) = True
isCorrupt _ = False

mkName :: T.Text -> WorkspaceName
mkName t = either (error . show) id (workspaceName t)

mkWs :: T.Text -> Workspace
mkWs t = Workspace {name = mkName t, image = "ubuntu:24.04", mounts = [], globals = []}

addWs :: Workspace -> State -> State
addWs ws st = either (error . show) id (addWorkspace ws st)
