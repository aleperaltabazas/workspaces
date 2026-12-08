module Workspaces.Command.Rm (run) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import qualified Data.Text as T
import Workspaces.Docker (ContainerStatus (..), containerStatus)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Image (removeWorkspaceImage)
import Workspaces.Run
import Workspaces.State (removeWorkspace)
import Workspaces.Store (saveState)
import Workspaces.Types

-- | Borra el container y después el workspace del estado. Un workspace corriendo no se borra.
run :: T.Text -> Run ()
run input = do
  ws <- lookupWorkspace input
  status <- orThrowIO (containerStatus ws.name)
  case status of
    Running -> orThrow (Left (WorkspaceRunning input))
    NotRunning -> do
      _ <- docker ["rm", T.unpack (unWorkspaceName ws.name)]
      pure ()
    NoContainer -> pure ()
  st <- asks (.state)
  st' <- orThrow (removeWorkspace ws.name st)
  liftIO $ do
    saveState st'
    removeWorkspaceImage ws.image
    putStrLn ("removed workspace " ++ T.unpack input)
