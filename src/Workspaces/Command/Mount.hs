module Workspaces.Command.Mount (run) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Workspaces.Docker (ContainerStatus (..), containerStatus)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Mounts (mergeMounts, resolveMounts)
import Workspaces.Recreate (recreate)
import Workspaces.Run
import Workspaces.Types

-- | Agrega mounts a un workspace detenido.
run :: Bool -> T.Text -> [String] -> Run ()
run force input specs = do
  old <- lookupWorkspace input
  status <- orThrowIO (containerStatus old.name)
  case status of
    Running -> orThrow (Left (WorkspaceRunning input))
    NoContainer -> orThrow (Left (ContainerMissing input))
    NotRunning -> pure ()
  homes <- mountHomes
  added <- orThrowIO (resolveMounts homes specs)
  merged <- orThrow (mergeMounts force old.mounts added)
  global <- currentGlobals
  recreate Workspace {name = old.name, image = old.image, mounts = merged, globals = global}
  liftIO (putStrLn ("updated mounts of workspace " ++ T.unpack input))
