module Workspaces.Command.New (run) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ask)
import qualified Data.Text as T
import Workspaces.Docker (createArgs)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Image (ensureBaseImage)
import Workspaces.Mounts (resolveMounts)
import Workspaces.Run
import Workspaces.State (addWorkspace, findWorkspace)
import Workspaces.Store (saveState)
import Workspaces.Types

-- | Crea un workspace: construye la imagen base si falta, crea el container y guarda el estado.
-- Cada mount es PATH[:DEST][:ro|rw]; por defecto va a /workspace/<nombre>, en lectura y escritura.
run :: T.Text -> [String] -> Run ()
run input specs = do
  context <- ask
  n <- orThrow (workspaceName input)
  case findWorkspace n context.state of
    Right _ -> orThrow (Left (WorkspaceAlreadyExists input))
    Left _ -> pure ()
  homes <- mountHomes
  mountList <- orThrowIO (resolveMounts homes specs)
  global <- currentGlobals
  tag <- orThrowIO (ensureBaseImage context.uid context.gid context.username)
  let ws = Workspace {name = n, image = tag, mounts = mountList, globals = global}
  _ <- docker (createArgs ws)
  st' <- orThrow (addWorkspace ws context.state)
  liftIO (saveState st')
  liftIO (putStrLn ("created workspace " ++ T.unpack input))
