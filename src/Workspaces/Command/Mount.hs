module Workspaces.Command.Mount (run) where

import Control.Exception (onException, throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import qualified Data.Text as T
import Workspaces.Docker (ContainerStatus (..), containerStatus, createArgs, runDocker)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Image (nextWorkspaceImage, removeWorkspaceImage)
import Workspaces.Mounts (mergeMounts, resolveMounts)
import Workspaces.Run
import Workspaces.State (updateWorkspace)
import Workspaces.Store (saveState)
import Workspaces.Types

-- | Agrega mounts a un workspace detenido. Docker no permite cambiarlos, así que
-- se guarda el container en una imagen y se crea de nuevo a partir de ella.
run :: Bool -> T.Text -> [String] -> Run ()
run force input specs = do
  old <- lookupWorkspace input
  status <- orThrowIO (containerStatus old.name)
  case status of
    Running -> orThrow (Left (WorkspaceRunning input))
    NoContainer -> orThrow (Left (ContainerMissing input))
    NotRunning -> pure ()
  added <- orThrowIO (resolveMounts specs)
  merged <- orThrow (mergeMounts force old.mounts added)

  let tag = nextWorkspaceImage old.name old.image
      new = Workspace {name = old.name, image = tag, mounts = merged}
      container = T.unpack (unWorkspaceName old.name)
      -- sin colisiones posibles: un nombre de workspace no tiene puntos
      backup = container ++ ".ws-old"
  st <- asks (.state)
  st' <- orThrow (updateWorkspace new st)

  _ <- docker ["commit", container, T.unpack tag]
  _ <- docker ["rename", container, backup]
  liftIO $ do
    -- algunos mounts inválidos pasan `create` y recién fallan al arrancar:
    -- se prueba el container nuevo antes de borrar el anterior
    ( do
        must (createArgs new)
        must ["start", container]
        must ["stop", container]
        saveState st'
      )
      `onException` do
        _ <- runDocker ["rm", "-f", container]
        _ <- runDocker ["rename", backup, container]
        removeWorkspaceImage tag
    _ <- runDocker ["rm", backup]
    removeWorkspaceImage old.image
    putStrLn ("updated mounts of workspace " ++ T.unpack input)
  where
    must args = runDocker args >>= either throwIO (const (pure ()))
