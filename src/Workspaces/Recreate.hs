module Workspaces.Recreate (recreate) where

import Control.Exception (onException, throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import qualified Data.Text as T
import Workspaces.Docker (createArgs, runDocker)
import Workspaces.Image (nextWorkspaceImage, removeWorkspaceImage)
import Workspaces.Run
import Workspaces.State (updateWorkspace)
import Workspaces.Store (saveState)
import Workspaces.Types

-- | Reemplaza el container de un workspace detenido por uno con los mounts de 'wanted'.
-- Docker no permite cambiarlos, así que se guarda el container en una imagen y se
-- crea de nuevo a partir de ella. Si algo falla, queda el anterior.
recreate :: Workspace -> Run ()
recreate wanted = do
  st <- asks (.state)
  old <- lookupWorkspace (unWorkspaceName wanted.name)
  let tag = nextWorkspaceImage old.name old.image
      new = Workspace {name = old.name, image = tag, mounts = wanted.mounts, globals = wanted.globals}
      container = T.unpack (unWorkspaceName old.name)
      -- sin colisiones posibles: un nombre de workspace no tiene puntos
      backup = container ++ ".ws-old"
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
  where
    must args = runDocker args >>= either throwIO (const (pure ()))
