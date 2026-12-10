module Workspaces.Command.Start (run) where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Workspaces.Copy (checkCopySources, copyMounts)
import Workspaces.Docker (ContainerStatus (..), containerStatus)
import Workspaces.Mounts (effectiveMounts)
import Workspaces.Recreate (recreate)
import Workspaces.Run
import Workspaces.Types

-- | Arranca el container del workspace. Si los mounts globales cambiaron desde que
-- se creó, antes lo recrea. Al arrancar copia los mounts 'Copy'; si ya estaba
-- corriendo no los toca, para no pisar cambios hechos adentro.
run :: T.Text -> Run ()
run input = do
  ws <- lookupWorkspace input
  status <- orThrowIO (containerStatus ws.name)
  case status of
    NotRunning -> do
      global <- currentGlobals
      let wanted = Workspace {name = ws.name, image = ws.image, mounts = ws.mounts, globals = global}
      when (effectiveMounts ws.mounts global /= effectiveMounts ws.mounts ws.globals) $ do
        liftIO (putStrLn "global mounts changed, recreating the container")
        recreate wanted
      checkCopySources wanted
      startContainer ws
      copyMounts wanted
    _ -> startContainer ws
  liftIO (putStrLn ("started workspace " ++ T.unpack input))
  where
    startContainer :: Workspace -> Run ()
    startContainer ws = do
      _ <- docker ["start", T.unpack (unWorkspaceName ws.name)]
      pure ()
