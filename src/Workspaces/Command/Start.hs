module Workspaces.Command.Start (run) where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Workspaces.Docker (ContainerStatus (..), containerStatus)
import Workspaces.Mounts (effectiveMounts)
import Workspaces.Recreate (recreate)
import Workspaces.Run
import Workspaces.Types

-- | Arranca el container del workspace. Si los mounts globales cambiaron desde que
-- se creó, antes lo recrea.
run :: T.Text -> Run ()
run input = do
  ws <- lookupWorkspace input
  status <- orThrowIO (containerStatus ws.name)
  when (status == NotRunning) $ do
    global <- currentGlobals
    when (effectiveMounts ws.mounts global /= effectiveMounts ws.mounts ws.globals) $ do
      liftIO (putStrLn "global mounts changed, recreating the container")
      recreate Workspace {name = ws.name, image = ws.image, mounts = ws.mounts, globals = global}
  _ <- docker ["start", T.unpack (unWorkspaceName ws.name)]
  liftIO (putStrLn ("started workspace " ++ T.unpack input))
