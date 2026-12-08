module Workspaces.Command.Ps (run) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import qualified Data.Map.Strict as M
import Workspaces.Command.Common (printWorkspace)
import Workspaces.Docker (ContainerStatus (..), containerStatus)
import Workspaces.Run
import Workspaces.State (State (..))
import Workspaces.Types

-- | Lista los workspaces cuyo container está corriendo. Consulta a Docker uno por uno.
run :: Run ()
run = do
  st <- asks (.state)
  running <- filterM isRunning (M.elems st.workspaces)
  liftIO $
    if null running
      then putStrLn "no running workspaces"
      else mapM_ printWorkspace running

isRunning :: Workspace -> Run Bool
isRunning ws = do
  status <- orThrowIO (containerStatus ws.name)
  pure (status == Running)
