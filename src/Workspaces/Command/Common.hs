module Workspaces.Command.Common
  ( printWorkspace,
    execInWorkspace,
  )
where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import System.Exit (exitWith)
import System.IO (hIsTerminalDevice, stdin)
import Workspaces.Docker (ContainerStatus (..), attachDocker, containerStatus, execArgs)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Run
import Workspaces.Types

printWorkspace :: Workspace -> IO ()
printWorkspace ws = putStrLn (T.unpack (unWorkspaceName ws.name) ++ "\t" ++ T.unpack ws.image)

-- | Ejecuta un comando dentro de un workspace corriendo y sale con su mismo código.
execInWorkspace :: T.Text -> [String] -> Run ()
execInWorkspace input cmd = do
  ws <- lookupWorkspace input
  status <- orThrowIO (containerStatus ws.name)
  unless (status == Running) $ orThrow (Left (WorkspaceNotRunning input))
  isTerminal <- liftIO (hIsTerminalDevice stdin)
  code <- orThrowIO (attachDocker (execArgs isTerminal ws.name cmd))
  liftIO (exitWith code)
