module Workspaces.Command.Common
  ( printWorkspace,
    execInWorkspace,
    existingTemplate,
  )
where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import System.Exit (exitWith)
import System.IO (hIsTerminalDevice, stdin)
import Workspaces.Docker (ContainerStatus (..), attachDocker, containerStatus, execArgs, imageExists)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Run
import Workspaces.Template (templateImage)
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
  colorTerm <- liftIO (lookupEnv "COLORTERM")
  code <- orThrowIO (attachDocker (execArgs isTerminal colorTerm ws.name cmd))
  liftIO (exitWith code)

-- | El tag de la imagen de un template, que tiene que existir.
existingTemplate :: T.Text -> Run T.Text
existingTemplate input = do
  tag <- orThrow (templateImage input)
  exists <- orThrowIO (imageExists (T.unpack tag))
  unless exists $ orThrow (Left (TemplateNotFound input))
  pure tag
