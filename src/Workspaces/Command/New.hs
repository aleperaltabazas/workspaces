module Workspaces.Command.New (run) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ask)
import qualified Data.Text as T
import System.Directory (makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, takeFileName, (</>))
import Workspaces.Docker (createArgs)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Image (ensureBaseImage)
import Workspaces.Run
import Workspaces.State (addWorkspace, findWorkspace)
import Workspaces.Store (saveState)
import Workspaces.Types

-- | Crea un workspace: construye la imagen base si falta, crea el container y guarda el estado.
-- Cada path se monta en /workspace/<basename>, en lectura y escritura.
run :: T.Text -> [FilePath] -> Run ()
run input paths = do
  context <- ask
  n <- orThrow (workspaceName input)
  case findWorkspace n context.state of
    Right _ -> orThrow (Left (WorkspaceAlreadyExists input))
    Left _ -> pure ()
  mountList <- liftIO (traverse mountFor paths)
  tag <- orThrowIO (ensureBaseImage context.uid context.gid context.username)
  let ws = Workspace {name = n, image = tag, mounts = mountList}
  _ <- docker (createArgs ws)
  st' <- orThrow (addWorkspace ws context.state)
  liftIO (saveState st')
  liftIO (putStrLn ("created workspace " ++ T.unpack input))

-- | Monta un path del host en /workspace/<basename>.
mountFor :: FilePath -> IO Mount
mountFor p = do
  absPath <- makeAbsolute p
  let base = takeFileName (dropTrailingPathSeparator absPath)
  pure Mount {hostPath = absPath, containerPath = "/workspace" </> base, accessMode = ReadWrite}
