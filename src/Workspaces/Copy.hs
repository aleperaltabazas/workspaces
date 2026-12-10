module Workspaces.Copy
  ( copySteps,
    checkCopySources,
    copyMounts,
  )
where

import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesPathExist)
import System.FilePath (takeDirectory)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Mounts (effectiveMounts)
import Workspaces.Run
import Workspaces.Types

-- | Comandos de docker para copiar un mount 'Copy' a un container que está corriendo.
-- Un directorio se copia por dentro (origen/.), para que el destino sea su copia.
-- Se crea el directorio destino porque `docker cp` falla si el padre no existe.
copySteps :: WorkspaceName -> Mount -> Bool -> [[String]]
copySteps n m isDir
  | isDir = [mkdir m.containerPath, cp (m.hostPath ++ "/.")]
  | otherwise = [mkdir (takeDirectory m.containerPath), cp m.hostPath]
  where
    container = T.unpack (unWorkspaceName n)
    mkdir dir = ["exec", container, "mkdir", "-p", dir]
    cp source = ["cp", source, container ++ ":" ++ m.containerPath]

copyMountsOf :: Workspace -> [Mount]
copyMountsOf ws = [m | m <- effectiveMounts ws.mounts ws.globals, m.accessMode == Copy]

-- | Falla si falta el origen de algún mount 'Copy'. Se llama antes de arrancar, para
-- no dejar el container corriendo cuando el comando falla.
checkCopySources :: Workspace -> Run ()
checkCopySources ws =
  forM_ (copyMountsOf ws) $ \m -> do
    exists <- liftIO (doesPathExist m.hostPath)
    unless exists $ orThrow (Left (MountSourceMissing m.hostPath))

-- | Copia al container los mounts 'Copy' del workspace. Pisa lo que haya en el destino.
copyMounts :: Workspace -> Run ()
copyMounts ws =
  forM_ (copyMountsOf ws) $ \m -> do
    isDir <- liftIO (doesDirectoryExist m.hostPath)
    forM_ (copySteps ws.name m isDir) docker
