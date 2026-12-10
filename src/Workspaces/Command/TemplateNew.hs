{-# LANGUAGE LambdaCase #-}

module Workspaces.Command.TemplateNew (run) where

import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ask)
import qualified Data.Text as T
import System.Directory (copyFile, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Workspaces.Command.Common (existingTemplate)
import Workspaces.Docker (attachDocker, imageExists)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Image (containerUser, ensureBaseImage)
import Workspaces.Run
import Workspaces.Template (templateDockerfile, templateImage)

-- | Construye la imagen de un template corriendo el script sobre otro template o
-- sobre la imagen base.
-- La salida del build se muestra a medida que avanza.
run :: T.Text -> Maybe T.Text -> FilePath -> Run ()
run input parent script = do
  context <- ask
  tag <- orThrow (templateImage input)
  exists <- orThrowIO (imageExists (T.unpack tag))
  when exists $ orThrow (Left (TemplateAlreadyExists input))
  hasScript <- liftIO (doesFileExist script)
  unless hasScript $ orThrow (Left (ScriptMissing script))
  base <- case parent of
    Nothing -> orThrowIO (ensureBaseImage context.uid context.gid context.username)
    Just p -> existingTemplate p
  result <- liftIO $ withSystemTempDirectory "ws-template" $ \dir -> do
    writeFile (dir </> "Dockerfile") (templateDockerfile base (containerUser context.username))
    copyFile script (dir </> "setup.sh")
    -- sin caché: recrear un template tiene que volver a correr el script
    attachDocker ["build", "--no-cache", "-t", T.unpack tag, dir]
  orThrow result >>= \case
    ExitSuccess -> liftIO (putStrLn ("created template " ++ T.unpack input))
    ExitFailure code -> orThrow (Left (TemplateBuildFailed input code))
