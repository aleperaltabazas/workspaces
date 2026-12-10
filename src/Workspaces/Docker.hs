module Workspaces.Docker
  ( createArgs,
    mountArg,
    runDocker,
    imageExists,
    attachDocker,
    execArgs,
    ContainerStatus (..),
    containerStatus,
    parseRunning,
  )
where

import Control.Exception (IOException, try)
import qualified Data.Text as T
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (..), proc, readProcessWithExitCode, waitForProcess, withCreateProcess)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Mounts (effectiveMounts)
import Workspaces.Types

-- | Argumentos de `docker create` para un workspace. Función pura: no ejecuta nada.
-- El container corre `sleep infinity` con init, para que `ws stop` sea rápido.
createArgs :: Workspace -> [String]
createArgs ws =
  [ "create",
    "--init",
    "--name", n,
    "--hostname", n
  ]
    ++ concat [["--mount", arg] | m <- effectiveMounts ws.mounts ws.globals, Just arg <- [mountArg m]]
    ++ [T.unpack ws.image, "sleep", "infinity"]
  where
    n = T.unpack (unWorkspaceName ws.name)

-- | Valor de `--mount` para un bind mount. Usamos `--mount` en vez de `-v`
-- porque su sintaxis no depende del orden de los campos con ':'.
-- Los mounts 'Copy' no son bind mounts: no tienen argumento.
mountArg :: Mount -> Maybe String
mountArg m = case m.accessMode of
  ReadWrite -> Just base
  ReadOnly -> Just (base ++ ",readonly")
  Copy -> Nothing
  where
    base = "type=bind,source=" ++ m.hostPath ++ ",target=" ++ m.containerPath

-- | Ejecuta `docker` con los argumentos dados y devuelve stdout.
-- Si el binario no existe o falla, devuelve un error del dominio.
runDocker :: [String] -> IO (Either WorkspaceError String)
runDocker args = do
  r <- try (readProcessWithExitCode "docker" args "")
  pure $ case r of
    Left e -> Left (DockerUnavailable (T.pack (show (e :: IOException))))
    Right (ExitSuccess, out, _) -> Right out
    Right (ExitFailure code, _, err) ->
      Left (DockerFailed (T.pack (unwords args)) code (T.pack err))

-- | Si hay una imagen con ese tag.
imageExists :: String -> IO (Either WorkspaceError Bool)
imageExists tag = do
  r <- runDocker ["image", "inspect", tag]
  pure $ case r of
    Right _ -> Right True
    Left (DockerFailed _ _ _) -> Right False
    Left e -> Left e

data ContainerStatus = Running | NotRunning | NoContainer
  deriving (Eq, Show)

-- | Estado del container de un workspace, según `docker container inspect`.
containerStatus :: WorkspaceName -> IO (Either WorkspaceError ContainerStatus)
containerStatus n = do
  r <- runDocker ["container", "inspect", "--format", "{{.State.Running}}", T.unpack (unWorkspaceName n)]
  pure $ case r of
    Right out -> Right (parseRunning out)
    Left (DockerFailed _ _ err)
      | "No such" `T.isInfixOf` err -> Right NoContainer
    Left e -> Left e

-- | Interpreta la salida de `{{.State.Running}}`.
parseRunning :: String -> ContainerStatus
parseRunning out = case T.strip (T.pack out) of
  "true" -> Running
  _ -> NotRunning

-- | Argumentos de `docker exec`. Con terminal se pide además un TTY y se habilitan los colores.
-- TERM va fijo porque el container puede no conocer el del host (kitty, alacritty, etc.).
-- El segundo argumento es el COLORTERM del host.
execArgs :: Bool -> Maybe String -> WorkspaceName -> [String] -> [String]
execArgs isTerminal colorTerm n cmd =
  ["exec", "-i"] ++ terminalArgs ++ [T.unpack (unWorkspaceName n)] ++ cmd
  where
    terminalArgs
      | isTerminal =
          ["-t", "-e", "TERM=xterm-256color"]
            ++ concat [["-e", "COLORTERM=" ++ value] | Just value <- [colorTerm]]
      | otherwise = []

-- | Como 'runDocker', pero conectado a la terminal del usuario: no captura nada.
-- Devuelve el código de salida del comando.
attachDocker :: [String] -> IO (Either WorkspaceError ExitCode)
attachDocker args = do
  r <- try (withCreateProcess (proc "docker" args) {delegate_ctlc = True} (\_ _ _ h -> waitForProcess h))
  pure $ case r of
    Left e -> Left (DockerUnavailable (T.pack (show (e :: IOException))))
    Right code -> Right code
