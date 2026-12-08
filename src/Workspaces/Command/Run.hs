module Workspaces.Command.Run (run) where

import qualified Data.Text as T
import Workspaces.Command.Common (execInWorkspace)
import Workspaces.Run (Run)

-- | Ejecuta una línea de comandos dentro del workspace, interpretada por bash.
run :: T.Text -> String -> Run ()
run input commandLine = execInWorkspace input ["bash", "-lc", commandLine]
