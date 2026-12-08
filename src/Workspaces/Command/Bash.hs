module Workspaces.Command.Bash (run) where

import qualified Data.Text as T
import Workspaces.Command.Common (execInWorkspace)
import Workspaces.Run (Run)

-- | Abre una shell dentro del workspace.
run :: T.Text -> Run ()
run input = execInWorkspace input ["bash"]
