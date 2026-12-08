module Workspaces.Command.Common (printWorkspace) where

import qualified Data.Text as T
import Workspaces.Types

printWorkspace :: Workspace -> IO ()
printWorkspace ws = putStrLn (T.unpack (unWorkspaceName ws.name) ++ "\t" ++ T.unpack ws.image)
