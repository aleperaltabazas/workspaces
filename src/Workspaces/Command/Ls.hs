module Workspaces.Command.Ls (run) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import qualified Data.Map.Strict as M
import Workspaces.Command.Common (printWorkspace)
import Workspaces.Run
import Workspaces.State (State (..))

-- | Lista todos los workspaces registrados.
run :: Run ()
run = do
  st <- asks (.state)
  liftIO $
    if M.null st.workspaces
      then putStrLn "no workspaces"
      else mapM_ printWorkspace (M.elems st.workspaces)
