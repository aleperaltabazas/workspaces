module Workspaces.Command.Start (run) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Workspaces.Run
import Workspaces.Types

-- | Arranca el container del workspace.
run :: T.Text -> Run ()
run input = do
  ws <- lookupWorkspace input
  _ <- docker ["start", T.unpack (unWorkspaceName ws.name)]
  liftIO (putStrLn ("started workspace " ++ T.unpack input))
