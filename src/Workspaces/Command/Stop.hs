module Workspaces.Command.Stop (run) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Workspaces.Run
import Workspaces.Types

-- | Detiene el container del workspace. Si ya está detenido, Docker no falla.
run :: T.Text -> Run ()
run input = do
  ws <- lookupWorkspace input
  _ <- docker ["stop", T.unpack (unWorkspaceName ws.name)]
  liftIO (putStrLn ("stopped workspace " ++ T.unpack input))
