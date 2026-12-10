module Workspaces.Command.TemplateRm (run) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Workspaces.Docker (imageExists)
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Run
import Workspaces.State (State (..))
import Workspaces.Template (templateImage)
import Workspaces.Types

-- | Borra un template, salvo que algún workspace use su imagen directamente.
run :: T.Text -> Run ()
run input = do
  tag <- orThrow (templateImage input)
  exists <- orThrowIO (imageExists (T.unpack tag))
  unless exists $ orThrow (Left (TemplateNotFound input))
  st <- asks (.state)
  let users = [unWorkspaceName ws.name | ws <- M.elems st.workspaces, ws.image == tag]
  unless (null users) $ orThrow (Left (TemplateInUse input users))
  _ <- docker ["rmi", T.unpack tag]
  liftIO (putStrLn ("removed template " ++ T.unpack input))
