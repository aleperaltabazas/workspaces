module Workspaces.Command.TemplateLs (run) where

import Control.Monad.IO.Class (liftIO)
import Workspaces.Run
import Workspaces.Template (templateRepository)

-- | Lista los templates.
run :: Run ()
run = do
  out <- docker ["images", templateRepository, "--format", "{{.Tag}}"]
  liftIO $ case lines out of
    [] -> putStrLn "no templates"
    names -> mapM_ putStrLn names
