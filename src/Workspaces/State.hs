module Workspaces.State
  ( State (..),
    emptyState,
    addWorkspace,
    findWorkspace,
    removeWorkspace,
    updateWorkspace,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Types

-- | Workspaces indexados por nombre. La clave es única por construcción.
newtype State = State {workspaces :: Map WorkspaceName Workspace}
  deriving (Eq, Show)

emptyState :: State
emptyState = State M.empty

-- | Falla si ya existe un workspace con el mismo nombre.
addWorkspace :: Workspace -> State -> Either WorkspaceError State
addWorkspace ws (State m)
  | M.member ws.name m = Left (WorkspaceAlreadyExists (unWorkspaceName ws.name))
  | otherwise = Right (State (M.insert ws.name ws m))

findWorkspace :: WorkspaceName -> State -> Either WorkspaceError Workspace
findWorkspace n (State m) =
  maybe (Left (WorkspaceNotFound (unWorkspaceName n))) Right (M.lookup n m)

-- | Falla si el workspace no existe.
removeWorkspace :: WorkspaceName -> State -> Either WorkspaceError State
removeWorkspace n (State m)
  | M.member n m = Right (State (M.delete n m))
  | otherwise = Left (WorkspaceNotFound (unWorkspaceName n))

-- | Reemplaza el workspace del mismo nombre. Falla si no existe.
updateWorkspace :: Workspace -> State -> Either WorkspaceError State
updateWorkspace ws (State m)
  | M.member ws.name m = Right (State (M.insert ws.name ws m))
  | otherwise = Left (WorkspaceNotFound (unWorkspaceName ws.name))
