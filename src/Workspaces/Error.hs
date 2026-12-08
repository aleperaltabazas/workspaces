{-# LANGUAGE LambdaCase #-}

module Workspaces.Error
  ( WorkspaceError (..),
    renderWorkspaceError,
  )
where

import Control.Exception (Exception)
import Data.Text (Text)
import qualified Data.Text as T

-- | Errores de dominio. Cada caso lleva solo lo necesario para explicarlo.
data WorkspaceError
  = EmptyWorkspaceName
  | WorkspaceNameTooLong Text
  | InvalidWorkspaceNameChars Text
  | WorkspaceNameHyphenEdge Text
  | WorkspaceNotFound Text
  | WorkspaceAlreadyExists Text
  | WorkspaceRunning Text
  | WorkspaceNotRunning Text
  | StateCorrupt FilePath Text
  | DockerUnavailable Text
  | DockerFailed Text Int Text -- ^ comando, código de salida, stderr
  deriving (Eq, Show)

instance Exception WorkspaceError

-- | Texto para el usuario. El CLI siempre muestra mensajes en inglés.
renderWorkspaceError :: WorkspaceError -> Text
renderWorkspaceError = \case
  EmptyWorkspaceName -> "workspace name cannot be empty"
  WorkspaceNameTooLong n -> "workspace name is longer than 63 characters: " <> n
  InvalidWorkspaceNameChars n ->
    "workspace name may only contain lowercase letters, digits and hyphens: " <> n
  WorkspaceNameHyphenEdge n -> "workspace name cannot start or end with a hyphen: " <> n
  WorkspaceNotFound n -> "no workspace named " <> n
  WorkspaceAlreadyExists n -> "a workspace named " <> n <> " already exists"
  WorkspaceRunning n -> "workspace " <> n <> " is running; stop it first"
  WorkspaceNotRunning n -> "workspace " <> n <> " is not running; start it first"
  StateCorrupt path reason ->
    "state file " <> T.pack path <> " is corrupt: " <> reason
  DockerUnavailable reason -> "could not run docker: " <> reason
  DockerFailed cmd code err ->
    "docker " <> cmd <> " failed (exit " <> T.pack (show code) <> "): " <> T.strip err
