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
  | ContainerMissing Text
  | StateCorrupt FilePath Text
  | MountTaken FilePath FilePath -- ^ destino ocupado y el path del host que lo usa
  | InvalidTemplateName Text
  | TemplateAlreadyExists Text
  | TemplateNotFound Text
  | TemplateInUse Text [Text] -- ^ template y los workspaces que lo usan
  | TemplateBuildFailed Text Int
  | ScriptMissing FilePath
  | ConfigInvalid FilePath Text
  | RelativeGlobalMount FilePath
  | InvalidMountSpec Text
  | MountSourceMissing FilePath
  | MountHasComma FilePath
  | MountCollision FilePath FilePath FilePath -- ^ los dos paths del host y el destino repetido
  | NotInteractive
  | WizardCancelled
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
  ContainerMissing n -> "the container of workspace " <> n <> " no longer exists"
  MountTaken dest current ->
    T.pack dest <> " is already mounted from " <> T.pack current <> "; use --force to replace it"
  StateCorrupt path reason ->
    "state file " <> T.pack path <> " is corrupt: " <> reason
  InvalidTemplateName n ->
    "invalid template name " <> n <> "; use lowercase letters, digits and hyphens"
  TemplateAlreadyExists n -> "a template named " <> n <> " already exists; remove it first"
  TemplateNotFound n -> "no template named " <> n
  TemplateInUse n users -> "template " <> n <> " is used by: " <> T.intercalate ", " users
  TemplateBuildFailed n code ->
    "building template " <> n <> " failed (exit " <> T.pack (show code) <> ")"
  ScriptMissing path -> "script does not exist: " <> T.pack path
  ConfigInvalid path reason -> "config file " <> T.pack path <> " is invalid: " <> reason
  RelativeGlobalMount path ->
    "global mounts need an absolute path or one starting with ~: " <> T.pack path
  InvalidMountSpec spec -> "invalid mount " <> spec <> "; expected PATH[:DEST][:ro|rw|copy]"
  MountSourceMissing path -> "path does not exist: " <> T.pack path
  MountHasComma path -> "mount paths cannot contain commas: " <> T.pack path
  MountCollision first second dest ->
    T.pack first <> " and " <> T.pack second <> " would both mount at " <> T.pack dest
      <> "; set a destination with PATH:DEST"
  NotInteractive -> "ws new without a NAME asks questions, so it needs a terminal; pass a NAME instead"
  WizardCancelled -> "cancelled"
  DockerUnavailable reason -> "could not run docker: " <> reason
  DockerFailed cmd code err ->
    "docker " <> cmd <> " failed (exit " <> T.pack (show code) <> "): " <> T.strip err
