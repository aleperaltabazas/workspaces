{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Workspaces.Types
  ( WorkspaceName,
    workspaceName,
    unWorkspaceName,
    AccessMode (..),
    Mount (..),
    Workspace (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Char (isAsciiLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Workspaces.Error (WorkspaceError (..), renderWorkspaceError)

-- | Nombre de workspace, validado con reglas de hostname.
-- El constructor no se exporta: la única forma de crear uno es 'workspaceName'.
newtype WorkspaceName = WorkspaceName Text
  deriving (Eq, Ord, Show)

-- | Minúsculas, números y guiones; 1 a 63 caracteres; sin guion al inicio ni al final.
workspaceName :: Text -> Either WorkspaceError WorkspaceName
workspaceName t
  | T.null t = Left EmptyWorkspaceName
  | T.length t > 63 = Left (WorkspaceNameTooLong t)
  | not (T.all validChar t) = Left (InvalidWorkspaceNameChars t)
  | T.head t == '-' || T.last t == '-' = Left (WorkspaceNameHyphenEdge t)
  | otherwise = Right (WorkspaceName t)
  where
    validChar c = isAsciiLower c || isDigit c || c == '-'

unWorkspaceName :: WorkspaceName -> Text
unWorkspaceName (WorkspaceName t) = t

instance ToJSON WorkspaceName where
  toJSON = toJSON . unWorkspaceName

instance FromJSON WorkspaceName where
  parseJSON v = do
    t <- parseJSON v
    either (fail . T.unpack . renderWorkspaceError) pure (workspaceName t)

-- | 'Copy' no es un bind mount: el contenido se copia al container en cada start.
data AccessMode = ReadOnly | ReadWrite | Copy
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Mount = Mount
  { hostPath :: FilePath, -- absoluto, canonicalizado en ws new
    containerPath :: FilePath, -- default /workspace/<basename>
    accessMode :: AccessMode
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | El estado (running o stopped) no se guarda: lo consulta 'ws ps' a Docker.
data Workspace = Workspace
  { name :: WorkspaceName,
    image :: Text, -- ref de la imagen base; después, el template
    mounts :: [Mount], -- los propios del workspace
    globals :: [Mount] -- los globales con los que se creó el container actual
  }
  deriving (Eq, Show, Generic, ToJSON)

-- | A mano para poder leer estados guardados sin "globals".
instance FromJSON Workspace where
  parseJSON = withObject "Workspace" $ \o ->
    Workspace
      <$> o .: "name"
      <*> o .: "image"
      <*> o .: "mounts"
      <*> o .:? "globals" .!= []
