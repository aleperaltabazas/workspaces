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

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Char (isAsciiLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

-- | Nombre de workspace, validado con reglas de hostname.
-- El constructor no se exporta: la única forma de crear uno es 'workspaceName'.
newtype WorkspaceName = WorkspaceName Text
  deriving (Eq, Ord, Show)

-- | Minúsculas, números y guiones; 1 a 63 caracteres; sin guion al inicio ni al final.
workspaceName :: Text -> Either Text WorkspaceName
workspaceName t
  | T.null t = Left "workspace name cannot be empty"
  | T.length t > 63 = Left ("workspace name is longer than 63 characters: " <> t)
  | not (T.all validChar t) = Left ("workspace name may only contain lowercase letters, digits and hyphens: " <> t)
  | T.head t == '-' || T.last t == '-' = Left ("workspace name cannot start or end with a hyphen: " <> t)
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
    either (fail . T.unpack) pure (workspaceName t)

data AccessMode = ReadOnly | ReadWrite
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
    mounts :: [Mount]
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)
