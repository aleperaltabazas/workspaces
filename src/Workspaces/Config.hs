module Workspaces.Config
  ( Config (..),
    emptyConfig,
    loadConfig,
    loadConfigFrom,
  )
where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:?))
import qualified Data.Text as T
import qualified Data.Yaml as Yaml
import System.Directory (doesFileExist, getHomeDirectory)
import System.FilePath ((</>))
import Workspaces.Error (WorkspaceError (..))

-- | Configuración global del usuario.
newtype Config = Config
  { mounts :: [String] -- PATH[:DEST][:ro|rw], se montan en todos los workspaces
  }
  deriving (Eq, Show)

instance FromJSON Config where
  parseJSON = withObject "Config" $ \o -> Config <$> o .:? "mounts" .!= []

emptyConfig :: Config
emptyConfig = Config []

-- | ~/.config/ws/config.yaml
loadConfig :: IO (Either WorkspaceError Config)
loadConfig = getHomeDirectory >>= \home -> loadConfigFrom (home </> ".config" </> "ws" </> "config.yaml")

-- | Un archivo inexistente o vacío es una configuración vacía.
loadConfigFrom :: FilePath -> IO (Either WorkspaceError Config)
loadConfigFrom path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right emptyConfig)
    else do
      result <- Yaml.decodeFileEither path
      pure $ case result of
        Left err -> Left (ConfigInvalid path (T.pack (Yaml.prettyPrintParseException err)))
        Right parsed -> Right (maybe emptyConfig id parsed)
