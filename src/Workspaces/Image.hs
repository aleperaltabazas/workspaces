{-# LANGUAGE TemplateHaskell #-}

module Workspaces.Image
  ( baseDockerfile,
    baseImageTag,
    ensureBaseImage,
  )
where

import Data.FileEmbed (embedStringFile)
import qualified Data.Text as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Workspaces.Docker (runDocker)
import Workspaces.Error (WorkspaceError)

-- | Dockerfile base, embebido en el binario al compilar.
baseDockerfile :: String
baseDockerfile = $(embedStringFile "support/Dockerfile.base")

-- | El Dockerfile crea un usuario con el UID/GID del host, así que la imagen depende de ambos.
baseImageTag :: Int -> Int -> T.Text
baseImageTag uid gid = "ws-base:uid" <> T.pack (show uid) <> "-gid" <> T.pack (show gid)

-- | Construye la imagen base si todavía no existe. Devuelve su tag.
ensureBaseImage :: Int -> Int -> IO (Either WorkspaceError T.Text)
ensureBaseImage uid gid = do
  let tag = baseImageTag uid gid
  exists <- runDocker ["image", "inspect", T.unpack tag]
  case exists of
    Right _ -> pure (Right tag)
    Left _ -> withSystemTempDirectory "ws-build" $ \dir -> do
      writeFile (dir </> "Dockerfile") baseDockerfile
      r <-
        runDocker
          [ "build",
            "-t", T.unpack tag,
            "--build-arg", "HOST_UID=" ++ show uid,
            "--build-arg", "HOST_GID=" ++ show gid,
            dir
          ]
      pure (tag <$ r)
