{-# LANGUAGE TemplateHaskell #-}

module Workspaces.Image
  ( baseDockerfile,
    baseImageTag,
    containerUser,
    ensureBaseImage,
  )
where

import Data.Char (isAsciiLower, isDigit)
import Data.FileEmbed (embedStringFile)
import qualified Data.Text as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Workspaces.Docker (runDocker)
import Workspaces.Error (WorkspaceError)

-- | Dockerfile base, embebido en el binario al compilar.
baseDockerfile :: String
baseDockerfile = $(embedStringFile "support/Dockerfile.base")

-- | Usuario del container: el del host si Ubuntu lo admite, "dev" si no.
containerUser :: String -> String
containerUser host
  | valid && host `notElem` taken = host
  | otherwise = "dev"
  where
    valid = case host of
      c : rest -> startChar c && all (\x -> startChar x || isDigit x || x == '-') rest && length host <= 32
      [] -> False
    startChar c = isAsciiLower c || c == '_'
    -- usuarios y grupos que ya existen en ubuntu:24.04 ('ubuntu' se borra en el Dockerfile)
    taken =
      words
        "adm _apt audio backup bin cdrom daemon dialout dip disk fax floppy games irc kmem \
        \list lp mail man news nobody nogroup operator plugdev proxy root sasl shadow src \
        \staff sudo sync sys tape tty users utmp uucp video voice www-data"

-- | La imagen crea un usuario con el nombre, UID y GID del host, así que depende de los tres.
baseImageTag :: Int -> Int -> String -> T.Text
baseImageTag uid gid user =
  T.pack ("ws-base:uid" ++ show uid ++ "-gid" ++ show gid ++ "-" ++ containerUser user)

-- | Construye la imagen base si todavía no existe. Devuelve su tag.
ensureBaseImage :: Int -> Int -> String -> IO (Either WorkspaceError T.Text)
ensureBaseImage uid gid user = do
  let tag = baseImageTag uid gid user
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
            "--build-arg", "HOST_USER=" ++ containerUser user,
            dir
          ]
      pure (tag <$ r)
