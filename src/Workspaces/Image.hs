{-# LANGUAGE TemplateHaskell #-}

module Workspaces.Image
  ( baseDockerfile,
    baseImageTag,
    containerUser,
    contentHash,
    ensureBaseImage,
    nextWorkspaceImage,
    isWorkspaceImage,
    removeWorkspaceImage,
  )
where

import Data.Bits (xor)
import Data.Char (isAsciiLower, isDigit, ord)
import Data.FileEmbed (embedStringFile)
import Control.Monad (when)
import Data.List (intercalate)
import qualified Data.Text as T
import Data.Word (Word64)
import Numeric (showHex)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Workspaces.Docker (runDocker)
import Workspaces.Error (WorkspaceError)
import Workspaces.Types (WorkspaceName, unWorkspaceName)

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

-- | FNV-1a de 64 bits, en hexadecimal. Solo detecta cambios: no es criptográfico.
contentHash :: String -> String
contentHash = hex . foldl' step 0xcbf29ce484222325
  where
    step :: Word64 -> Char -> Word64
    step h c = (h `xor` fromIntegral (ord c)) * 0x100000001b3
    hex h = let digits = showHex h "" in replicate (16 - length digits) '0' ++ digits

-- | La imagen depende del usuario del host (nombre, UID, GID) y del contenido del Dockerfile.
baseImageTag :: Int -> Int -> String -> T.Text
baseImageTag uid gid user =
  T.pack (intercalate "-" ["ws-base:uid" ++ show uid, "gid" ++ show gid, containerUser user, contentHash baseDockerfile])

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

-- | Tag para la próxima imagen propia de un workspace: ws-workspace:<nombre>.<n>.
-- Un nombre de workspace no puede tener puntos, así que no hay ambigüedad.
nextWorkspaceImage :: WorkspaceName -> T.Text -> T.Text
nextWorkspaceImage n current = prefix <> T.pack (show (previous + 1))
  where
    prefix = "ws-workspace:" <> unWorkspaceName n <> "."
    previous :: Int
    previous = case (reads . T.unpack) <$> T.stripPrefix prefix current of
      Just [(value, "")] -> value
      _ -> 0

isWorkspaceImage :: T.Text -> Bool
isWorkspaceImage = T.isPrefixOf "ws-workspace:"

-- | Borra la imagen si es propia de un workspace. La imagen base se comparte y no se toca.
-- Es limpieza: si falla, no interrumpe el comando.
removeWorkspaceImage :: T.Text -> IO ()
removeWorkspaceImage tag =
  when (isWorkspaceImage tag) $ do
    _ <- runDocker ["rmi", T.unpack tag]
    pure ()
