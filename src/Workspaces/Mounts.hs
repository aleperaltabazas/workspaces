{-# LANGUAGE LambdaCase #-}

module Workspaces.Mounts
  ( MountSpec (..),
    parseMountSpec,
    mountDestination,
    checkCollisions,
    Homes (..),
    expandHome,
    resolveMounts,
    resolveGlobals,
    effectiveMounts,
    mergeMounts,
  )
where

import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.List (sortOn)
import qualified Data.Text as T
import System.Directory (canonicalizePath, doesPathExist)
import System.FilePath (isAbsolute, joinPath, splitDirectories, takeFileName, (</>))
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Types

-- | Un mount tal como lo escribe el usuario: PATH[:DEST][:ro|rw|copy].
data MountSpec = MountSpec
  { source :: FilePath,
    destination :: Maybe FilePath,
    mode :: AccessMode
  }
  deriving (Eq, Show)

parseMountSpec :: String -> Either WorkspaceError MountSpec
parseMountSpec raw = case T.unpack <$> T.splitOn ":" (T.pack raw) of
  [path] -> spec path Nothing ReadWrite
  [path, second]
    | Just m <- accessModeFrom second -> spec path Nothing m
    | otherwise -> destinationSpec path second ReadWrite
  [path, dest, third]
    | Just m <- accessModeFrom third -> destinationSpec path dest m
  _ -> invalid
  where
    invalid = Left (InvalidMountSpec (T.pack raw))
    spec path dest m
      | null path = invalid
      | otherwise = Right (MountSpec path dest m)
    destinationSpec path dest m
      | null dest || ".." `elem` splitDirectories dest = invalid
      | otherwise = spec path (Just dest) m
    accessModeFrom = \case
      "ro" -> Just ReadOnly
      "rw" -> Just ReadWrite
      "copy" -> Just Copy
      _ -> Nothing

-- | Destino dentro del container. Sin DEST es /workspace/<nombre>; un DEST relativo
-- cuelga de /workspace. Se normaliza para poder comparar destinos.
mountDestination :: FilePath -> Maybe FilePath -> FilePath
mountDestination absSource dest =
  normalised ("/workspace" </> maybe (takeFileName absSource) id dest)
  where
    -- (</>) descarta "/workspace" cuando el segundo path es absoluto
    normalised = joinPath . filter (/= ".") . map dropSlash . splitDirectories
    dropSlash d = if d == "/" then d else filter (/= '/') d

-- | Cada elemento es el path como lo escribió el usuario y el mount resultante.
checkCollisions :: [(FilePath, Mount)] -> Either WorkspaceError ()
checkCollisions = \case
  [] -> Right ()
  (path, m) : rest ->
    case [other | (other, o) <- rest, o.containerPath == m.containerPath] of
      other : _ -> Left (MountCollision path other m.containerPath)
      [] -> checkCollisions rest

-- | El home de cada lado, para expandir ~ en el origen y en el destino.
data Homes = Homes
  { hostHome :: FilePath,
    containerHome :: FilePath
  }

expandHome :: FilePath -> FilePath -> FilePath
expandHome home = \case
  "~" -> home
  '~' : '/' : rest -> home </> rest
  path -> path

-- | Parsea y valida los mounts pedidos, antes de tocar Docker.
resolveMounts :: Homes -> [String] -> IO (Either WorkspaceError [Mount])
resolveMounts homes raws = runExceptT $ do
  resolved <- traverse resolve raws
  except (checkCollisions resolved)
  pure (map snd resolved)
  where
    resolve raw = do
      spec <- except (parseMountSpec raw)
      let path = expandHome homes.hostHome spec.source
      exists <- liftIO (doesPathExist path)
      unless exists $ throwE (MountSourceMissing path)
      absSource <- liftIO (canonicalizePath path)
      let dest = mountDestination absSource (expandHome homes.containerHome <$> spec.destination)
      when (',' `elem` absSource) $ throwE (MountHasComma absSource)
      when (',' `elem` dest) $ throwE (MountHasComma dest)
      -- montar sobre la raíz del container no es válido
      when (dest == "/") $ throwE (InvalidMountSpec (T.pack raw))
      pure (spec.source, Mount {hostPath = absSource, containerPath = dest, accessMode = spec.mode})

-- | Como 'resolveMounts', para el archivo de configuración: ahí un path relativo
-- no tiene sentido, porque dependería del directorio actual.
resolveGlobals :: Homes -> [String] -> IO (Either WorkspaceError [Mount])
resolveGlobals homes raws = runExceptT $ do
  specs <- except (traverse parseMountSpec raws)
  let relative = [s.source | s <- specs, not (isAbsolute (expandHome homes.hostHome s.source))]
  case relative of
    path : _ -> throwE (RelativeGlobalMount path)
    [] -> pure ()
  ExceptT (resolveMounts homes raws)

-- | Los mounts que recibe el container. En un mismo destino gana el del workspace.
-- Ordenados por destino, para poder comparar dos conjuntos.
effectiveMounts :: [Mount] -> [Mount] -> [Mount]
effectiveMounts own global =
  sortOn (.containerPath) (own ++ filter free global)
  where
    free :: Mount -> Bool
    free g = g.containerPath `notElem` map (.containerPath) own

-- | Suma mounts nuevos a los existentes. Un destino ocupado es error, salvo con force,
-- que reemplaza el mount anterior.
mergeMounts :: Bool -> [Mount] -> [Mount] -> Either WorkspaceError [Mount]
mergeMounts force current new =
  case [old | old <- current, taken old] of
    old : _ | not force -> Left (MountTaken old.containerPath old.hostPath)
    _ -> Right (filter (not . taken) current ++ new)
  where
    taken :: Mount -> Bool
    taken old = old.containerPath `elem` map (.containerPath) new
