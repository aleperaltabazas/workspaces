-- | Los directorios que ofrece el picker de mounts. Dos fuentes:
-- relativa al directorio actual (recorre unos pocos niveles) y absoluta,
-- cuando lo tipeado empieza con @/@ o @~@ (lista solo el directorio que se está escribiendo).
module Workspaces.DirSearch
  ( isPathQuery,
    typedDir,
    relativeDirs,
    absoluteDirs,
  )
where

import Control.Exception (IOException, handle)
import Control.Monad (filterM)
import Data.List (sort)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (splitFileName, (</>))
import Workspaces.Mounts (expandHome)

-- | Carpetas que casi nunca se quieren montar y que hacen ruidosa la lista.
ignored :: [FilePath]
ignored = [".git", "node_modules", ".stack-work"]

-- | ¿Lo tipeado es un path absoluto (o del home)?
isPathQuery :: String -> Bool
isPathQuery query = take 1 query `elem` ["/", "~"]

-- | El directorio que contiene lo tipeado, con @/@ al final: @"~/wor"@ es @"~/"@,
-- @"/etc/ng"@ es @"/etc/"@ y @"/etc/"@ es @"/etc/"@.
typedDir :: String -> FilePath
typedDir "~" = "~/"
typedDir query = fst (splitFileName query)

-- | Los subdirectorios de un directorio, ordenados. Si no se puede leer, no hay ninguno.
subdirs :: FilePath -> IO [FilePath]
subdirs dir = handle (\(_ :: IOException) -> pure []) $ do
  names <- listDirectory dir
  sort <$> filterM (\name -> doesDirectoryExist (dir </> name)) (filter (`notElem` ignored) names)

-- | @"./"@ y todos los directorios hasta @depth@ niveles bajo @root@, como paths
-- relativos a @root@ y terminados en @/@. Cada directorio va seguido de lo que tiene adentro.
relativeDirs :: Int -> FilePath -> IO [FilePath]
relativeDirs depth root = ("./" :) <$> go depth ""
  where
    go :: Int -> FilePath -> IO [FilePath]
    go 0 _ = pure []
    go level prefix = do
      names <- subdirs (root </> prefix)
      concat <$> traverse (entry level prefix) names
    entry :: Int -> FilePath -> FilePath -> IO [FilePath]
    entry level prefix name = do
      let path = prefix </> name
      below <- go (level - 1) path
      pure ((path ++ "/") : below)

-- | El directorio que se está tipeando y sus subdirectorios (un nivel), escritos
-- con el mismo prefijo que tipeó el usuario (@~/@ se conserva). Vacío si no existe.
absoluteDirs :: FilePath -> String -> IO [FilePath]
absoluteDirs home query = do
  let dir = typedDir query
  exists <- doesDirectoryExist (expandHome home dir)
  if exists
    then do
      names <- subdirs (expandHome home dir)
      pure (dir : [dir ++ name ++ "/" | name <- names])
    else pure []
