-- | Los directorios que ofrece el picker de mounts. Dos fuentes:
-- relativa al directorio actual (unos pocos niveles; dentro de un repo de git, sin lo que
-- git ignora) y absoluta, cuando lo tipeado empieza con @/@ o @~@ (lista solo el directorio
-- que se está escribiendo, sin filtrar nada).
module Workspaces.DirSearch
  ( isPathQuery,
    typedDir,
    relativeDirs,
    absoluteDirs,
  )
where

import Control.Exception (IOException, handle)
import Control.Monad (filterM)
import Data.List (sort, sortOn)
import qualified Data.Set as Set
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (splitDirectories, splitFileName, (</>))
import System.Process (readProcessWithExitCode)
import Workspaces.Mounts (expandHome)

-- | Carpetas que casi nunca se quieren montar y que hacen ruidosa la lista relativa.
-- Solo se usan fuera de un repo de git; dentro de uno, decide git (ver 'gitDirs').
ignored :: [FilePath]
ignored = [".git", "node_modules", ".stack-work"]

-- | ¿Lo tipeado es un path absoluto (o del home)?
isPathQuery :: String -> Bool
isPathQuery query = take 1 query `elem` ["/", "~"]

-- | El directorio que contiene lo tipeado, con @/@ al final: @"~/wor"@ es @"~/"@,
-- @"/etc/ng"@ es @"/etc/"@ y @"/etc/"@ es @"/etc/"@.
typedDir :: String -> FilePath
typedDir "~" = "~/"
typedDir query = fst $ splitFileName query

-- | Los subdirectorios de un directorio, ordenados. Si no se puede leer, no hay ninguno.
listSubdirs :: FilePath -> IO [FilePath]
listSubdirs dir = handle (\(_ :: IOException) -> pure []) $ do
  names <- listDirectory dir
  sort <$> filterM (\name -> doesDirectoryExist $ dir </> name) names

-- | @"./"@ y todos los directorios hasta @depth@ niveles bajo @root@, como paths
-- relativos a @root@ y terminados en @/@. Cada directorio va seguido de lo que tiene adentro.
-- Dentro de un repo de git no aparece lo que git ignora; fuera de uno, se saltean
-- las carpetas de 'ignored'.
relativeDirs :: Int -> FilePath -> IO [FilePath]
relativeDirs depth root = do
  fromGit <- gitDirs depth root
  dirs <- maybe (walk depth "") pure fromGit
  pure $ "./" : dirs
  where
    walk :: Int -> FilePath -> IO [FilePath]
    walk 0 _ = pure []
    walk level prefix = do
      names <- filter (`notElem` ignored) <$> listSubdirs (root </> prefix)
      concat <$> traverse (entry level prefix) names
    entry :: Int -> FilePath -> FilePath -> IO [FilePath]
    entry level prefix name = do
      let path = prefix </> name
      below <- walk (level - 1) path
      pure $ (path ++ "/") : below

-- | Los directorios bajo @root@ que git no ignora, hasta @depth@ niveles, en el mismo
-- orden que 'relativeDirs' (cada uno seguido de lo que tiene adentro). 'Nothing' si
-- @root@ no está en un repo o no hay git, y entonces se recorre el disco.
--
-- Es git quien aplica las reglas de los @.gitignore@ (globs, @!@, archivos anidados,
-- @.git/info/exclude@, el ignore global) en vez de reimplementarlas acá. Pedimos los
-- archivos que git conoce (@--cached@) o que todavía no conoce y no ignora (@--others@),
-- y de sus paths sacamos los directorios que los contienen. Un directorio sin archivos
-- no aparece, y tampoco uno que contenga solo archivos ignorados.
gitDirs :: Int -> FilePath -> IO (Maybe [FilePath])
gitDirs depth root = handle (\(_ :: IOException) -> pure Nothing) $ do
  (code, out, _) <-
    readProcessWithExitCode "git" ["-C", root, "ls-files", "-z", "--cached", "--others", "--exclude-standard"] ""
  case code of
    ExitFailure _ -> pure Nothing
    ExitSuccess -> do
      let files = filter (not . null) $ map T.unpack $ T.splitOn "\NUL" $ T.pack out
          candidates = Set.toList $ Set.fromList $ concatMap (pathsWithin depth) files
      existing <- filterM (\path -> doesDirectoryExist $ root </> path) candidates
      pure $ Just $ map (++ "/") $ sortOn splitDirectories existing

-- | Los paths que pueden ser directorios en la lista: los que contienen al archivo y, si
-- entra en la profundidad, el path mismo (un submódulo o un symlink a un directorio
-- aparecen en git como si fueran un archivo). Cada uno de a lo sumo @depth@ niveles.
pathsWithin :: Int -> FilePath -> [FilePath]
pathsWithin depth file = filter ((<= depth) . length . splitDirectories) $ scanl1 (</>) $ splitDirectories file

-- | El directorio que se está tipeando y sus subdirectorios (un nivel), escritos
-- con el mismo prefijo que tipeó el usuario (@~/@ se conserva). Vacío si no existe.
absoluteDirs :: FilePath -> String -> IO [FilePath]
absoluteDirs home query = do
  let dir = typedDir query
  exists <- doesDirectoryExist (expandHome home dir)
  if exists
    then do
      names <- listSubdirs $ expandHome home dir
      pure $ dir : [dir ++ name ++ "/" | name <- names]
    else pure []
