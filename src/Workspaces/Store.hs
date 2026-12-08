module Workspaces.Store
  ( statePath,
    loadState,
    saveState,
    loadStateFrom,
    saveStateTo,
  )
where

import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (foldlM)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openBinaryTempFile)
import Workspaces.Error (WorkspaceError (..), renderWorkspaceError)
import Workspaces.State
import Workspaces.Types

-- | ~/.ws/workspaces.json
statePath :: IO FilePath
statePath = (</> ".ws" </> "workspaces.json") <$> getHomeDirectory

loadState :: IO (Either WorkspaceError State)
loadState = statePath >>= loadStateFrom

saveState :: State -> IO ()
saveState st = statePath >>= \p -> saveStateTo p st

-- | Archivo inexistente = estado vacío. Contenido inválido o nombres repetidos = 'StateCorrupt'.
loadStateFrom :: FilePath -> IO (Either WorkspaceError State)
loadStateFrom path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right emptyState)
    else do
      bytes <- BS.readFile path
      pure $ case (eitherDecodeStrict' bytes :: Either String [Workspace]) of
        Left err -> Left (StateCorrupt path (T.pack err))
        Right wss -> either (Left . corrupt) Right (foldlM (flip addWorkspace) emptyState wss)
  where
    corrupt e = StateCorrupt path (renderWorkspaceError e)

-- | Escribe a un temporal en el mismo directorio y lo renombra, así un corte a mitad
-- de la escritura no deja el JSON incompleto.
saveStateTo :: FilePath -> State -> IO ()
saveStateTo path st = do
  let dir = takeDirectory path
  createDirectoryIfMissing True dir
  (tmp, h) <- openBinaryTempFile dir "workspaces.json.tmp"
  BL.hPut h (encode (M.elems (workspaces st)))
  hClose h
  renameFile tmp path
