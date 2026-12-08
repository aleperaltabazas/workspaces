module Workspaces.Run
  ( Context (..),
    Run,
    runWithContext,
    orThrow,
    orThrowIO,
    docker,
    lookupWorkspace,
  )
where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ReaderT, asks, runReaderT)
import qualified Data.Text as T
import System.Posix.User (getRealGroupID, getRealUserID, getUserEntryForID, userName)
import Workspaces.Docker (runDocker)
import Workspaces.Error (WorkspaceError)
import Workspaces.State (State, findWorkspace)
import Workspaces.Store (loadState)
import Workspaces.Types

-- | Datos que cualquier comando puede necesitar. Se cargan una vez por invocación.
data Context = Context
  { state :: State, -- foto al arrancar: quien la modifica tiene que guardarla
    uid :: Int,
    gid :: Int,
    username :: String
  }

-- | Un comando. Los errores de dominio viajan como excepciones 'WorkspaceError'.
type Run a = ReaderT Context IO a

runWithContext :: Run a -> IO a
runWithContext action = do
  st <- loadState >>= either throwIO pure
  userId <- getRealUserID
  groupId <- getRealGroupID
  entry <- getUserEntryForID userId
  runReaderT
    action
    Context
      { state = st,
        uid = fromIntegral userId,
        gid = fromIntegral groupId,
        username = userName entry
      }

orThrow :: Either WorkspaceError a -> Run a
orThrow = either (liftIO . throwIO) pure

orThrowIO :: IO (Either WorkspaceError a) -> Run a
orThrowIO act = liftIO act >>= orThrow

docker :: [String] -> Run String
docker = orThrowIO . runDocker

-- | Valida el nombre y busca el workspace en el estado.
lookupWorkspace :: T.Text -> Run Workspace
lookupWorkspace input = do
  n <- orThrow (workspaceName input)
  st <- asks (.state)
  orThrow (findWorkspace n st)
