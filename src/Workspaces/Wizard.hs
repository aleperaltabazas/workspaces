-- | El asistente de @ws new@ sin argumentos: pregunta el nombre, el template y los
-- mounts, muestra el comando equivalente y pide confirmación.
module Workspaces.Wizard
  ( Answers (..),
    runWizard,
    validName,
    mountSpec,
    renderCommand,
  )
where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import Data.Bifunctor (first)
import Data.Either (isRight)
import qualified Data.Text as T
import Workspaces.DirSearch (absoluteDirs, isPathQuery, relativeDirs)
import Workspaces.Error (WorkspaceError (..), renderWorkspaceError)
import Workspaces.Mounts (Homes (..))
import Workspaces.Picker (newPicker)
import Workspaces.Run
import Workspaces.State (findWorkspace)
import Workspaces.Template (templateRepository)
import Workspaces.Terminal (isInteractive, promptText, runPicker, runPickerWith)
import Workspaces.Types

-- | Lo que el usuario eligió; son los mismos datos que los argumentos de @ws new@.
data Answers = Answers
  { chosenName :: T.Text,
    chosenTemplate :: Maybe T.Text,
    chosenMounts :: [String] -- ^ cada uno como PATH:ro|rw|copy
  }
  deriving (Eq, Show)

-- | Opciones con las que el picker avisa que no hay más mounts / que no se usa template.
doneLabel, noTemplateLabel :: String
doneLabel = "(done)"
noTemplateLabel = "(none)" -- los nombres de template no pueden tener paréntesis

-- | Valida un nombre tipeado: tiene que ser un nombre válido y no estar tomado.
-- Los motivos son los mismos mensajes que da @ws new NAME@.
validName :: (WorkspaceName -> Bool) -> String -> Either String WorkspaceName
validName taken typed = do
  n <- first (T.unpack . renderWorkspaceError) (workspaceName (T.pack typed))
  if taken n
    then Left $ "a workspace named " ++ typed ++ " already exists"
    else Right n

-- | El mount como lo espera @ws new@. El destino es el de por defecto (/workspace/<carpeta>).
mountSpec :: FilePath -> String -> String
mountSpec path mode = path ++ ":" ++ mode

-- | El comando equivalente, para que el usuario lo pueda repetir sin el asistente.
renderCommand :: Answers -> String
renderCommand a =
  unwords $ ["ws", "new", quote $ T.unpack a.chosenName] ++ template ++ map quote a.chosenMounts
  where
    template :: [String]
    template = maybe [] (\t -> ["-t", T.unpack t]) a.chosenTemplate
    quote :: String -> String
    quote s
      | all safe s && not (null s) = s
      | otherwise = "'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) s ++ "'"
    safe :: Char -> Bool
    safe c = c `elem` ("-_./:~+@%=," :: String) || c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9']

-- | Hace las preguntas en orden. Cualquier Esc o Ctrl-C cancela todo.
runWizard :: Run Answers
runWizard = do
  interactive <- liftIO isInteractive
  unless interactive $ orThrow $ Left NotInteractive
  st <- asks (.state)
  homes <- mountHomes
  chosen <- answered $ promptText "Name:" $ validName $ \n -> isRight $ findWorkspace n st
  templates <- lines <$> docker ["images", templateRepository, "--format", "{{.Tag}}"]
  template <- case templates of
    [] -> pure Nothing
    _ -> do
      t <- answered $ runPicker "Template:" $ newPicker False 8 $ noTemplateLabel : templates
      pure $ if t == noTemplateLabel then Nothing else Just $ T.pack t
  relative <- liftIO $ relativeDirs 3 "."
  specs <- answered $ pickMounts homes.hostHome relative
  let answers = Answers {chosenName = unWorkspaceName chosen, chosenTemplate = template, chosenMounts = specs}
  liftIO $ putStrLn $ "  " ++ renderCommand answers
  ok <- answered $ runPicker "Create it?" $ newPicker False 2 ["yes", "no"]
  unless (ok == "yes") $ orThrow $ Left WizardCancelled
  pure answers
  where
    answered :: IO (Maybe a) -> Run a
    answered act = liftIO act >>= maybe (orThrow (Left WizardCancelled)) pure

-- | Pregunta mounts hasta que se elija "Done". Cada uno pide su modo (rw por defecto).
-- Lo ya elegido deja de ofrecerse. Mientras lo tipeado empieza con @/@ o @~@, las
-- opciones salen del directorio que se está escribiendo; si no, de la lista relativa.
pickMounts :: FilePath -> [FilePath] -> IO (Maybe [String])
pickMounts userHome relative = go []
  where
    go :: [(FilePath, String)] -> IO (Maybe [String])
    go picked = do
      let left = filter (`notElem` map fst picked)
          source :: String -> IO (Maybe [String])
          source typed
            | isPathQuery typed = Just . left <$> absoluteDirs userHome typed
            | otherwise = pure $ Just $ doneLabel : left relative
      choice <- runPickerWith "Mount:" source (newPicker True 8 (doneLabel : left relative))
      case choice of
        Nothing -> pure Nothing
        Just c
          | c == doneLabel -> pure $ Just [mountSpec p m | (p, m) <- reverse picked]
          | otherwise -> do
              mode <- runPicker "Mode:" (newPicker False 3 ["rw", "ro", "copy"])
              maybe (pure Nothing) (\m -> go ((c, m) : picked)) mode
