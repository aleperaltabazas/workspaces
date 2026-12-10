module Workspaces.Template
  ( templateImage,
    templateRepository,
    templateDockerfile,
  )
where

import qualified Data.Text as T
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Types (unWorkspaceName, workspaceName)

-- | Los templates son imágenes de Docker: no se guarda nada aparte.
templateRepository :: String
templateRepository = "ws-template"

-- | Tag de la imagen de un template. El nombre sigue las reglas de los workspaces.
templateImage :: T.Text -> Either WorkspaceError T.Text
templateImage input = case workspaceName input of
  Left _ -> Left (InvalidTemplateName input)
  Right n -> Right (T.pack templateRepository <> ":" <> unWorkspaceName n)

-- | Corre el script como root sobre la imagen base. WS_USER le dice al script
-- cuál es el usuario del workspace.
templateDockerfile :: T.Text -> String -> String
templateDockerfile base user =
  unlines
    [ "FROM " ++ T.unpack base,
      "ARG DEBIAN_FRONTEND=noninteractive",
      "ARG WS_USER=" ++ user,
      "USER root",
      "COPY setup.sh /tmp/ws-setup.sh",
      "RUN cd /tmp && bash -e /tmp/ws-setup.sh && rm /tmp/ws-setup.sh",
      "USER " ++ user
    ]
