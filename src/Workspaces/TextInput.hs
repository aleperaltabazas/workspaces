-- | Núcleo puro de una línea de texto con validación (el nombre del workspace).
-- Como "Workspaces.Picker", no toca la terminal: la capa de IO traduce teclas.
module Workspaces.TextInput
  ( TextInput (..),
    TextStep (..),
    newTextInput,
    textStep,
  )
where

import Workspaces.Picker (Key (..))

data TextInput = TextInput
  { value :: String, -- lo tipeado hasta ahora
    problem :: Maybe String -- por qué se rechazó el último Enter, si pasó
  }
  deriving (Eq, Show)

-- | Qué pasa después de una tecla: seguir editando, terminar con el valor ya
-- validado (@a@ es lo que devuelve la validación), o cancelar.
data TextStep a
  = Editing TextInput
  | Submitted a
  | Aborted
  deriving (Eq, Show)

newTextInput :: TextInput
newTextInput = TextInput {value = "", problem = Nothing}

-- | Enter solo termina si la validación acepta el texto; si no, queda el motivo
-- en 'problem' hasta la próxima tecla que modifique el texto.
textStep :: (String -> Either String a) -> Key -> TextInput -> TextStep a
textStep validate key t = case key of
  KCancel -> Aborted
  KEnter -> case validate t.value of
    Right a -> Submitted a
    Left err -> Editing $ t {problem = Just err}
  KChar c -> Editing $ TextInput {value = t.value ++ [c], problem = Nothing}
  KBackspace -> Editing $ TextInput {value = take (length t.value - 1) t.value, problem = Nothing}
  _ -> Editing t
