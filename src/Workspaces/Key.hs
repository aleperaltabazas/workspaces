-- | Las teclas que entienden los pickers y los campos de texto.
module Workspaces.Key (Key (..)) where

data Key
  = KUp
  | KDown
  | KLeft
  | KRight
  | KHome
  | KEnd
  | KEnter
  | KCancel -- Esc o Ctrl-C
  | KBackspace
  | KDelete
  | KChar Char
  deriving (Eq, Show)
