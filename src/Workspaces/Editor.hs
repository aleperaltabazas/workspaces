-- | La edición de una línea de texto con cursor, compartida por el filtro de los pickers
-- y por el campo del nombre. Es pura: la capa de IO solo dibuja el resultado.
module Workspaces.Editor (editText) where

import Workspaces.Key (Key (..))

-- | Aplica una tecla de edición a un texto y a la posición del cursor (0 es antes del
-- primer carácter, @length texto@ es después del último). Devuelve el texto y el cursor
-- nuevos, o 'Nothing' si la tecla no edita (↑, ↓, Enter, Esc). Un cursor fuera de rango
-- se acerca al borde más cercano.
editText :: Key -> String -> Int -> Maybe (String, Int)
editText key text caret = case key of
  KChar c -> Just (before ++ [c] ++ after, at + 1)
  KBackspace
    | at == 0 -> Just (text, 0)
    | otherwise -> Just (take (at - 1) text ++ after, at - 1)
  KDelete -> Just (before ++ drop 1 after, at)
  KLeft -> Just (text, max 0 (at - 1))
  KRight -> Just (text, min (length text) (at + 1))
  KHome -> Just (text, 0)
  KEnd -> Just (text, length text)
  _ -> Nothing
  where
    at :: Int
    at = max 0 (min (length text) caret)
    before, after :: String
    (before, after) = splitAt at text
