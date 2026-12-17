-- | Núcleo puro de los pickers del wizard: no toca la terminal.
-- La capa de IO traduce teclas a 'Key', llama a 'step' y dibuja 'window'.
module Workspaces.Picker
  ( Key (..),
    Picker (..),
    Step (..),
    newPicker,
    setItems,
    step,
    visible,
    window,
  )
where

import Data.Char (toLower)
import Data.List (isInfixOf)
import Workspaces.Editor (editText)
import Workspaces.Key (Key (..))

data Picker = Picker
  { items :: [String], -- todas las opciones, sin filtrar
    searchable :: Bool, -- si tipear filtra la lista (si no, las letras se ignoran)
    height :: Int, -- cuántas filas se muestran a la vez
    query :: String, -- lo tipeado hasta ahora
    caret :: Int, -- dónde está el cursor dentro de 'query'
    cursor :: Int, -- índice dentro de la lista filtrada ('visible')
    offset :: Int -- primera fila de 'visible' que entra en la ventana
  }
  deriving (Eq, Show)

-- | Qué pasa después de una tecla: seguir con otro estado, terminar con una opción, o cancelar.
data Step
  = Continue Picker
  | Chosen String
  | Cancelled
  deriving (Eq, Show)

-- | @newPicker buscable filas opciones@
newPicker :: Bool -> Int -> [String] -> Picker
newPicker isSearchable rows options =
  Picker
    { items = options,
      searchable = isSearchable,
      height = max 1 rows,
      query = "",
      caret = 0,
      cursor = 0,
      offset = 0
    }

-- | Cambia las opciones y conserva lo tipeado; el cursor vuelve al principio.
-- Sirve cuando las opciones dependen de lo que se escribe (por ejemplo, los paths).
setItems :: [String] -> Picker -> Picker
setItems options p = p {items = options, cursor = 0, offset = 0}

-- | Las opciones que contienen lo tipeado, sin distinguir mayúsculas.
-- Con el filtro vacío entran todas.
visible :: Picker -> [String]
visible p = filter matches p.items
  where
    matches :: String -> Bool
    matches item = lower p.query `isInfixOf` lower item
    lower :: String -> String
    lower = map toLower

step :: Key -> Picker -> Step
step key p = case key of
  KCancel -> Cancelled
  KEnter -> case drop p.cursor (visible p) of
    item : _ -> Chosen item
    [] -> Continue p -- no hay coincidencias: Enter no hace nada
  KUp -> Continue (move (-1) p)
  KDown -> Continue (move 1 p)
  _
    | p.searchable,
      Just (q, c) <- editText key p.query p.caret ->
        Continue $ typing q c p
  _ -> Continue p

-- | Mueve el cursor y lo hace dar la vuelta en los extremos.
move :: Int -> Picker -> Picker
move delta p
  | n == 0 = p
  | otherwise = scrollTo (p {cursor = (p.cursor + delta) `mod` n})
  where
    n :: Int
    n = length (visible p)

-- | Aplica el resultado de editar el filtro. Si cambió el texto, la lista cambia y el
-- cursor vuelve al principio; si solo se movió el cursor del texto, la fila elegida se queda.
typing :: String -> Int -> Picker -> Picker
typing q c p
  | q == p.query = p {caret = c}
  | otherwise = p {query = q, caret = c, cursor = 0, offset = 0}

-- | Desplaza la ventana lo justo para que el cursor quede dentro.
scrollTo :: Picker -> Picker
scrollTo p
  | p.cursor < p.offset = p {offset = p.cursor}
  | p.cursor >= p.offset + p.height = p {offset = p.cursor - p.height + 1}
  | otherwise = p

-- | Las filas a dibujar; el Bool marca la fila bajo el cursor.
window :: Picker -> [(Bool, String)]
window p =
  zipWith
    (\i item -> (i == p.cursor, item))
    [p.offset ..]
    (take p.height (drop p.offset (visible p)))
