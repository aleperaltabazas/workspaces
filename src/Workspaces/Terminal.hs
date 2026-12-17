{-# LANGUAGE LambdaCase #-}

-- | Capa de IO de los pickers: modo raw, lectura de teclas y dibujo inline.
-- No toma la pantalla completa: dibuja unas pocas líneas donde está el cursor,
-- las redibuja en cada tecla y, al terminar, las reemplaza por una sola línea.
module Workspaces.Terminal
  ( isInteractive,
    runPicker,
    runPickerWith,
    promptText,
    -- * Exportado para los tests
    Style (..),
    Line (..),
    frame,
    textFrame,
    csiKey,
  )
where

import Control.Exception (IOException, bracket_, handle)
import Control.Monad (forM_, when)
import Data.Char (isControl)
import System.Console.ANSI
import qualified System.Console.Terminal.Size as TS
import System.IO
import System.Posix.IO (stdInput)
import System.Posix.Terminal
import Workspaces.Picker
import Workspaces.TextInput

-- | Los pickers necesitan una terminal de verdad en la entrada y en la salida.
isInteractive :: IO Bool
isInteractive = (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stdout

-- | Muestra el picker y espera una elección. 'Nothing' si se cancela (Esc o Ctrl-C).
-- Llamarlo solo si 'isInteractive'.
runPicker :: String -> Picker -> IO (Maybe String)
runPicker prompt = runPickerWith prompt (\_ -> pure Nothing)

-- | Como 'runPicker', pero las opciones pueden depender de lo tipeado: cada vez que
-- cambia el texto se llama a @source@ y, si devuelve @Just opciones@, reemplazan a las actuales.
runPickerWith :: String -> (String -> IO (Maybe [String])) -> Picker -> IO (Maybe String)
runPickerWith prompt source picker = withRawInput $ bracket_ hideCursor showCursor $ do
  rows <- maybe 24 (.height) <$> TS.size
  loop 0 picker {height = max 1 (min picker.height (rows - 3))}
  where
    loop :: Int -> Picker -> IO (Maybe String)
    loop drawn p = do
      n <- draw drawn (frame prompt p)
      key <- readKey
      case step key p of
        Continue p' -> refresh p p' >>= loop n
        Chosen item -> finish n prompt (Just item) >> pure (Just item)
        Cancelled -> finish n prompt Nothing >> pure Nothing

    refresh :: Picker -> Picker -> IO Picker
    refresh before after
      | after.query == before.query = pure after
      | otherwise = maybe after (`setItems` after) <$> source after.query

-- | Pide una línea de texto y la valida al dar Enter: si la validación falla, muestra
-- el motivo debajo y sigue pidiendo. 'Nothing' si se cancela. Llamarlo solo si 'isInteractive'.
promptText :: String -> (String -> Either String a) -> IO (Maybe a)
promptText prompt validate = withRawInput $ bracket_ hideCursor showCursor $ loop 0 newTextInput
  where
    loop drawn t = do
      n <- draw drawn $ textFrame prompt t
      key <- readKey
      case textStep validate key t of
        Editing t' -> loop n t'
        Submitted a -> finish n prompt (Just t.value) >> pure (Just a)
        Aborted -> finish n prompt Nothing >> pure Nothing

-- | Entrada sin eco, sin esperar el Enter y sin que Ctrl-C mate el programa
-- (llega como la tecla '\ETX'). Restaura la terminal pase lo que pase.
withRawInput :: IO a -> IO a
withRawInput action = do
  saved <- getTerminalAttributes stdInput
  buffering <- hGetBuffering stdin
  inEnc <- hGetEncoding stdin
  outEnc <- hGetEncoding stdout
  let raw = foldl withoutMode saved [EnableEcho, ProcessInput, KeyboardInterrupts]
  bracket_
    ( do
        -- El orden importa. La primera vez que se cambia el modo de la terminal con
        -- hSetBuffering, GHC se guarda cómo estaba para restaurarla al salir del programa.
        -- Si antes ya la pusimos en raw, guarda ese estado como si fuera el original y
        -- `ws` termina dejando la consola sin eco.
        hSetBuffering stdin NoBuffering
        setTerminalAttributes stdInput raw Immediately
        -- las flechas y los "✔" no dependen del locale
        hSetEncoding stdin utf8
        hSetEncoding stdout utf8
    )
    ( do
        setTerminalAttributes stdInput saved Immediately
        hSetBuffering stdin buffering
        forM_ inEnc $ hSetEncoding stdin
        forM_ outEnc $ hSetEncoding stdout
    )
    action

-- * Teclas

-- | Bloquea hasta la próxima tecla que el picker entienda; ignora el resto.
-- Si la entrada se cierra, cuenta como cancelar.
readKey :: IO Key
readKey = handle (\(_ :: IOException) -> pure KCancel) $ do
  c <- getChar
  mkey <- case c of
    '\ESC' -> escape
    '\r' -> pure $ Just KEnter
    '\n' -> pure $ Just KEnter
    '\DEL' -> pure $ Just KBackspace
    '\b' -> pure $ Just KBackspace
    '\ETX' -> pure $ Just KCancel
    '\SOH' -> pure $ Just KHome -- Ctrl-A
    '\ENQ' -> pure $ Just KEnd -- Ctrl-E
    _
      | isControl c -> pure Nothing
      | otherwise -> pure $ Just (KChar c)
  maybe readKey pure mkey

-- | Después de un ESC: si no llega nada enseguida era la tecla Esc; si llega algo,
-- es una secuencia (las flechas son ESC [ A, B, C y D, o ESC O A, B, C y D).
escape :: IO (Maybe Key)
escape = do
  more <- hWaitForInput stdin 50
  if not more
    then pure $ Just KCancel
    else do
      c <- getChar
      case c of
        '[' -> csi ""
        'O' -> csiKey "" <$> getChar
        _ -> pure Nothing

-- | Consume una secuencia ESC [ ... hasta su byte final y la traduce con 'csiKey'.
csi :: String -> IO (Maybe Key)
csi params = do
  c <- getChar
  if c >= '0' && c <= '?'
    then csi (c : params) -- los parámetros se acumulan al revés
    else pure $ csiKey (reverse params) c

-- | Las teclas especiales llegan como @ESC [ <parámetros> <letra>@ (o @ESC O <letra>@).
-- La letra (el "final byte") dice cuál es. No tiene que ver con lo que dice la tecla: viene
-- de los comandos de cursor de las terminales VT100, donde A sube, B baja, C avanza y D
-- retrocede; son las mismas secuencias que 'ansi-terminal' le manda a la terminal para
-- mover el cursor. H y F son Inicio y Fin.
--
-- Algunas teclas usan la letra @~@ y el número va en los parámetros: @ESC [ 3 ~@ es Supr,
-- @ESC [ 1 ~@ y @ESC [ 7 ~@ son Inicio, @ESC [ 4 ~@ y @ESC [ 8 ~@ son Fin (según la terminal).
--
-- Con modificadores, como Ctrl+↑ = @ESC [ 1 ; 5 A@, los parámetros (@1;5@) no cambian la
-- tecla. Lo que el picker no usa (RePág, F5...) da 'Nothing' y 'readKey' lo ignora.
csiKey :: String -> Char -> Maybe Key
csiKey params final = case final of
  'A' -> Just KUp
  'B' -> Just KDown
  'C' -> Just KRight
  'D' -> Just KLeft
  'H' -> Just KHome
  'F' -> Just KEnd
  '~' -> case takeWhile (/= ';') params of
    "3" -> Just KDelete
    "1" -> Just KHome
    "7" -> Just KHome
    "4" -> Just KEnd
    "8" -> Just KEnd
    _ -> Nothing
  _ -> Nothing

-- * Dibujo

data Style = Plain | Highlight | Muted | Danger
  deriving (Eq, Show)

data Line = Line Style String
  deriving (Eq, Show)

-- | Las líneas del picker: el prompt (con lo tipeado, si se puede buscar), la ventana
-- de opciones y, si hay más de las que entran, la posición del cursor.
frame :: String -> Picker -> [Line]
frame prompt p = header : body ++ position
  where
    header :: Line
    header
      | p.searchable = Line Plain $ prompt ++ " " ++ withCaret p.caret p.query
      | otherwise = Line Plain prompt
    body :: [Line]
    body = case window p of
      [] -> [Line Muted "  (no matches)"]
      rows -> [Line (if selected then Highlight else Plain) (marker selected ++ item) | (selected, item) <- rows]
    marker :: Bool -> String
    marker selected = if selected then "❯ " else "  "
    total :: Int
    total = length $ visible p
    position :: [Line]
    position = [Line Muted ("  " ++ show (p.cursor + 1) ++ "/" ++ show total) | total > p.height]

-- | La línea del prompt con lo tipeado y, si Enter fue rechazado, el motivo debajo.
textFrame :: String -> TextInput -> [Line]
textFrame prompt t =
  Line Plain (prompt ++ " " ++ withCaret t.caret t.value)
    : [Line Danger ("  " ++ err) | Just err <- [t.problem]]

-- | El texto con la barra del cursor en su posición.
withCaret :: Int -> String -> String
withCaret at text = before ++ "▏" ++ after
  where
    before, after :: String
    (before, after) = splitAt at text

-- | Borra lo dibujado antes (@drawn@ líneas) y dibuja las líneas dadas.
-- Devuelve cuántas líneas dibujó.
draw :: Int -> [Line] -> IO Int
draw drawn ls = do
  cols <- maybe 80 (.width) <$> TS.size
  erase drawn
  forM_ ls $ putLine cols
  hFlush stdout
  pure $ length ls

erase :: Int -> IO ()
erase n = do
  when (n > 0) $ cursorUpLine n
  clearFromCursorToScreenEnd

-- | Una línea recortada al ancho de la terminal: si se partiera en dos,
-- 'erase' contaría mal cuántas líneas subir.
putLine :: Int -> Line -> IO ()
putLine cols (Line style text) = do
  setSGR $ sgrFor style
  putStr $ take (cols - 1) text
  setSGR [Reset]
  putStr "\n"

sgrFor :: Style -> [SGR]
sgrFor = \case
  Plain -> []
  Highlight -> [SetColor Foreground Vivid Cyan]
  Muted -> [SetConsoleIntensity FaintIntensity]
  Danger -> [SetColor Foreground Vivid Red]

-- | Reemplaza el picker por una línea con la respuesta (nada si se canceló).
finish :: Int -> String -> Maybe String -> IO ()
finish drawn prompt answer = do
  erase drawn
  forM_ answer $ \item -> do
    setSGR [SetColor Foreground Vivid Green]
    putStr "✔"
    setSGR [Reset]
    putStrLn $ " " ++ prompt ++ " " ++ item
  hFlush stdout
