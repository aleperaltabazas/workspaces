module Workspaces.Options
  ( makeInfo,
    parseArgs,
    programHeader,
  )
where

import Options.Applicative

-- | Copiado de haskell-commons (Options.Class.makeInfo).
-- Agrega --help al parser y le pone una descripción.
makeInfo :: String -> Parser a -> ParserInfo a
makeInfo desc parser = info (parser <**> helper) (progDesc desc)

-- | Variable de entorno que, si está definida, se muestra como encabezado del help.
programHeader :: String
programHeader = "ws - tool for sandboxed development"

-- | Copiado de haskell-commons (Options.Class.parseArgs), sin la clase.
-- Parsea los argumentos; si hay error o --help, imprime y sale.
parseArgs :: Parser a -> [String] -> IO a
parseArgs parser args = do
  let opts = info (parser <**> helper) (fullDesc <> header programHeader)
  handleParseResult (execParserPure defaultPrefs opts args)
