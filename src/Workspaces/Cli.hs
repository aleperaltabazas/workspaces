{-# LANGUAGE LambdaCase #-}

module Workspaces.Cli (run) where

import Control.Exception (catch)
import qualified Data.Text as T
import Options.Applicative
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import qualified Workspaces.Command.Bash as Cmd.Bash
import qualified Workspaces.Command.Ls as Cmd.Ls
import qualified Workspaces.Command.Mount as Cmd.Mount
import qualified Workspaces.Command.New as Cmd.New
import qualified Workspaces.Command.Ps as Cmd.Ps
import qualified Workspaces.Command.Rm as Cmd.Rm
import qualified Workspaces.Command.Run as Cmd.Run
import qualified Workspaces.Command.Start as Cmd.Start
import qualified Workspaces.Command.Stop as Cmd.Stop
import qualified Workspaces.Command.TemplateLs as Cmd.TemplateLs
import qualified Workspaces.Command.TemplateNew as Cmd.TemplateNew
import qualified Workspaces.Command.TemplateRm as Cmd.TemplateRm
import Workspaces.Error (WorkspaceError, renderWorkspaceError)
import Workspaces.Options (makeInfo, parseArgs)
import Workspaces.Run (Run, runWithContext)

data Command
  = New (Maybe T.Text) (Maybe T.Text) [String]
  | Ls
  | Rm T.Text
  | Start T.Text
  | Stop T.Text
  | Ps
  | Bash T.Text
  | Exec T.Text String
  | Mount Bool T.Text [String]
  | TemplateNew T.Text (Maybe T.Text) FilePath
  | TemplateLs
  | TemplateRm T.Text

-- | Sin --help propio: parseArgs lo agrega.
parser :: Parser Command
parser = subparser (newCmd <> lsCmd <> rmCmd <> startCmd <> stopCmd <> psCmd <> bashCmd <> runCmd <> mountCmd <> templateCmd)
  where
    newCmd = command "new" (makeInfo "Create a workspace, mounting each PATH. Without arguments, ask for everything interactively" newP)
    lsCmd =
      command "ls" (makeInfo "List workspaces" (pure Ls))
        <> command "list" (makeInfo "List workspaces" (pure Ls))
    rmCmd =
      command "rm" (makeInfo "Remove a workspace" rmP)
        <> command "remove" (makeInfo "Remove a workspace" rmP)
    startCmd = command "start" (makeInfo "Start a workspace" startP)
    stopCmd = command "stop" (makeInfo "Stop a workspace" stopP)
    psCmd = command "ps" (makeInfo "List running workspaces" (pure Ps))
    bashCmd = command "bash" (makeInfo "Open a shell inside a workspace" bashP)
    runCmd = command "run" (makeInfo "Run a command line inside a workspace" runP)
    mountCmd = command "mount" (makeInfo "Add mounts to a stopped workspace" mountP)
    templateOption description =
      optional (strOption (short 't' <> long "template" <> metavar "TEMPLATE" <> help description))
    templateCmd = command "template" (makeInfo "Manage templates" templateP)
    templateP =
      subparser
        ( command "new" (makeInfo "Build a template by running a script as root" templateNewP)
            <> command "ls" (makeInfo "List templates" (pure TemplateLs))
            <> command "rm" (makeInfo "Remove a template" (TemplateRm <$> strArgument (metavar "NAME")))
        )
    templateNewP =
      TemplateNew
        <$> strArgument (metavar "NAME")
        <*> templateOption "Build on top of another template"
        <*> strOption (long "script" <> metavar "FILE" <> help "Script that installs what the template needs")
    newP =
      New
        <$> optional (strArgument (metavar "NAME"))
        <*> templateOption "Start from a template"
        <*> many (strArgument (metavar "PATH[:DEST][:ro|rw|copy]"))
    rmP = Rm <$> strArgument (metavar "NAME")
    startP = Start <$> strArgument (metavar "NAME")
    stopP = Stop <$> strArgument (metavar "NAME")
    bashP = Bash <$> strArgument (metavar "NAME")
    runP = Exec <$> strArgument (metavar "NAME") <*> strArgument (metavar "COMMAND")
    mountP =
      Mount
        <$> switch (short 'f' <> long "force" <> help "Replace mounts that use the same destination")
        <*> strArgument (metavar "NAME")
        <*> some (strArgument (metavar "PATH[:DEST][:ro|rw|copy]"))

run :: IO ()
run = do
  cmd <- getArgs >>= parseArgs parser
  runWithContext (dispatch cmd) `catch` \(e :: WorkspaceError) -> do
    hPutStrLn stderr ("ws: " ++ T.unpack (renderWorkspaceError e))
    exitFailure

dispatch :: Command -> Run ()
dispatch = \case
  New n template specs -> Cmd.New.run n template specs
  Ls -> Cmd.Ls.run
  Rm n -> Cmd.Rm.run n
  Start n -> Cmd.Start.run n
  Stop n -> Cmd.Stop.run n
  Ps -> Cmd.Ps.run
  Bash n -> Cmd.Bash.run n
  Exec n commandLine -> Cmd.Run.run n commandLine
  Mount force n specs -> Cmd.Mount.run force n specs
  TemplateNew n parent script -> Cmd.TemplateNew.run n parent script
  TemplateLs -> Cmd.TemplateLs.run
  TemplateRm n -> Cmd.TemplateRm.run n
