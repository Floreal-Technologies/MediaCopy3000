{-# LANGUAGE MultilineStrings #-}

module Main (main) where

import Control.Exception (displayException)
import Data.Text qualified as T
import Effectful.Exception (try)
import Effectful.Time (currentTime)
import Floreal.Commons.Environment (getArgs, lookupEnv)
import Floreal.Commons.Log (withStderrLogger)
import Options.Applicative
import System.Exit (ExitCode (..), die, exitWith)
import System.OsPath (encodeUtf)
import Prelude hiding (first, try)

import MediaCopy.Demo (Scene (..), lookupScene, sceneNames)
import MediaCopy.Domain.Job (Job)
import MediaCopy.Domain.Job qualified as Job
import MediaCopy.Domain.JobId qualified as JobId
import MediaCopy.Domain.JobSpec qualified as JobSpec
import MediaCopy.Domain.Offload qualified as Offload
import MediaCopy.Domain.Plan qualified as Plan
import MediaCopy.Effects.AppStack (AppStack)
import MediaCopy.Effects.AppStack qualified as AppStack
import MediaCopy.Effects.Console qualified as Console
import MediaCopy.Engine.Planner qualified as Planner
import MediaCopy.Gtk.Runtime qualified as Runtime
import MediaCopy.Gtk.Screenshot (Startup (..))
import MediaCopy.Interface.Report (renderPlanText)

type Outcome = Either String ExitCode

main :: IO ()
main =
  withStderrLogger (\logger -> AppStack.run logger program) >>= \case
    Left message -> die message
    Right code -> exitWith code

program :: Eff AppStack Outcome
program = do
  args <- getArgs
  case args of
    first : _ | first `elem` ownArguments -> parseAndRun args
    _ -> run Gui

ownArguments :: List String
ownArguments =
  [ "plan"
  , "--list-scenes"
  , "--help"
  , "-h"
  ]
    <> completionArguments

completionArguments :: List String
completionArguments =
  [ "--bash-completion-index"
  , "--bash-completion-word"
  , "--bash-completion-enriched"
  , "--bash-completion-script"
  , "--zsh-completion-script"
  , "--fish-completion-script"
  ]

parseAndRun :: List String -> Eff AppStack Outcome
parseAndRun args =
  case execParserPure defaultPrefs commandInfo args of
    Success cmd -> run cmd
    Failure failure -> do
      let (message, code) = renderFailure failure "mediacopy3000"
      case code of
        ExitSuccess -> Console.writeLine Console.Stdout (T.pack message) >> pure (Right ExitSuccess)
        ExitFailure _ -> Console.writeLine Console.Stderr (T.pack message) >> pure (Right (ExitFailure 2))
    CompletionInvoked completion -> do
      output <- liftIO (execCompletion completion "mediacopy3000")
      Console.writeText Console.Stdout (T.pack output)
      pure (Right ExitSuccess)

data Command
  = ListScenes
  | PlanOnly Job
  | Gui

run :: Command -> Eff AppStack Outcome
run = \case
  ListScenes -> forM_ sceneNames (Console.writeLine Console.Stdout) >> pure (Right ExitSuccess)
  PlanOnly job -> planCommand job
  Gui -> do
    Console.writeLine Console.Stdout banner
    startup >>= \case
      Left message -> pure (Left message)
      Right chosen -> liftIO (Runtime.start chosen) >> pure (Right ExitSuccess)

commandInfo :: ParserInfo Command
commandInfo =
  info
    (commandParser <**> helper)
    (fullDesc <> progDesc "Copy a media source and record every file it copied. With no command, the window opens.")

commandParser :: Parser Command
commandParser =
  flag' ListScenes (long "list-scenes" <> help "Print the demo scene names, one per line, and exit")
    <|> hsubparser (command "plan" (info planParser (progDesc "Print a plan without the window")))

planParser :: Parser Command
planParser =
  hsubparser
    ( command "offload" (info (PlanOnly <$> offloadParser) (progDesc "Plan an offload of SOURCE into every DEST"))
        <> command "verify" (info (folderArg <&> Job.Verify <&> Job.VerifyFolder <&> PlanOnly) (progDesc "Plan a verify of FOLDER against its history"))
        <> command "seal" (info (folderArg <&> Job.Seal <&> Job.SealMediaSource <&> PlanOnly) (progDesc "Plan a seal of FOLDER"))
    )

offloadParser :: Parser Job
offloadParser =
  offloadOf
    <$> argument pathReader (metavar "SOURCE" <> help "The media source folder")
    <*> argument pathReader (metavar "DEST" <> help "A destination folder")
    <*> many (argument pathReader (metavar "DEST..."))
    <*> optional
      ( flag' Offload.Resume (long "resume" <> help "Keep the files a partial destination already holds")
          <|> flag' Offload.Replace (long "replace" <> help "Copy every file again over a partial destination")
      )
    <*> flag Offload.UseHistory (Offload.SealBeforeCopy Offload.StopBeforeCopy) (long "seal-first" <> help "Seal the media source first, and stop if the seal finds a problem")
  where
    offloadOf source firstDest moreDests existingCopy sealFirst =
      Job.Offload Offload.Offload {source, destinations = firstDest :| moreDests, sealFirst, existingCopy}

folderArg :: Parser OsPath
folderArg = argument pathReader (metavar "FOLDER")

pathReader :: ReadM OsPath
pathReader = eitherReader (\raw -> maybe (Left ("not a usable path: " <> raw)) Right (encodeUtf raw))

planCommand :: Job -> Eff AppStack Outcome
planCommand job = do
  Console.useUtf8
  now <- currentTime
  let spec = JobSpec.JobSpec {id = JobId.JobId 1, job, createdAt = now}
  attempt <- try @SomeException (Planner.plan spec)
  case attempt of
    Left err -> Console.writeLine Console.Stderr (T.pack (displayException err)) >> pure (Right (ExitFailure 2))
    Right plan -> do
      Console.writeText Console.Stdout (renderPlanText spec plan)
      pure (Right (if Plan.blocked plan then ExitFailure 1 else ExitSuccess))

startup :: Eff AppStack (Either String (Maybe Startup))
startup =
  lookupEnv "MC3K_DEMO" >>= \case
    Nothing -> pure (Right Nothing)
    Just wanted -> case lookupScene (T.pack wanted) of
      Nothing -> pure (Left ("no such demo scene: " <> wanted <> "\nknown scenes: " <> T.unpack (T.intercalate ", " sceneNames)))
      Just scene -> do
        shot <- lookupEnv "MC3K_SHOT"
        pure (Right (Just Startup {scene = scene.frame, shot}))

banner :: T.Text
banner =
  """
   __  __          _ _        _____                  ____  ___   ___   ___
  |  \\/  |        | (_)      / ____|                |__ / / _ \\ / _ \\ / _ \\
  | \\  / | ___  __| |_  __ _| |     ___  _ __  _   _ |_ \\| (_) | (_) | (_) |
  | |\\/| |/ _ \\/ _` | |/ _` | |    / _ \\| '_ \\| | | |___/ \\___/ \\___/ \\___/
  | |  | |  __/ (_| | | (_| | |___| (_) | |_) | |_| |
  |_|  |_|\\___|\\__,_|_|\\__,_|\\_____\\___/| .__/ \\__, |
                                        | |     __/ |
                                        |_|    |___/
  """
