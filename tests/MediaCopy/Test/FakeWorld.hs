{-# LANGUAGE ExplicitLevelImports #-}
{-# LANGUAGE QuasiQuotes #-}

module MediaCopy.Test.FakeWorld
  ( runEnvironmentFake
  , runXdgFake
  , fakeRunner
  ) where

import Effectful (runEff)
import Effectful.Concurrent.STM
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Log (runNoLog)
import Effectful.Time (runTime)
import Effectful.Timeout (runTimeout)
import Floreal.Commons.Environment (Environment (..))
import Floreal.Commons.Process (Process)
import Floreal.Commons.Xdg (Xdg (..), XdgDirectory (..))
import System.OsPath ((</>))
import splice System.OsPath (osp)

import MediaCopy.Effects.Console (Console)
import MediaCopy.Effects.Console qualified as Console
import MediaCopy.Effects.Hasher qualified as Hasher
import MediaCopy.Runtime (Runner (..))
import MediaCopy.Test.InMemoryFS (MemFS)
import MediaCopy.Test.InMemoryFS qualified as InMemoryFS

runEnvironmentFake :: Eff (Environment : es) a -> Eff es a
runEnvironmentFake = interpret_ $ \case
  LookupEnv _ -> pure Nothing
  GetEnvironment -> pure []
  GetArgs -> pure []
  GetExecutablePath -> pure [osp|/opt/mediacopy3000/bin/mediacopy3000|]
  GetHomeDirectory -> pure [osp|/home/operator|]
  GetHostName -> pure "localhost"

runXdgFake :: Eff (Xdg : es) a -> Eff es a
runXdgFake = interpret_ $ \case
  GetXdgDirectory kind program -> pure (xdgRoot kind </> program)
  GetXdgDirectoryList _ -> pure []

xdgRoot :: XdgDirectory -> OsPath
xdgRoot = \case
  XdgData -> [osp|/xdg/data|]
  XdgConfig -> [osp|/xdg/config|]
  XdgState -> [osp|/xdg/state|]
  XdgCache -> [osp|/xdg/cache|]

runProcessNone :: (IOE :> es) => Eff (Process : es) a -> Eff es a
runProcessNone = interpret_ $ \_ -> liftIO (ioError (userError "this world has no executable"))

fakeRunner :: IORef MemFS -> Runner
fakeRunner disk =
  Runner
    ( \action ->
        action
          & InMemoryFS.runFileSystemMem disk
          & Hasher.run
          & runProcessNone
          & runEnvironmentFake
          & runXdgFake
          & runConsoleQuiet
          & runNoLog
          & runTime
          & runTimeout
          & runConcurrent
          & runEff
    )

runConsoleQuiet :: Eff (Console : es) a -> Eff es a
runConsoleQuiet = interpret_ $ \case
  Console.WriteText _ _ -> pure ()
  Console.UseUtf8 -> pure ()
