{-# LANGUAGE ImplicitParams #-}

module Main (main) where

import Ascmhl.RelPath (RelPath)
import Data.GI.Base (AttrOp (On, (:=)), new)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (addUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Vector qualified as V
import Effectful.Time (currentTime, monotonicTime)
import Floreal.Commons.Environment (getArgs)
import Floreal.Commons.GLib.MainLoop (postAfter)
import Floreal.Commons.Gtk.Signal (onSelf)
import GI.Adw qualified as Adw
import GI.GLib qualified as GLib
import GI.Gio qualified as Gio
import GI.Gtk qualified as Gtk
import Numeric (showFFloat)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.OsPath (encodeUtf)
import Text.Printf (printf)

import MediaCopy.Demo.Fixtures qualified as Fixtures
import MediaCopy.Domain.FileOutcome qualified as FileOutcome
import MediaCopy.Domain.FileSize (FileSize)
import MediaCopy.Domain.FileStatus qualified as FileStatus
import MediaCopy.Domain.JobEvent qualified as JobEvent
import MediaCopy.Domain.JobId (JobId)
import MediaCopy.Domain.JobId qualified as JobId
import MediaCopy.Domain.JobResult qualified as JobResult
import MediaCopy.Domain.Offload qualified as Offload
import MediaCopy.Effects.AppStack (AppStack)
import MediaCopy.Effects.Console qualified as Console
import MediaCopy.Effects.FileSystem qualified as FileSystem
import MediaCopy.Gtk.Environment (Environment, runIn, withEnvironment)
import MediaCopy.Gtk.Runtime (buildView)
import MediaCopy.Gtk.View (Widgets (..))
import MediaCopy.Interface.Model
import MediaCopy.Interface.Theme (Accent (..), PaletteMode (..))

benchJob :: JobId
benchJob = JobId.JobId 1

defaultFileCount :: Int
defaultFileCount = 500

defaultResultsPath :: FilePath
defaultResultsPath = "bench/results.csv"

main :: IO ()
main = withEnvironment $ \environment -> do
  args <- runIn environment getArgs
  let fileCount = readFileCount args
      resultsPath = readResultsPath args
  app <-
    new
      Adw.Application
      [ #applicationId := "eu.choutri.MediaCopy3000.RenderBench"
      , #flags := [Gio.ApplicationFlagsNonUnique]
      , On #activate (bench environment fileCount resultsPath ?self)
      ]
  status <- Gio.applicationRun app Nothing
  when (status /= 0) (exitWith (ExitFailure (fromIntegral status)))

readFileCount :: List String -> Int
readFileCount = \case
  raw : _ -> case reads raw of
    (parsed, "") : _ | parsed > 0 -> parsed
    _ -> defaultFileCount
  [] -> defaultFileCount

readResultsPath :: List String -> FilePath
readResultsPath = \case
  _ : raw : _ -> raw
  _ -> defaultResultsPath

bench :: Environment -> Int -> FilePath -> Adw.Application -> IO ()
bench environment fileCount resultsPath app = do
  (_themeAdapter, widgets) <- buildView environment app (\_intent -> pure ()) (\_intent -> pure ())
  Gtk.windowPresent widgets.window
  settle environment 500
  counters <- newCounters widgets.window
  let stream = streamOf (benchFiles fileCount)
  samples <- runIn environment (measure widgets stream)
  settle environment 500
  result <- resultOf fileCount (length stream) counters samples
  baseline <- runIn environment (readBaseline resultsPath fileCount)
  runIn environment (report result baseline resultsPath)
  runIn environment (appendResult resultsPath result)
  Gtk.windowDestroy widgets.window

benchFiles :: Int -> Vector (RelPath, FileSize)
benchFiles fileCount = V.generate fileCount (\index -> (Fixtures.rel (nameOf index), sizeOf index))
  where
    nameOf index = "A001C" <> T.justifyRight 4 '0' (T.show index) <> "_260912_R1AB.mov"
    sizeOf index = fromIntegral (1_000_000_000 + index * 7_654_321)

streamOf :: Vector (RelPath, FileSize) -> List Message
streamOf files = setupMessages files <> copyMessages files <> [EngineEvent benchJob (JobEvent.Finished JobResult.AllOk)]

setupMessages :: Vector (RelPath, FileSize) -> List Message
setupMessages files =
  [ RequestPlan job
  , PlanComputed spec (Right (Fixtures.readyPlan spec))
  , Ui ConfirmPlan
  , EngineEvent benchJob (JobEvent.Planned (JobEvent.PlannedWork files (V.sum (V.map snd files))))
  ]
  where
    job = Fixtures.offloadJob Offload.UseHistory
    spec = Fixtures.specFor benchJob job

copyMessages :: Vector (RelPath, FileSize) -> List Message
copyMessages files = files & V.toList & zip [0 ..] & walk 0
  where
    walk _ [] = []
    walk doneSoFar ((index, (path, size)) : rest) =
      let done = doneSoFar + size
      in fileMessages path done <> tickAt index <> walk done rest

fileMessages :: RelPath -> FileSize -> List Message
fileMessages path done =
  [ EngineEvent benchJob (JobEvent.FileStatusChanged path FileStatus.Copying)
  , EngineEvent benchJob (JobEvent.FileStatusChanged path FileStatus.Verifying)
  , EngineEvent benchJob (JobEvent.FileStatusChanged path (FileStatus.Done FileOutcome.Ok))
  , EngineEvent benchJob (JobEvent.Progress done)
  ]

tickAt :: Int -> List Message
tickAt index
  | index `mod` 10 == 9 = [Tick (addUTCTime (fromIntegral index) Fixtures.at)]
  | otherwise = []

data Counters = Counters
  { layouts :: IORef Int
  , paints :: IORef Int
  }

newCounters :: Adw.ApplicationWindow -> IO (Maybe Counters)
newCounters window =
  Gtk.widgetGetFrameClock window >>= \case
    Nothing -> pure Nothing
    Just clock -> do
      layouts <- newIORef 0
      paints <- newIORef 0
      void $ onSelf clock #layout (bump layouts)
      void $ onSelf clock #afterPaint (bump paints)
      pure (Just Counters {layouts, paints})
  where
    bump counter = modifyIORef' counter (\seen -> seen + 1)

measure :: Widgets -> List Message -> Eff AppStack (List Word64)
measure widgets stream = do
  let step (model, samples) msg = do
        let (next, _cmds) = update msg model
        before <- monotonicTime
        liftIO (widgets.render next >> drain)
        after <- monotonicTime
        pure (next, nanosecondsBetween before after : samples)
  (_final, samples) <- foldM step (initialModel Fixtures.at LightPalette Blue, []) stream
  pure (reverse samples)

nanosecondsBetween :: Double -> Double -> Word64
nanosecondsBetween before after = round ((after - before) * 1e9)

drain :: IO ()
drain = do
  more <- GLib.mainContextIteration (Nothing @GLib.MainContext) False
  when more drain

settle :: Environment -> Word32 -> IO ()
settle environment milliseconds = do
  loop <- GLib.mainLoopNew Nothing False
  runIn environment (postAfter milliseconds (liftIO (GLib.mainLoopQuit loop)))
  GLib.mainLoopRun loop

data Result = Result
  { files :: Int
  , messages :: Int
  , renders :: Int
  , layouts :: Maybe Int
  , paints :: Maybe Int
  , totalNs :: Word64
  , meanNs :: Word64
  , p50Ns :: Word64
  , p99Ns :: Word64
  , maxNs :: Word64
  }

resultOf :: Int -> Int -> Maybe Counters -> List Word64 -> IO Result
resultOf files messages counters samples = do
  layouts <- traverse (\seen -> readIORef seen.layouts) counters
  paints <- traverse (\seen -> readIORef seen.paints) counters
  let sorted = samples & sort & V.fromList
      total = V.sum sorted
  pure
    Result
      { files
      , messages
      , renders = V.length sorted
      , layouts
      , paints
      , totalNs = total
      , meanNs = if V.null sorted then 0 else total `div` fromIntegral (V.length sorted)
      , p50Ns = percentile sorted 0.50
      , p99Ns = percentile sorted 0.99
      , maxNs = percentile sorted 1.00
      }

percentile :: Vector Word64 -> Double -> Word64
percentile sorted quantile
  | V.null sorted = 0
  | otherwise = sorted V.! place
  where
    place = min (V.length sorted - 1) (floor (quantile * fromIntegral (V.length sorted)))

resultsHeader :: Text
resultsHeader = "timestamp,files,messages,renders,layout,after_paint,total_ns,mean_ns,p50_ns,p99_ns,max_ns"

appendResult :: FilePath -> Result -> Eff AppStack ()
appendResult path result = do
  target <- encodeUtf path
  exists <- FileSystem.doesFileExist target
  unless exists (FileSystem.writeBytes target (encodeUtf8 (resultsHeader <> "\n")))
  stamp <- currentTime <&> \now -> T.pack (iso8601Show now)
  FileSystem.appendBytes target (encodeUtf8 (rowOf stamp result <> "\n"))

rowOf :: Text -> Result -> Text
rowOf stamp result =
  T.intercalate
    ","
    [ stamp
    , number result.files
    , number result.messages
    , number result.renders
    , maybe "" number result.layouts
    , maybe "" number result.paints
    , number result.totalNs
    , number result.meanNs
    , number result.p50Ns
    , number result.p99Ns
    , number result.maxNs
    ]
  where
    number value = T.show value

readBaseline :: FilePath -> Int -> Eff AppStack (Maybe (Text, Result))
readBaseline path fileCount = do
  target <- encodeUtf path
  exists <- FileSystem.doesFileExist target
  if not exists
    then pure Nothing
    else do
      recorded <- FileSystem.readText target <&> \contents -> fromMaybe "" contents & T.lines & drop 1 & mapMaybe parseRow
      recorded & filter (\pair -> (snd pair).files == fileCount) & lastOrNothing & pure

lastOrNothing :: List a -> Maybe a
lastOrNothing = \case
  [] -> Nothing
  values -> Just (last values)

parseRow :: Text -> Maybe (Text, Result)
parseRow line = case T.splitOn "," line of
  [stamp, files, messages, renders, layouts, paints, total, mean, p50, p99, peak] -> do
    parsedFiles <- readNumber files
    parsedMessages <- readNumber messages
    parsedRenders <- readNumber renders
    parsedTotal <- readNumber total
    parsedMean <- readNumber mean
    parsedP50 <- readNumber p50
    parsedP99 <- readNumber p99
    parsedMax <- readNumber peak
    pure
      ( stamp
      , Result
          { files = parsedFiles
          , messages = parsedMessages
          , renders = parsedRenders
          , layouts = readNumber layouts
          , paints = readNumber paints
          , totalNs = parsedTotal
          , meanNs = parsedMean
          , p50Ns = parsedP50
          , p99Ns = parsedP99
          , maxNs = parsedMax
          }
      )
  _ -> Nothing

readNumber :: (Read a) => Text -> Maybe a
readNumber raw = case reads (T.unpack raw) of
  (parsed, "") : _ -> Just parsed
  _ -> Nothing

report :: Result -> Maybe (Text, Result) -> FilePath -> Eff AppStack ()
report result baseline path = do
  say (printf "render-bench  files=%d  messages=%d\n" result.files result.messages)
  case baseline of
    Nothing -> say (printf "no baseline for files=%d in %s\n\n" result.files path)
    Just (stamp, _) -> say (printf "baseline %s from %s\n\n" (T.unpack stamp) path)
  say (printf "%-24s %12s %12s %11s\n" ("" :: String) ("this run" :: String) ("baseline" :: String) ("change" :: String))
  forM_ (metricsOf result (fmap snd baseline)) printMetric

say :: String -> Eff AppStack ()
say line = Console.writeText Console.Stdout (T.pack line)

data Metric = Metric
  { name :: String
  , decimals :: Int
  , current :: Maybe Double
  , baseline :: Maybe Double
  }

metricsOf :: Result -> Maybe Result -> List Metric
metricsOf result baseline =
  [ count "renders" (\seen -> Just seen.renders)
  , count "frameclock layout" (.layouts)
  , count "frameclock after-paint" (.paints)
  , duration "render total ms" (.totalNs)
  , duration "render mean ms" (.meanNs)
  , duration "render p50 ms" (.p50Ns)
  , duration "render p99 ms" (.p99Ns)
  , duration "render max ms" (.maxNs)
  ]
  where
    count name readOut =
      Metric
        { name
        , decimals = 0
        , current = readOut result <&> \seen -> fromIntegral seen
        , baseline = case baseline of
            Nothing -> Nothing
            Just earlier -> readOut earlier <&> \seen -> fromIntegral seen
        }
    duration name readOut =
      Metric
        { name
        , decimals = 3
        , current = Just (millis (readOut result))
        , baseline = baseline <&> \earlier -> millis (readOut earlier)
        }

printMetric :: Metric -> Eff AppStack ()
printMetric metric =
  say
    ( printf
        "%-24s %12s %12s %11s\n"
        metric.name
        (numberOf metric.decimals metric.current)
        (numberOf metric.decimals metric.baseline)
        (changeOf metric.current metric.baseline)
    )

numberOf :: Int -> Maybe Double -> String
numberOf decimals = \case
  Nothing -> "n/a"
  Just value -> showFFloat (Just decimals) value ""

changeOf :: Maybe Double -> Maybe Double -> String
changeOf current baseline = case (current, baseline) of
  (Just now, Just before) | before /= 0 -> printf "%+.1f%%" ((now - before) / before * 100)
  _ -> "n/a"

millis :: Word64 -> Double
millis nanoseconds = fromIntegral nanoseconds / 1e6
