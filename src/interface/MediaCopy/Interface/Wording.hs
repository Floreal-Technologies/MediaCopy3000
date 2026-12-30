module MediaCopy.Interface.Wording
  ( count
  , humanBytes
  , humanRate
  , humanEta
  , humanPercent
  , resultText
  , jobFinishedToast
  , jobFailedToast
  , jobFinishedNotifTitle
  , jobFailedNotifTitle
  , savePlanTitle
  , saveReportTitle
  , noHistoryText
  , quietText
  , quietLine
  , fileStatusText
  , KindUi (..)
  , kindUi
  , runningVerbText
  , jobKindText
  , writeModeText
  , processKindText
  , targetStateText
  , findingText
  ) where

import Ascmhl.OsPath qualified as OsPath
import Ascmhl.Process (Process)
import Ascmhl.Process qualified as Process
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Language.Fluent (toValue)

import MediaCopy.Domain.FileOutcome qualified as FileOutcome
import MediaCopy.Domain.FileStatus (FileStatus)
import MediaCopy.Domain.FileStatus qualified as FileStatus
import MediaCopy.Domain.Finding qualified as Finding
import MediaCopy.Domain.Job qualified as Job
import MediaCopy.Domain.JobResult (JobResult)
import MediaCopy.Domain.JobResult qualified as JobResult
import MediaCopy.Domain.JobState (JobState)
import MediaCopy.Domain.JobState qualified as JobState
import MediaCopy.Domain.PlannedWrite qualified as PlannedWrite
import MediaCopy.Domain.Target qualified as Target
import MediaCopy.Interface.Translation
import MediaCopy.Interface.Translation.English qualified as English
import MediaCopy.Interface.Translation.French qualified as French
import MediaCopy.Interface.Translation.Messages qualified as Messages

-- $setup
-- >>> import System.OsPath (unsafeEncodeUtf)
-- >>> import MediaCopy.Interface.Translation (SupportedLanguage (..))
-- >>> import MediaCopy.Interface.Translation.Embedded (embeddedWording)
-- >>> import MediaCopy.Domain.Severity qualified as Severity

count :: (Show a) => a -> Text
count n = T.show n

-- |
-- >>> humanBytes (embeddedWording English) 95_600_000_000
-- "95.6 GB"
-- >>> humanBytes (embeddedWording French) 12_288
-- "12\160ko"
-- >>> humanBytes (embeddedWording French) 95_600_000_000
-- "95,6\160Go"
humanBytes :: Wording -> Int64 -> Text
humanBytes wording n
  | n < 1_000 = sized Messages.sizeBytes (count n)
  | n < 999_500 = sized Messages.sizeKilobytes (count (round (bytes / 1e3) :: Int64))
  | n < 999_950_000 = sized Messages.sizeMegabytes (decimal wording (bytes / 1e6))
  | n < 999_950_000_000 = sized Messages.sizeGigabytes (decimal wording (bytes / 1e9))
  | otherwise = sized Messages.sizeTerabytes (decimal wording (bytes / 1e12))
  where
    bytes = fromIntegral n :: Double
    sized reference size = getTranslation wording reference [("size", str size)]

-- |
-- >>> humanRate (embeddedWording French) 0
-- "0\160o/s"
-- >>> humanRate (embeddedWording French) 1.1e9
-- "1,1\160Go/s"
humanRate :: Wording -> Double -> Text
humanRate wording bytesPerSecond = getTranslation wording Messages.sizePerSecond [("size", str (humanBytes wording bytes))]
  where
    bytes
      | isNormalPositive bytesPerSecond = round bytesPerSecond
      | otherwise = 0

-- |
-- >>> humanPercent (embeddedWording English) 42
-- "42 %"
-- >>> humanPercent (embeddedWording French) 42
-- "42\160%"
humanPercent :: Wording -> Int -> Text
humanPercent wording percent = getTranslation wording Messages.progressPercent [("percent", str (count percent))]

-- |
-- >>> humanEta (embeddedWording English) 125
-- "2 min 05 s"
-- >>> humanEta (embeddedWording French) 185
-- "3\160min 5\160s"
-- >>> humanEta (embeddedWording French) 3_900
-- "1\160h 5\160min"
humanEta :: Wording -> Double -> Text
humanEta wording seconds
  | total < 60 = getTranslation wording Messages.durationSeconds [("seconds", str (count total))]
  | total < 3_600 = getTranslation wording Messages.durationMinutes [("minutes", str (count (total `div` 60))), ("seconds", str (subunit wording (total `mod` 60)))]
  | otherwise = getTranslation wording Messages.durationHours [("hours", str (count (total `div` 3_600))), ("minutes", str (subunit wording (total `mod` 3_600 `div` 60)))]
  where
    total
      | isNormalPositive seconds = round seconds :: Int
      | otherwise = 0

isNormalPositive :: Double -> Bool
isNormalPositive x = not (isNaN x) && not (isInfinite x) && x > 0

quietFor :: NominalDiffTime
quietFor = 2

quietText :: Wording -> UTCTime -> JobState -> Maybe Text
quietText wording now state
  | Just doing <- state.doing
  , unfinished doing
  , quiet >= quietFor =
      Just (quietLine wording doing quiet)
  | otherwise = Nothing
  where
    quiet = diffUTCTime now state.lastMovedAt
    unfinished = \case
      JobState.OnFile status -> not (FileStatus.isDone status)
      JobState.WritingManifest -> True

quietLine :: Wording -> JobState.Doing -> NominalDiffTime -> Text
quietLine wording doing quiet =
  getTranslation
    wording
    Messages.quietDoing
    [ ("doing", str (doingText wording doing))
    , ("elapsed", str (humanEta wording (realToFrac quiet)))
    ]

doingText :: Wording -> JobState.Doing -> Text
doingText wording = \case
  JobState.OnFile status -> fileStatusText wording status
  JobState.WritingManifest -> getTranslation wording Messages.doingWritingManifest []

-- |
-- >>> fileStatusText (embeddedWording English) FileStatus.Flushing
-- "Saving to disk"
-- >>> fileStatusText (embeddedWording English) (FileStatus.Done (FileOutcome.IoError "disk full"))
-- "I/O error: disk full"
fileStatusText :: Wording -> FileStatus -> Text
fileStatusText wording = \case
  FileStatus.Pending -> plain Messages.fileStatusPending
  FileStatus.Hashing -> plain Messages.fileStatusHashing
  FileStatus.Copying -> plain Messages.fileStatusCopying
  FileStatus.Flushing -> plain Messages.fileStatusFlushing
  FileStatus.Publishing -> plain Messages.fileStatusPublishing
  FileStatus.Verifying -> plain Messages.fileStatusVerifying
  FileStatus.Done FileOutcome.Ok -> plain Messages.fileStatusVerified
  FileStatus.Done (FileOutcome.HashMismatch _) -> plain Messages.fileStatusHashMismatch
  FileStatus.Done FileOutcome.Missing -> plain Messages.fileStatusMissing
  FileStatus.Done FileOutcome.New -> plain Messages.fileStatusNew
  FileStatus.Done (FileOutcome.IoError message) -> getTranslation wording Messages.fileStatusIoError [("message", str message)]
  FileStatus.Done (FileOutcome.Replaced _) -> plain Messages.fileStatusReplaced
  where
    plain reference = getTranslation wording reference []

decimal :: Wording -> Double -> Text
decimal wording = case wording.language of
  English -> English.decimal
  French -> French.decimal

subunit :: Wording -> Int -> Text
subunit wording = case wording.language of
  English -> English.subunit
  French -> French.subunit

-- |
-- >>> resultText (embeddedWording English) Job.SealKind JobResult.AllOk
-- "finished, all files sealed"
-- >>> resultText (embeddedWording English) Job.OffloadKind (JobResult.WithFailures 1)
-- "finished with 1 failure"
resultText :: Wording -> Job.Kind -> JobResult -> Text
resultText wording kind = \case
  JobResult.AllOk -> case kind of
    (Job.OffloadKind; Job.VerifyKind) -> getTranslation wording Messages.resultAllVerified []
    Job.SealKind -> getTranslation wording Messages.resultAllSealed []
  JobResult.WithFailures n -> getTranslation wording Messages.resultWithFailures [("count", toValue n)]

-- >>> jobFinishedToast (embeddedWording English) "A001" Job.OffloadKind JobResult.AllOk
-- "A001: finished, all files verified"
jobFinishedToast :: Wording -> Text -> Job.Kind -> JobResult -> Text
jobFinishedToast wording label kind result =
  getTranslation wording Messages.toastJobFinished [("label", str label), ("result", str (resultText wording kind result))]

jobFinishedNotifTitle :: Wording -> Text -> Text
jobFinishedNotifTitle wording label =
  getTranslation wording Messages.notifJobFinishedTitle [("label", str label)]

jobFailedNotifTitle :: Wording -> Text -> Text
jobFailedNotifTitle wording label =
  getTranslation wording Messages.notifJobFailedTitle [("label", str label)]

jobFailedToast :: Wording -> Text -> Text -> Text
jobFailedToast wording label message = getTranslation wording Messages.toastJobFailed [("label", str label), ("message", str message)]

savePlanTitle :: Wording -> Text
savePlanTitle wording = getTranslation wording Messages.dialogSavePlan []

saveReportTitle :: Wording -> Text
saveReportTitle wording = getTranslation wording Messages.dialogSaveReport []

-- |
-- >>> noHistoryText (embeddedWording English) (unsafeEncodeUtf "card")
-- "no ASC Media Hash List history (ascmhl/) in card"
noHistoryText :: Wording -> OsPath -> Text
noHistoryText wording folder = getTranslation wording Messages.toastNoHistory [("folder", str (OsPath.toText folder))]

data KindUi = KindUi
  { icon :: Text
  , showsProgress :: Bool
  , showsOriginals :: Bool
  }

-- >>> (kindUi Job.VerifyKind).showsProgress
-- False
kindUi :: Job.Kind -> KindUi
kindUi = \case
  Job.OffloadKind ->
    KindUi {icon = "folder-download-symbolic", showsProgress = True, showsOriginals = True}
  Job.VerifyKind ->
    KindUi {icon = "emblem-ok-symbolic", showsProgress = False, showsOriginals = False}
  Job.SealKind ->
    KindUi {icon = "channel-secure-symbolic", showsProgress = False, showsOriginals = False}

-- | >>> runningVerbText (embeddedWording English) Job.OffloadKind
-- "Copying"
runningVerbText :: Wording -> Job.Kind -> Text
runningVerbText wording = \case
  Job.OffloadKind -> getTranslation wording Messages.runningCopying []
  Job.VerifyKind -> getTranslation wording Messages.runningVerifying []
  Job.SealKind -> getTranslation wording Messages.runningSealing []

jobKindText :: Wording -> Job.Kind -> Text
jobKindText wording = \case
  Job.OffloadKind -> getTranslation wording Messages.jobKindOffload []
  Job.VerifyKind -> getTranslation wording Messages.jobKindVerify []
  Job.SealKind -> getTranslation wording Messages.jobKindSeal []

writeModeText :: Wording -> PlannedWrite.Mode -> Text
writeModeText wording = \case
  PlannedWrite.New -> getTranslation wording Messages.writeModeCopy []
  PlannedWrite.Overwrite -> getTranslation wording Messages.writeModeOverwrite []
  PlannedWrite.Reuse -> getTranslation wording Messages.writeModeReuse []

processKindText :: Wording -> Process -> Text
processKindText wording = \case
  Process.Transfer -> getTranslation wording Messages.processTransfer []
  Process.InPlace -> getTranslation wording Messages.processInPlace []
  Process.Flatten -> getTranslation wording Messages.processFlatten []

targetStateText :: Wording -> Target.State -> Text
targetStateText wording = \case
  Target.Fresh -> getTranslation wording Messages.targetEmpty []
  Target.NotEmpty -> getTranslation wording Messages.targetNotEmpty []
  Target.Absent -> getTranslation wording Messages.targetAbsent []
  Target.Partial -> getTranslation wording Messages.targetPartial []

-- |
-- >>> findingText (embeddedWording English) Finding.DestinationForeign
-- "destination holds files that are not on the media source"
findingText :: Wording -> Finding.Code -> Text
findingText wording code = getTranslation wording reference []
  where
    reference = case code of
      Finding.SourceMissing -> Messages.findingSourceMissing
      Finding.SourceEmpty -> Messages.findingSourceEmpty
      Finding.SourceReadOnly -> Messages.findingSourceReadOnly
      Finding.DestinationPartial -> Messages.findingDestinationPartial
      Finding.DestinationForeign -> Messages.findingDestinationForeign
      Finding.DestinationOtherSource -> Messages.findingDestinationOtherSource
      Finding.DestinationUnavailable -> Messages.findingDestinationUnavailable
      Finding.DestinationHistoryUnreadable -> Messages.findingDestinationHistoryUnreadable
      Finding.InsufficientSpace -> Messages.findingInsufficientSpace
      Finding.FormatUnsettled -> Messages.findingFormatUnsettled
      Finding.ChainNamesNoManifest -> Messages.findingChainNamesNoManifest
      Finding.ChainUnreadable -> Messages.findingChainUnreadable
      Finding.ManifestUnreadable -> Messages.findingManifestUnreadable
      Finding.NoSeal -> Messages.findingNoSeal
      Finding.AlreadySealed -> Messages.findingAlreadySealed
