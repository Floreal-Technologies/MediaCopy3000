module MediaCopy.Domain.Job
  ( Job (..)
  , Kind (..)
  , kind
  , root
  , historyFolder
  , label
  ) where

import Ascmhl.OsPath qualified as OsPath
import System.OsPath (takeFileName)

import MediaCopy.Domain.Offload (Offload)
import MediaCopy.Domain.Offload qualified as Offload

data Kind = OffloadKind | VerifyKind | SealKind
  deriving stock (Eq, Ord, Show, Bounded, Enum)

instance Display Kind where
  displayBuilder = \case
    OffloadKind -> "offload"
    VerifyKind -> "verify"
    SealKind -> "seal"

data Job
  = Offload Offload
  | VerifyFolder OsPath
  | SealMediaSource OsPath
  deriving stock (Eq, Show)

kind :: Job -> Kind
kind = \case
  Offload _ -> OffloadKind
  VerifyFolder _ -> VerifyKind
  SealMediaSource _ -> SealKind

root :: Job -> OsPath
root = \case
  Offload oj -> oj.source
  VerifyFolder folder -> folder
  SealMediaSource folder -> folder

historyFolder :: Job -> Maybe OsPath
historyFolder = \case
  Offload _ -> Nothing
  VerifyFolder folder -> Just folder
  SealMediaSource folder -> Just folder

label :: Job -> Text
label job = OsPath.toText (takeFileName (root job))
