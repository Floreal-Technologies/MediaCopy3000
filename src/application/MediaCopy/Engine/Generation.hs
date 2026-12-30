module MediaCopy.Engine.Generation
  ( write
  , require
  ) where

import Ascmhl.Algo (Algo)
import Ascmhl.Algo qualified as Algo
import Ascmhl.Chain (Chain)
import Ascmhl.Chain qualified as Chain
import Ascmhl.Creator (Creator)
import Ascmhl.Creator qualified as Creator
import Ascmhl.DirHash qualified as DirHash
import Ascmhl.DirectoryEntry qualified as DirectoryEntry
import Ascmhl.FileEntry (FileEntry)
import Ascmhl.FileEntry qualified as FileEntry
import Ascmhl.Layout qualified as Layout
import Ascmhl.Manifest qualified as Manifest
import Ascmhl.ManifestEntry qualified as ManifestEntry
import Ascmhl.OsPath qualified as OsPath
import Ascmhl.RelPath qualified as RelPath
import Data.Set qualified as Set
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Effectful.Error.Static (Error, runErrorNoCallStackWith, throwError)
import Effectful.Reader.Static (Reader, ask)
import System.OsPath (takeFileName)

import MediaCopy.Domain.DirectoryHash (DirectoryHashError)
import MediaCopy.Domain.DirectoryHash qualified as DirectoryHash
import MediaCopy.Domain.HistoryRead qualified as HistoryRead
import MediaCopy.Domain.JobEvent qualified as JobEvent
import MediaCopy.Domain.PlannedGeneration (PlannedGeneration)
import MediaCopy.Domain.PlannedGeneration qualified as PlannedGeneration
import MediaCopy.Effects.Emit (Emit)
import MediaCopy.Effects.Emit qualified as Emit
import MediaCopy.Effects.FileSystem (FileSystem)
import MediaCopy.Effects.FileSystem qualified as FileSystem
import MediaCopy.Effects.Hasher (Hasher)
import MediaCopy.Effects.Hasher qualified as Hasher
import MediaCopy.Engine.PlanViolation (PlanViolation)
import MediaCopy.Engine.PlanViolation qualified as PlanViolation
import MediaCopy.Mhl.Store qualified as Store

require :: (FileSystem :> es, Error PlanViolation :> es) => OsPath -> Int -> Eff es Chain
require folder number = do
  chain <-
    Store.loadChain folder >>= \case
      HistoryRead.Unreadable e -> throwError (PlanViolation.HistoryFaultAt folder e)
      HistoryRead.NoHistory -> pure Chain.Chain {entries = V.empty}
      HistoryRead.Recorded found -> pure found
  let found = 1 + Chain.highestGeneration chain
  when (found /= number) (throwError (PlanViolation.GenerationRaced folder number found))
  pure chain

write
  :: (FileSystem :> es, Hasher :> es, Emit :> es, Error PlanViolation :> es, Reader Algo :> es, Reader Creator :> es)
  => PlannedGeneration
  -> Vector Text
  -> Vector FileEntry
  -> Eff es ()
write planned patterns files = do
  creator <- ask @Creator
  let t = creator.creationDate
  chain <- require planned.folder planned.number
  hashedFiles <- forM files $ \e -> maybe (throwError (PlanViolation.EntryWithoutHash e.path)) (\mh -> pure (e.path, mh.hash)) (e.hashes V.!? 0)
  let tree = DirectoryHash.buildTree hashedFiles planned.directories
  fmt <- ask @Algo
  (rootPair, rows) <- runErrorNoCallStackWith @DirectoryHashError (throwError . PlanViolation.HashUndecodable) (DirectoryHash.compute (Hasher.hashBytes fmt) tree)
  let dirEntry (path, pair) = do
        mtime <- FileSystem.mtimeOf (RelPath.toOsPath planned.folder path)
        pure (DirectoryEntry.new path mtime (DirHash.new t pair.content pair.structure))
  dirRows <- traverse dirEntry rows
  let entries = ManifestEntry.ordered files dirRows
      placed = Set.fromList (V.toList (V.map (.path) (ManifestEntry.files entries)))
      missing = V.filter (\p -> not (Set.member p placed)) (V.map (.path) files)
  unless (V.null missing) (throwError (PlanViolation.EntriesNotPlaced missing))
  let manifest =
        Manifest.new
          creator
          planned.process
          (DirHash.new t rootPair.content rootPair.structure)
          patterns
          entries
      txt = Manifest.render manifest
      bytes = TE.encodeUtf8 txt
  FileSystem.writeTextAtomically planned.manifest txt
  mh <- Hasher.hashBytes Algo.C4 bytes
  nameRel <- maybe (throwError (PlanViolation.ManifestNameUnusable planned.manifest)) pure (RelPath.parse (OsPath.toText (takeFileName planned.manifest)))
  backfilled <-
    traverse
      (\e -> Store.backfillChainEntry planned.folder e >>= either (throwError . PlanViolation.HistoryFaultAt planned.folder) pure)
      (Chain.inOrder chain)
  let chain' = Chain.append Chain.Chain {entries = V.fromList backfilled} planned.number nameRel mh
  FileSystem.writeTextAtomically (Layout.chainFile planned.folder) (Chain.render chain')
  Emit.event (JobEvent.MhlWritten planned.manifest)
