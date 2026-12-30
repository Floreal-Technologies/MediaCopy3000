module MediaCopy.Domain.HistoryRead
  ( HistoryRead (..)
  , fromEither
  , fault
  , readOr
  ) where

import MediaCopy.Domain.HistoryError (HistoryError)

-- $setup
-- >>> import MediaCopy.Domain.HistoryError qualified as HistoryError
-- >>> import System.OsPath (unsafeEncodeUtf)

data HistoryRead a
  = Unreadable HistoryError
  | NoHistory
  | Recorded a
  deriving stock (Eq, Functor, Show)

fromEither :: Either HistoryError a -> HistoryRead a
fromEither = either Unreadable Recorded

-- |
-- >>> fault (Unreadable (HistoryError.ChainEmpty (unsafeEncodeUtf "ascmhl_chain.xml")) :: HistoryRead Int)
-- Just (ChainEmpty "ascmhl_chain.xml")
-- >>> fault (NoHistory :: HistoryRead Int)
-- Nothing
fault :: HistoryRead a -> Maybe HistoryError
fault = \case
  Unreadable e -> Just e
  NoHistory -> Nothing
  Recorded _ -> Nothing

-- |
-- >>> readOr 'n' (Recorded 'r')
-- 'r'
-- >>> readOr 'n' NoHistory
-- 'n'
readOr :: a -> HistoryRead a -> a
readOr empty = \case
  Unreadable _ -> empty
  NoHistory -> empty
  Recorded found -> found
