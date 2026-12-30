module Ascmhl.Algo
  ( Algo (..)
  , preferred
  , fromMhlElement
  , renderSet
  ) where

import Data.Foldable (find)
import Data.Function ((&))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Display (Display (..), display)

-- $setup
-- >>> import Data.Set qualified as Set

data Algo = XXH64 | MD5 | SHA1 | C4
  deriving stock (Eq, Ord, Show, Bounded, Enum)

-- |
-- >>> preferred
-- XXH64
preferred :: Algo
preferred = XXH64

-- |
-- >>> map display [minBound .. maxBound :: Algo]
-- ["xxh64","md5","sha1","c4"]
instance Display Algo where
  displayBuilder = \case
    XXH64 -> "xxh64"
    MD5 -> "md5"
    SHA1 -> "sha1"
    C4 -> "c4"

fromMhlElement :: Text -> Maybe Algo
fromMhlElement (T.toLower -> t) = find (\which -> display which == t) [minBound .. maxBound]

-- |
-- >>> renderSet (Set.fromList [SHA1, XXH64])
-- "xxh64/sha1"
renderSet :: Set Algo -> Text
renderSet algos = algos & Set.toList & map display & T.intercalate "/"
