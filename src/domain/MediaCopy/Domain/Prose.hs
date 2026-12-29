module MediaCopy.Domain.Prose
  ( plural
  ) where

import Data.Text qualified as T

plural :: Text -> Int -> Text
plural noun 1 = "1 " <> noun
plural noun n = T.show n <> " " <> noun <> "s"
