module Core.Quote (quote) where

import Data.Char (isControl)
import Data.Text qualified as T
import GHC.Show (showLitChar)

-- | Put the text between double quotes.
quote :: Text -> Text
quote text = "\"" <> T.concatMap escape text <> "\""
  where
    escape = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      c
        | isControl c -> T.pack (showLitChar c "")
        | otherwise -> T.singleton c
