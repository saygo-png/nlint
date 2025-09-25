module Utils (toFile) where

import Nix
import Nix.Utils qualified
import Path
import Relude hiding (span)

toFile :: SrcSpan -> Either Text (SomeBase File)
toFile span =
  coerce @Nix.Utils.Path @FilePath span.getSpanBegin.getSourceName
    & parseSomeFile
    & \case
      Nothing -> Left "Failed to get file from srcspan"
      (Just x) -> Right x
