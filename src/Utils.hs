module Utils (toFile, mkHint) where

import Data.Fix
import Data.Vector qualified as V
import Idea
import Nix
import Nix.Utils qualified
import Path
import Relude hiding (span)

mkHint :: NExprLocF (Fix NExprLocF) -> Text -> Maybe (NExprLocF (Fix NExprLocF)) -> Text -> Idea
mkHint from@(AnnF span _) hint to why =
  Idea
    { files = V.singleton $ toFile span
    , -- \^ The modules the idea is for, usually a singleton.
      severity = Hint
    , -- \^ The severity of the idea, e.g. 'Warning'.
      hint = hint
    , -- \^ The name of the hint that generated the idea, e.g. @\"Use reverse\"@.
      span = span
    , -- \^ The source code the idea relates to.
      from = from
    , -- \^ The contents of the source code the idea relates to.
      to = to
    , -- \^ The suggested replacement
      why = why
    }

toFile :: SrcSpan -> Either Text (SomeBase File)
toFile span =
  coerce @Nix.Utils.Path @FilePath span.getSpanBegin.getSourceName
    & parseSomeFile
    & \case
      Nothing -> Left "Failed to get file from srcspan"
      (Just x) -> Right x
