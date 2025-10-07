module Utils (toFile, mkHint, mkWarn, showExpr) where

import Data.Fix
import Data.Vector qualified as V
import Idea
import Nix hiding (Warning)
import Nix.Utils qualified
import Path
import Relude hiding (span)

mkHint :: Text -> SrcSpan -> Text -> Maybe Text -> Text -> Idea
mkHint hint span from to why =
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

mkWarn :: Text -> SrcSpan -> Text -> Maybe Text -> Text -> Idea
mkWarn hint span from to why =
  Idea
    { files = V.singleton $ toFile span
    , -- \^ The modules the idea is for, usually a singleton.
      severity = Warning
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

showExpr :: NExprLocF (Fix NExprLocF) -> Text
showExpr = show . prettyNix . stripAnnotation . Fix
