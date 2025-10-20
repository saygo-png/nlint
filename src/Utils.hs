module Utils (toFile, mkHint, mkWarn, showExpr) where

import Data.Fix
import Idea
import Nix hiding (Warning, unPos)
import Nix.Utils qualified
import Path
import Relude hiding (span)

mkGeneric :: Severity -> Text -> SrcSpan -> Text -> Maybe Text -> Text -> Idea
mkGeneric severity hint span from to why = Idea{file = toFile span, ..}

mkWarn, mkHint :: Text -> SrcSpan -> Text -> Maybe Text -> Text -> Idea
mkWarn = mkGeneric Warning
mkHint = mkGeneric Hint

toFile :: SrcSpan -> Either Text (SomeBase File)
toFile span =
  coerce @Nix.Utils.Path @FilePath span.getSpanBegin.getSourceName
    & parseSomeFile
    & \case
      Nothing -> Left "Failed to get file from srcspan"
      (Just x) -> Right x

showExpr :: NExprLocF (Fix NExprLocF) -> Text
showExpr = show . prettyNix . stripAnnotation . Fix
