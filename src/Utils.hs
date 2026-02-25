module Utils (toFile, universe, parConcatMapVec, mkHint, mkWarn, showExpr) where

import Control.Parallel.Strategies (evalTraversable, rdeepseq, runEval)
import Data.Fix
import Data.MonoTraversable (oconcat)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix hiding (Warning, unPos)
import Nix.Utils qualified
import Path
import Relude hiding (span, universe)

universe :: (Foldable f) => Fix f -> Vector (Fix f)
universe x = V.cons x (V.concatMap universe (children x))
  where
    children :: (Foldable f) => Fix f -> Vector (Fix f)
    children = foldr V.cons V.empty . unFix

parConcatMapVec :: (NFData b) => (a -> V.Vector b) -> V.Vector a -> V.Vector b
parConcatMapVec f v = oconcat . runEval . evalTraversable rdeepseq $ V.map f v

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
