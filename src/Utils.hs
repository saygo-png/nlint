module Utils (universe, parConcatMapVec, mkHint, mkWarn, showExpr, boundNames) where

import Control.Parallel.Strategies (evalTraversable, rdeepseq, runEval)
import Data.Fix
import Data.MonoTraversable (oconcat)
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix hiding (Warning)
import Relude hiding (span, universe)

universe :: (Foldable f) => Fix f -> Vector (Fix f)
universe x = V.cons x (V.concatMap universe (children x))
  where
    children :: (Foldable f) => Fix f -> Vector (Fix f)
    children = foldr V.cons V.empty . unFix

parConcatMapVec :: (NFData b) => (a -> V.Vector b) -> V.Vector a -> V.Vector b
parConcatMapVec f v = oconcat . runEval . evalTraversable rdeepseq $ V.map f v

mkGeneric :: Severity -> Text -> SrcSpan -> Text -> Maybe Text -> Text -> [Edit] -> Idea
mkGeneric severity hint span from to why edits = Idea{..}

mkWarn, mkHint :: Text -> SrcSpan -> Text -> Maybe Text -> Text -> [Edit] -> Idea
mkWarn = mkGeneric Warning
mkHint = mkGeneric Hint

showExpr :: NExprLoc -> Text
showExpr = show . prettyNix . stripAnnotation

-- | Every name a let, rec set or function argument binds anywhere in the expression.
-- Fixes that would make a name refer to something else check it, as we don't track scopes.
boundNames :: NExprLoc -> Set Text
boundNames = foldMap (here . unFix) . universe
  where
    here :: NExprLocF NExprLoc -> Set Text
    here = \case
      NLetAnnF _ bs _ -> foldMap bindingNames bs
      NSetAnnF _ Recursive bs -> foldMap bindingNames bs
      NAbsAnnF _ params _ -> paramNames params
      _ -> mempty

    bindingNames :: Binding r -> Set Text
    bindingNames = \case
      NamedVar (StaticKey (VarName k) :| _) _ _ -> one k
      NamedVar{} -> mempty
      Inherit _ names _ -> Set.fromList (coerce names)

    paramNames :: Params r -> Set Text
    paramNames = \case
      Param (VarName n) -> one n
      ParamSet name _ ps -> Set.fromList (coerce (maybeToList name <> map fst ps))
