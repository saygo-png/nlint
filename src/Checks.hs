module Checks (emptyLet, removeBuiltins) where

import Data.Fix
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix
import Relude hiding (span)
import Utils

infixr 1 ¢

(¢) :: a -> Vector a -> Vector a
(¢) = V.cons

removeBuiltins :: NExprLoc -> Vector Idea
removeBuiltins = \case
  whole@(NSelectAnn span Nothing _ (StaticKey (VarName innerAttr) :| [])) ->
    bool
      V.empty
      ( V.singleton
          $ mkHint
            "removeBuiltins"
            span
            (showExpr $ unFix whole)
            (Just innerAttr)
            "`builtins` is not needed because these are always in scope"
      )
      $ V.elem innerAttr alwaysInScope
  _ -> V.empty
  where
    alwaysInScope :: Vector Text
    alwaysInScope = "baseNameOf" ¢ "break" ¢ "abort" ¢ "map" ¢ V.empty

emptyLet :: NExprLoc -> Vector Idea
emptyLet e =
  case unFix e of
    wholeExpr@(NLetAnnF span [] (Fix innerExpr)) ->
      V.singleton
        $ mkHint "emptyLet" span (showExpr wholeExpr) (Just (showExpr innerExpr)) "An empty let in does nothing"
    _ -> V.empty
