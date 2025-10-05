module Checks (checkEmptyLet) where

import Data.Fix
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix
import Relude
import Utils

checkEmptyLet :: NExprLoc -> Vector Idea
checkEmptyLet e =
  case unFix e of
    wholeExpr@(NLetAnnF _ [] (Fix innerExpr)) ->
      V.singleton
        $ mkHint wholeExpr "emptyLet" (Just innerExpr) "An empty let in does nothing"
    _ -> V.empty
