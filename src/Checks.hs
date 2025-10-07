module Checks (allChecks) where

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

allChecks :: Vector (NExprLoc -> Vector Idea)
allChecks = globalBuiltins ¢ V.singleton emptyLet

-- https://github.com/NixOS/nix/blob/eea6d75783e10e6057a097af29741c9a47cbb7e0/doc/manual/source/language/builtins-prefix.md
alwaysInScope :: Vector Text
alwaysInScope =
  "derivation"
    ¢ "derivationStrict"
    ¢ "abort"
    ¢ "baseNameOf"
    ¢ "break"
    ¢ "dirOf"
    ¢ "false"
    ¢ "fetchGit"
    ¢ "fetchMercurial"
    ¢ "fetchTarball"
    ¢ "fetchTree"
    ¢ "fromTOML"
    ¢ "import"
    ¢ "isNull"
    ¢ "map"
    ¢ "null"
    ¢ "placeholder"
    ¢ "removeAttrs"
    ¢ "scopedImport"
    ¢ "throw"
    ¢ "toString"
    ¢ V.singleton "true"

globalBuiltins :: NExprLoc -> Vector Idea
globalBuiltins = \case
  whole@(NSelectAnn span Nothing _ (StaticKey (VarName innerAttr) :| [])) ->
    bool
      V.empty
      ( V.singleton
          $ mkHint
            "globalBuiltins"
            span
            (showExpr $ unFix whole)
            (Just innerAttr)
            ("`builtins` not needed because `" <> innerAttr <> "` is in the global scope")
      )
      $ V.elem innerAttr alwaysInScope
  _ -> V.empty

emptyLet :: NExprLoc -> Vector Idea
emptyLet e =
  case unFix e of
    wholeExpr@(NLetAnnF span [] (Fix innerExpr)) ->
      V.singleton
        $ mkHint "emptyLet" span (showExpr wholeExpr) (Just (showExpr innerExpr)) "An empty let in does nothing"
    _ -> V.empty
