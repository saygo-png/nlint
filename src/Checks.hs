module Checks (allChecks, AnyCheck (..)) where

import Data.Fix
import Data.Text (toLower)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix
import Nix.Atoms (NAtom (NBool))
import Pretty
import Relude hiding (span)
import Utils

infixr 0 ¢

(¢) :: a -> Vector a -> Vector a
(¢) = V.cons

type SafeCheck = NExprLoc -> Maybe Idea

type ExceptionCheck = NExprLoc -> Either Text (Maybe Idea)

data AnyCheck = SCheck SafeCheck | ECheck ExceptionCheck

allChecks :: Vector AnyCheck
allChecks =
  SCheck negatedBool
    ¢ SCheck globalBuiltins
    ¢ SCheck emptyLet
    ¢ V.empty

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
    ¢ "true"
    ¢ V.empty

-- DIYInherit
-- EmptyInherit
-- EtaReduce
-- FreeLetInFunc
-- LetInInheritRecset
-- ListLiteralConcat
-- SequentialLet
-- SetLiteralUpdate
-- UnfortunateArgName
-- UnneededRec
-- UnusedArg
-- UnusedLetBind
-- UpdateEmptySet
-- AlphabeticalArgs (disabled by default)
-- AlphabeticalBindings (disabled by default)
-- BetaReduction (disabled by default)
-- EmptyVariadicParamSet (disabled by default)
-- UnneededAntiquote (disabled by default)

-- EmptyLet
-- NegateAtom

-- etaReduce :: SafeCheck
-- etaReduce expr =
--   unFix expr & \case
--     NAbsAnnF span args (Fix (NBinaryAnnF _ _ (Fix (NAppAnnF _ xs (Fix (NSymAnnF _ x)))) _)) -> Nothing
--     _ -> Nothing
--   where
--     mkIdea s e = mkHint "etaReduce" s "from" (Just "to") "Eta reduction brings clarity and elegance"

-- negatedBool :: SafeCheck
-- negatedBool expr =
--   unFix expr & \case
--     (NUnaryAnn b e s) -> Just e
--      _ -> Nothing

negatedBool :: SafeCheck
negatedBool node =
  unFix node & \case
    wholeExpr@(NUnaryAnnF span NNot (NConstantAnn _ (NBool b))) ->
      Just
        $ mkHint
          "negatedBool"
          span
          (showExpr wholeExpr)
          (Just . toLower . show $ not b)
          ((quote . toLower . show $ not b) <> " is clearer")
    _ -> Nothing

globalBuiltins :: SafeCheck
globalBuiltins = \case
  whole@(NSelectAnn span Nothing _ (StaticKey (VarName innerAttr) :| [])) ->
    bool
      Nothing
      ( Just
          $ mkHint
            "globalBuiltins"
            span
            (showExpr $ unFix whole)
            (Just innerAttr)
            ("`builtins` not needed because `" <> innerAttr <> "` is in the global scope")
      )
      $ V.elem innerAttr alwaysInScope
  _ -> Nothing

emptyLet :: SafeCheck
emptyLet node =
  unFix node & \case
    wholeExpr@(NLetAnnF span [] (Fix innerExpr@(AnnF spanInner _))) ->
      Just
        $ mkHint
          "emptyLet"
          (span{getSpanEnd = spanInner.getSpanBegin})
          (unwords . words $ showExpr wholeExpr)
          (Just (showExpr innerExpr))
          "An empty let in does nothing"
    _ -> Nothing
