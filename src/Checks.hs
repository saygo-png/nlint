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

type SafeCheck = NExprLoc -> Vector (Maybe Idea)

type ExceptionCheck = NExprLoc -> Either Text (Vector (Maybe Idea))

data AnyCheck = SCheck SafeCheck | ECheck ExceptionCheck

allChecks :: Vector AnyCheck
allChecks =
  SCheck negatedBool
    ¢ SCheck emptyInherit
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

emptyInherit :: SafeCheck
emptyInherit = \case
  wholeExpr@(NLetAnn span b _) ->
    V.singleton
      ( bool
          Nothing
          (hint span wholeExpr)
          . not
          . null
          $ getEmptyInherits b
      )
  wholeExpr@(NSetAnn span _ b) ->
    V.singleton
      ( bool
          Nothing
          (hint span wholeExpr)
          . not
          . null
          $ getEmptyInherits b
      )
  _ -> V.singleton Nothing
  where
    getEmptyInherits = filter (\case (Inherit (Just _) [] _) -> True; _ -> False)
    hint s e =
      Just
        $ mkHint
          "emptyInherit"
          s
          (showExpr $ unFix e)
          (Just "foo")
          "An empty scoped inherit does nothing"

negatedBool :: SafeCheck
negatedBool =
  \case
    wholeExpr@(NUnaryAnn span NNot (NConstantAnn _ (NBool b))) ->
      V.singleton
        . Just
        $ mkHint
          "negatedBool"
          span
          (showExpr $ unFix wholeExpr)
          (Just . toLower . show $ not b)
          ((quote . toLower . show $ not b) <> " is clearer")
    _ -> V.singleton Nothing

globalBuiltins :: SafeCheck
globalBuiltins = \case
  whole@(NSelectAnn span Nothing (NSymAnn _ (VarName outerSet)) (StaticKey (VarName innerAttr) :| [])) ->
    V.singleton
      $ bool
        Nothing
        ( Just
            $ mkHint
              "globalBuiltins"
              span
              (showExpr $ unFix whole)
              (Just innerAttr)
              (unwords [quoteC outerSet, "not needed because", quoteC innerAttr, "is in the global scope"])
        )
        (V.elem innerAttr alwaysInScope && outerSet == "builtins")
  _ -> V.singleton Nothing

emptyLet :: SafeCheck
emptyLet = \case
  wholeExpr@(NLetAnn span [] (Fix innerExpr@(AnnF spanInner _))) ->
    V.singleton
      . Just
      $ mkHint
        "emptyLet"
        (span{getSpanEnd = spanInner.getSpanBegin})
        (unwords . words . showExpr $ unFix wholeExpr)
        (Just (showExpr innerExpr))
        "An empty let in does nothing"
  _ -> V.singleton Nothing
