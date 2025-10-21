module Checks (allChecks, AnyCheck (..)) where

import Data.Fix
import Data.Text (replace, toLower)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix
import Nix.Atoms (NAtom (NBool, NNull))
import Pretty
import Relude hiding (span, universe)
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
    ¢ SCheck useRaw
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

useRaw :: SafeCheck
useRaw = \case
  (NSetAnn _ _ b) ->
    let
      isSettingsSet :: Binding NExprLoc -> Bool
      isSettingsSet (NamedVar (StaticKey (VarName "settings") :| []) _ _) = True
      isSettingsSet _ = False

      extractBindings :: NExprLoc -> Vector (Binding NExprLoc)
      extractBindings (NSetAnn _ _ bindings) = V.fromList bindings
      extractBindings _ = V.empty

      settingsBinds :: Vector (Binding NExprLoc)
      settingsBinds =
        V.concatMap extractBindings
          . V.concat
          $ foldMap universe
          <$> filter isSettingsSet b

      suggest startPos span from attrKey attr value =
        Just
          $ mkHint
            "useRaw"
            span{getSpanBegin = startPos}
            (showBinding from stripAnnotation)
            (Just . replace ";" "" $ showBinding (NamedVar path value nullPos) id)
            "This gets filtered during Lua generation"
        where
          showBinding bi f = show . prettyBind $ fmap (leastPrecedence . prettyNix . f) bi
          path = StaticKey (VarName attrKey) :| [StaticKey (VarName attr)]

      makeHint = \case
        w@(NamedVar (StaticKey (VarName k) :| []) val startPos) -> case val of
          (NListAnn s []) -> suggest' s w k "__empty" . Fix $ NSet NonRecursive []
          v@(NSetAnn s _ []) -> suggest' s w k "__empty" $ stripAnnotation v
          v@(NStrAnn s (DoubleQuoted [Plain "nil"])) -> suggest' s w k "__raw" $ stripAnnotation v
          (NConstantAnn s NNull) -> suggest' s w k "__raw" (Fix (NStr (DoubleQuoted [Plain "nil"])))
          _ -> Nothing
          where
            suggest' = suggest startPos
        _ -> Nothing
     in
      V.map makeHint settingsBinds
  _ -> V.singleton Nothing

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
