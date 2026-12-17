module Checks (allChecks, AnyCheck (..), Ctx (..)) where

import Data.Char (isSpace)
import Data.Fix
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix hiding (Warning)
import Nix.Atoms (NAtom (NBool, NNull))
import Pretty
import Relude hiding (span, universe)
import Source
import Utils

infixr 0 ¢

(¢) :: a -> Vector a -> Vector a
(¢) = V.cons

-- | What checks know besides the node they look at.
data Ctx = Ctx
  { source :: Source
  , bound :: Set Text
  -- ^ 'boundNames' of the whole file.
  }

type SafeCheck = Ctx -> NExprLoc -> Vector Idea

type ExceptionCheck = Ctx -> NExprLoc -> Either Text (Vector Idea)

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

-- | The source text of a node, or its pretty printed form when the span is off.
original :: Ctx -> NExprLoc -> Text
original ctx e@(Fix (AnnF span _)) = fromMaybe (showExpr e) (sliceSpan ctx.source span)

-- | Replace a span, or no edit when the span doesn't fit the source.
replaceSpan :: Ctx -> SrcSpan -> Text -> [Edit]
replaceSpan ctx span new = maybeToList $ do
  begin <- posToOffset ctx.source span.getSpanBegin
  end <- posToOffset ctx.source span.getSpanEnd
  pure Edit{begin, end, replacement = new}

-- | Nixvim drops empty tables and nulls from `settings` when it generates Lua.
useRaw :: SafeCheck
useRaw ctx = \case
  NSetAnn _ _ bs ->
    V.fromList
      . mapMaybe suggest
      $ concatMap nestedBindings [v | NamedVar (StaticKey (VarName "settings") :| []) v _ <- bs]
  _ -> V.empty
  where
    nestedBindings :: NExprLoc -> [Binding NExprLoc]
    nestedBindings v = [b | NSetAnn _ _ bs <- toList (universe v), b <- bs]

    suggest = \case
      NamedVar (StaticKey (VarName k) :| []) val@(Fix (AnnF valSpan _)) begin -> do
        (attr, new) <- case val of
          NListAnn _ [] -> Just ("__empty", "{}")
          NSetAnn _ _ [] -> Just ("__empty", "{}")
          NStrAnn _ (DoubleQuoted [Plain "nil"]) -> Just ("__raw", "\"nil\"")
          NConstantAnn _ NNull -> Just ("__raw", "\"nil\"")
          _ -> Nothing
        let span = SrcSpan begin valSpan.getSpanEnd
            replacement = k <> "." <> attr <> " = " <> new
        pure
          $ mkHint
            "useRaw"
            span
            (fromMaybe (k <> " = " <> original ctx val) (sliceSpan ctx.source span))
            (Just replacement)
            "This gets filtered during Lua generation"
            (replaceSpan ctx span replacement)
      _ -> Nothing

emptyInherit :: SafeCheck
emptyInherit ctx = \case
  NLetAnn _ bs _ -> V.fromList (mapMaybe check bs)
  NSetAnn _ _ bs -> V.fromList (mapMaybe check bs)
  _ -> V.empty
  where
    why :: Text
    why = "An empty inherit does nothing"
    check = \case
      Inherit scope [] keywordEnd -> Just $ case inheritStatement ctx.source scope keywordEnd of
        Just (span, begin, end) ->
          mkHint "emptyInherit" span (slice ctx.source begin end) (Just "") why [Edit{begin, end, replacement = ""}]
        Nothing -> mkHint "emptyInherit" (SrcSpan keywordEnd keywordEnd) "inherit" (Just "") why []
      _ -> Nothing

-- | Where `inherit (scope);` is. hnix only gives the end of the `inherit` keyword
-- and the scope, so the rest is read from the source.
inheritStatement :: Source -> Maybe NExprLoc -> NSourcePos -> Maybe (SrcSpan, Int, Int)
inheritStatement src scope keywordEnd = do
  afterKeyword <- posToOffset src keywordEnd
  let begin = afterKeyword - T.length "inherit"
  guard (begin >= 0 && slice src begin afterKeyword == "inherit")
  afterScope <- maybe (Just afterKeyword) (\(Fix (AnnF s _)) -> posToOffset src s.getSpanEnd) scope
  let semicolon = skipTrivia src afterScope
  guard (slice src semicolon (semicolon + 1) == ";")
  let end = semicolon + 1
  beginPos <- offsetToPos src keywordEnd.getSourceName begin
  endPos <- offsetToPos src keywordEnd.getSourceName end
  pure (SrcSpan beginPos endPos, begin, end)

negatedBool :: SafeCheck
negatedBool ctx = \case
  e@(NUnaryAnn span NNot (NConstantAnn _ (NBool b))) ->
    let new = bool "true" "false" b
     in V.singleton
          $ mkHint
            "negatedBool"
            span
            (original ctx e)
            (Just new)
            (quote new <> " is clearer")
            (replaceSpan ctx span new)
  _ -> V.empty

globalBuiltins :: SafeCheck
globalBuiltins ctx = \case
  e@(NSelectAnn span Nothing (NSymAnn _ (VarName "builtins")) (StaticKey (VarName attr) :| []))
    | V.elem attr alwaysInScope && not ("builtins" `Set.member` ctx.bound) ->
        V.singleton
          $ mkHint
            "globalBuiltins"
            span
            (original ctx e)
            (Just attr)
            (unwords [quoteC "builtins", "not needed because", quoteC attr, "is in the global scope"])
            -- Somewhere a binding could shadow the global one.
            (if attr `Set.member` ctx.bound then [] else replaceSpan ctx span attr)
  _ -> V.empty

emptyLet :: SafeCheck
emptyLet ctx = \case
  e@(NLetAnn span [] body@(Fix (AnnF bodySpan _))) ->
    V.singleton
      $ mkHint
        "emptyLet"
        span
        (original ctx e)
        (Just (original ctx body))
        "An empty let in does nothing"
        (dropLetIn ctx.source span bodySpan)
  _ -> V.empty

-- | Drops `let in`, keeping the body as it's written. Comments between the keywords stay.
dropLetIn :: Source -> SrcSpan -> SrcSpan -> [Edit]
dropLetIn src letSpan bodySpan = fromMaybe [] $ do
  letBegin <- posToOffset src letSpan.getSpanBegin
  bodyBegin <- posToOffset src bodySpan.getSpanBegin
  let afterLet = letBegin + T.length "let"
      inBegin = skipTrivia src afterLet
      afterIn = inBegin + T.length "in"
      delete begin end = Edit{begin, end, replacement = ""}
  guard (slice src letBegin afterLet == "let" && slice src inBegin afterIn == "in")
  pure
    $ if T.all isSpace (slice src afterLet inBegin)
      then [delete letBegin bodyBegin]
      else [delete letBegin afterLet, delete inBegin afterIn]
