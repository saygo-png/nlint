module Checks (Ctx (..), allChecks, boundNames, universe) where

import Data.Char (isSpace)
import Data.Fix
import Data.Set qualified as Set
import Data.Text qualified as T
import Idea
import Nix hiding (Warning)
import Nix.Atoms (NAtom (NBool, NNull))
import Relude hiding (span, universe)
import Source

-- | What checks know besides the node they look at.
data Ctx = Ctx
  { source :: Source
  , bound :: Set Text
  -- ^ 'boundNames' of the whole file.
  }

-- | Looks at one node. Every check runs on every node of the file.
type Check = Ctx -> NExprLoc -> [Idea]

allChecks :: [Check]
allChecks = [negatedBool, emptyInherit, globalBuiltins, emptyLet, useRaw]

-- Ideas for more checks, from nix-linter:
-- DIYInherit, EtaReduce, FreeLetInFunc, LetInInheritRecset, ListLiteralConcat,
-- SequentialLet, SetLiteralUpdate, UnfortunateArgName, UnneededRec, UnusedArg,
-- UnusedLetBind, UpdateEmptySet, AlphabeticalArgs, AlphabeticalBindings,
-- BetaReduction, EmptyVariadicParamSet, UnneededAntiquote.

negatedBool :: Check
negatedBool ctx = \case
  e@(NUnaryAnn span NNot (NConstantAnn _ (NBool b))) ->
    let new = bool "true" "false" b
     in [mkHint "negatedBool" span (original ctx e) new ("`" <> new <> "` is clearer") (replaceSpan ctx span new)]
  _ -> []

-- https://github.com/NixOS/nix/blob/eea6d75783e10e6057a097af29741c9a47cbb7e0/doc/manual/source/language/builtins-prefix.md
alwaysInScope :: Set Text
alwaysInScope =
  Set.fromList
    . words
    $ "derivation derivationStrict abort baseNameOf break dirOf false fetchGit fetchMercurial fetchTarball \
      \fetchTree fromTOML import isNull map null placeholder removeAttrs scopedImport throw toString true"

globalBuiltins :: Check
globalBuiltins ctx = \case
  e@(NSelectAnn span Nothing (NSymAnn _ "builtins") (StaticKey (VarName attr) :| []))
    | attr `Set.member` alwaysInScope && not ("builtins" `Set.member` ctx.bound) ->
        [ mkHint
            "globalBuiltins"
            span
            (original ctx e)
            attr
            ("`builtins` not needed because `" <> attr <> "` is in the global scope")
            -- A binding somewhere could shadow the global one.
            (if attr `Set.member` ctx.bound then [] else replaceSpan ctx span attr)
        ]
  _ -> []

emptyLet :: Check
emptyLet ctx = \case
  e@(NLetAnn span [] body@(Fix (AnnF bodySpan _))) ->
    [mkHint "emptyLet" span (original ctx e) (original ctx body) "An empty let in does nothing" (dropLetIn ctx.source span bodySpan)]
  _ -> []

-- | Drops `let in`, keeping the body as it's written. Comments between the keywords stay.
dropLetIn :: Source -> SrcSpan -> SrcSpan -> [Edit]
dropLetIn src letSpan bodySpan = fromMaybe [] $ do
  letBegin <- posToOffset src letSpan.getSpanBegin
  bodyBegin <- posToOffset src bodySpan.getSpanBegin
  let afterLet = letBegin + T.length "let"
      inBegin = skipTrivia src afterLet
      afterIn = inBegin + T.length "in"
  guard (slice src letBegin afterLet == "let" && slice src inBegin afterIn == "in")
  pure
    $ if T.all isSpace (slice src afterLet inBegin)
      then [Edit letBegin bodyBegin ""]
      else [Edit letBegin afterLet "", Edit inBegin afterIn ""]

emptyInherit :: Check
emptyInherit ctx = \case
  NLetAnn _ bs _ -> mapMaybe check bs
  NSetAnn _ _ bs -> mapMaybe check bs
  _ -> []
  where
    check = \case
      Inherit scope [] keywordEnd -> Just $ case inheritStatement ctx.source scope keywordEnd of
        Just (span, edit) -> idea span (slice ctx.source edit.begin edit.end) [edit]
        Nothing -> idea (SrcSpan keywordEnd keywordEnd) "inherit" []
      _ -> Nothing
    idea span from = mkHint "emptyInherit" span from "" "An empty inherit does nothing"

-- | Deletes `inherit (scope);`. hnix only gives the end of the `inherit` keyword
-- and the scope, so the rest is read from the source.
inheritStatement :: Source -> Maybe NExprLoc -> NSourcePos -> Maybe (SrcSpan, Edit)
inheritStatement src scope keywordEnd = do
  afterKeyword <- posToOffset src keywordEnd
  let begin = afterKeyword - T.length "inherit"
  guard (begin >= 0 && slice src begin afterKeyword == "inherit")
  afterScope <- maybe (Just afterKeyword) (\(Fix (AnnF s _)) -> posToOffset src s.getSpanEnd) scope
  let semicolon = skipTrivia src afterScope
  guard (slice src semicolon (semicolon + 1) == ";")
  span <- SrcSpan <$> offsetToPos src keywordEnd.getSourceName begin <*> offsetToPos src keywordEnd.getSourceName (semicolon + 1)
  pure (span, Edit begin (semicolon + 1) "")

-- | Nixvim drops empty tables and nulls from `settings` when it generates Lua.
useRaw :: Check
useRaw ctx = \case
  NSetAnn _ _ bs -> mapMaybe suggest [b | NamedVar ("settings" :| []) v _ <- bs, NSetAnn _ _ nested <- universe v, b <- nested]
  _ -> []
  where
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
            from = fromMaybe (k <> " = " <> original ctx val) (sliceSpan ctx.source span)
        pure $ mkHint "useRaw" span from replacement "This gets filtered during Lua generation" (replaceSpan ctx span replacement)
      _ -> Nothing

mkHint :: Text -> SrcSpan -> Text -> Text -> Text -> [Edit] -> Idea
mkHint hint span from to why edits = Idea{severity = Hint, ..}

-- | The source text of a node, or its pretty printed form when the span is off.
original :: Ctx -> NExprLoc -> Text
original ctx e@(Fix (AnnF span _)) = fromMaybe (show . prettyNix $ stripAnnotation e) (sliceSpan ctx.source span)

-- | Replaces a span, or no edit when the span doesn't fit the source.
replaceSpan :: Ctx -> SrcSpan -> Text -> [Edit]
replaceSpan ctx span new = maybeToList $ Edit <$> posToOffset ctx.source span.getSpanBegin <*> posToOffset ctx.source span.getSpanEnd <*> pure new

universe :: (Foldable f) => Fix f -> [Fix f]
universe x = x : foldMap universe (unFix x)

-- | Every name a let, rec set or function argument binds anywhere in the expression.
-- Fixes that would make a name refer to something else check it, as we don't track scopes.
boundNames :: NExprLoc -> Set Text
boundNames = foldMap (here . unFix) . universe
  where
    here :: NExprLocF NExprLoc -> Set Text
    here = \case
      NLetAnnF _ bs _ -> foldMap bindingNames bs
      NSetAnnF _ Recursive bs -> foldMap bindingNames bs
      NAbsAnnF _ (Param (VarName n)) _ -> one n
      NAbsAnnF _ (ParamSet name _ ps) _ -> Set.fromList (coerce (maybeToList name <> map fst ps))
      _ -> mempty
    bindingNames = \case
      NamedVar (StaticKey (VarName k) :| _) _ _ -> one k
      NamedVar{} -> mempty
      Inherit _ names _ -> Set.fromList (coerce names)
