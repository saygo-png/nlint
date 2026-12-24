{-# LANGUAGE PatternSynonyms #-}

-- | Parsing Nix with nixon, into the syntax tree of "Syntax".
module Parse (parse) where

import Nixon (Kind)
import Nixon qualified as N
import Relude
import Source
import Syntax hiding (children)

#include "nixon.h"

-- | The expression in the source, with the problems Nix would reject it for but that don't stop
-- parsing, or its syntax errors as byte offsets and messages.
-- Only calling nixon is IO; turning its tree into an @Expr@ is pure. That's done in full here: it lets go
-- of nixon's tree, and cores that share an @Expr@ would each work out the parts that aren't yet.
parse :: Source -> IO (Either [(Int, Text)] (Expr, [(Range, Text)]))
parse src =
  N.parse src.text >>= \case
    Left errors -> pure (Left errors)
    Right (t, problems) -> evaluateWHNF $ case exprs (Doc src t) (N.firstChildOf t 0) of
      -- All of the expression is worked out with it: what's made here is strict, see 'collect'.
      [root] -> Right (root, [(Range begin end, message) | (begin, end, message) <- problems])
      _ -> Left [(0, "Expected one expression")]

-- | The source with nixon's tree of it.
data Doc = Doc Source N.Tree

-- | An element of the tree. The ones after it in the same node follow from it, so it stands for
-- those too, without a list of them. 'none' comes after the last.
type Element = Int

none :: Element
none = -1

kind :: Doc -> Element -> Kind
kind (Doc _ t) = N.kindOf t

-- | The first element right inside the element.
inside :: Doc -> Element -> Element
inside (Doc _ t) = N.firstChildOf t

after :: Doc -> Element -> Element
after (Doc _ t) = N.nextSiblingOf t

textOf :: Doc -> Element -> Text
textOf (Doc src t) i = sliceToken src (N.startOf t i) (N.endOf t i)

-- | Where the element starts and ends, without the whitespace and comments around it.
rangeOf :: Doc -> Element -> Range
rangeOf (Doc _ t) i = Range (N.startOf t i) (N.endOf t i)

-- | The first element that the condition holds for, from the given one on.
seek :: Doc -> (Kind -> Bool) -> Element -> Element
seek d found = go
  where
    go i
      | i == none || found (kind d i) = i
      | otherwise = go (after d i)
{-# INLINE seek #-}

-- | The first element of the kind, from the given one on.
firstOf :: Doc -> Kind -> Element -> Maybe Element
firstOf d k i = if found == none then Nothing else Just found
  where
    found = seek d (== k) i

has :: Doc -> Kind -> Element -> Bool
has d k = isJust . firstOf d k

-- | What the function makes of the elements from the given one on. The list is worked out in full.
collect :: Doc -> (Element -> Maybe a) -> Element -> [a]
collect d f = go
  where
    go i
      | i == none = []
      | otherwise = case f i of
          Nothing -> go (after d i)
          Just !x -> let !rest = go (after d i) in x : rest
{-# INLINE collect #-}

-- | Every node from 'KErrorNode' on is an expression, but for these.
isExpr :: Kind -> Bool
isExpr k = k >= KErrorNode && k /= KInterpolation && (k < KBinding || k > KInherit) && k /= KFormalSet && k /= KFormal

-- | The expressions among the elements.
exprs :: Doc -> Element -> [Expr]
exprs d = collect d (\i -> if isExpr (kind d i) then Just (expr d i) else Nothing)

-- | The first expression among the elements.
firstExpr :: Doc -> Element -> Maybe Expr
firstExpr d i = if found == none then Nothing else let !e = expr d found in Just e
  where
    found = seek d isExpr i
{-# INLINE firstExpr #-}

-- | The first two expressions among the elements.
firstTwo :: Doc -> Element -> Maybe (Expr, Expr)
firstTwo d i
  | a == none || b == none = Nothing
  | otherwise = Just (expr d a, expr d b)
  where
    a = seek d isExpr i
    b = if a == none then none else seek d isExpr (after d a)
{-# INLINE firstTwo #-}

expr :: Doc -> Element -> Expr
expr d i = case kind d i of
  KParenthesized | Just inner <- firstExpr d start -> inner{extent = r}
  KLiteral | start /= none -> mk $ case kind d start of
    KIdentifier -> NVar (textOf d start)
    KUri -> NUri (textOf d start)
    KSearchPath -> NSearchPath (textOf d start)
    _ -> NLit []
  KPathExpression -> mk (NLit (interpolated d start))
  KString -> mk $ case interpolated d start of
    [] -> NStr (Just (stringText d i)) []
    parts -> NStr Nothing parts
  KList -> mk (NList (exprs d start))
  KAttributeSet -> mk (NSet (has d KRecKeyword start) (bindings d start))
  KLegacyLet -> mk (NLegacyLet (bindings d start))
  KLetIn | Just body <- firstExpr d start -> mk (NLet (bindings d start) body)
  KIfThenElse | [c, yes, no] <- exprs d start -> mk (NIf c yes no)
  KWith | Just (scope, body) <- firstTwo d start -> mk (NWith scope body)
  KLambda | Just body <- firstExpr d start, Just ps <- params d start -> mk (NAbs ps body)
  KApply | Just (f, x) <- firstTwo d start -> mk (NApp f x)
  KSelect | Just x <- firstExpr d start, Just path <- firstOf d KAttributePath start -> mk (NSelect x (pathOf d path) (firstExpr d (after d path)))
  KHasAttribute | Just x <- firstExpr d start, Just path <- firstOf d KAttributePath start -> mk (NHasAttr x (pathOf d path))
  KUnaryOperation | Just x <- firstExpr d start -> mk (NUnary (operator d start) x)
  KBinaryOperation | Just (a, b) <- firstTwo d start -> mk (NBinary (operator d start) a b)
  _ -> mk (NOther (exprs d start))
  where
    start = inside d i
    r = rangeOf d i
    mk node = Expr{range = r, extent = r, node}

-- | The text of the first token, like the @++@ of @a ++ b@.
operator :: Doc -> Element -> Text
operator d i = if token == none then "" else textOf d token
  where
    token = seek d (< KRoot) i

-- | What the @${...}@ of a string or path hold.
interpolated :: Doc -> Element -> [Expr]
interpolated d i
  | found == none = []
  | otherwise = let !rest = interpolated d (after d found) in foldr (\x !others -> x : others) rest (exprs d (inside d found))
  where
    found = seek d (== KInterpolation) i

-- | The text of a string, without what's interpolated.
stringText :: Doc -> Element -> Text
stringText d i = mconcat (collect d (\c -> if kind d c == KStringFragment then Just (textOf d c) else Nothing) (inside d i))

-- | The attribute path of the element.
pathOf :: Doc -> Element -> Path
pathOf d i
  | seek d (\k -> k == KString || k == KInterpolation) start == none = Names (collect d (\c -> if isName c then Just (textOf d c) else Nothing) start)
  | otherwise = Computed (collect d key start)
  where
    start = inside d i
    isName c = kind d c == KIdentifier || kind d c == KOrKeyword
    key c
      | isName c = Just (StaticKey (textOf d c))
      | kind d c == KString = Just (DynamicKey (interpolated d (inside d c)))
      | kind d c == KInterpolation = Just (DynamicKey (exprs d (inside d c)))
      | otherwise = Nothing

bindings :: Doc -> Element -> [Binding]
bindings d = collect d $ \i ->
  let start = inside d i
   in case kind d i of
        KBinding
          | Just path <- firstOf d KAttributePath start
          , Just value <- firstExpr d start ->
              Just (NamedVar (pathOf d path) value (rangeOf d i))
        KInherit ->
          -- Quoted names are expressions too, so the scope is looked for in the parentheses.
          let (scope, names) = case firstOf d KRightParen start of
                Just paren -> (firstExpr d start, after d paren)
                Nothing -> (Nothing, start)
           in Just (Inherit scope (collect d inheritedName names) (rangeOf d i))
        _ -> Nothing
  where
    inheritedName c = case kind d c of
      KIdentifier -> Just (named (textOf d c))
      KOrKeyword -> Just (named (textOf d c))
      KString -> Just (named (stringText d c))
      -- Only a string can be in it.
      KInterpolation -> Just (named (maybe "" (stringText d) (firstOf d KString (inside d c))))
      _ -> Nothing
      where
        named !name = let !r = rangeOf d c in (name, r)

-- | The parameters of a lambda, from its first element, before its @:@.
params :: Doc -> Element -> Maybe Params
params d start
  | kind d start == KIdentifier, colon == after d start = Just (Param (textOf d start))
  | otherwise = do
      set <- firstOf d KFormalSet start
      let r = rangeOf d set
          args = do
            name <- firstOf d KIdentifier start
            let !text = textOf d name
                !place = rangeOf d name
                !removal = if place.begin < r.begin then Range place.begin r.begin else Range r.end place.end
            pure (text, removal)
          lastEnd = foldl' max 0 (collect d (\i -> if i < colon then Just (rangeOf d i).end else Nothing) start)
      Just
        . ParamSet
        $ SetParams
          { formals = formals d (inside d set)
          , variadic = has d KEllipsis (inside d set)
          , args
          , whole = Range (rangeOf d start).begin lastEnd
          }
  where
    colon = seek d (== KColon) start

-- | The formals of @{ a, b ? 1 }@, each removed with the comma after it, or else the one before.
formals :: Doc -> Element -> [Formal]
formals d = go none
  where
    go before i
      | i == none = []
      | kind d i == KFormal = let !f = formal before i (after d i); !rest = go i (after d i) in f : rest
      | otherwise = go i (after d i)
    isComma i = i /= none && kind d i == KComma
    formal before i next =
      Formal
        { name = maybe "" (textOf d) (firstOf d KIdentifier (inside d i))
        , defaultValue = firstExpr d (inside d i)
        , removal =
            if
              | isComma next -> Range (rangeOf d i).begin (rangeOf d next).end
              | isComma before -> Range (rangeOf d before).begin (rangeOf d i).end
              | otherwise -> rangeOf d i
        }

-- The kinds parsing looks at, from nixon.h's NIXON_SYNTAX_ constants.
pattern KIdentifier, KUri, KSearchPath, KOrKeyword, KRecKeyword, KComma, KColon, KEllipsis, KRightParen, KStringFragment :: Kind
pattern KIdentifier = #{const NIXON_SYNTAX_IDENTIFIER}
pattern KStringFragment = #{const NIXON_SYNTAX_STRING_FRAGMENT}
pattern KUri = #{const NIXON_SYNTAX_URI}
pattern KSearchPath = #{const NIXON_SYNTAX_SEARCH_PATH}
pattern KRecKeyword = #{const NIXON_SYNTAX_REC_KEYWORD}
pattern KOrKeyword = #{const NIXON_SYNTAX_OR_KEYWORD}
pattern KComma = #{const NIXON_SYNTAX_COMMA}
pattern KColon = #{const NIXON_SYNTAX_COLON}
pattern KEllipsis = #{const NIXON_SYNTAX_ELLIPSIS}
pattern KRightParen = #{const NIXON_SYNTAX_RIGHT_PAREN}

pattern KRoot, KErrorNode, KLiteral, KString, KInterpolation, KPathExpression, KParenthesized, KList, KAttributeSet :: Kind
pattern KRoot = #{const NIXON_SYNTAX_ROOT}
pattern KErrorNode = #{const NIXON_SYNTAX_ERROR_NODE}
pattern KLiteral = #{const NIXON_SYNTAX_LITERAL}
pattern KString = #{const NIXON_SYNTAX_STRING}
pattern KInterpolation = #{const NIXON_SYNTAX_INTERPOLATION}
pattern KPathExpression = #{const NIXON_SYNTAX_PATH_EXPRESSION}
pattern KParenthesized = #{const NIXON_SYNTAX_PARENTHESIZED}
pattern KList = #{const NIXON_SYNTAX_LIST}
pattern KAttributeSet = #{const NIXON_SYNTAX_ATTRIBUTE_SET}

pattern KBinding, KAttributePath, KInherit, KLetIn, KLegacyLet, KIfThenElse, KWith, KLambda :: Kind
pattern KBinding = #{const NIXON_SYNTAX_BINDING}
pattern KAttributePath = #{const NIXON_SYNTAX_ATTRIBUTE_PATH}
pattern KInherit = #{const NIXON_SYNTAX_INHERIT}
pattern KLetIn = #{const NIXON_SYNTAX_LET_IN}
pattern KLegacyLet = #{const NIXON_SYNTAX_LEGACY_LET}
pattern KIfThenElse = #{const NIXON_SYNTAX_IF_THEN_ELSE}
pattern KWith = #{const NIXON_SYNTAX_WITH}
pattern KLambda = #{const NIXON_SYNTAX_LAMBDA}

pattern KFormalSet, KFormal, KApply, KSelect, KHasAttribute, KUnaryOperation, KBinaryOperation :: Kind
pattern KFormalSet = #{const NIXON_SYNTAX_FORMAL_SET}
pattern KFormal = #{const NIXON_SYNTAX_FORMAL}
pattern KApply = #{const NIXON_SYNTAX_APPLY}
pattern KSelect = #{const NIXON_SYNTAX_SELECT}
pattern KHasAttribute = #{const NIXON_SYNTAX_HAS_ATTRIBUTE}
pattern KUnaryOperation = #{const NIXON_SYNTAX_UNARY_OPERATION}
pattern KBinaryOperation = #{const NIXON_SYNTAX_BINARY_OPERATION}
