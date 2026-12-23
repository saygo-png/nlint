{-# LANGUAGE PatternSynonyms #-}

-- | Parsing Nix with nixon, into the syntax tree of "Syntax".
module Parse (parse) where

import Data.Array.Unboxed ((!))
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
parse src = evaluateNF . (>>= fromTree) =<< N.parse src.text
  where
    fromTree (t, problems) = case exprs (Doc src t) (N.children t 0) of
      [root] -> Right (root, [(Range begin end, message) | (begin, end, message) <- problems])
      _ -> Left [(0, "Expected one expression")]

-- | The source with nixon's tree of it.
data Doc = Doc Source N.Tree

kind :: Doc -> Int -> Kind
kind (Doc _ t) i = t.kinds ! i

children :: Doc -> Int -> [Int]
children (Doc _ t) = N.children t

textOf :: Doc -> Int -> Text
textOf (Doc src t) i = slice src (N.startOf t i) (N.endOf t i)

-- | Where the element starts and ends, without the whitespace and comments before it.
-- nixon puts those in the next node, and nothing after the last token but at the end of the file.
tight :: Doc -> Int -> Range
tight (Doc _ t) i = Range (start i) (N.endOf t i)
  where
    start j
      | t.kinds ! j < KRoot = N.startOf t j
      | otherwise = maybe (N.startOf t j) start (firstSolid (N.firstChildOf t j))
    firstSolid c
      | c < 0 = Nothing
      | N.isTrivia (t.kinds ! c) = firstSolid (N.nextSiblingOf t c)
      | otherwise = Just c

-- | The elements, without whitespace and comments.
solid :: Doc -> [Int] -> [Int]
solid d = filter (not . N.isTrivia . kind d)

ofKind :: Doc -> Kind -> [Int] -> [Int]
ofKind d k = filter ((== k) . kind d)

-- | Every node from 'KErrorNode' on is an expression, but for these.
isExpr :: Kind -> Bool
isExpr k = k >= KErrorNode && k /= KInterpolation && (k < KBinding || k > KInherit) && k /= KFormalSet && k /= KFormal

-- | The expressions among the elements.
exprs :: Doc -> [Int] -> [Expr]
exprs d cs = [expr d c | c <- cs, isExpr (kind d c)]

expr :: Doc -> Int -> Expr
expr d i = case (kind d i, exprs d cs) of
  (KParenthesized, [inner]) -> inner{extent = r}
  (KLiteral, _) -> case solid d cs of
    [token] | kind d token == KIdentifier -> mk (NVar (textOf d token))
    [token] | kind d token == KUri -> mk (NUri (textOf d token))
    [token] | kind d token == KSearchPath -> mk (NSearchPath (textOf d token))
    _ -> mk (NLit [])
  (KPathExpression, _) -> mk (NLit (interpolated d cs))
  (KString, _) -> mk (NStr plain parts)
    where
      parts = interpolated d cs
      plain = if null parts then Just (stringText d i) else Nothing
  (KList, items) -> mk (NList items)
  (KAttributeSet, _) -> mk (NSet (not (null (ofKind d KRecKeyword cs))) (bindings d cs))
  (KLegacyLet, _) -> mk (NLegacyLet (bindings d cs))
  (KLetIn, [body]) -> mk (NLet (bindings d cs) body)
  (KIfThenElse, [c, yes, no]) -> mk (NIf c yes no)
  (KWith, [scope, body]) -> mk (NWith scope body)
  (KLambda, [body]) | Just ps <- params d cs -> mk (NAbs ps body)
  (KApply, [f, x]) -> mk (NApp f x)
  (KSelect, x : fallback) | [path] <- ofKind d KAttributePath cs -> mk (NSelect x (keys d path) (listToMaybe fallback))
  (KHasAttribute, [x]) | [path] <- ofKind d KAttributePath cs -> mk (NHasAttr x (keys d path))
  (KUnaryOperation, [x]) -> mk (NUnary (operator d cs) x)
  (KBinaryOperation, [a, b]) -> mk (NBinary (operator d cs) a b)
  (_, parts) -> mk (NOther parts)
  where
    cs = children d i
    r = tight d i
    mk = Expr r r

-- | The text of the first token, like the @++@ of @a ++ b@.
operator :: Doc -> [Int] -> Text
operator d cs = maybe "" (textOf d) (find ((< KRoot) . kind d) (solid d cs))

-- | What the @${...}@ of a string or path hold.
interpolated :: Doc -> [Int] -> [Expr]
interpolated d cs = foldMap (exprs d . children d) (ofKind d KInterpolation cs)

-- | The text of a string, without what's interpolated.
stringText :: Doc -> Int -> Text
stringText d = foldMap (textOf d) . ofKind d KStringFragment . children d

keys :: Doc -> Int -> [Key]
keys d path = mapMaybe key (solid d (children d path))
  where
    key c
      | kind d c == KIdentifier || kind d c == KOrKeyword = Just (StaticKey (textOf d c))
      | kind d c == KString = Just (DynamicKey (interpolated d (children d c)))
      | kind d c == KInterpolation = Just (DynamicKey (exprs d (children d c)))
      | otherwise = Nothing

bindings :: Doc -> [Int] -> [Binding]
bindings d = mapMaybe binding
  where
    binding c
      | kind d c == KBinding
      , [path] <- ofKind d KAttributePath cs
      , [value] <- exprs d cs =
          Just (NamedVar (keys d path) value (tight d c))
      | kind d c == KInherit =
          -- Quoted names are expressions too, so the scope is looked for in the parentheses.
          let (scope, names) = case break ((== KRightParen) . kind d) cs of
                (inParens, _ : afterParens) -> (listToMaybe (exprs d inParens), afterParens)
                (_, []) -> (Nothing, cs)
           in Just (Inherit scope (mapMaybe inheritedName names) (tight d c))
      | otherwise = Nothing
      where
        cs = children d c
    inheritedName c
      | kind d c == KIdentifier || kind d c == KOrKeyword = Just (textOf d c, tight d c)
      | kind d c == KString = Just (stringText d c, tight d c)
      -- Only a string can be in it.
      | kind d c == KInterpolation = Just (foldMap (stringText d) (ofKind d KString (children d c)), tight d c)
      | otherwise = Nothing

-- | The parameters of a lambda, before its @:@.
params :: Doc -> [Int] -> Maybe Params
params d cs = case before of
  [arg] | kind d arg == KIdentifier -> Just (Param (textOf d arg))
  _ -> do
    set <- find ((== KFormalSet) . kind d) before
    firstParam <- viaNonEmpty head before
    lastParam <- viaNonEmpty last before
    let setChildren = children d set
        name = find ((== KIdentifier) . kind d) before
        args = name <&> \n -> (textOf d n, if (tight d n).begin < (tight d set).begin then Range (tight d n).begin (tight d set).begin else Range (tight d set).end (tight d n).end)
    pure
      . ParamSet
      $ SetParams
        { formals = formals d (solid d setChildren)
        , variadic = not (null (ofKind d KEllipsis setChildren))
        , args
        , whole = Range (tight d firstParam).begin (tight d lastParam).end
        }
  where
    before = takeWhile ((/= KColon) . kind d) (solid d cs)

-- | The formals of @{ a, b ? 1 }@, each removed with the comma after it, or else the one before.
formals :: Doc -> [Int] -> [Formal]
formals d items = [formal f prev next | (prev, f, next) <- zip3 (Nothing : map Just items) items (map Just (drop 1 items) <> [Nothing]), kind d f == KFormal]
  where
    comma = mfilter ((== KComma) . kind d)
    formal f prev next =
      Formal
        { name = maybe "" (textOf d) (viaNonEmpty head (ofKind d KIdentifier cs))
        , defaultValue = listToMaybe (exprs d cs)
        , removal = case (comma next, comma prev) of
            (Just c, _) -> Range (tight d f).begin (tight d c).end
            (Nothing, Just c) -> Range (tight d c).begin (tight d f).end
            (Nothing, Nothing) -> tight d f
        }
      where
        cs = children d f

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
