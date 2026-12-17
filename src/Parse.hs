{-# LANGUAGE PatternSynonyms #-}

-- | Parsing Nix with nixon, into the syntax tree of "Syntax".
module Parse (parse) where

import Data.Vector.Unboxed qualified as U
import Nixon (Kind)
import Nixon qualified as N
import Relude
import Source
import Syntax hiding (children)

-- | The expression in the source, or its syntax errors as byte offsets and messages.
parse :: Source -> Either [(Int, Text)] Expr
parse src = do
  t <- N.parse src.text
  case exprs (Doc src t) (N.children t 0) of
    [root] -> Right root
    _ -> Left [(0, "Expected one expression")]

-- | The source with nixon's tree of it.
data Doc = Doc Source N.Tree

kind :: Doc -> Int -> Kind
kind (Doc _ t) i = t.kinds U.! i

children :: Doc -> Int -> [Int]
children (Doc _ t) = N.children t

textOf :: Doc -> Int -> Text
textOf (Doc src t) i = slice src (t.starts U.! i) (t.ends U.! i)

-- | Where the element starts and ends, without the whitespace and comments before it.
-- nixon puts those in the next node, and nothing after the last token but at the end of the file.
tight :: Doc -> Int -> Range
tight (Doc _ t) i = Range (start i) (t.ends U.! i)
  where
    start j
      | t.kinds U.! j < KRoot = t.starts U.! j
      | otherwise = maybe (t.starts U.! j) start (firstSolid (t.firstChild U.! j))
    firstSolid c
      | c < 0 = Nothing
      | N.isTrivia (t.kinds U.! c) = firstSolid (t.nextSibling U.! c)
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
    _ -> mk (NLit [])
  (KPathExpression, _) -> mk (NLit (interpolated d cs))
  (KString, _) -> mk (NStr plain parts)
    where
      parts = interpolated d cs
      plain = if null parts then Just (foldMap (textOf d) (ofKind d KStringFragment cs)) else Nothing
  (KList, items) -> mk (NList items)
  (KAttributeSet, _) -> mk (NSet (not (null (ofKind d KRecKeyword cs))) (bindings d cs))
  (KLegacyLet, _) -> mk (NLegacyLet (bindings d cs))
  (KLetIn, [body]) -> mk (NLet (bindings d cs) body)
  (KIfThenElse, [c, yes, no]) -> mk (NIf c yes no)
  (KAssert, [c, body]) -> mk (NAssert c body)
  (KWith, [scope, body]) -> mk (NWith scope body)
  (KLambda, [body]) | Just ps <- params d cs -> mk (NAbs ps body)
  (KApply, [f, x]) -> mk (NApp f x)
  (KSelect, x : fallback) | [path] <- ofKind d KAttributePath cs -> mk (NSelect x (keys d path) (listToMaybe fallback))
  (KHasAttribute, [x]) | [path] <- ofKind d KAttributePath cs -> mk (NHasAttr x (keys d path))
  (KUnaryOperation, [x]) -> mk (NUnary (operator d cs) x)
  (KBinaryOperation, [a, b]) -> mk (NBinary (operator d cs) a b)
  (_, parts) -> mk (NError parts)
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
          Just (Inherit (listToMaybe (exprs d cs)) (map (textOf d) (ofKind d KIdentifier cs)) (tight d c))
      | otherwise = Nothing
      where
        cs = children d c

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

-- The kinds of nixon.h's NIXON_SYNTAX_ constants that parsing looks at.
pattern KIdentifier, KUri, KOrKeyword, KRecKeyword, KComma, KColon, KEllipsis, KStringFragment :: Kind
pattern KIdentifier = 6
pattern KStringFragment = 9
pattern KUri = 13
pattern KRecKeyword = 21
pattern KOrKeyword = 23
pattern KComma = 33
pattern KColon = 35
pattern KEllipsis = 38

pattern KRoot, KErrorNode, KLiteral, KString, KInterpolation, KPathExpression, KParenthesized, KList, KAttributeSet :: Kind
pattern KRoot = 59
pattern KErrorNode = 60
pattern KLiteral = 61
pattern KString = 62
pattern KInterpolation = 63
pattern KPathExpression = 64
pattern KParenthesized = 65
pattern KList = 66
pattern KAttributeSet = 67

pattern KBinding, KAttributePath, KInherit, KLetIn, KLegacyLet, KIfThenElse, KAssert, KWith, KLambda :: Kind
pattern KBinding = 68
pattern KAttributePath = 69
pattern KInherit = 70
pattern KLetIn = 71
pattern KLegacyLet = 72
pattern KIfThenElse = 73
pattern KAssert = 74
pattern KWith = 75
pattern KLambda = 76

pattern KFormalSet, KFormal, KApply, KSelect, KHasAttribute, KUnaryOperation, KBinaryOperation :: Kind
pattern KFormalSet = 77
pattern KFormal = 78
pattern KApply = 79
pattern KSelect = 80
pattern KHasAttribute = 81
pattern KUnaryOperation = 82
pattern KBinaryOperation = 83
