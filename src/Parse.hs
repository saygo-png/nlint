{-# LANGUAGE PatternSynonyms #-}

-- | Parsing Nix with nixon, into the syntax tree of "Syntax".
module Parse (parse) where

import Data.Vector.Unboxed qualified as U
import Nixon (Kind)
import Nixon qualified as N
import Relude
import Source
import Syntax

-- | The expression in the source, or its syntax errors as byte offsets and messages.
parse :: Source -> Either [(Int, Text)] Expr
parse src = do
  t <- N.parse src.text
  case exprsIn (Doc src t) 0 of
    [root] -> Right root
    _ -> Left [(0, "Expected one expression")]

data Doc = Doc Source N.Tree

kind :: Doc -> Int -> Kind
kind (Doc _ t) i = t.kinds U.! i

isToken :: Doc -> Int -> Bool
isToken d i = kind d i < KRoot

textOf :: Doc -> Int -> Text
textOf (Doc src t) i = slice src (t.starts U.! i) (t.ends U.! i)

-- | The elements inside, without whitespace and comments.
solid :: Doc -> Int -> [Int]
solid d@(Doc _ t) i = filter (not . N.isTrivia . kind d) (N.children t i)

ofKind :: Doc -> Kind -> Int -> [Int]
ofKind d k i = filter ((== k) . kind d) (N.children (tree d) i)

tree :: Doc -> N.Tree
tree (Doc _ t) = t

-- | Where the element starts and ends, without the whitespace and comments before it.
tight :: Doc -> Int -> Range
tight d@(Doc _ t) i = Range (start i) (lastEnd d i)
  where
    start j = if isToken d j then t.starts U.! j else maybe (t.starts U.! j) start (viaNonEmpty head (solid d j))

lastEnd :: Doc -> Int -> Int
lastEnd d@(Doc _ t) j = if isToken d j then t.ends U.! j else maybe (t.ends U.! j) (lastEnd d) (viaNonEmpty last (solid d j))

isExpr :: Kind -> Bool
isExpr k = k `elem` [KLiteral, KString, KPathExpression, KParenthesized, KList, KAttributeSet, KLetIn, KLegacyLet, KIfThenElse, KAssert, KWith, KLambda, KApply, KSelect, KHasAttribute, KUnaryOperation, KBinaryOperation, KErrorNode]

-- | The expressions right inside the element.
exprsIn :: Doc -> Int -> [Expr]
exprsIn d i = [expr d c | c <- N.children (tree d) i, isExpr (kind d c)]

expr :: Doc -> Int -> Expr
expr d i = case (kind d i, exprsIn d i) of
  (KParenthesized, [inner]) -> inner{extent = r}
  (KLiteral, _) -> case solid d i of
    [token] | kind d token == KIdentifier -> mk (NVar (textOf d token))
    [token] | kind d token == KUri -> mk (NUri (textOf d token))
    _ -> mk (NLit [])
  (KPathExpression, _) -> mk (NLit (interpolated d i))
  (KString, _) -> mk (NStr plain parts)
    where
      parts = interpolated d i
      plain = if null parts then Just (foldMap (textOf d) (ofKind d KStringFragment i)) else Nothing
  (KList, items) -> mk (NList items)
  (KAttributeSet, _) -> mk (NSet (not (null (ofKind d KRecKeyword i))) (bindings d i))
  (KLegacyLet, _) -> mk (NLegacyLet (bindings d i))
  (KLetIn, [body]) -> mk (NLet (bindings d i) body)
  (KIfThenElse, [c, yes, no]) -> mk (NIf c yes no)
  (KAssert, [c, body]) -> mk (NAssert c body)
  (KWith, [scope, body]) -> mk (NWith scope body)
  (KLambda, [body]) | Just ps <- params d i -> mk (NAbs ps body)
  (KApply, [f, x]) -> mk (NApp f x)
  (KSelect, x : fallback) | [path] <- ofKind d KAttributePath i -> mk (NSelect x (keys d path) (listToMaybe fallback))
  (KHasAttribute, [x]) | [path] <- ofKind d KAttributePath i -> mk (NHasAttr x (keys d path))
  (KUnaryOperation, [x]) -> mk (NUnary (operator d i) x)
  (KBinaryOperation, [a, b]) -> mk (NBinary (operator d i) a b)
  (_, parts) -> mk (NError parts)
  where
    r = tight d i
    mk = Expr r r

-- | The text of the element's first token, like the @++@ of @a ++ b@.
operator :: Doc -> Int -> Text
operator d i = maybe "" (textOf d) (find (isToken d) (solid d i))

-- | What the @${...}@ of a string or path hold.
interpolated :: Doc -> Int -> [Expr]
interpolated d i = foldMap (exprsIn d) (ofKind d KInterpolation i)

keys :: Doc -> Int -> [Key]
keys d path = mapMaybe key (solid d path)
  where
    key c
      | kind d c `elem` [KIdentifier, KOrKeyword] = Just (StaticKey (textOf d c))
      | kind d c == KString = Just (DynamicKey (interpolated d c))
      | kind d c == KInterpolation = Just (DynamicKey (exprsIn d c))
      | otherwise = Nothing

bindings :: Doc -> Int -> [Binding]
bindings d i = mapMaybe binding (N.children (tree d) i)
  where
    binding c
      | kind d c == KBinding
      , [path] <- ofKind d KAttributePath c
      , [value] <- exprsIn d c =
          Just (NamedVar (keys d path) value (tight d c))
      | kind d c == KInherit =
          Just (Inherit (listToMaybe (exprsIn d c)) (map (textOf d) (ofKind d KIdentifier c)) (tight d c))
      | otherwise = Nothing

-- | The parameters of a lambda, before its @:@.
params :: Doc -> Int -> Maybe Params
params d i = case before of
  [arg] | kind d arg == KIdentifier -> Just (Param (textOf d arg))
  _ -> do
    set <- find ((== KFormalSet) . kind d) before
    let name = find ((== KIdentifier) . kind d) before
        args = name <&> \n -> (textOf d n, if (tight d n).begin < (tight d set).begin then Range (tight d n).begin (tight d set).begin else Range (lastEnd d set) (lastEnd d n))
    firstParam <- viaNonEmpty head before
    lastParam <- viaNonEmpty last before
    pure
      . ParamSet
      $ SetParams
        { formals = formals d set
        , variadic = not (null (ofKind d KEllipsis set))
        , args
        , whole = Range (tight d firstParam).begin (lastEnd d lastParam)
        }
  where
    before = takeWhile ((/= KColon) . kind d) (solid d i)

-- | The formals of @{ a, b ? 1 }@, each removed with the comma after it, or else the one before.
formals :: Doc -> Int -> [Formal]
formals d set = [formal f prev next | (prev, f, next) <- zip3 (Nothing : map Just items) items (map Just (drop 1 items) <> [Nothing]), kind d f == KFormal]
  where
    items = solid d set
    comma = mfilter ((== KComma) . kind d)
    formal f prev next =
      Formal
        { name = maybe "" (textOf d) (viaNonEmpty head (ofKind d KIdentifier f))
        , defaultValue = listToMaybe (exprsIn d f)
        , removal = case (comma next, comma prev) of
            (Just c, _) -> Range (tight d f).begin (lastEnd d c)
            (Nothing, Just c) -> Range (tight d c).begin (lastEnd d f)
            (Nothing, Nothing) -> tight d f
        }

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
