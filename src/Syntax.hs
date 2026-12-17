{-# LANGUAGE PatternSynonyms #-}

-- | Patterns for the Nix syntax tree that hide hnix's location wrappers.
-- They only match. To make code, write its text.
module Syntax (
  pattern Sym,
  pattern Bool,
  pattern Null,
  pattern Str,
  pattern List,
  pattern Set,
  pattern RecSet,
  pattern Let,
  pattern Not,
  pattern Select,
  pattern Bind,
  pattern App,
  pattern Update,
  pattern Concat,
  pattern Equal,
  pattern NotEqual,
  pattern HasAttr,
  pattern If,
  pattern Lambda,
  pattern SetLambda,
  node,
  spanOf,
  children,
  isAtom,
  bindingsOf,
  universe,
  boundNames,
  bindingNames,
  freeVars,
  uses,
  usesCount,
  usedByBindings,
  plainInherits,
) where

import Data.Fix
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Nix
import Nix.Atoms (NAtom (NBool, NNull))
import Relude hiding (span, universe)

-- | A variable, @x@.
pattern Sym :: Text -> NExprLoc
pattern Sym name <- (node -> NSym (VarName name))

-- | @true@ or @false@.
pattern Bool :: Bool -> NExprLoc
pattern Bool b <- (node -> NConstant (NBool b))

-- | @null@.
pattern Null :: NExprLoc
pattern Null <- (node -> NConstant NNull)

-- | A string without interpolation, @\"text\"@ or @\'\'text\'\'@.
pattern Str :: Text -> NExprLoc
pattern Str text <- (node -> NStr (plainString -> Just text))

-- | @[ items ]@.
pattern List :: [NExprLoc] -> NExprLoc
pattern List items <- (node -> NList items)

-- | An attribute set that isn't @rec@.
pattern Set :: [Binding NExprLoc] -> NExprLoc
pattern Set bindings <- (node -> NSet NonRecursive bindings)

-- | @rec { bindings }@.
pattern RecSet :: [Binding NExprLoc] -> NExprLoc
pattern RecSet bindings <- (node -> NSet Recursive bindings)

-- | @let bindings in body@.
pattern Let :: [Binding NExprLoc] -> NExprLoc -> NExprLoc
pattern Let bindings body <- (node -> NLet bindings body)

-- | @!e@.
pattern Not :: NExprLoc -> NExprLoc
pattern Not e <- (node -> NUnary NNot e)

-- | @e.a.b@ with a path of plain names and no @or@ default.
pattern Select :: NExprLoc -> [Text] -> NExprLoc
pattern Select e path <- (node -> NSelect Nothing e (staticPath -> Just path))

-- | @f x@.
pattern App :: NExprLoc -> NExprLoc -> NExprLoc
pattern App f x <- (node -> NApp f x)

-- | @a \/\/ b@.
pattern Update :: NExprLoc -> NExprLoc -> NExprLoc
pattern Update a b <- (node -> NBinary NUpdate a b)

-- | @a ++ b@.
pattern Concat :: NExprLoc -> NExprLoc -> NExprLoc
pattern Concat a b <- (node -> NBinary NConcat a b)

-- | @a == b@.
pattern Equal :: NExprLoc -> NExprLoc -> NExprLoc
pattern Equal a b <- (node -> NBinary NEq a b)

-- | @a != b@.
pattern NotEqual :: NExprLoc -> NExprLoc -> NExprLoc
pattern NotEqual a b <- (node -> NBinary NNEq a b)

-- | @e ? a.b@ with a path of plain names.
pattern HasAttr :: NExprLoc -> [Text] -> NExprLoc
pattern HasAttr e path <- (node -> NHasAttr e (staticPath -> Just path))

-- | @if cond then yes else no@.
pattern If :: NExprLoc -> NExprLoc -> NExprLoc -> NExprLoc
pattern If cond yes no <- (node -> NIf cond yes no)

-- | @x: body@.
pattern Lambda :: Text -> NExprLoc -> NExprLoc
pattern Lambda arg body <- (node -> NAbs (Param (VarName arg)) body)

-- | @{ a, b ? default, ... }\@args: body@: the formals with their defaults,
-- whether there's a @...@, the name of @\@args@ and the body.
pattern SetLambda :: [(Text, Maybe NExprLoc)] -> Bool -> Maybe Text -> NExprLoc -> NExprLoc
pattern SetLambda formals variadic args body <-
  (node -> NAbs (ParamSet (coerce -> args) ((== Variadic) -> variadic) (coerce -> formals)) body)

-- | @a.b = value;@ with a path of plain names.
pattern Bind :: [Text] -> NExprLoc -> Binding NExprLoc
pattern Bind path value <- NamedVar (staticPath -> Just path) value _

-- | A node without its location.
node :: NExprLoc -> NExprF NExprLoc
node (Fix (AnnF _ e)) = e

-- | Where the node is.
spanOf :: NExprLoc -> SrcSpan
spanOf (Fix (AnnF span _)) = span

-- | The nodes right inside the node.
children :: NExprLoc -> [NExprLoc]
children = toList . node

-- | Whether nothing binds tighter than the node, so it never needs parentheses:
-- a variable, literal, string, path, list, set, or select without @or@.
isAtom :: NExprLoc -> Bool
isAtom e = case node e of
  NSym _ -> True
  NConstant _ -> True
  NStr _ -> True
  NLiteralPath _ -> True
  NEnvPath _ -> True
  NList _ -> True
  NSet _ _ -> True
  NSelect Nothing _ _ -> True
  _ -> False

-- | The path as names, or Nothing if part of it is computed, like @\${x}@.
staticPath :: NAttrPath r -> Maybe [Text]
staticPath = traverse (\case StaticKey (VarName k) -> Just k; DynamicKey _ -> Nothing) . toList

-- | The text of the string, or Nothing if it has interpolation.
plainString :: NString r -> Maybe Text
plainString = \case
  DoubleQuoted parts -> plain parts
  Indented _ parts -> plain parts
  where
    plain :: [Antiquoted Text r] -> Maybe Text
    plain = fmap mconcat . traverse (\case Plain t -> Just t; EscapedNewline -> Just "\n"; Antiquoted _ -> Nothing)

-- | The bindings of a let or an attribute set.
bindingsOf :: NExprLoc -> [Binding NExprLoc]
bindingsOf = \case
  Let bindings _ -> bindings
  Set bindings -> bindings
  RecSet bindings -> bindings
  _ -> []

-- | The node and every node inside it.
universe :: NExprLoc -> [NExprLoc]
universe e = e : foldMap universe (node e)

-- | The names the bindings define.
bindingNames :: [Binding r] -> Set Text
bindingNames = foldMap $ \case
  NamedVar (StaticKey (VarName k) :| _) _ _ -> one k
  NamedVar{} -> mempty
  Inherit _ inherited _ -> Set.fromList (coerce inherited)

-- | The names the parameters of a function bind.
paramNames :: Params r -> Set Text
paramNames = \case
  Param (VarName n) -> one n
  ParamSet name _ params -> Set.fromList (coerce (maybeToList name <> map fst params))

-- | Every name a let, rec set or function argument binds anywhere in the expression.
-- Fixes that could make a name refer to something else check it, as scopes aren't tracked.
boundNames :: NExprLoc -> Set Text
boundNames = foldMap names . universe
  where
    names = \case
      Let bindings _ -> bindingNames bindings
      RecSet bindings -> bindingNames bindings
      (node -> NAbs params _) -> paramNames params
      _ -> mempty

-- | The variables the expression takes from outside it, with how often.
-- @inherit x;@ counts as using @x@.
freeVarCounts :: NExprLoc -> Map Text Int
freeVarCounts e = case node e of
  NSym (VarName v) -> one (v, 1)
  NAbs params body -> (counts body <+> inAll params) `without` paramNames params
  NLet bindings body -> scoped bindings (counts body)
  NSet Recursive bindings -> scoped bindings mempty
  NSet NonRecursive bindings -> inBindings bindings <+> inherited bindings
  other -> inAll other
  where
    counts = freeVarCounts
    a <+> b = Map.unionWith (+) a b
    inAll :: (Foldable f) => f NExprLoc -> Map Text Int
    inAll = foldl' (\acc x -> acc <+> counts x) mempty
    without m names = Map.withoutKeys m names
    -- In a let or rec set the bindings see each other, but `inherit x;` takes x from outside.
    scoped bindings inner = ((inBindings bindings <+> inner) `without` bindingNames bindings) <+> inherited bindings
    inBindings :: [Binding NExprLoc] -> Map Text Int
    inBindings = foldl' (\acc b -> acc <+> inAll b) mempty
    inherited bindings = Map.fromSet (const 1) (plainInherits bindings)

-- | The variables the expression takes from outside it.
freeVars :: NExprLoc -> Set Text
freeVars = Map.keysSet . freeVarCounts

-- | Whether the expression uses the variable from outside it.
-- @uses e@ works out the variables once, for asking about many.
uses :: NExprLoc -> Text -> Bool
uses e = let free = freeVars e in (`Set.member` free)

-- | How often the expression uses the variable from outside it.
-- @usesCount e@ works out the counts once, for asking about many.
usesCount :: NExprLoc -> Text -> Int
usesCount e = let counts = freeVarCounts e in \name -> Map.findWithDefault 0 name counts

-- | The variables the values (and inherit scopes) of the bindings use.
-- Not the names of plain inherits, which come from outside the bindings.
usedByBindings :: [Binding NExprLoc] -> Set Text
usedByBindings = foldMap (foldMap freeVars)

-- | The names @inherit name;@ takes from outside the bindings.
plainInherits :: [Binding r] -> Set Text
plainInherits bindings = Set.fromList [coerce name | Inherit Nothing names _ <- bindings, name <- names]
