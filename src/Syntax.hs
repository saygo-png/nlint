{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RoleAnnotations #-}

-- | The Nix syntax tree checks look at, and patterns for matching it.
-- The patterns only match. To make code, write its text.
module Syntax (
  -- * The tree
  Expr (..),
  Node (..),
  BindingF (..),
  Binding,
  KeyF (..),
  Key,
  ParamsF (..),
  Params,
  SetParamsF (..),
  FormalF (..),
  Formal,

  -- * Patterns
  pattern Sym,
  pattern Bool,
  pattern Null,
  pattern Str,
  pattern Uri,
  pattern SearchPath,
  pattern List,
  pattern Set,
  pattern RecSet,
  pattern LegacyLet,
  pattern Let,
  pattern Not,
  pattern Binary,
  pattern Select,
  pattern Bind,
  pattern App,
  pattern Update,
  pattern Concat,
  pattern Equal,
  pattern NotEqual,
  pattern HasAttr,
  pattern If,
  pattern With,
  pattern Lambda,
  pattern SetLambda,

  -- * Queries
  children,
  isAtom,
  isBool,
  Precedence,
  precedence,
  loosest,
  precedenceOf,
  placed,
  bindingsOf,
  bindingRange,
  universe,
  boundNames,
  bindingNames,
  freeVars,
  uses,
  usesCount,
  usedByBindings,
  plainInherits,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Relude hiding (universe)
import Source (Range (..))

-- | An expression. Parentheses aren't nodes: they're the difference between
-- its 'range' and its 'extent'.
data Expr = Expr
  { range :: Range
  -- ^ The expression itself.
  , extent :: Range
  -- ^ With the parentheses around it.
  , node :: Node Expr
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

type role Node representational

-- | What an expression is, with the expressions @e@ in it.
-- Folding over it visits those, which is what 'children' does.
data Node e
  = NVar Text
  | -- | Numbers and paths, with what's interpolated in a path.
    NLit [e]
  | NUri Text
  | -- | As written, like @<nixpkgs>@.
    NSearchPath Text
  | -- | The text as written if nothing's interpolated, and what's interpolated.
    NStr (Maybe Text) [e]
  | NList [e]
  | -- | Whether it's @rec@.
    NSet Bool [BindingF e]
  | NLegacyLet [BindingF e]
  | NLet [BindingF e] e
  | NIf e e e
  | NWith e e
  | NAbs (ParamsF e) e
  | NApp e e
  | -- | The @or@ default.
    NSelect e [KeyF e] (Maybe e)
  | NHasAttr e [KeyF e]
  | -- | The operator, @!@ or @-@.
    NUnary Text e
  | -- | The operator, like @++@.
    NBinary Text e e
  | -- | @assert@, and broken parts of the file.
    NOther [e]
  deriving stock (Foldable, Generic)
  deriving anyclass (NFData)

-- | A binding with its place, @;@ included.
type Binding = BindingF Expr

type role BindingF representational

-- | A binding with the expressions @e@ in it.
data BindingF e
  = NamedVar [KeyF e] e Range
  | -- | @inherit (scope) names;@, with where each name is.
    Inherit (Maybe e) [(Text, Range)] Range
  deriving stock (Foldable, Generic)
  deriving anyclass (NFData)

-- | A part of an attribute path: a plain name, or a string or @${...}@.
type Key = KeyF Expr

type role KeyF representational

-- | A part of an attribute path with the expressions @e@ in it.
data KeyF e = StaticKey Text | DynamicKey [e]
  deriving stock (Foldable, Generic)
  deriving anyclass (NFData)

-- | The parameters of a function.
type Params = ParamsF Expr

type role ParamsF representational

-- | Parameters with the expressions @e@ in their defaults.
data ParamsF e
  = -- | @x:@
    Param Text
  | -- | @{ formals, ... }\@args:@
    ParamSet (SetParamsF e)
  deriving stock (Foldable, Generic)
  deriving anyclass (NFData)

type role SetParamsF representational

-- | @{ formals, ... }\@args@.
data SetParamsF e = SetParams
  { formals :: [FormalF e]
  , variadic :: Bool
  , args :: Maybe (Text, Range)
  -- ^ The name, and where @args\@@ or @\@args@ is.
  , whole :: Range
  -- ^ All the parameters, without the @:@.
  }
  deriving stock (Foldable, Generic)
  deriving anyclass (NFData)

-- | A formal of a set pattern, like @b ? 1@.
type Formal = FormalF Expr

type role FormalF representational

-- | A formal with the expression @e@ of its default.
data FormalF e = Formal
  { name :: Text
  , defaultValue :: Maybe e
  , removal :: Range
  -- ^ What to remove to remove it: it, its default and a comma.
  }
  deriving stock (Foldable, Generic)
  deriving anyclass (NFData)

-- | A variable, @x@.
pattern Sym :: Text -> Expr
pattern Sym name <- ((.node) -> NVar name)

-- | @true@ or @false@.
pattern Bool :: Bool -> Expr
pattern Bool b <- ((.node) -> NVar (boolean -> Just b))

-- | @null@.
pattern Null :: Expr
pattern Null <- ((.node) -> NVar "null")

-- | A string without interpolation, @\"text\"@ or @\'\'text\'\'@, as written.
pattern Str :: Text -> Expr
pattern Str text <- ((.node) -> NStr (Just text) _)

-- | A URL without quotes, @https://example.com@.
pattern Uri :: Text -> Expr
pattern Uri uri <- ((.node) -> NUri uri)

-- | A search path, as written, like @<nixpkgs>@.
pattern SearchPath :: Text -> Expr
pattern SearchPath path <- ((.node) -> NSearchPath path)

-- | @[ items ]@.
pattern List :: [Expr] -> Expr
pattern List items <- ((.node) -> NList items)

-- | An attribute set that isn't @rec@.
pattern Set :: [Binding] -> Expr
pattern Set bindings <- ((.node) -> NSet False bindings)

-- | @rec { bindings }@.
pattern RecSet :: [Binding] -> Expr
pattern RecSet bindings <- ((.node) -> NSet True bindings)

-- | The undocumented @let { bindings }@.
pattern LegacyLet :: [Binding] -> Expr
pattern LegacyLet bindings <- ((.node) -> NLegacyLet bindings)

-- | @let bindings in body@.
pattern Let :: [Binding] -> Expr -> Expr
pattern Let bindings body <- ((.node) -> NLet bindings body)

-- | @!e@.
pattern Not :: Expr -> Expr
pattern Not e <- ((.node) -> NUnary "!" e)

-- | @e.a.b@ with a path of plain names and no @or@ default.
pattern Select :: Expr -> [Text] -> Expr
pattern Select e path <- ((.node) -> NSelect e (staticPath -> Just path) Nothing)

-- | @f x@.
pattern App :: Expr -> Expr -> Expr
pattern App f x <- ((.node) -> NApp f x)

-- | @a \/\/ b@.
pattern Update :: Expr -> Expr -> Expr
pattern Update a b <- ((.node) -> NBinary "//" a b)

-- | @a ++ b@.
pattern Concat :: Expr -> Expr -> Expr
pattern Concat a b <- ((.node) -> NBinary "++" a b)

-- | A binary operation, with its operator as written, like @a < b@.
pattern Binary :: Text -> Expr -> Expr -> Expr
pattern Binary op a b <- ((.node) -> NBinary op a b)

-- | @a == b@.
pattern Equal :: Expr -> Expr -> Expr
pattern Equal a b <- ((.node) -> NBinary "==" a b)

-- | @a != b@.
pattern NotEqual :: Expr -> Expr -> Expr
pattern NotEqual a b <- ((.node) -> NBinary "!=" a b)

-- | @e ? a.b@ with a path of plain names.
pattern HasAttr :: Expr -> [Text] -> Expr
pattern HasAttr e path <- ((.node) -> NHasAttr e (staticPath -> Just path))

-- | @if cond then yes else no@.
pattern If :: Expr -> Expr -> Expr -> Expr
pattern If cond yes no <- ((.node) -> NIf cond yes no)

-- | @with scope; body@.
pattern With :: Expr -> Expr -> Expr
pattern With scope body <- ((.node) -> NWith scope body)

-- | @x: body@.
pattern Lambda :: Text -> Expr -> Expr
pattern Lambda arg body <- ((.node) -> NAbs (Param arg) body)

-- | @{ a, b ? default, ... }\@args: body@: the formals with their defaults,
-- whether there's a @...@, the name of @\@args@ and the body.
pattern SetLambda :: [(Text, Maybe Expr)] -> Bool -> Maybe Text -> Expr -> Expr
pattern SetLambda formals variadic args body <-
  ((.node) -> NAbs (ParamSet (SetParams (map (\f -> (f.name, f.defaultValue)) -> formals) variadic (fmap fst -> args) _)) body)

-- | @a.b = value;@ with a path of plain names.
pattern Bind :: [Text] -> Expr -> Binding
pattern Bind path value <- NamedVar (staticPath -> Just path) value _

boolean :: Text -> Maybe Bool
boolean = \case
  "true" -> Just True
  "false" -> Just False
  _ -> Nothing

-- | The path as names, or Nothing if part of it is computed, like @\${x}@ or a string.
staticPath :: [KeyF e] -> Maybe [Text]
staticPath = traverse (\case StaticKey k -> Just k; DynamicKey _ -> Nothing)

-- | The expressions right inside the expression.
children :: Expr -> [Expr]
children e = toList e.node

-- | Where the binding is, @;@ included.
bindingRange :: Binding -> Range
bindingRange = \case
  NamedVar _ _ r -> r
  Inherit _ _ r -> r

-- | Whether nothing binds tighter than the node, so it never needs parentheses:
-- a variable, literal, string, path, list, set, or select without @or@.
isAtom :: Expr -> Bool
isAtom e = case e.node of
  NVar _ -> True
  NLit _ -> True
  NUri _ -> True
  NSearchPath _ -> True
  NStr _ _ -> True
  NList _ -> True
  NSet _ _ -> True
  NLegacyLet _ -> True
  NSelect _ _ Nothing -> True
  _ -> False

-- | Whether the node is sure to be a bool, if it has a value.
isBool :: Expr -> Bool
isBool e = case e.node of
  NVar (boolean -> Just _) -> True
  NUnary "!" _ -> True
  NHasAttr _ _ -> True
  NBinary op _ _ -> op `elem` ["==", "!=", "<", "<=", ">", ">=", "&&", "||", "->"]
  _ -> False

-- | How loosely an expression binds: the lower, the tighter. An expression needs parentheses
-- where only tighter ones may go.
type Precedence = Int

-- | How loosely the expression binds, without its parentheses.
precedence :: Expr -> Precedence
precedence e = case e.node of
  _ | isAtom e -> 0
  NSelect{} -> 1
  NApp _ _ -> 2
  NUnary "-" _ -> 3
  NHasAttr _ _ -> 4
  NUnary _ _ -> precedenceOf "!"
  NBinary op _ _ -> precedenceOf op
  _ -> loosest

-- | How loosely the operator binds, see
-- <https://nix.dev/manual/nix/latest/language/operators.html>.
precedenceOf :: Text -> Precedence
precedenceOf = \case
  "++" -> 5
  "*" -> 6
  "/" -> 6
  "+" -> 7
  "-" -> 7
  "!" -> 8
  "//" -> 9
  "<" -> 10
  "<=" -> 10
  ">" -> 10
  ">=" -> 10
  "==" -> 11
  "!=" -> 11
  "&&" -> 12
  "||" -> 13
  "->" -> 14
  _ -> 15

-- | What functions, @let@, @if@, @with@ and @assert@ have, which take everything after them.
loosest :: Precedence
loosest = 16

-- | The node and every node inside it, each with the loosest precedence
-- that needs no parentheses in its place.
placed :: Expr -> [(Precedence, Expr)]
placed = go loosest
  where
    go limit e = (limit, e) : inside e
    inside e = case e.node of
      NList items -> foldMap (go 0) items
      NApp f x -> go 2 f <> go 0 x
      NSelect x path fallback -> go 0 x <> foldMap (foldMap (go loosest)) path <> foldMap (go 0) fallback
      NHasAttr x path -> go 3 x <> foldMap (foldMap (go loosest)) path
      NUnary "-" x -> go 2 x
      NUnary op x -> go (precedenceOf op) x
      NBinary op a b -> let (left, right) = operands op in go left a <> go right b
      NOther parts -> foldMap (go 0) parts
      _ -> foldMap (go loosest) (children e)
    -- An operator that associates takes itself on that side.
    operands op
      | op `elem` ["++", "//", "->"] = (p - 1, p)
      | op `elem` ["+", "-", "*", "/", "&&", "||"] = (p, p - 1)
      | otherwise = (p - 1, p - 1)
      where
        p = precedenceOf op

-- | The bindings of a let or an attribute set.
bindingsOf :: Expr -> [Binding]
bindingsOf e = case e.node of
  NLet bindings _ -> bindings
  NSet _ bindings -> bindings
  NLegacyLet bindings -> bindings
  _ -> []

-- | The node and every node inside it.
universe :: Expr -> [Expr]
universe e = e : foldMap universe (children e)

-- | The names the bindings define.
bindingNames :: [Binding] -> Set Text
bindingNames = foldMap $ \case
  NamedVar (StaticKey k : _) _ _ -> one k
  NamedVar{} -> mempty
  Inherit _ inherited _ -> Set.fromList (map fst inherited)

-- | The names the parameters of a function bind.
paramNames :: Params -> Set Text
paramNames = \case
  Param n -> one n
  ParamSet ps -> Set.fromList (maybeToList (fst <$> ps.args) <> map (.name) ps.formals)

-- | Every name a let, rec set or function argument binds anywhere in the expression.
-- Fixes that could make a name refer to something else check it, as scopes aren't tracked.
boundNames :: Expr -> Set Text
boundNames = foldMap names . universe
  where
    names e = case e.node of
      NLet bindings _ -> bindingNames bindings
      NSet True bindings -> bindingNames bindings
      NLegacyLet bindings -> bindingNames bindings
      NAbs params _ -> paramNames params
      _ -> mempty

-- | The variables the expression takes from outside it, with how often.
-- @inherit x;@ counts as using @x@.
freeVarCounts :: Expr -> Map Text Int
freeVarCounts e = case e.node of
  NVar v -> one (v, 1)
  NAbs params body -> (counts body <+> inAll (toList params)) `without` paramNames params
  NLet bindings body -> scoped bindings (counts body)
  NSet True bindings -> scoped bindings mempty
  NLegacyLet bindings -> scoped bindings mempty
  NSet False bindings -> inBindings bindings <+> inherited bindings
  _ -> inAll (children e)
  where
    counts = freeVarCounts
    a <+> b = Map.unionWith (+) a b
    inAll :: [Expr] -> Map Text Int
    inAll = foldl' (\acc x -> acc <+> counts x) mempty
    without m names = Map.withoutKeys m names
    -- In a let or rec set the bindings see each other, but `inherit x;` takes x from outside.
    scoped bindings inner = ((inBindings bindings <+> inner) `without` bindingNames bindings) <+> inherited bindings
    inBindings :: [Binding] -> Map Text Int
    inBindings = inAll . foldMap toList
    inherited bindings = Map.fromSet (const 1) (plainInherits bindings)

-- | The variables the expression takes from outside it.
freeVars :: Expr -> Set Text
freeVars = Map.keysSet . freeVarCounts

-- | Whether the expression uses the variable from outside it.
-- @uses e@ works out the variables once, for asking about many.
uses :: Expr -> Text -> Bool
uses e = let free = freeVars e in (`Set.member` free)

-- | How often the expression uses the variable from outside it.
-- @usesCount e@ works out the counts once, for asking about many.
usesCount :: Expr -> Text -> Int
usesCount e = let counts = freeVarCounts e in \name -> Map.findWithDefault 0 name counts

-- | The variables the values (and inherit scopes) of the bindings use.
-- Not the names of plain inherits, which come from outside the bindings.
usedByBindings :: [Binding] -> Set Text
usedByBindings = foldMap (foldMap freeVars)

-- | The names @inherit name;@ takes from outside the bindings.
plainInherits :: [Binding] -> Set Text
plainInherits bindings = Set.fromList [name | Inherit Nothing names _ <- bindings, (name, _) <- names]
