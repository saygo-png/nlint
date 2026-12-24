{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RoleAnnotations #-}

-- | The Nix syntax tree checks look at, and patterns for matching it.
-- The patterns only match. To make code, write its text.
module Syntax (
  -- * The tree
  Expr (..),
  Node (..),
  NodeKind (..),
  nodeKind,
  bindingNodes,
  parentNodes,
  BindingF (..),
  Binding,
  PathF (..),
  Path,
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
  overPlaced,
  bindingsOf,
  bindingRange,
  universe,
  overNodes,
  boundNames,
  namesBoundBy,
  bindingNames,
  listBindingNames,
  defines,
  isClosed,
  uses,
  useAny,
  usesCount,
  usedOf,
  inBindings,
  plainInherits,
) where

import Data.Array (Ix)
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
  deriving stock (Show, Eq, Generic)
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
    NSelect e (PathF e) (Maybe e)
  | NHasAttr e (PathF e)
  | -- | The operator, @!@ or @-@.
    NUnary Text e
  | -- | The operator, like @++@.
    NBinary Text e e
  | -- | @assert@, and broken parts of the file.
    NOther [e]
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Visits the expressions in the order they're written, but an @or@ default after the path.
-- Written out, as every walk over the tree goes through it: a derived @foldl'@ makes a function for each
-- expression, and inlined, each walk calls its own function directly.
instance Foldable Node where
  foldr f z = \case
    NVar _ -> z
    NLit es -> foldr f z es
    NUri _ -> z
    NSearchPath _ -> z
    NStr _ es -> foldr f z es
    NList es -> foldr f z es
    NSet _ bindings -> foldrInEach f z bindings
    NLegacyLet bindings -> foldrInEach f z bindings
    NLet bindings body -> foldrInEach f (f body z) bindings
    NIf c yes no -> f c (f yes (f no z))
    NWith scope body -> f scope (f body z)
    NAbs params body -> foldr f (f body z) params
    NApp g x -> f g (f x z)
    NSelect e path fallback -> f e (foldr f (foldr f z fallback) path)
    NHasAttr e path -> f e (foldr f z path)
    NUnary _ e -> f e z
    NBinary _ a b -> f a (f b z)
    NOther es -> foldr f z es
  {-# INLINE foldl' #-}
  foldl' f !z = \case
    NVar _ -> z
    NLit es -> foldl' f z es
    NUri _ -> z
    NSearchPath _ -> z
    NStr _ es -> foldl' f z es
    NList es -> foldl' f z es
    NSet _ bindings -> foldlInEach f z bindings
    NLegacyLet bindings -> foldlInEach f z bindings
    NLet bindings body -> f (foldlInEach f z bindings) body
    NIf c yes no -> f (f (f z c) yes) no
    NWith scope body -> f (f z scope) body
    NAbs params body -> f (foldl' f z params) body
    NApp g x -> f (f z g) x
    NSelect e path fallback -> foldl' f (foldl' f (f z e) path) fallback
    NHasAttr e path -> foldl' f (f z e) path
    NUnary _ e -> f z e
    NBinary _ a b -> f (f z a) b
    NOther es -> foldl' f z es

-- | Folds over the expressions in each of the items.
foldrInEach :: (Foldable f) => (e -> b -> b) -> b -> [f e] -> b
foldrInEach f = foldr (flip (foldr f))

-- | The same from the left.
foldlInEach :: (Foldable f) => (b -> e -> b) -> b -> [f e] -> b
foldlInEach f = foldl' (foldl' f)
{-# INLINE foldlInEach #-}

-- | Which kind of node an expression is, one for each constructor of 'Node'.
-- Checks say with it which nodes they look at.
data NodeKind
  = VarNode
  | LitNode
  | UriNode
  | SearchPathNode
  | StrNode
  | ListNode
  | SetNode
  | LegacyLetNode
  | LetNode
  | IfNode
  | WithNode
  | AbsNode
  | AppNode
  | SelectNode
  | HasAttrNode
  | UnaryNode
  | BinaryNode
  | OtherNode
  deriving stock (Show, Eq, Ord, Enum, Bounded, Ix)

-- | The kind of the expression's node.
nodeKind :: Expr -> NodeKind
nodeKind e = case e.node of
  NVar _ -> VarNode
  NLit _ -> LitNode
  NUri _ -> UriNode
  NSearchPath _ -> SearchPathNode
  NStr _ _ -> StrNode
  NList _ -> ListNode
  NSet _ _ -> SetNode
  NLegacyLet _ -> LegacyLetNode
  NLet _ _ -> LetNode
  NIf{} -> IfNode
  NWith _ _ -> WithNode
  NAbs _ _ -> AbsNode
  NApp _ _ -> AppNode
  NSelect{} -> SelectNode
  NHasAttr _ _ -> HasAttrNode
  NUnary _ _ -> UnaryNode
  NBinary{} -> BinaryNode
  NOther _ -> OtherNode

-- | The kinds that 'bindingsOf' gives bindings for.
bindingNodes :: [NodeKind]
bindingNodes = [SetNode, LegacyLetNode, LetNode]

-- | The kinds that can have 'children'.
parentNodes :: [NodeKind]
parentNodes = [kind | kind <- [minBound ..], kind `notElem` [VarNode, UriNode, SearchPathNode]]

-- | A binding with its place, @;@ included.
type Binding = BindingF Expr

type role BindingF representational

-- | A binding with the expressions @e@ in it.
data BindingF e
  = NamedVar (PathF e) e Range
  | -- | @inherit (scope) names;@, with where each name is.
    Inherit (Maybe e) [(Text, Range)] Range
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

instance Foldable BindingF where
  foldr f z = \case
    NamedVar path value _ -> foldr f (f value z) path
    Inherit scope _ _ -> foldr f z scope
  {-# INLINE foldl' #-}
  foldl' f !z = \case
    NamedVar path value _ -> f (foldl' f z path) value
    Inherit scope _ _ -> foldl' f z scope

-- | An attribute path, like @a.b@.
type Path = PathF Expr

type role PathF representational

-- | An attribute path with the expressions @e@ in it.
data PathF e
  = -- | Only plain names, as nearly every path is.
    Names [Text]
  | -- | With a string or @${...}@ in it.
    Computed [KeyF e]
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

instance Foldable PathF where
  foldr f z = \case
    Names _ -> z
    Computed keys -> foldrInEach f z keys
  {-# INLINE foldl' #-}
  foldl' f !z = \case
    Names _ -> z
    Computed keys -> foldlInEach f z keys

-- | A part of an attribute path: a plain name, or a string or @${...}@.
type Key = KeyF Expr

type role KeyF representational

-- | A part of an attribute path with the expressions @e@ in it.
data KeyF e = StaticKey Text | DynamicKey [e]
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

instance Foldable KeyF where
  foldr f z = \case
    StaticKey _ -> z
    DynamicKey es -> foldr f z es
  {-# INLINE foldl' #-}
  foldl' f !z = \case
    StaticKey _ -> z
    DynamicKey es -> foldl' f z es

-- | The parameters of a function.
type Params = ParamsF Expr

type role ParamsF representational

-- | Parameters with the expressions @e@ in their defaults.
data ParamsF e
  = -- | @x:@
    Param Text
  | -- | @{ formals, ... }\@args:@
    ParamSet (SetParamsF e)
  deriving stock (Show, Eq, Foldable, Generic)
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
  deriving stock (Show, Eq, Foldable, Generic)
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
  deriving stock (Show, Eq, Foldable, Generic)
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
pattern Select e path <- ((.node) -> NSelect e (Names path) Nothing)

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
pattern HasAttr e path <- ((.node) -> NHasAttr e (Names path))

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
pattern Bind path value <- NamedVar (Names path) value _

boolean :: Text -> Maybe Bool
boolean = \case
  "true" -> Just True
  "false" -> Just False
  _ -> Nothing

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

-- | Folds over the expressions right inside the expression, in order, each with the loosest
-- precedence that needs no parentheses in its place.
overPlaced :: forall a. (a -> Precedence -> Expr -> a) -> a -> Expr -> a
overPlaced f z e = case e.node of
  NList items -> each 0 z items
  NApp g x -> f (f z 2 g) 0 x
  NSelect x path fallback -> each 0 (each loosest (f z 0 x) path) fallback
  NHasAttr x path -> each loosest (f z 3 x) path
  NUnary "-" x -> f z 2 x
  NUnary op x -> f z (precedenceOf op) x
  NBinary op a b -> let (left, right) = operands op in f (f z left a) right b
  NOther parts -> each 0 z parts
  node -> each loosest z node
  where
    each :: (Foldable t) => Precedence -> a -> t Expr -> a
    each limit = foldl' (`f` limit)
    -- An operator that associates takes itself on that side.
    operands op
      | op `elem` ["++", "//", "->"] = (p - 1, p)
      | op `elem` ["+", "-", "*", "/", "&&", "||"] = (p, p - 1)
      | otherwise = (p - 1, p - 1)
      where
        p = precedenceOf op
{-# INLINE overPlaced #-}

-- | The bindings of a let or an attribute set.
bindingsOf :: Expr -> [Binding]
bindingsOf e = case e.node of
  NLet bindings _ -> bindings
  NSet _ bindings -> bindings
  NLegacyLet bindings -> bindings
  _ -> []

-- | The node and every node inside it.
universe :: Expr -> [Expr]
universe root = go root []
  where
    go e rest = e : foldr go rest e.node

-- | Folds over the node and every node inside it, like @foldl'@ over 'universe' but without making the list.
overNodes :: (a -> Expr -> a) -> a -> Expr -> a
overNodes f = go
  where
    go !acc e = foldl' go (f acc e) e.node
{-# INLINE overNodes #-}

-- | The names the bindings define.
bindingNames :: [Binding] -> Set Text
bindingNames = Set.fromList . listBindingNames

-- | The names the bindings define, in order.
listBindingNames :: [Binding] -> [Text]
listBindingNames = concatMap $ \case
  NamedVar (Names (k : _)) _ _ -> [k]
  NamedVar (Computed (StaticKey k : _)) _ _ -> [k]
  NamedVar{} -> []
  Inherit _ inherited _ -> map fst inherited

-- | The names the parameters of a function bind.
listParamNames :: Params -> [Text]
listParamNames = \case
  Param n -> [n]
  ParamSet ps -> maybeToList (fst <$> ps.args) <> map (.name) ps.formals

-- | Every name a let, rec set or function argument binds anywhere in the expression.
-- Fixes that could make a name refer to something else check it, as scopes aren't tracked.
boundNames :: Expr -> [Text]
boundNames = overNodes (\found e -> foldl' (flip (:)) found (namesBoundBy e)) []

-- | The names a let, rec set or function binds for the expressions right inside it.
namesBoundBy :: Expr -> [Text]
namesBoundBy e = case e.node of
  NLet bindings _ -> listBindingNames bindings
  NSet True bindings -> listBindingNames bindings
  NLegacyLet bindings -> listBindingNames bindings
  NAbs params _ -> listParamNames params
  _ -> []

-- | Whether a binding defines the name.
defines :: [Binding] -> Text -> Bool
defines bindings name = any (elem name . listBindingNames . one) bindings

-- | Names to look for: these, or all but these.
data Wanted = Only (Set Text) | AllBut (Set Text)

-- | Goes through the variables an expression takes from outside it, of those wanted, until it has enough.
-- @inherit x;@ counts as using @x@. It only reads the tree, so it costs little when it's not for long.
overFree :: (a -> Bool) -> (a -> Text -> a) -> Wanted -> a -> Expr -> a
overFree enough step = go
  where
    go wanted !acc e
      | enough acc = acc
      | otherwise = case e.node of
          NVar v -> var wanted acc v
          NAbs params body -> let inner = without (listParamNames params) wanted in go inner (foldl' (go inner) acc params) body
          NLet bindings body -> let inner = without (listBindingNames bindings) wanted in go inner (scoped wanted inner acc bindings) body
          NSet True bindings -> scoped wanted (without (listBindingNames bindings) wanted) acc bindings
          NLegacyLet bindings -> scoped wanted (without (listBindingNames bindings) wanted) acc bindings
          NSet False bindings -> scoped wanted wanted acc bindings
          node -> foldl' (go wanted) acc node
    -- In a let or rec set the bindings see each other, but `inherit x;` takes x from outside.
    scoped outer inner = foldl' $ \acc -> \case
      Inherit Nothing names _ -> foldl' (\found (name, _) -> var outer found name) acc names
      binding -> foldl' (go inner) acc binding
    var wanted acc v = if wants wanted v then step acc v else acc
    wants = \case
      Only names -> (`Set.member` names)
      AllBut names -> (`Set.notMember` names)
    without names = \case
      Only wanted -> Only (foldl' (flip Set.delete) wanted names)
      AllBut unwanted -> AllBut (foldl' (flip Set.insert) unwanted names)
{-# INLINE overFree #-}

-- | Whether the expression takes nothing from outside it.
isClosed :: Expr -> Bool
isClosed = not . overFree id (\_ _ -> True) (AllBut mempty) False

-- | Whether the expression uses the variable from outside it.
uses :: Expr -> Text -> Bool
uses e name = [e] `useAny` one name

-- | Whether any of the expressions uses any of the variables from outside it.
useAny :: [Expr] -> Set Text -> Bool
useAny es names = foldl' (overFree id (\_ _ -> True) (Only names)) False es

-- | How often the expression uses the variable from outside it.
usesCount :: Expr -> Text -> Int
usesCount e name = overFree (const False) (\n _ -> n + 1) (Only (one name)) 0 e

-- | Which of the variables the expressions use from outside them. Asking for all at once
-- takes about as long as for one.
usedOf :: [Expr] -> Set Text -> Set Text
usedOf es names = foldl' (overFree ((== Set.size names) . Set.size) (flip Set.insert) (Only names)) mempty es

-- | The expressions in the bindings.
inBindings :: [Binding] -> [Expr]
inBindings = concatMap toList

-- | The names @inherit name;@ takes from outside the bindings.
plainInherits :: [Binding] -> Set Text
plainInherits bindings = Set.fromList [name | Inherit Nothing names _ <- bindings, (name, _) <- names]
