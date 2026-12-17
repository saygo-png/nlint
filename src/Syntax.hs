{-# LANGUAGE PatternSynonyms #-}

-- | The Nix syntax tree checks look at, and patterns for matching it.
-- The patterns only match. To make code, write its text.
module Syntax (
  -- * The tree
  Expr (..),
  Node (..),
  Binding (..),
  Key (..),
  Params (..),
  SetParams (..),
  Formal (..),

  -- * Patterns
  pattern Sym,
  pattern Bool,
  pattern Null,
  pattern Str,
  pattern Uri,
  pattern List,
  pattern Set,
  pattern RecSet,
  pattern LegacyLet,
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

  -- * Queries
  children,
  isAtom,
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
  , node :: Node
  }

-- | What an expression is.
data Node
  = NVar Text
  | -- | Numbers and paths, with what's interpolated in a path.
    NLit [Expr]
  | NUri Text
  | -- | The text as written if nothing's interpolated, and what's interpolated.
    NStr (Maybe Text) [Expr]
  | NList [Expr]
  | -- | Whether it's @rec@.
    NSet Bool [Binding]
  | NLegacyLet [Binding]
  | NLet [Binding] Expr
  | NIf Expr Expr Expr
  | NWith Expr Expr
  | NAssert Expr Expr
  | NAbs Params Expr
  | NApp Expr Expr
  | -- | The @or@ default.
    NSelect Expr [Key] (Maybe Expr)
  | NHasAttr Expr [Key]
  | -- | The operator, @!@ or @-@.
    NUnary Text Expr
  | -- | The operator, like @++@.
    NBinary Text Expr Expr
  | -- | What a broken part of the file has inside.
    NError [Expr]

-- | A binding with its place, @;@ included.
data Binding
  = NamedVar [Key] Expr Range
  | -- | @inherit (scope) names;@
    Inherit (Maybe Expr) [Text] Range

-- | A part of an attribute path: a plain name, or a string or @${...}@.
data Key = StaticKey Text | DynamicKey [Expr]

-- | The parameters of a function.
data Params
  = -- | @x:@
    Param Text
  | -- | @{ formals, ... }\@args:@
    ParamSet SetParams

-- | @{ formals, ... }\@args@.
data SetParams = SetParams
  { formals :: [Formal]
  , variadic :: Bool
  , args :: Maybe (Text, Range)
  -- ^ The name, and where @args\@@ or @\@args@ is.
  , whole :: Range
  -- ^ All the parameters, without the @:@.
  }

-- | A formal of a set pattern, like @b ? 1@.
data Formal = Formal
  { name :: Text
  , defaultValue :: Maybe Expr
  , removal :: Range
  -- ^ What to remove to remove it: it, its default and a comma.
  }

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
staticPath :: [Key] -> Maybe [Text]
staticPath = traverse (\case StaticKey k -> Just k; DynamicKey _ -> Nothing)

-- | The expressions right inside the expression.
children :: Expr -> [Expr]
children e = case e.node of
  NVar _ -> []
  NLit parts -> parts
  NUri _ -> []
  NStr _ parts -> parts
  NList items -> items
  NSet _ bindings -> foldMap bindingExprs bindings
  NLegacyLet bindings -> foldMap bindingExprs bindings
  NLet bindings body -> foldMap bindingExprs bindings <> [body]
  NIf a b c -> [a, b, c]
  NWith a b -> [a, b]
  NAssert a b -> [a, b]
  NAbs params body -> paramExprs params <> [body]
  NApp f x -> [f, x]
  NSelect x path fallback -> x : foldMap keyExprs path <> maybeToList fallback
  NHasAttr x path -> x : foldMap keyExprs path
  NUnary _ x -> [x]
  NBinary _ a b -> [a, b]
  NError parts -> parts

bindingExprs :: Binding -> [Expr]
bindingExprs = \case
  NamedVar path value _ -> foldMap keyExprs path <> [value]
  Inherit scope _ _ -> maybeToList scope

keyExprs :: Key -> [Expr]
keyExprs = \case
  StaticKey _ -> []
  DynamicKey parts -> parts

paramExprs :: Params -> [Expr]
paramExprs = \case
  Param _ -> []
  ParamSet ps -> mapMaybe (.defaultValue) ps.formals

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
  NStr _ _ -> True
  NList _ -> True
  NSet _ _ -> True
  NLegacyLet _ -> True
  NSelect _ _ Nothing -> True
  _ -> False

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
  Inherit _ inherited _ -> Set.fromList inherited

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
  NAbs params body -> (counts body <+> inAll (paramExprs params)) `without` paramNames params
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
    inBindings = inAll . foldMap bindingExprs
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
usedByBindings = foldMap (foldMap freeVars . bindingExprs)

-- | The names @inherit name;@ takes from outside the bindings.
plainInherits :: [Binding] -> Set Text
plainInherits bindings = Set.fromList [name | Inherit Nothing names _ <- bindings, name <- names]
