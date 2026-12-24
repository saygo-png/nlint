{-# LANGUAGE PatternSynonyms #-}

-- | Checks made from the rules of a config, like hlint's: code to look for, and what to write instead.
-- In the code, a name of one letter stands for any code, and @_@ for code that doesn't matter.
module Rules (
  Pattern (..),
  Code (..),
  parseCode,
  checkLhs,
  checkRhs,
  checkSide,
  guessName,
  ruleCheck,
) where

import Check
import Data.Char (isAlpha, isAlphaNum)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (isSuffixOf, partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Fix (applyEdits)
import Idea (Edit (..))
import Parse (parse)
import Relude hiding (universe)
import Source
import Syntax
import System.IO.Unsafe (unsafePerformIO)

-- | What a rule looks for.
data Pattern = Pattern
  { lhs :: Code
  , rhs :: Maybe Code
  -- ^ What to write instead, or nothing to only report it.
  , side :: Maybe Code
  -- ^ What has to hold for it.
  , note :: Maybe Text
  -- ^ Why, for people to read.
  }
  deriving stock (Show, Eq)

-- | A piece of Nix from a config.
data Code = Code {source :: Source, root :: Expr}
  deriving stock (Show, Eq)

-- * Reading

-- | Parses the code, or says why it doesn't.
parseCode :: Text -> Either Text Code
parseCode text = bimap (T.intercalate ", " . map located) (Code src . fst) (unsafePerformIO (parse src))
  where
    -- Parsing only is IO because it calls C. It gives the same for the same text.
    src = mkSource text
    located (offset, message) = let p = position src offset in message <> " (" <> show p.line <> ":" <> show p.column <> " in the code)"

-- | Whether the name stands for any code.
isVariable :: Text -> Bool
isVariable name = T.length name == 1 && T.all isAlpha name

-- | The code as written, without parentheses around it.
codeText :: Code -> Text
codeText c = textOf c.source c.root.range

-- | A variable in some code.
data Site = Site
  { name :: Text
  , place :: Expr
  , limit :: Precedence
  -- ^ The loosest code that can go there without parentheses.
  , around :: Set Text
  -- ^ What the code around it binds.
  }

-- | The variables in the code.
sites :: Code -> [Site]
sites c = reverse (go mempty [] loosest c.root)
  where
    go around found limit e = case e.node of
      NVar name -> Site{place = e, ..} : found
      _ -> overPlaced (go (around <> Set.fromList (namesBoundBy e))) found e

-- | The names the code takes from outside it, in order.
freeNames :: Code -> [Text]
freeNames c = [site.name | site <- sites c, site.name `Set.notMember` site.around]

-- | Whether the code can be looked for, or why not.
checkLhs :: Code -> Either Text ()
checkLhs c = do
  checkNames c
  case c.root of
    Sym name | isVariable name || name == "_" -> Left "This would find any code"
    _ -> pass

-- | One-letter names stand for something else, so they can't be ones that are only ever themselves.
checkNames :: Code -> Either Text ()
checkNames c = for_ (universe c.root) $ \e -> case e.node of
  NAbs (Param _) _ -> pass
  _ -> for_ (namesBoundBy e <> toList (plainInherits (bindingsOf e))) $ \name ->
    when (isVariable name) . Left $ "One letter stands for any code, so " <> name <> " needs a longer name here"

-- | Whether the last can be written instead of the first when the condition holds, or why not.
checkRhs :: Code -> Maybe Code -> Code -> Either Text ()
checkRhs lhs side rhs = do
  checkNames rhs
  for_ (freeNames rhs) $ \name -> do
    when (name == "_") $ Left "_ stands for code that's left out, so it can't be written"
    when (isVariable name && name `notElem` freeNames lhs) . Left $ name <> " isn't in lhs, so it's unclear what to write for it"
  when (any (any isRest . bindingsOf) (universe lhs.root)) $ Left "This would lose the bindings that _ = _; stands for"
  -- Fixing would go on forever.
  when (any (isJust . instanceOf (Pattern lhs (Just rhs) side Nothing) rhs.source) (universe rhs.root)) $ Left "The rule would also find this"

-- | Whether the last is a condition on the names of the first.
checkSide :: Code -> Code -> Either Text ()
checkSide lhs side =
  when (isNothing (holds lhs.source (fromList (map (,lhs.root) (freeNames lhs))) side.root))
    . Left
    $ "Expected a condition on the one-letter names of lhs, like isString x && x != y, with "
    <> T.intercalate ", " (Map.keys predicates)

-- | Whether the condition holds for the code the names stand for, if it's one.
holds :: Source -> Map Text Expr -> Expr -> Maybe Bool
holds src codes = \case
  Not e -> not <$> holds src codes e
  Binary "&&" a b -> (&&) <$> holds src codes a <*> holds src codes b
  Binary "||" a b -> (||) <$> holds src codes a <*> holds src codes b
  Equal a b -> same src <$> code' a <*> code' b
  NotEqual a b -> not <$> (same src <$> code' a <*> code' b)
  App (Sym what) x -> Map.lookup what predicates <*> pure src <*> code' x
  _ -> Nothing
  where
    code' = \case
      Sym name | isVariable name -> Map.lookup name codes
      _ -> Nothing

-- | What conditions can ask about code, which goes by how it's written.
predicates :: Map Text (Source -> Expr -> Bool)
predicates =
  fromList
    $ [("isAtom", const isAtom), ("isBool", const isBool), ("isNumber", isNumber), ("isPath", \src e -> nodeKind e `elem` [LitNode, SearchPathNode] && not (isNumber src e))]
    <> [ (name, \_ e -> nodeKind e `elem` kinds)
       | (name, kinds) <- [("isAttrs", [SetNode]), ("isFunction", [AbsNode]), ("isList", [ListNode]), ("isString", [StrNode, UriNode]), ("isVar", [VarNode])]
       ]
  where
    isNumber src e = nodeKind e == LitNode && not (T.any (== '/') (textOf src e.range))

-- | What to call a rule without a name.
guessName :: Code -> Maybe Code -> Text
guessName lhs rhs = unwords (maybe "Avoid" (const "Use") rhs : words (codeText (fromMaybe lhs rhs)))

-- * Matching

-- | What the one-letter names of a rule stand for in some code.
data Found = Found
  { codes :: Map Text (Expr, Set Text)
  -- ^ With the names that are bound around it in the code that was found.
  , params :: Map Text Text
  -- ^ The parameters of functions.
  , aliased :: Bool
  -- ^ Whether @map@ was taken for @builtins.map@, or the like.
  }

-- | How the code, of the source, is an instance of what the rule looks for.
instanceOf :: Pattern -> Source -> Expr -> Maybe Found
instanceOf p src e = find (\found -> maybe True ((== Just True) . holds src (fst <$> found.codes) . (.root)) p.side) (go mempty p.lhs.root e (Found mempty mempty False))
  where
    -- Every way it is, with the names bound around the code.
    go :: Set Text -> Expr -> Expr -> Found -> [Found]
    go around x y found = case (x.node, y.node) of
      (NVar name, _)
        | Just actual <- Map.lookup name found.params -> [found | isVar actual]
        | isVariable name -> case Map.lookup name found.codes of
            Just (before, _) -> [found | same src before y]
            Nothing -> [found{codes = Map.insert name (y, around) found.codes}]
        | name == "_" || isVar name -> [found]
        | isBuiltin name y -> [found{aliased = True}]
      (_, NVar name) | isBuiltin name x -> [found{aliased = True}]
      -- The x of x.c can be a.b.
      (NSelect a (Names path) other, NSelect _ (Names path') other')
        | path `isSuffixOf` path', Just b <- selects src y !!? (length path' - length path) -> pairs (a : toList other) (b : toList other') found
      (NAbs (Param name) body, NAbs (Param actual) body')
        | isVariable name, Map.findWithDefault actual name found.params == actual -> inner body body' found{params = Map.insert name actual found.params}
      _
        | nodeKind x /= nodeKind y -> []
        | nodeKind x `elem` bindingNodes, isRec x == isRec y -> bindings (bindingsOf x) (bindingsOf y) found >>= pairs (bodyOf x) (bodyOf y)
        | shape p.lhs.source x == shape src y -> pairs (children x) (children y) found
        | otherwise -> []
      where
        isVar name = case y.node of
          NVar name' -> name == name'
          _ -> False
        inner = go (around <> Set.fromList (namesBoundBy y))
        pairs xs ys f = [f' | length xs == length ys, f' <- foldlM (\f'' (a, b) -> inner a b f'') f (zip xs ys)]
        -- In any order. _ = _; stands for the ones that are left.
        bindings xs ys f = case partition isRest xs of
          (rest, []) -> [f | null ys || not (null rest)]
          (rest, b : bs) ->
            [ f''
            | (before, b' : after) <- zip (inits ys) (tails ys)
            , writtenAround False p.lhs.source (bindingRange b) (toList b) == writtenAround False src (bindingRange b') (toList b')
            , f' <- pairs (toList b) (toList b') f
            , f'' <- bindings (rest <> bs) (before <> after) f'
            ]
    isBuiltin name = \case
      Select (Sym "builtins") [name'] -> name == name' && name `Set.member` alwaysInScope
      _ -> False
    isRec e' = case e'.node of
      NSet r _ -> r
      _ -> False
    bodyOf e' = case e'.node of
      NLet _ body -> [body]
      _ -> []

-- | @_ = _;@
isRest :: Binding -> Bool
isRest = \case
  Bind ["_"] (Sym "_") -> True
  _ -> False

-- | Whether the nodes are the same code, but for whitespace, comments and parentheses.
same :: Source -> Expr -> Expr -> Bool
same src a b = shape src a == shape src b && and (zipWith (same src) (children a) (children b))

-- | What's written in the node around the ones in it, and its kind.
shape :: Source -> Expr -> (NodeKind, [Text])
shape src e = (nodeKind e, writtenAround (nodeKind e `elem` [StrNode, LitNode]) src e.range (children e))

-- | What's written in the place around the nodes, which are in it. Exactly, or without whitespace and comments.
writtenAround :: Bool -> Source -> Range -> [Expr] -> [Text]
writtenAround exactly src r inner = zipWith written (r.begin : map (.extent.end) inner) (map (.extent.begin) inner <> [r.end])
  where
    written begin end
      -- A quoted name can have a # in it, which isn't a comment.
      | exactly || "\"" `T.isInfixOf` tokens = T.strip (textOf src (Range begin end))
      | otherwise = tokens
      where
        tokens = foldl' separate "" (map (textOf src) (codeRuns src (Range begin end)))
    separate a b = if any (isWord . snd) (T.unsnoc a) && any (isWord . fst) (T.uncons b) then a <> " " <> b else a <> b
    isWord c = isAlphaNum c || c == '_'

textOf :: Source -> Range -> Text
textOf src r = slice src r.begin r.end

-- | What a select starts with, like the @a@, @a.b@ and @a.b.c@ of @a.b.c.d@.
selects :: Source -> Expr -> [Expr]
selects src e = case e.node of
  NSelect x (Names path) _ ->
    x
      : [ Expr{range = r, extent = r, node = NSelect x (Names names) Nothing}
        | (names, end) <- drop 1 (zip (inits path) (scanl after x.extent.end path))
        , length names < length path
        , let r = Range x.extent.begin end
        ]
  _ -> []
  where
    -- Past the dot and the name.
    after offset name = skipTrivia src (skipTrivia src offset + 1) + byteLength name

-- * Checking

-- | The check that finds what the rule looks for.
ruleCheck :: Text -> Pattern -> Check
ruleCheck name p = Check name kinds $ \e -> do
  src <- askSource
  let search action parts = forEach (take 1 [(part, found) | part <- parts, Just found <- [instanceOf p src part]]) $ \(part, found) -> do
        rebound <- anyM isBound ("builtins" : filter (`Set.member` alwaysInScope) (freeNames p.lhs))
        guard (not (found.aliased && rebound))
        action part found
  search (\part found -> maybe (report part why) (write src e part found) p.rhs) (e : if kind == SelectNode then reverse (drop 1 (selects src e)) else [])
  -- An inherited name is a variable or a select too.
  forEach [(place, maybe (NVar attr) (\x -> NSelect x (Names [attr]) Nothing) scope) | Inherit scope names _ <- bindingsOf e, (attr, place) <- names]
    $ \(place, node) -> search (\part _ -> report part why) [Expr{range = place, extent = place, node}]
  where
    kind = nodeKind p.lhs.root
    kinds = if kind `elem` [VarNode, SelectNode] then VarNode : SelectNode : bindingNodes else [kind]
    why = fromMaybe (maybe (code (codeText p.lhs) <> " is to be avoided") (\rhs -> "Write " <> code (codeText rhs) <> " instead") p.rhs) p.note
    write src e part found rhs = do
      let new = instantiate src rhs found
          (globals, names) = partition (`Set.member` Set.insert "builtins" alwaysInScope) [name' | name' <- freeNames rhs, not (isVariable name'), name' `notElem` freeNames p.lhs]
      guard (not new.lost)
      shadowed <- anyM (inScope part) globals
      if new.unclear
        then report part why
        else
          (if part.range == e.range then id else placedIn 0)
            . fixOnlyIf (not shadowed)
            . usingNames part names
            $ rewrite part new.kept new.binds new.text why

-- | What the other side of a rule becomes.
data Instance = Instance
  { lost :: Bool
  -- ^ It isn't an instance after all, as code uses a parameter that's gone.
  , unclear :: Bool
  -- ^ A name in the code would mean something else.
  , kept :: [Range]
  -- ^ The code that's in it.
  , binds :: Precedence
  , text :: Text
  }

-- | Writes out the code with what its names stand for.
instantiate :: Source -> Code -> Found -> Instance
instantiate src rhs found =
  Instance
    { lost = or [[x] `useAny` (Set.intersection params before `Set.difference` now) | (_, x, before, now) <- used]
    , unclear = or [[x] `useAny` ((before `Set.difference` now) <> (now `Set.difference` before)) | (_, x, before, now) <- used]
    , kept = nubOrdOn (.begin) [x.range | (_, x, _, _) <- used]
    , binds = precedence (case used of [(site, x, _, _)] | site.place.range == rhs.root.range -> x; _ -> rhs.root)
    , text = applyEdits (codeText rhs) (map fill used <> renames)
    }
  where
    params = Set.fromList (Map.elems found.params)
    actual name = Map.findWithDefault name name found.params
    -- With the names bound around the code before and now.
    used = [(site, x, before, Set.map actual site.around) | site <- sites rhs, site.name `Set.notMember` site.around, Just (x, before) <- [Map.lookup site.name found.codes]]
    fill (site, x, _, _) =
      let written = textOf src x.range
       in at site.place.range (if hasParens site.place || precedence x <= site.limit then written else "(" <> written <> ")")
    -- Parameters keep the names they have in the code.
    renames =
      [at r (actual name) | (name, r) <- places, Map.member name found.params]
    places =
      [(site.name, site.place.range) | site <- sites rhs, site.name `Set.member` site.around]
        <> [(name, Range e.range.begin (e.range.begin + byteLength name)) | e@(Lambda name _) <- universe rhs.root]
    at r = Edit (r.begin - rhs.root.range.begin) (r.end - rhs.root.range.begin)
