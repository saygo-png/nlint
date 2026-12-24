{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE UnboxedTuples #-}

-- | What checks are written with. A check looks at one node of a file at a time, of the kinds it names,
-- and suggests changes to it. A failed match or 'guard' just means no idea.
module Check (
  -- * Checks
  Check (..),
  Lint,
  forEach,

  -- * Ideas
  suggest,
  replace,
  rewrite,
  placedIn,
  delete,
  unwrap,
  report,
  fixOnlyIf,
  withoutFix,
  usingNames,

  -- * Changes
  Change,
  becomes,
  remove,
  insertBefore,
  insertAfter,
  removeKeepingComments,
  removeParens,

  -- * Places
  Located (..),
  Range,
  tokenAt,
  tokenAfter,
  through,
  upTo,
  formal,
  argsPattern,
  parameters,

  -- * The file
  isBound,
  isDefined,
  inScope,
  isRoot,
  hasParens,
  sourceOf,
  askSource,
  codeRuns,

  -- * Helpers
  atomCode,
  operand,
  sameCode,
  builtin,
  alwaysInScope,
  code,

  -- * Running
  Context,
  context,
  ChecksByKind,
  byKind,
  runChecks,
) where

import Control.Monad (ap, liftM)
import Data.Array (Array, listArray, (!))
import Data.Char (isSpace)
import Data.Set qualified as Set
import Data.Text qualified as T
import Fix (applyEdits)
import GHC.Exts (oneShot)
import Idea
import Relude hiding (universe)
import Source
import Syntax

-- | A named check.
data Check = Check
  { name :: Text
  -- ^ What its ideas give as their hint, e.g. @\"negatedBool\"@.
  , nodes :: [NodeKind]
  -- ^ The kinds of node it looks at. It never sees the others, so none may be missing.
  , visit :: Expr -> Lint ()
  -- ^ Runs on every node of those kinds in the file.
  }

type role Lint nominal

-- | What checks run in. It reads the file and collects ideas, the last one first,
-- and failing, with a failed match or 'guard', means no idea.
--
-- It's a @ReaderT Env (MaybeT (State [Idea]))@, written out: every check runs on every node,
-- mostly to fail or pass right away, which this does without allocating.
newtype Lint a = MkLint (Env -> [Idea] -> (# Maybe a, [Idea] #))

-- | The function of a 'Lint'. Made with it, GHC knows that it's called with everything at once.
pattern Lint :: (Env -> [Idea] -> (# Maybe a, [Idea] #)) -> Lint a
pattern Lint f <- MkLint f
  where
    Lint f = MkLint (oneShot (\env -> oneShot (\ideas -> f env ideas)))

{-# COMPLETE Lint #-}

instance Functor Lint where
  fmap = liftM

instance Applicative Lint where
  pure a = Lint $ \_ ideas -> (# Just a, ideas #)
  (<*>) = ap

instance Monad Lint where
  Lint m >>= f = Lint $ \env ideas -> case m env ideas of
    (# Just a, ideas' #) -> let Lint next = f a in next env ideas'
    (# Nothing, ideas' #) -> (# Nothing, ideas' #)

-- | The first that doesn't fail. Ideas from before a failure are kept.
instance Alternative Lint where
  empty = Lint $ \_ ideas -> (# Nothing, ideas #)
  Lint a <|> Lint b = Lint $ \env ideas -> case a env ideas of
    (# Nothing, ideas' #) -> b env ideas'
    found -> found

instance MonadFail Lint where
  fail _ = empty

-- | Something about the file or the node being visited.
asking :: (Env -> a) -> Lint a
asking f = Lint $ \env ideas -> (# Just (f env), ideas #)

-- | What a check runs with.
data Env = Env
  { context :: Context
  , fixing :: Bool
  -- ^ Whether its ideas get their fixes, see 'fixOnlyIf'.
  , usesNames :: Bool
  -- ^ Whether the fixes use names from around the node, see 'usingNames'.
  , limit :: Precedence
  -- ^ The loosest the node can bind without needing parentheses, see 'overPlaced'.
  }

-- | What checks know about the whole file.
data Context = Context
  { source :: Source
  , bound :: ~[Text]
  -- ^ Every name bound anywhere in the file, see 'boundNames'.
  , defined :: ~[Text]
  -- ^ Every name a binding anywhere in the file defines, in sets too.
  -- Few checks get as far as asking for either, so making a set of them takes longer than searching them.
  , root :: Expr
  -- ^ The file's expression.
  }

-- | What checks know about the file, from its source and syntax tree.
context :: Source -> Expr -> Context
context source ast =
  Context
    { source
    , bound = boundNames ast
    , defined = overNodes (\found e -> foldl' (flip (:)) found (listBindingNames (bindingsOf e))) [] ast
    , root = ast
    }

-- | The checks to run on each kind of node, with how severe their ideas are.
type ChecksByKind = Array NodeKind [(Check, Severity)]

-- | Sorts the checks by the kinds of node they look at.
byKind :: [(Check, Severity)] -> ChecksByKind
byKind checks = listArray (minBound, maxBound) [[c | c@(check, _) <- checks, kind `elem` check.nodes] | kind <- [minBound ..]]

-- | Puts the ideas of the checks about one node before the ones found so far, the last one first.
-- The precedence is the one 'overPlaced' gives with the node, and the ideas are as severe as given with each check.
runChecks :: Context -> ChecksByKind -> [Idea] -> Precedence -> Expr -> [Idea]
runChecks ctx checks found limit e = go found (checks ! nodeKind e)
  where
    env = Env{context = ctx, fixing = True, usesNames = False, limit}
    go !before = \case
      [] -> before
      (c, severity) : rest ->
        let Lint m = c.visit e
         in case m env [] of
              (# _, [] #) -> go before rest
              (# _, ideas #) -> go (foldr (\i later -> i{hint = c.name, severity} : later) before ideas) rest

-- | Runs the action, and carries on if it fails.
attempt :: Lint () -> Lint ()
attempt m = m <|> pass

-- | Runs the action for each item. One that fails a match or 'guard' doesn't stop the others.
--
-- > forEach (bindingsOf e) $ \binding -> do
-- >   Bind [name] _ <- pure binding  -- skips bindings like a.b = 1;
forEach :: [a] -> (a -> Lint ()) -> Lint ()
forEach items f = for_ items (attempt . f)

-- * Ideas

-- | Suggests the changes to the target. Without changes, or when they can't be made, it's only reported.
--
-- > suggest (e `upTo` body) why [remove (e `upTo` letIn), insertBefore body "x: "]
--
-- > x: let a = 1; in a   -->   let a = 1; in x: a
suggest :: (Located a) => a -> Text -> [Change] -> Lint ()
suggest target why changes = attempt $ do
  r <- range target
  edits <- optional (concat <$> traverse (\(Change c) -> c) changes)
  emit r why edits

-- | Suggests writing the target as the text.
--
-- > replace e "false" why
--
-- > !true   -->   false
replace :: (Located a) => a -> Text -> Text -> Lint ()
replace target new why = suggest target why [target `becomes` new]

-- | Suggests writing the node being visited as code of another precedence, in parentheses if it needs them there.
-- The ranges are of the code that is in the new code too. It's not fixed if that would lose a comment between them.
--
-- > rewrite e [x.range, y.range] (precedenceOf "==") (xCode <> " == " <> yCode) why
--
-- > builtins.elem x [ y ]    -->   x == y
-- > !builtins.elem x [ y ]   -->   !(x == y)
rewrite :: Expr -> [Range] -> Precedence -> Text -> Text -> Lint ()
rewrite e kept binds new why = do
  limit <- asking (.limit)
  src <- askSource
  let ranges = sortOn (.begin) kept
      between = zipWith (slice src) (e.range.begin : map (.end) ranges) (map (.begin) ranges <> [e.range.end])
      -- A string with these in it counts as one too, which only leaves out a fix.
      commented = any (\t -> "#" `T.isInfixOf` t || "/*" `T.isInfixOf` t) between
  fixOnlyIf (not commented) $ replace e (if binds <= limit || hasParens e then new else "(" <> new <> ")") why

-- | Runs the action as if the node being visited were in a place that takes this precedence,
-- for a 'rewrite' of only a part of it.
--
-- > placedIn 0 $ rewrite part ...  -- part is the a.b of a.b.c
placedIn :: Precedence -> Lint a -> Lint a
placedIn limit (Lint m) = Lint $ \env -> m env{limit}

-- | Suggests removing the target.
--
-- > delete binding why  -- the binding of x
--
-- > let x = 1; y = 2; in y   -->   let y = 2; in y
delete :: (Located a) => a -> Text -> Lint ()
delete target why = suggest target why [remove target]

-- | Suggests writing the outer node as the inner one, as it's written.
-- Comments in the rest of the outer node stay, so that should only be keywords and brackets.
--
-- > unwrap e body why  -- e is the let, body the f x
--
-- > let in /* note */ f x   -->   /* note */ f x
unwrap :: Expr -> Expr -> Text -> Lint ()
unwrap outer inner why = suggest outer why [removeKeepingComments (outer `upTo` inner), removeKeepingComments (afterEnd inner outer)]
  where
    afterEnd a b = Range . ((.end)) <$> extent a <*> ((.end) <$> range b)

-- | Reports the target, without a suggestion.
--
-- > report e why  -- e is x: f x, which stays as it is
report :: (Located a) => a -> Text -> Lint ()
report target why = attempt $ do
  r <- range target
  emit r why Nothing

-- | Only reports the ideas inside, unless the condition holds. For fixes that could change what the code means.
--
-- > fixOnlyIf (not shadowed) $ replace e name why
--
-- > builtins.map          -->   map
-- > map: builtins.map     -->   map: builtins.map, only reported
fixOnlyIf :: Bool -> Lint a -> Lint a
fixOnlyIf ok (Lint m) = Lint $ \env -> m env{fixing = env.fixing && ok}

-- | For fixes that write the names in place of the node. Only reports the ideas inside, unless the names are 'inScope'.
--
-- > usingNames e ["lib"] $ replace e "lib.optional c x" why
--
-- > { lib }: if c then [ x ] else [ ]   -->   { lib }: lib.optional c x
usingNames :: Expr -> [Text] -> Lint a -> Lint a
usingNames _ [] m = m
usingNames e names m = do
  there <- allM (inScope e) names
  let Lint f = fixOnlyIf there m
  Lint $ \env -> f env{usesNames = True}

-- | Only reports the ideas inside.
--
-- > withoutFix $ unwrap e f why  -- x: f x is only reported
withoutFix :: Lint a -> Lint a
withoutFix = fixOnlyIf False

-- | Adds an idea about the range, with its edits if it has any.
emit :: Range -> Text -> Maybe [Edit] -> Lint ()
emit target why edits = do
  env <- asking id
  let src = env.context.source
      -- From and to cover what the edits touch, even past the target.
      r = foldl' (\acc e -> Range (min acc.begin e.begin) (max acc.end e.end)) target (fold edits)
      local' e = Edit (e.begin - r.begin) (e.end - r.begin) e.replacement
  let idea =
        Idea
          { -- 'runChecks' knows which check it is.
            hint = ""
          , severity = Hint
          , begin = position src r.begin
          , end = position src r.end
          , from = slice src r.begin r.end
          , to = applyEdits (slice src r.begin r.end) . map local' <$> edits
          , why
          , edits = if env.fixing then filter (not . noop) (fold edits) else []
          , addsNames = env.usesNames
          }
  Lint $ \_ ideas -> (# Just (), idea : ideas #)
  where
    -- A fix that changes nothing would be applied forever.
    noop e = e.begin == e.end && T.null e.replacement

-- * Changes

-- | Part of a fix. It may fail when the source isn't as expected, and then there's no fix.
newtype Change = Change (Lint [Edit])

-- | Writes the target as the text.
--
-- > tokenAt e "let" `becomes` "rec"
--
-- > let { body = 1; }   -->   rec { body = 1; }
becomes :: (Located a) => a -> Text -> Change
becomes target new = Change $ do
  r <- range target
  pure [Edit r.begin r.end new]

-- | Removes the target.
--
-- > remove (formal e "b")
--
-- > { a, b, ... }: a   -->   { a, ... }: a
remove :: (Located a) => a -> Change
remove target = target `becomes` ""

-- | Puts the text before the target, outside its parentheses.
--
-- > insertBefore body "x: "  -- body is the a
--
-- > let a = 1; in a   -->   let a = 1; in x: a
insertBefore :: (Located a) => a -> Text -> Change
insertBefore target text = Change $ do
  r <- extent target
  pure [Edit r.begin r.begin text]

-- | Puts the text after the target, outside its parentheses.
--
-- > insertAfter e ".body"
--
-- > rec { body = 1; }   -->   rec { body = 1; }.body
insertAfter :: (Located a) => a -> Text -> Change
insertAfter target text = Change $ do
  r <- extent target
  pure [Edit r.end r.end text]

-- | Removes the parentheses around the node, with a space where the tokens
-- either side would run together. Comments in them stay.
--
-- > removeParens x
--
-- > f (x)              -->   f x
-- > f(x)               -->   f x
-- > f (/* note */ x)   -->   f /* note */ x
removeParens :: Expr -> Change
removeParens e = Change $ do
  guard (hasParens e)
  src <- askSource
  let inner = e.range
      outer = e.extent
      before = if outer.begin == 0 then "" else slice src (outer.begin - 1) outer.begin
      after = slice src outer.end (outer.end + 1)
      -- Like @f(x)@, which would become @fx@, and @x:(y)@, which would become the URL @x:y@.
      gap separators t = if T.null t || T.any (\c -> isSpace c || c `elem` separators) t then "" else " "
      side r separators neighbour
        | T.all (\c -> isSpace c || c `elem` ("()" :: String)) (slice src r.begin r.end) = [Edit r.begin r.end (gap separators neighbour)]
        | otherwise = [Edit c.begin c.end "" | c <- codeRuns src r]
  pure (side (Range outer.begin inner.begin) ("([{=;!," :: String) before <> side (Range inner.end outer.end) ")]};,." after)

-- | Removes the code in the target but not the comments.
--
-- > removeKeepingComments inLet  -- the in let between the two lets
--
-- > let a = 1; in let b = 2; in a + b   -->   let a = 1; b = 2; in a + b
-- > let a = 1; in /* b */ let b = 2; in a + b   -->   let a = 1; /* b */ b = 2; in a + b
removeKeepingComments :: (Located a) => a -> Change
removeKeepingComments target = Change $ do
  r <- range target
  src <- askSource
  let runs = codeRuns src r
      gaps = zip (r.begin : map (.end) runs) (map (.begin) runs <> [r.end])
      -- Code with only whitespace between it goes together, like @[ ]@, so tidying removes its line.
      merge = \case
        a : b : rest | T.all isSpace (slice src a.end b.begin) -> merge (Range a.begin b.end : rest)
        a : rest -> a : merge rest
        [] -> []
  pure
    $ if T.all isSpace (T.concat [slice src a b | (a, b) <- gaps])
      then [Edit r.begin r.end ""]
      else [Edit c.begin c.end "" | c <- merge runs]

-- | The stretches of code between the whitespace and comments.
codeRuns :: Source -> Range -> [Range]
codeRuns src r = go (skipTrivia src r.begin)
  where
    go i
      | i >= r.end = []
      | otherwise = let j = min r.end (i + max 1 (codeLength (slice src i r.end))) in Range i j : go (skipTrivia src j)
    -- Up to whitespace or a comment.
    codeLength = byteLength . fst . T.breakOn "/*" . T.takeWhile (\c -> not (isSpace c) && (c /= '#'))

-- * Places

-- | Things with a place in the source.
class Located a where
  -- | What replacing it replaces.
  range :: a -> Lint Range

  -- | Where it starts and ends for what's around it. A node's parentheses
  -- are part of its extent but not its range.
  extent :: a -> Lint Range
  extent = range

-- | A range is where it says.
instance Located Range where
  range = pure

-- | Replacing a node keeps its parentheses.
instance Located Expr where
  range e = pure e.range
  extent e = pure e.extent

-- | A place that has to be looked for, like 'tokenAt'.
instance (Located a) => Located (Lint a) where
  range = (>>= range)
  extent = (>>= extent)

-- | The whole binding, @;@ included.
instance Located Binding where
  range = pure . bindingRange

-- | The token the target starts with, which has to be the text.
--
-- > tokenAt e "rec"  -- the rec of rec { a = 1; }
tokenAt :: (Located a) => a -> Text -> Lint Range
tokenAt target token = do
  r <- range target
  token' (max 0 r.begin) token

-- | The next token after the target, which has to be the text.
--
-- > tokenAfter a "=="  -- the == of !(a == b), even with a comment before it
tokenAfter :: (Located a) => a -> Text -> Lint Range
tokenAfter target token = do
  r <- extent target
  src <- askSource
  token' (skipTrivia src r.end) token

-- | The token at the offset, which has to be the text.
token' :: Int -> Text -> Lint Range
token' begin token = do
  src <- askSource
  let r = Range begin (begin + byteLength token)
  guard (slice src r.begin r.end == token)
  pure r

-- | From the start of one to the end of the other, which is inside it or after it.
--
-- > tokenAfter lastBinding "in" `through` tokenAt inner "let"
--
-- > let a = 1; in let b = 2; in a + b   -- the in let
through :: (Located a, Located b) => a -> b -> Lint Range
through a b = (Range . ((.begin)) <$> range a) <*> ((.end) <$> extent b)

-- | From the start of one to the start of the other, which is inside it or after it.
--
-- > e `upTo` body  -- e is the lambda, body the a
--
-- > x: let a = 1; in a   -- x: let a = 1; in
upTo :: (Located a, Located b) => a -> b -> Lint Range
upTo a b = (Range . ((.begin)) <$> range a) <*> ((.begin) <$> extent b)

-- | The formal of a lambda like @{ a, b ? 1 }: body@, with its default and a comma, for removing it.
--
-- > formal e "b"
--
-- > { a, b ? 1, c }: a   -- b ? 1,
formal :: Expr -> Text -> Lint Range
formal lambda name = do
  NAbs (ParamSet ps) _ <- pure lambda.node
  Just f <- pure (find ((== name) . (.name)) ps.formals)
  pure f.removal

-- | The @args\@@ or @\@args@ of a lambda like @args\@{ a }: body@.
--
-- > argsPattern e
--
-- > args@{ a, ... }: a   -- args@
-- > { a, ... }@args: a   -- @args
argsPattern :: Expr -> Lint Range
argsPattern lambda = do
  NAbs (ParamSet SetParams{args = Just (_, r)}) _ <- pure lambda.node
  pure r

-- | The parameters of a lambda like @args\@{ a, ... }: body@, without the @:@.
--
-- > replace (parameters e) "_" why
--
-- > { ... }: 1   -->   _: 1
parameters :: Expr -> Lint Range
parameters lambda = do
  NAbs (ParamSet ps) _ <- pure lambda.node
  pure ps.whole

-- * The file

-- | Whether the file binds the name anywhere.
--
-- > isBound "map"  -- True in map: builtins.map
isBound :: Text -> Lint Bool
isBound name = asking (elem name . (.context.bound))

-- | Whether a binding anywhere in the file defines the name, in a set too.
--
-- > isDefined "optional"  -- True in nixpkgs' lib/lists.nix, which defines it
isDefined :: Text -> Lint Bool
isDefined name = asking (elem name . (.context.defined))

-- | Whether the name is sure to be there for code in place of the node: something around it binds it,
-- or the node takes it from there already. What a @with@ gives can't be known, so that doesn't count,
-- nor does being in the definition of the name itself.
--
-- > inScope e "lib"  -- True for the f x of { lib }: f x, but not of { f = { lib }: 1; b = f x; }
inScope :: Expr -> Text -> Lint Bool
inScope e name = asking $ \env -> fromMaybe False (bindingAround env.context.root e.range name) || (e `uses` name && not (any isWith (universe e)))
  where
    -- In the node, the name could come from one.
    isWith = \case
      With _ _ -> True
      _ -> False

-- | Whether the name is bound around the place, by the node or one inside it. It's nothing if it isn't,
-- and false if the innermost binding of it is what the place is in.
bindingAround :: Expr -> Range -> Text -> Maybe Bool
bindingAround root place name = go Nothing root
  where
    go found e = case find holdsPlace (children e) of
      Nothing -> found
      Just inner -> go (if name `elem` namesBoundBy e then Just (not (any holdsPlace (definitions e))) else found) inner
    holdsPlace e = e.extent.begin <= place.begin && place.end <= e.extent.end
    definitions e = case e.node of
      NAbs (ParamSet ps) _ -> [value | f <- ps.formals, f.name == name, Just value <- [f.defaultValue]]
      _ -> [value | NamedVar (Names (n : _)) value _ <- bindingsOf e, n == name]

-- | Whether the node is the file's expression.
--
-- > isRoot e  -- True for the { ... } of _: { ... }, if that's the whole file
isRoot :: Expr -> Lint Bool
isRoot e = asking ((== e.range) . (.context.root.range))

-- | Whether the node is written in parentheses.
--
-- > hasParens x  -- True for the x of f (x), and of f ((x))
hasParens :: Expr -> Bool
hasParens e = e.range /= e.extent

-- | The code of the target. For a node with its parentheses, use @sourceOf (extent e)@.
--
-- > sourceOf x            -- f y, for the x of g (f y)
-- > sourceOf (extent x)   -- (f y)
sourceOf :: (Located a) => a -> Lint Text
sourceOf target = do
  r <- range target
  src <- askSource
  pure (slice src r.begin r.end)

-- | The text of the file.
askSource :: Lint Source
askSource = asking (.context.source)

-- * Helpers

-- | The code of the node, in parentheses unless it's an atom.
--
-- > atomCode x  -- (f y) for the f y of !(f y), and x.y for x.y
atomCode :: Expr -> Lint Text
atomCode x = do
  xCode <- sourceOf x
  pure (if isAtom x then xCode else "(" <> xCode <> ")")

-- | The code of the node as part of something, in parentheses if it binds looser than fits there.
--
-- > operand (precedenceOf "&&") x  -- (a || b) for a || b, and a == b for a == b
operand :: Precedence -> Expr -> Lint Text
operand limit x = do
  xCode <- sourceOf x
  pure (if precedence x <= limit then xCode else "(" <> xCode <> ")")

-- | Whether the nodes are written the same.
sameCode :: Expr -> Expr -> Lint Bool
sameCode a b = (==) <$> sourceOf a <*> sourceOf b

-- | The name of @builtins.name@, unless the file binds @builtins@ to something else.
--
-- > "toPath" <- builtin e  -- for builtins.toPath
builtin :: Expr -> Lint Text
builtin e = do
  Select (Sym "builtins") [name] <- pure e
  rebound <- isBound "builtins"
  guard (not rebound)
  pure name

-- | The builtins Nix also puts in the global scope, as listed in
-- <https://github.com/NixOS/nix/blob/eea6d75783e10e6057a097af29741c9a47cbb7e0/doc/manual/source/language/builtins-prefix.md>.
alwaysInScope :: Set Text
alwaysInScope =
  Set.fromList
    . words
    $ "derivation derivationStrict abort baseNameOf break dirOf false fetchGit fetchMercurial fetchTarball \
      \fetchTree fromTOML import isNull map null placeholder removeAttrs scopedImport throw toString true"

-- | The text as Markdown code.
--
-- > code "rec"  -- `rec`
code :: Text -> Text
code t = "`" <> t <> "`"
