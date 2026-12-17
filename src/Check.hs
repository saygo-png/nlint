{-# LANGUAGE RoleAnnotations #-}

-- | What checks are written with. A check looks at one node of a file at a time
-- and suggests changes to it. A failed match or 'guard' just means no idea.
module Check (
  -- * Checks
  Check (..),
  Lint,
  forEach,

  -- * Ideas
  suggest,
  replace,
  delete,
  unwrap,
  report,
  fixOnlyIf,
  withoutFix,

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
  hasParens,
  sourceOf,

  -- * Running
  Context,
  context,
  runChecks,
) where

import Data.Char (isSpace)
import Data.Set qualified as Set
import Data.Text qualified as T
import Fix (applyEdits)
import Idea
import Nix (Binding (..), NExprLoc, NSourcePos (..), SrcSpan (..))
import Nix.Utils (Path)
import Relude hiding (span)
import Source
import Syntax

-- | A named check.
data Check = Check
  { name :: Text
  -- ^ What its ideas give as their hint, e.g. @\"negatedBool\"@.
  , visit :: NExprLoc -> Lint ()
  -- ^ Runs on every node of the file.
  }

type role Lint nominal

-- | What checks run in. It reads the file and collects ideas,
-- and failing, with a failed match or 'guard', means no idea.
newtype Lint a = Lint (ReaderT Env (MaybeT (State [Idea])) a)
  deriving newtype (Functor, Applicative, Monad, Alternative, MonadFail)

-- | What a check runs with.
data Env = Env
  { context :: Context
  , check :: Text
  -- ^ The name of the check.
  , fixing :: Bool
  -- ^ Whether its ideas get their fixes, see 'fixOnlyIf'.
  }

-- | What checks know about the whole file.
data Context = Context
  { source :: Source
  , bound :: Set Text
  -- ^ Every name bound anywhere in the file, see 'boundNames'.
  , file :: Path
  -- ^ The file's name, for the positions of ideas.
  }

-- | What checks know about the file, from its text and syntax tree.
context :: Text -> NExprLoc -> Context
context text ast = Context{source = mkSource text, bound = boundNames ast, file = (spanOf ast).getSpanBegin.getSourceName}

-- | The ideas of the checks about one node.
runChecks :: Context -> [Check] -> NExprLoc -> [Idea]
runChecks ctx checks e = concatMap run checks
  where
    run c =
      let Lint m = attempt (c.visit e)
       in reverse (execState (runMaybeT (runReaderT m Env{context = ctx, check = c.name, fixing = True})) [])

-- | Runs the action, and carries on if it fails.
attempt :: Lint () -> Lint ()
attempt m = m <|> pass

-- | Runs the action for each item. One that fails a match or 'guard' doesn't stop the others.
forEach :: [a] -> (a -> Lint ()) -> Lint ()
forEach items f = for_ items (attempt . f)

-- * Ideas

-- | Suggests the changes to the target. Without changes, or when they can't be made, it's only reported.
suggest :: (Located a) => a -> Text -> [Change] -> Lint ()
suggest target why changes = attempt $ do
  r <- range target
  edits <- optional (concat <$> traverse (\(Change c) -> c) changes)
  emit r why edits

-- | Suggests writing the target as the text.
replace :: (Located a) => a -> Text -> Text -> Lint ()
replace target new why = suggest target why [target `becomes` new]

-- | Suggests removing the target.
delete :: (Located a) => a -> Text -> Lint ()
delete target why = suggest target why [remove target]

-- | Suggests writing the outer node as the inner one, as it's written.
-- Comments in the rest of the outer node stay, so that should only be keywords and brackets.
unwrap :: NExprLoc -> NExprLoc -> Text -> Lint ()
unwrap outer inner why = suggest outer why [removeKeepingComments (outer `upTo` inner), removeKeepingComments (afterEnd inner outer)]
  where
    afterEnd a b = Range <$> ((.end) <$> extent a) <*> ((.end) <$> range b)

-- | Reports the target, without a suggestion.
report :: (Located a) => a -> Text -> Lint ()
report target why = attempt $ do
  r <- range target
  emit r why Nothing

-- | Only reports the ideas inside, unless the condition holds. For fixes that could change what the code means.
fixOnlyIf :: Bool -> Lint a -> Lint a
fixOnlyIf ok (Lint m) = Lint (local (\env -> env{fixing = env.fixing && ok}) m)

-- | Only reports the ideas inside.
withoutFix :: Lint a -> Lint a
withoutFix = fixOnlyIf False

-- | Adds an idea about the range, with its edits if it has any.
emit :: Range -> Text -> Maybe [Edit] -> Lint ()
emit target why edits = do
  env <- Lint ask
  let src = env.context.source
      -- From and to cover what the edits touch, even past the target.
      r = foldl' (\acc e -> Range (min acc.begin e.begin) (max acc.end e.end)) target (fold edits)
      local' e = Edit (e.begin - r.begin) (e.end - r.begin) e.replacement
  span <- SrcSpan <$> position r.begin <*> position r.end
  let idea =
        Idea
          { severity = Hint
          , hint = env.check
          , span
          , from = slice src r.begin r.end
          , to = applyEdits (slice src r.begin r.end) . map local' <$> edits
          , why
          , edits = if env.fixing then filter (not . noop) (fold edits) else []
          }
  Lint (lift (lift (modify' (idea :))))
  where
    -- A fix that changes nothing would be applied forever.
    noop e = e.begin == e.end && T.null e.replacement

-- * Changes

-- | Part of a fix. It may fail when the source isn't as expected, and then there's no fix.
newtype Change = Change (Lint [Edit])

-- | Writes the target as the text.
becomes :: (Located a) => a -> Text -> Change
becomes target new = Change $ do
  r <- range target
  pure [Edit r.begin r.end new]

-- | Removes the target.
remove :: (Located a) => a -> Change
remove target = target `becomes` ""

-- | Puts the text before the target, outside its parentheses.
insertBefore :: (Located a) => a -> Text -> Change
insertBefore target text = Change $ do
  r <- extent target
  pure [Edit r.begin r.begin text]

-- | Puts the text after the target, outside its parentheses.
insertAfter :: (Located a) => a -> Text -> Change
insertAfter target text = Change $ do
  r <- extent target
  pure [Edit r.end r.end text]

-- | Removes the parentheses around the node, with a space where the tokens
-- either side would run together. Fails if there's a comment in them.
removeParens :: NExprLoc -> Change
removeParens e = Change $ do
  inner <- range e
  outer <- extent e
  src <- askSource
  let only c t = T.all (\x -> isSpace x || x == c) t
      before = if outer.begin == 0 then "" else slice src (outer.begin - 1) outer.begin
      after = slice src outer.end (outer.end + 1)
      -- Like @f(x)@, which would become @fx@.
      gap separators t = if T.null t || T.any (\c -> isSpace c || c `elem` separators) t then "" else " "
  guard (inner /= outer && only '(' (slice src outer.begin inner.begin) && only ')' (slice src inner.end outer.end))
  pure [Edit outer.begin inner.begin (gap ("([{=:;!," :: String) before), Edit inner.end outer.end (gap (")]};,." :: String) after)]

-- | Removes the code in the target but not the comments.
removeKeepingComments :: (Located a) => a -> Change
removeKeepingComments target = Change $ do
  r <- range target
  src <- askSource
  let code = codeRuns src r
      gaps = zip (r.begin : map (.end) code) (map (.begin) code <> [r.end])
  pure
    $ if T.all isSpace (T.concat [slice src a b | (a, b) <- gaps])
      then [Edit r.begin r.end ""]
      else [Edit c.begin c.end "" | c <- code]

-- | The stretches of code between the whitespace and comments.
codeRuns :: Source -> Range -> [Range]
codeRuns src r = go (skipTrivia src r.begin)
  where
    go i
      | i >= r.end = []
      | otherwise = let j = min r.end (i + max 1 (codeLength (T.drop i src.text))) in Range i j : go (skipTrivia src j)
    codeLength t = case T.uncons t of
      Just (c, rest) | not (isSpace c || c == '#' || "/*" `T.isPrefixOf` t) -> 1 + codeLength rest
      _ -> 0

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
instance Located NExprLoc where
  extent = written
  range e = do
    src <- askSource
    childStarts <- traverse (fmap (.begin) . written) (toList (node e))
    let
      -- `(a) + (b)` starts and ends with parentheses too, but its first child starts with it.
      insideParens r
        | slice src r.begin (r.begin + 1) == "("
        , slice src (r.end - 1) r.end == ")"
        , r.begin `notElem` childStarts =
            insideParens (trimmed src (Range (r.begin + 1) (r.end - 1)))
        | otherwise = r
    insideParens <$> written e

-- | The node as written, with its parentheses. hnix includes them in the node,
-- and the whitespace at the end of the file in the top node.
written :: NExprLoc -> Lint Range
written e = do
  src <- askSource
  trimmed src <$> spanRange (spanOf e)

-- | The range without the whitespace at its start and end.
trimmed :: Source -> Range -> Range
trimmed src r =
  let text = slice src r.begin r.end
      leading = T.length (T.takeWhile isSpace text)
   in Range (r.begin + leading) (r.begin + T.length (T.dropWhileEnd isSpace text))

-- | A place that has to be looked for, like 'tokenAt'.
instance (Located a) => Located (Lint a) where
  range = (>>= range)
  extent = (>>= extent)

-- | The whole binding, @;@ included.
instance Located (Binding NExprLoc) where
  range = \case
    NamedVar _ value keyBegin -> do
      begin <- offset keyBegin
      semicolon <- tokenAfter value ";"
      pure (Range begin semicolon.end)
    -- hnix only gives where the `inherit` keyword ends.
    Inherit scope _ keywordEnd -> do
      afterKeyword <- offset keywordEnd
      inherit <- tokenAt (Range (afterKeyword - T.length "inherit") afterKeyword) "inherit"
      semicolon <- tokenAfter (maybe (range inherit) extent scope) ";"
      pure (Range inherit.begin semicolon.end)

-- | The token the target starts with, which has to be the text.
tokenAt :: (Located a) => a -> Text -> Lint Range
tokenAt target token = do
  r <- range target
  token' (max 0 r.begin) token

-- | The next token after the target, which has to be the text.
tokenAfter :: (Located a) => a -> Text -> Lint Range
tokenAfter target token = do
  r <- extent target
  src <- askSource
  token' (skipTrivia src r.end) token

-- | The token at the offset, which has to be the text.
token' :: Int -> Text -> Lint Range
token' begin token = do
  src <- askSource
  let r = Range begin (begin + T.length token)
  guard (slice src r.begin r.end == token)
  pure r

-- | From the start of one to the end of the other, which is inside it or after it.
through :: (Located a, Located b) => a -> b -> Lint Range
through a b = Range <$> ((.begin) <$> range a) <*> ((.end) <$> extent b)

-- | From the start of one to the start of the other, which is inside it or after it.
upTo :: (Located a, Located b) => a -> b -> Lint Range
upTo a b = Range <$> ((.begin) <$> range a) <*> ((.begin) <$> extent b)

-- | The formal of a lambda like @{ a, b ? 1 }: body@, with its default and a comma, for removing it.
formal :: NExprLoc -> Text -> Lint Range
formal lambda name = do
  (formals, pat) <- setPatternOf lambda
  Just (_, r) <- pure (find ((== name) . fst) (zip formals pat.removals))
  pure r

-- | The @args\@@ or @\@args@ of a lambda like @args\@{ a }: body@.
argsPattern :: NExprLoc -> Lint Range
argsPattern lambda = do
  (_, pat) <- setPatternOf lambda
  Just r <- pure pat.args
  pure r

-- | The parameters of a lambda like @args\@{ a, ... }: body@, without the @:@.
parameters :: NExprLoc -> Lint Range
parameters lambda = (.whole) . snd <$> setPatternOf lambda

setPatternOf :: NExprLoc -> Lint ([Text], SetPattern)
setPatternOf lambda = do
  SetLambda formals _ _ _ <- pure lambda
  start <- (.begin) <$> range lambda
  defaultEnds <- traverse (traverse (fmap (.end) . range) . snd) formals
  src <- askSource
  Just pat <- pure (setPattern src start (zip (map fst formals) defaultEnds))
  pure (map fst formals, pat)

-- * The file

-- | Whether the file binds the name anywhere.
isBound :: Text -> Lint Bool
isBound name = Lint (asks (Set.member name . (.context.bound)))

-- | Whether the node is written in parentheses.
hasParens :: NExprLoc -> Lint Bool
hasParens e = (/=) <$> range e <*> extent e

-- | The code of the target. For a node with its parentheses, use @sourceOf (extent e)@.
sourceOf :: (Located a) => a -> Lint Text
sourceOf target = do
  r <- range target
  src <- askSource
  pure (slice src r.begin r.end)

-- | The text of the file.
askSource :: Lint Source
askSource = Lint (asks (.context.source))

-- | The offset of a position. Fails if it isn't in the file.
offset :: NSourcePos -> Lint Int
offset pos = do
  src <- askSource
  Just o <- pure (posToOffset src pos)
  pure o

-- | The position of an offset. Fails if it isn't in the file.
position :: Int -> Lint NSourcePos
position o = do
  src <- askSource
  name <- Lint (asks (.context.file))
  Just pos <- pure (offsetToPos src name o)
  pure pos

-- | The offsets a span starts and ends at.
spanRange :: SrcSpan -> Lint Range
spanRange span = Range <$> offset span.getSpanBegin <*> offset span.getSpanEnd
