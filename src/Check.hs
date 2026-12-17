{-# LANGUAGE RoleAnnotations #-}

-- | What checks are written with. A check looks at one node of a file at a time
-- and suggests changes with 'replace', 'delete', 'unwrap' or 'report'.
-- The text it found, the fix and the check's name go into the idea by themselves.
module Check (
  Check (..),
  Lint,
  Located (..),
  replace,
  delete,
  unwrap,
  report,
  fixOnlyIf,
  isBound,
  sourceOf,
  Context,
  context,
  runChecks,
) where

import Data.Char (isSpace)
import Data.Set qualified as Set
import Data.Text qualified as T
import Idea
import Nix (Binding (..), NExprLoc, NSourcePos (..), SrcSpan (..))
import Relude hiding (span)
import Source
import Syntax

data Check = Check
  { name :: Text
  , visit :: NExprLoc -> Lint ()
  -- ^ Runs on every node of the file.
  }

type role Lint nominal

newtype Lint a = Lint (ReaderT Env (State [Idea]) a)
  deriving newtype (Functor, Applicative, Monad)

data Env = Env
  { context :: Context
  , check :: Text
  , fixing :: Bool
  }

-- | What checks know about the whole file.
data Context = Context
  { source :: Source
  , bound :: Set Text
  }

context :: Text -> NExprLoc -> Context
context text ast = Context{source = mkSource text, bound = boundNames ast}

-- | The ideas of the checks about one node.
runChecks :: Context -> [Check] -> NExprLoc -> [Idea]
runChecks ctx checks e = concatMap run checks
  where
    run c =
      let Lint m = c.visit e
       in reverse (execState (runReaderT m Env{context = ctx, check = c.name, fixing = True}) [])

-- | Things with a place in the source: nodes, bindings and spans.
class Located a where
  locate :: a -> Lint SrcSpan

instance Located SrcSpan where
  locate = pure

instance Located NExprLoc where
  locate = pure . spanOf

-- | From the start of the binding to the end of its value, or the `;` of an inherit.
instance Located (Binding NExprLoc) where
  locate = \case
    NamedVar _ value begin -> pure (SrcSpan begin (spanOf value).getSpanEnd)
    -- hnix only gives where the `inherit` keyword ends, so the rest is read from the source.
    Inherit scope _ keywordEnd -> do
      src <- askSource
      pure . fromMaybe (SrcSpan keywordEnd keywordEnd) $ do
        afterKeyword <- posToOffset src keywordEnd
        let begin = afterKeyword - T.length "inherit"
        guard (begin >= 0 && slice src begin afterKeyword == "inherit")
        afterScope <- maybe (Just afterKeyword) (posToOffset src . (.getSpanEnd) . spanOf) scope
        let semicolon = skipTrivia src afterScope
        guard (slice src semicolon (semicolon + 1) == ";")
        SrcSpan <$> offsetToPos src keywordEnd.getSourceName begin <*> offsetToPos src keywordEnd.getSourceName (semicolon + 1)

-- | Suggests writing the target as the text.
replace :: (Located a) => a -> Text -> Text -> Lint ()
replace target new why = do
  span <- locate target
  src <- askSource
  suggest span new why . maybeToList $ do
    (begin, end) <- offsets src span
    pure (Edit begin end new)

-- | Suggests removing the target.
delete :: (Located a) => a -> Text -> Lint ()
delete target = replace target ""

-- | Suggests writing the outer node as the inner one, as it's written.
-- Comments in the rest of the outer node stay, so that should only be keywords and brackets.
unwrap :: NExprLoc -> NExprLoc -> Text -> Lint ()
unwrap outer inner why = do
  src <- askSource
  to <- sourceOf inner
  suggest (spanOf outer) to why . fromMaybe [] $ do
    (outerBegin, outerEnd) <- offsets src (spanOf outer)
    (innerBegin, innerEnd) <- offsets src (spanOf inner)
    pure (removeKeepingComments src outerBegin innerBegin <> removeKeepingComments src innerEnd outerEnd)

-- | Reports the target without a fix.
report :: (Located a) => a -> Text -> Text -> Lint ()
report target to why = do
  span <- locate target
  suggest span to why []

-- | Fixes the suggestions inside only if the condition holds, else just reports them.
-- For when the fix could change what the code means.
fixOnlyIf :: Bool -> Lint a -> Lint a
fixOnlyIf ok (Lint m) = Lint (local (\env -> env{fixing = env.fixing && ok}) m)

-- | Whether the file binds the name anywhere.
isBound :: Text -> Lint Bool
isBound name = Lint (asks (Set.member name . (.context.bound)))

sourceOf :: (Located a) => a -> Lint Text
sourceOf target = do
  span <- locate target
  src <- askSource
  pure (fromMaybe "" (sliceSpan src span))

askSource :: Lint Source
askSource = Lint (asks (.context.source))

suggest :: SrcSpan -> Text -> Text -> [Edit] -> Lint ()
suggest span to why edits = do
  from <- sourceOf span
  Lint $ do
    env <- ask
    let idea =
          Idea
            { severity = Hint
            , hint = env.check
            , span
            , from
            , to
            , why
            , edits = if env.fixing then filter (not . noop) edits else []
            }
    modify' (idea :)
  where
    -- A fix that changes nothing would be applied forever.
    noop e = e.begin == e.end && T.null e.replacement

offsets :: Source -> SrcSpan -> Maybe (Int, Int)
offsets src span = (,) <$> posToOffset src span.getSpanBegin <*> posToOffset src span.getSpanEnd

-- | Removes the code from begin to end, but not the comments.
removeKeepingComments :: Source -> Int -> Int -> [Edit]
removeKeepingComments src begin end
  | T.all isSpace (T.concat [slice src a b | (a, b) <- gaps]) = [Edit begin end ""]
  | otherwise = [Edit a b "" | (a, b) <- code]
  where
    code = go (skipTrivia src begin)
    gaps = zip (begin : map snd code) (map fst code <> [end])
    go i
      | i >= end = []
      | otherwise = let j = min end (i + max 1 (codeLength (T.drop i src.text))) in (i, j) : go (skipTrivia src j)
    codeLength t = case T.uncons t of
      Just (c, rest) | not (isSpace c || c == '#' || "/*" `T.isPrefixOf` t) -> 1 + codeLength rest
      _ -> 0
