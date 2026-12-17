{-# LANGUAGE DeriveAnyClass #-}

-- | Linting and fixing files. Parsing them with nixon is the only IO here:
-- linting a parsed file and working out its fixes are pure. Reading and writing files is up to the caller.
module Lint (lintFiles, lintTree, Linted (..), notes, Group (..), checksFor, ideasJSON) where

import Check (Check, context, runChecks)
import Checks
import Checks.Nixpkgs (nixpkgsChecks)
import Checks.Nixvim (nixvimChecks)
import Control.Concurrent (forkIO)
import Control.Exception (throwIO, try)
import Control.Parallel.Strategies (parList, parListChunk, rdeepseq, withStrategy)
import Data.Aeson.Micro (Value, encode, object, (.=))
import Data.Containers.ListUtils (nubOrdOn)
import Data.Text qualified as T
import Fix
import Idea
import Parse (parse)
import Relude hiding (universe)
import Source (Range (..), Source, mkSource, position, skipTrivia, slice)
import Syntax (Expr, universe)

-- | Checks for some kinds of files only, which elsewhere could be wrong.
data Group
  = -- | NixOS modules and nixpkgs, with @--nixpkgs@.
    Nixpkgs
  | -- | nixvim configurations, with @--nixvim@.
    Nixvim
  deriving stock (Eq)

-- | The default checks, and the ones of the groups.
checksFor :: [Group] -> [Check]
checksFor groups = defaultChecks <> [c | Nixpkgs `elem` groups, c <- nixpkgsChecks] <> [c | Nixvim `elem` groups, c <- nixvimChecks]

-- | A parsed file.
data Parsed = Parsed
  { source :: Source
  , ast :: Expr
  , problems :: [(Range, Text)]
  -- ^ What Nix would reject the file for, though it parses, like a duplicate attribute.
  }

-- | The ideas of the checks about a parsed file, worked out in parallel over its nodes,
-- and its problems, as @nixError@ ideas.
lintTree :: [Check] -> Parsed -> [Idea]
lintTree checks p =
  sortOn (\i -> (i.begin, i.end))
    -- A check can find the same thing from more than one node.
    . nubOrdOn (\i -> (i.hint, i.begin, i.end, i.to))
    . (map problem p.problems <>)
    . concat
    . withStrategy (parListChunk 64 rdeepseq)
    $ map (runChecks (context p.source p.ast) checks) (universe p.ast)
  where
    -- nixon's ranges start with the whitespace before them.
    problem (r, why) =
      let begin = skipTrivia p.source r.begin
       in Idea
            { hint = "nixError"
            , begin = position p.source begin
            , end = position p.source r.end
            , from = slice p.source begin r.end
            , to = Nothing
            , why
            , edits = []
            }

-- | Parses the text, or says why it doesn't, a line per error.
parseText :: Text -> IO (Either Text Parsed)
parseText txt = bimap (T.intercalate "\n" . map located) (uncurry (Parsed src)) <$> parse src
  where
    src = mkSource txt
    located (offset, message) = let p = position src offset in show p.line <> ":" <> show p.column <> ": " <> message

-- | A linted file, or one being fixed.
data Linted = Linted
  { text :: Text
  -- ^ Its text, fixed if it was fixed.
  , ideas :: [Idea]
  -- ^ The ideas in that text.
  , fixed :: Int
  -- ^ How many ideas were fixed.
  , problem :: Maybe Text
  -- ^ Why fixing stopped before every fixable idea was fixed.
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- | What fixing did, and why it stopped early.
notes :: Linted -> [Text]
notes l = maybeToList l.problem <> ["fixed " <> show l.fixed <> (if l.fixed == 1 then " idea" else " ideas") | l.fixed > 0]

-- | Lints the files, fixing them if asked, or says why one doesn't parse.
-- Parsing is the only IO, done on a thread per file. The files go through each step
-- together, so linting them, which is pure, is done in parallel too.
lintFiles :: [Check] -> Bool -> [(FilePath, Text)] -> IO [Either Text Linted]
lintFiles checks fixing files = do
  parsed <- concurrently (parseText . snd) files
  let linted = inParallel [lintParsed text <$> p | ((_, text), p) <- zip files parsed]
  done <- if fixing then fixRounds checks 100 linted else pure linted
  pure [first (T.intercalate "\n" . map ((toText path <> ":") <>) . lines) l | ((path, _), l) <- zip files done]
  where
    lintParsed text parsed = Linted text (lintTree checks parsed) 0 Nothing

-- | Rounds of fixes for the files, until no fixable idea is left. Each applies every fix that
-- doesn't overlap another, then lints again, as a fix can make another fixable (removing the
-- last inherit of a let leaves an empty let) and fixes that overlapped get fixed against the new text.
fixRounds :: [Check] -> Int -> [Either Text Linted] -> IO [Either Text Linted]
fixRounds checks rounds files
  | all (either (const True) finished) files = pure files
  -- Only fixes that keep making new work get here, which is a bug in a check.
  | rounds <= 0 = pure (map (fmap (\l -> if finished l then l else l{problem = Just "Gave up: fixes keep producing more fixes"})) files)
  | otherwise = do
      next <- concurrently (traverse fixRound) files
      fixRounds checks (rounds - 1) (inParallel (map (fmap relint) next))
  where
    finished l = isJust l.problem || not (any fixable l.ideas)
    fixRound l = if finished l then pure (Left l) else firstThatParses l (attempts l.text l.ideas)
    -- If the fixes together break the file, try them on their own: one may be at fault.
    firstThatParses l = \case
      [] -> pure (Left l)
      (chosen, txt) : rest ->
        parseText txt >>= \case
          Right parsed -> pure (Right (l{text = txt, fixed = l.fixed + length chosen}, parsed))
          Left err
            | null rest -> pure (Left l{problem = Just ("Fixing would make the file fail to parse: " <> err)})
            | otherwise -> firstThatParses l rest
    relint = either id (\(l, parsed) -> l{ideas = lintTree checks parsed})

inParallel :: (NFData a) => [a] -> [a]
inParallel = withStrategy (parList rdeepseq)

-- | Runs the action for each item on a thread of its own, and waits for them all.
-- An exception in one is thrown again here.
concurrently :: (a -> IO b) -> [a] -> IO [b]
concurrently f items = do
  results <- forM items $ \x -> do
    result <- newEmptyMVar
    _ <- forkIO (putMVar result =<< try @SomeException (f x))
    pure result
  traverse (either throwIO pure <=< takeMVar) results

-- | The ideas of the files as JSON, on one line.
ideasJSON :: [(FilePath, Idea)] -> LByteString
ideasJSON = encode . map (uncurry ideaJSON)

-- | An idea in a file, as it's printed.
ideaJSON :: FilePath -> Idea -> Value
ideaJSON file i =
  object
    [ "file" .= toText file
    , -- Nix rejects what nixError finds; the rest is advice.
      "severity" .= (if i.hint == "nixError" then "Error" else "Hint" :: Text)
    , "hint" .= i.hint
    , "startLine" .= i.begin.line
    , "startColumn" .= i.begin.column
    , "endLine" .= i.end.line
    , "endColumn" .= i.end.column
    , "from" .= i.from
    , "to" .= i.to
    , "why" .= i.why
    , "fixable" .= fixable i
    ]
