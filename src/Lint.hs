{-# LANGUAGE DeriveAnyClass #-}

-- | Linting and fixing files. Parsing them with nixon is the only IO here:
-- linting a parsed file and working out its fixes are pure. Reading and writing files is up to the caller.
module Lint (
  lintFile,
  lintFiles,
  concurrently,
  lintTree,
  Linted (..),
  notes,
  ideaJSON,

  -- * What to look for
  Lints (..),
  mkLints,
  hintsOf,
  checksFor,
  allChecks,
  checkNames,
  nixError,
  Group (..),
  groupName,
) where

import Check (Check (..), ChecksByKind, byKind, context, runChecks)
import Checks
import Checks.Nixpkgs (nixpkgsChecks)
import Checks.Nixvim (nixvimChecks)
import Control.Concurrent (forkOn, getNumCapabilities)
import Control.Exception (throwIO, try)
import Data.ByteString.Builder (Builder, intDec)
import Data.ByteString.Builder.Prim qualified as P
import Data.Containers.ListUtils (nubOrdOn)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8BuilderEscaped)
import Fix
import Idea
import Parse (parse)
import Relude hiding (group)
import Source (Range (..), Source, mkSource, position, skipTrivia, slice)
import Syntax (Expr (..), Precedence, loosest, overPlaced)

-- | Checks for some kinds of files only, which elsewhere could be wrong.
data Group
  = -- | NixOS modules and nixpkgs, with @--nixpkgs@.
    Nixpkgs
  | -- | nixvim configurations, with @--nixvim@.
    Nixvim
  deriving stock (Show, Eq, Ord, Enum, Bounded)

-- | What configs call it.
groupName :: Group -> Text
groupName = \case
  Nixpkgs -> "nixpkgs"
  Nixvim -> "nixvim"

-- | Every check, with the group it's in unless it's on by default.
allChecks :: [(Maybe Group, [Check])]
allChecks = [(Nothing, defaultChecks), (Just Nixpkgs, nixpkgsChecks), (Just Nixvim, nixvimChecks)]

-- | The default checks, and the ones of the groups.
checksFor :: [Group] -> [Check]
checksFor groups = concat [checks | (group, checks) <- allChecks, maybe True (`elem` groups) group]

-- | The names of every check, and 'nixError'.
checkNames :: [Text]
checkNames = nixError : [check.name | (_, checks) <- allChecks, check <- checks]

-- | What to look for in a file.
data Lints = Lints
  { checks :: [(Check, Severity)]
  -- ^ The checks to run, with how severe their ideas are.
  , kinds :: ChecksByKind
  -- ^ The same checks, by the kinds of node they look at.
  , nixErrors :: Severity
  -- ^ How severe a 'nixError' is.
  }

-- | Looks for what the checks find, and what Nix rejects, as severe as given.
-- Sorts the checks, so it's best made once for many files.
mkLints :: [(Check, Severity)] -> Severity -> Lints
mkLints checks nixErrors = Lints{checks, kinds = byKind checks, nixErrors}

-- | The ideas of the checks as hints, and what Nix rejects as errors.
hintsOf :: [Check] -> Lints
hintsOf checks = mkLints (map (,Hint) checks) Error

-- | The hint of what Nix rejects a file for, which no check finds.
nixError :: Text
nixError = "nixError"

-- | A parsed file.
data Parsed = Parsed
  { source :: Source
  , ast :: Expr
  , problems :: [(Range, Text)]
  -- ^ What Nix would reject the file for, though it parses, like a duplicate attribute.
  }

-- | The ideas of the checks about a parsed file, worked out in parallel over its parts,
-- and its problems, as 'nixError' ideas.
lintTree :: Lints -> Parsed -> IO [Idea]
lintTree lints p = do
  found <- concurrently (evaluateNF . reverse . foldl' lintPart []) (parts p.ast)
  pure
    . sortOn (\i -> (i.begin, i.end))
    -- A check can find the same thing from more than one node.
    . nubOrdOn (\i -> (i.hint, i.begin, i.end, i.to))
    $ [problem r | lints.nixErrors /= Ignore, r <- p.problems]
    <> concat found
  where
    lintNode = runChecks (context p.source p.ast) lints.kinds
    lintPart found = \case
      Alone limit e -> lintNode found limit e
      Whole limit e -> lintAll found limit e
    lintAll found limit e = overPlaced lintAll (lintNode found limit e) e
    -- nixon's ranges start with the whitespace before them.
    problem (r, why) =
      let begin = skipTrivia p.source r.begin
       in Idea
            { hint = nixError
            , severity = lints.nixErrors
            , begin = position p.source begin
            , end = position p.source r.end
            , from = slice p.source begin r.end
            , to = Nothing
            , why
            , edits = []
            , addsNames = False
            }

-- | A part of a file to look for ideas in, with the precedence of its place: a node, or a node and all in it.
data Part = Alone Precedence Expr | Whole Precedence Expr

-- | Every node of the expression, in order, in lists of parts that are each worth handing to another core.
parts :: Expr -> [[Part]]
parts root = let Gathered done _ gathered = gather (Gathered [] 0 []) loosest root in reverse (map reverse (gathered : done))
  where
    gather found limit e
      | size <= enough = add size (Whole limit e) found
      -- Some checks look at all in the node, so this takes a while too.
      | otherwise = overPlaced gather (add enough (Alone limit e) found) e
      where
        -- In bytes of code, which goes with the number of nodes.
        size = e.extent.end - e.extent.begin
    add size part (Gathered done n gathered)
      | n + size > enough = Gathered (gathered : done) size [part]
      | otherwise = Gathered done (n + size) (part : gathered)
    enough = 8192 :: Int

-- | The lists of parts that are done, and the size of the next with what's in it so far, all the last one first.
data Gathered = Gathered [[Part]] Int [Part]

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

-- | Lints a file, fixing it if asked, or says why it doesn't parse. Everything is worked out
-- when it returns, so nothing of the syntax tree stays in memory.
lintFile :: Bool -> Lints -> FilePath -> Text -> IO (Either Text Linted)
lintFile fixing lints path text =
  parseText text >>= \case
    Left err -> pure (Left (T.intercalate "\n" (map ((toText path <> ":") <>) (lines err))))
    Right parsed -> do
      ideas <- lintTree lints parsed
      let linted = Linted text ideas 0 Nothing
      evaluateNF . Right =<< if fixing then fixRounds lints linted else pure linted

-- | Lints the files, see 'lintFile'.
lintFiles :: Bool -> [(Lints, FilePath, Text)] -> IO [Either Text Linted]
lintFiles fixing = concurrently (\(lints, path, text) -> lintFile fixing lints path text)

-- | Rounds of fixes for the file until no fixable idea is left. Each applies every fix that
-- doesn't overlap another, then lints again, as a fix can make another fixable (removing the
-- last inherit of a let leaves an empty let) and fixes that overlapped get fixed against the new text.
fixRounds :: Lints -> Linted -> IO Linted
fixRounds lints original = go (100 :: Int) original
  where
    go rounds l
      | isJust l.problem || not (any fixable l.ideas) = pure l
      -- Only fixes that keep making new work get here, like rules of a config that undo each other.
      | rounds <= 0 = pure original{problem = Just "Not fixed: fixes keep producing more fixes"}
      | otherwise = go (rounds - 1) =<< firstThatParses l (attempts l.text l.ideas)
    -- If the fixes together break the file, try them on their own: one may be at fault.
    firstThatParses l = \case
      [] -> pure l
      (chosen, txt) : rest ->
        parseText txt >>= \case
          Right parsed -> (\ideas -> l{text = txt, fixed = l.fixed + length chosen, ideas}) <$> lintTree lints parsed
          Left err
            | null rest -> pure l{problem = Just ("Fixing would make the file fail to parse: " <> err)}
            | otherwise -> firstThatParses l rest

-- | Runs the action for each item, as many at once as there are cores, and waits for them all.
-- An exception in one is thrown again here.
concurrently :: (a -> IO b) -> [a] -> IO [b]
concurrently f = \case
  -- As it is for the parts of most files.
  [x] -> one <$> f x
  items -> do
    jobs <- forM items $ \x -> (x,) <$> newEmptyMVar
    queue <- newIORef jobs
    let worker =
          atomicModifyIORef' queue (\case [] -> ([], Nothing); job : rest -> (rest, Just job)) >>= \case
            Nothing -> pass
            Just (x, result) -> (putMVar result =<< try @SomeException (f x)) >> worker
    cores <- getNumCapabilities
    -- One on each core: left to GHC, two can end up on the same core while another has nothing to do.
    for_ [1 .. cores] (`forkOn` worker)
    forM jobs $ \(_, result) -> either throwIO pure =<< takeMVar result

-- | An idea in a file as JSON, on one line. Written out, as making a JSON value of each
-- idea first takes longer than finding it.
ideaJSON :: FilePath -> Idea -> Builder
ideaJSON file i =
  "{"
    <> mconcat
      ( intersperse
          ","
          [ "\"endColumn\":" <> intDec i.end.column
          , "\"endLine\":" <> intDec i.end.line
          , "\"file\":" <> jsonString (toText file)
          , "\"fixable\":" <> if fixable i then "true" else "false"
          , "\"from\":" <> jsonString i.from
          , "\"hint\":" <> jsonString i.hint
          , "\"severity\":" <> jsonString (show i.severity)
          , "\"startColumn\":" <> intDec i.begin.column
          , "\"startLine\":" <> intDec i.begin.line
          , "\"to\":" <> maybe "null" jsonString i.to
          , "\"why\":" <> jsonString i.why
          ]
      )
    <> "}"

-- | The text as a JSON string.
jsonString :: Text -> Builder
jsonString text = "\"" <> encodeUtf8BuilderEscaped escaped text <> "\""
  where
    -- Bytes of longer characters are all past these.
    escaped :: P.BoundedPrim Word8
    escaped =
      P.condB (> 0x5c) (P.liftFixedToBounded P.word8)
        . P.condB (== 0x5c) (two '\\')
        . P.condB (== 0x22) (two '"')
        . P.condB (>= 0x20) (P.liftFixedToBounded P.word8)
        . P.condB (== 0x0a) (two 'n')
        . P.condB (== 0x09) (two 't')
        . P.condB (== 0x0d) (two 'r')
        . P.condB (== 0x08) (two 'b')
        . P.condB (== 0x0c) (two 'f')
        $ P.liftFixedToBounded (const ('\\', ('u', ('0', '0'))) P.>$< P.char7 P.>*< P.char7 P.>*< P.char7 P.>*< P.char7)
        `before` P.liftFixedToBounded P.word8HexFixed
    two c = P.liftFixedToBounded (const ('\\', c) P.>$< P.char7 P.>*< P.char7)
    before a b = (\x -> (x, x)) P.>$< a P.>*< b
