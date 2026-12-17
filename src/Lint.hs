-- | Running the checks on files.
module Lint (lint, lintText, checksFor, Options (..)) where

import Check (Check, context, runChecks)
import Checks
import Control.Parallel.Strategies (parListChunk, rdeepseq, withStrategy)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Encode.Pretty (Config (..), Indent (..), defConfig, encodePretty')
import Data.Containers.ListUtils (nubOrdOn)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Fix
import Idea
import Nix (SrcSpan (..), parseNixTextLoc)
import Path
import Relude hiding (span, universe)
import Source (lineColumn)
import Syntax (universe)

-- | What to do, from the command line.
data Options = Options
  { fix :: Bool
  -- ^ Fix what can be fixed safely, in place.
  , nixvim :: Bool
  -- ^ Also run 'nixvimChecks'.
  , toStdout :: Bool
  -- ^ With --fix, print the fixed file instead of writing it.
  , files :: NonEmpty (SomeBase File)
  -- ^ The files to lint.
  }

-- | Lints the text of a Nix file, or says why it doesn't parse.
lintText :: [Check] -> Text -> Either Text [Idea]
lintText checks txt = do
  ast <- first show (parseNixTextLoc txt)
  let ideasAt = runChecks (context txt ast) checks
  pure
    . sortOn (.span)
    -- A check can find the same thing from more than one node.
    . nubOrdOn (\i -> (i.hint, i.span, i.to))
    . concat
    . withStrategy (parListChunk 64 rdeepseq)
    $ map ideasAt (universe ast)

-- | Lints or fixes each file, printing the ideas left as JSON.
-- Exits with 1 when an idea is left or a file fails to parse.
lint :: Options -> IO ()
lint opts = do
  results <- traverse lintFile (toList opts.files)
  let ideas = concat (catMaybes results)
  unless opts.toStdout . putLBSLn . encodePretty' defConfig{confIndent = Spaces 2} $ map (uncurry ideaJSON) ideas
  when (any isNothing results || not (null ideas)) exitFailure
  where
    checks = checksFor opts.nixvim

    lintFile :: SomeBase File -> IO (Maybe [(FilePath, Idea)])
    lintFile file = do
      let path = fromSomeFile file
          say msg = T.hPutStrLn stderr (toText path <> ": " <> msg)
      input <- decodeUtf8 <$> readFileBS path
      case lintText checks input of
        Left e -> T.hPutStrLn stderr (T.replace "<string>" (toText path) e) $> Nothing
        Right ideas | not opts.fix -> pure (Just (map (path,) ideas))
        Right ideas -> do
          let r = fixText (lintText checks) input ideas
              n = length r.applied
          traverse_ say r.problem
          unless (n == 0) $ say ("fixed " <> show n <> (if n == 1 then " idea" else " ideas"))
          if opts.toStdout
            then putText r.text
            else when (r.text /= input) $ writeFileBS path (encodeUtf8 r.text)
          pure (Just (map (path,) r.remaining))

-- | An idea in a file, as it's printed.
ideaJSON :: FilePath -> Idea -> Value
ideaJSON file i =
  object
    [ "file" .= file
    , "severity" .= show @Text i.severity
    , "hint" .= i.hint
    , "startLine" .= fst begin
    , "startColumn" .= snd begin
    , "endLine" .= fst end
    , "endColumn" .= snd end
    , "from" .= i.from
    , "to" .= i.to
    , "why" .= i.why
    , "fixable" .= fixable i
    ]
  where
    begin = lineColumn i.span.getSpanBegin
    end = lineColumn i.span.getSpanEnd

-- | The checks to run, with the nixvim ones or not.
checksFor :: Bool -> [Check]
checksFor nixvim = defaultChecks <> (if nixvim then nixvimChecks else [])
