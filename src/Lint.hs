module Lint (lint, lintText, Options (..), Report (..)) where

import Checks
import Data.Containers.ListUtils (nubOrdOn)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Fix
import Idea
import Nix (NExprLoc, parseNixTextLoc)
import Path
import Pretty
import Relude hiding (span, universe)
import Source
import Utils

data Options = Options
  { fix :: Bool
  , toStdout :: Bool
  , files :: NonEmpty (SomeBase File)
  }

data Report = Report
  { errors :: [Text]
  -- ^ Checks that failed.
  , ideas :: [Idea]
  }

-- | Lints the text of a Nix file, or says why it doesn't parse.
lintText :: Text -> Either Text Report
lintText txt = do
  ast <- first show (parseNixTextLoc txt)
  let ctx = Ctx{source = mkSource txt, bound = boundNames ast}
      results = parConcatMapVec (runChecks ctx) (universe ast)
  pure
    Report
      { errors = lefts (V.toList results)
      , -- A check can find the same thing from more than one node.
        ideas = sortOn (.span) . nubOrdOn key . concatMap V.toList $ rights (V.toList results)
      }
  where
    key i = (i.hint, i.span)

runChecks :: Ctx -> NExprLoc -> Vector (Either Text (Vector Idea))
runChecks ctx expr =
  V.map
    ( \case
        SCheck c -> Right (c ctx expr)
        ECheck c -> c ctx expr
    )
    allChecks

-- | Lints or fixes each file. Exits with 1 when an idea is left or a file can't be read.
lint :: Options -> IO ()
lint opts = do
  results <- traverse lintFile (toList opts.files)
  let ideas = concatMap snd results
  unless opts.toStdout . putTextLn . showIdeasJSON $ V.fromList ideas
  when (not (all fst results) || not (null ideas)) exitFailure
  where
    lintFile :: SomeBase File -> IO (Bool, [(FilePath, Idea)])
    lintFile file = do
      let path = fromSomeFile file
          problem msg = T.hPutStrLn stderr (toText path <> ": " <> msg)
          parseError e = problem (T.replace "<string>" (toText path) e) $> (False, [])
          report r = do
            traverse_ problem r.errors
            pure (null r.errors, map (path,) r.ideas)
      input <- decodeUtf8 <$> readFileBS path
      if not opts.fix
        then either parseError report (lintText input)
        else case fixText (fmap (.ideas) . lintText) input of
          Left e -> parseError e
          Right result -> do
            traverse_ problem result.problem
            unless (null result.applied)
              $ problem ("fixed " <> plural (length result.applied) "idea")
            if opts.toStdout
              then putText result.text
              else when (result.text /= input) $ writeFileBS path (encodeUtf8 result.text)
            either parseError report (lintText result.text)

plural :: Int -> Text -> Text
plural n word = show n <> " " <> word <> (if n == 1 then "" else "s")
