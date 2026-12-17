-- | Golden tests. For every tests/NAME.nix, tests/NAME.golden holds the ideas found in it
-- and the file after --fix. Run with NLINT_ACCEPT=1 to write the golden files.
module Main (main) where

import Data.Text qualified as T
import Data.Text.IO qualified as T
import Fix
import Idea
import Lint
import Nix (NPos (..), NSourcePos (..), SrcSpan (..))
import Relude
import System.Directory (listDirectory)
import System.FilePath (replaceExtension, takeExtension, (</>))
import Text.Megaparsec.Pos (unPos)

main :: IO ()
main = do
  accept <- isJust <$> lookupEnv "NLINT_ACCEPT"
  cases <- sort . filter ((== ".nix") . takeExtension) <$> listDirectory "tests"
  failures <- catMaybes <$> traverse (runCase accept . ("tests" </>)) cases
  traverse_ (T.hPutStrLn stderr) failures
  if null failures
    then putTextLn ("All " <> show (length cases) <> " cases passed")
    else exitFailure

runCase :: Bool -> FilePath -> IO (Maybe Text)
runCase accept path = do
  input <- decodeUtf8 <$> readFileBS path
  let goldenPath = replaceExtension path "golden"
      fail' msg = pure . Just $ toText path <> ": " <> msg
  case (lintText input, fixText (fmap (.ideas) . lintText) input) of
    (Left e, _) -> fail' e
    (_, Left e) -> fail' e
    (Right report, Right fixed) -> case lintText fixed.text of
      Left e -> fail' ("fixed file doesn't parse: " <> e)
      Right after
        | Just p <- fixed.problem -> fail' p
        | any fixable after.ideas -> fail' "fixing left fixable ideas"
        | accept -> writeFileBS goldenPath (encodeUtf8 actual) $> Nothing
        | otherwise -> do
            expected <- decodeUtf8 <$> readFileBS goldenPath
            if expected == actual
              then pure Nothing
              else fail' ("doesn't match " <> toText goldenPath <> ", got:\n" <> actual)
        where
          actual = T.unlines (map showIdea report.ideas) <> "--- fixed\n" <> fixed.text

showIdea :: Idea -> Text
showIdea i =
  T.unwords
    [ pos i.span.getSpanBegin <> "-" <> pos i.span.getSpanEnd
    , i.hint
    , show i.from
    , "->"
    , maybe "none" show i.to
    , if fixable i then "(fix)" else "(no fix)"
    ]
  where
    pos :: NSourcePos -> Text
    pos (NSourcePos _ (NPos l) (NPos c)) = show (unPos l) <> ":" <> show (unPos c)
