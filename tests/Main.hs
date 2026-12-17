module Main (main) where

import Data.Text qualified as T
import Fix
import Idea
import Lint
import Nix (SrcSpan (..))
import Relude
import Source
import System.FilePath (replaceExtension, takeBaseName)
import Test.Tasty
import Test.Tasty.Golden (findByExtension, goldenVsString)
import Test.Tasty.HUnit (assertFailure)
import Test.Tasty.QuickCheck (conjoin, elements, forAll, listOf, testProperty, (===))

main :: IO ()
main = do
  cases <- sort <$> findByExtension [".nix"] "tests"
  defaultMain
    $ testGroup
      "nlint"
      [ testGroup "golden" (map golden cases)
      , testProperty "offsetToPos and posToOffset agree" . forAll (toText <$> listOf (elements "a \t\n")) $ \t ->
          let src = mkSource t
           in conjoin [(offsetToPos src "" o >>= posToOffset src) === Just o | o <- [0 .. T.length t]]
      ]

-- | tests/NAME.golden holds the ideas found in tests/NAME.nix and the file after fixing.
-- Run `cabal test --test-options=--accept` to write the golden files.
golden :: FilePath -> TestTree
golden path = goldenVsString (takeBaseName path) (replaceExtension path "golden") $ do
  input <- decodeUtf8 <$> readFileBS path
  ideas <- either (assertFailure . toString) pure (lintText input)
  let fixed = fixText lintText input ideas
  traverse_ (assertFailure . toString) fixed.problem
  when (any fixable fixed.remaining) $ assertFailure "fixing left fixable ideas"
  pure . encodeUtf8 $ T.unlines (map showIdea ideas) <> "--- fixed\n" <> fixed.text

showIdea :: Idea -> Text
showIdea i =
  T.unwords [pos i.span.getSpanBegin <> "-" <> pos i.span.getSpanEnd, i.hint, show i.from, "->", maybe "none" show i.to, if fixable i then "(fix)" else "(no fix)"]
  where
    pos p = let (l, c) = lineColumn p in show l <> ":" <> show c
