-- | nlint's tests.
module Main (main) where

import Data.Text qualified as T
import Data.Text.Unsafe qualified as T
import Fix
import Idea
import Lint
import Relude
import Source
import System.FilePath (replaceExtension, takeBaseName)
import Test.Tasty
import Test.Tasty.Golden (findByExtension, goldenVsString)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Test.Tasty.QuickCheck (conjoin, elements, forAll, listOf, testProperty, (===))

-- | The golden tests for each tests/*.nix, and a few others.
main :: IO ()
main = do
  cases <- sort <$> findByExtension [".nix"] "tests"
  defaultMain
    $ testGroup
      "nlint"
      [ testGroup "golden" (map golden cases)
      , testCase "nixvim checks are off by default" $ do
          input <- decodeUtf8 <$> readFileBS "tests/nixvim.nix"
          ideas <- either (assertFailure . toString) pure (lintText (checksFor False) input)
          assertBool "useRaw ran" (all ((/= "useRaw") . (.hint)) ideas)
      , testProperty "position counts lines and characters" . forAll (toText <$> listOf (elements "a \t\nä")) $ \t ->
          let src = mkSource t
              expected before = Pos (1 + T.count "\n" before) (1 + T.length (T.takeWhileEnd (/= '\n') before))
           in conjoin [position src (T.lengthWord8 (T.take n t)) === expected (T.take n t) | n <- [0 .. T.length t]]
      ]

-- | tests/NAME.golden holds the ideas found in tests/NAME.nix and the file after fixing.
-- Run @cabal test --test-options=--accept@ to write the golden files.
golden :: FilePath -> TestTree
golden path = goldenVsString (takeBaseName path) (replaceExtension path "golden") $ do
  input <- decodeUtf8 <$> readFileBS path
  -- The nixvim checks run on the nixvim cases only, as they do with --nixvim.
  let lintText' = lintText (checksFor ("nixvim" `isPrefixOf` takeBaseName path))
  ideas <- either (assertFailure . toString) pure (lintText' input)
  let fixed = fixText lintText' input ideas
  traverse_ (assertFailure . toString) fixed.problem
  when (any fixable fixed.remaining) $ assertFailure "fixing left fixable ideas"
  pure . encodeUtf8 $ T.unlines (map showIdea ideas) <> "--- fixed\n" <> fixed.text

-- | An idea as a line of a golden file: where it is, the check,
-- the code before and after, and whether it can be fixed.
showIdea :: Idea -> Text
showIdea i =
  T.unwords [pos i.begin <> "-" <> pos i.end, i.hint, show i.from, "->", maybe "none" show i.to, if fixable i then "(fix)" else "(no fix)"]
  where
    pos p = show p.line <> ":" <> show p.column
