-- | nlint's tests.
module Main (main) where

import Check (Check)
import Data.Text qualified as T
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
          linted <- lintOne (checksFor []) False "tests/nixvim.nix" input
          assertBool "useRaw ran" (all ((/= "useRaw") . (.hint)) linted.ideas)
      , testProperty "position counts lines and characters" . forAll (toText <$> listOf (elements "a \t\nä")) $ \t ->
          let src = mkSource t
              expected before = Pos (1 + T.count "\n" before) (1 + T.length (T.takeWhileEnd (/= '\n') before))
           in conjoin [position src (byteLength (T.take n t)) === expected (T.take n t) | n <- [0 .. T.length t]]
      ]

-- | tests/NAME.golden holds the ideas found in tests/NAME.nix and the file after fixing.
-- Run @cabal test --test-options=--accept@ to write the golden files.
golden :: FilePath -> TestTree
golden path = goldenVsString (takeBaseName path) (replaceExtension path "golden") $ do
  input <- decodeUtf8 <$> readFileBS path
  -- Cases named after a group run with its checks, as with --nixvim or --nixpkgs.
  let checks = checksFor [g | (prefix, g) <- [("nixvim", Nixvim), ("nixpkgs", Nixpkgs)], prefix `isPrefixOf` takeBaseName path]
  linted <- lintOne checks False path input
  fixed <- lintOne checks True path input
  traverse_ (assertFailure . toString) fixed.problem
  when (any fixable fixed.ideas) $ assertFailure "fixing left fixable ideas"
  pure . encodeUtf8 $ T.unlines (map showIdea linted.ideas) <> "--- fixed\n" <> fixed.text

-- | Lints or fixes one file, which has to parse.
lintOne :: [Check] -> Bool -> FilePath -> Text -> IO Linted
lintOne checks fixing path input =
  lintFiles checks fixing [(path, input)] >>= \case
    [Right linted] -> pure linted
    results -> assertFailure (toString (T.unlines (lefts results)))

-- | An idea as a line of a golden file: where it is, the check,
-- the code before and after, and whether it can be fixed.
showIdea :: Idea -> Text
showIdea i =
  T.unwords [pos i.begin <> "-" <> pos i.end, i.hint, show i.from, "->", maybe "none" show i.to, if fixable i then "(fix)" else "(no fix)"]
  where
    pos p = show p.line <> ":" <> show p.column
