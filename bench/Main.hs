-- | How long linting and fixing take, on files from nixpkgs (see licenses/nixpkgs-license.txt).
-- Run @cabal bench@, or @cabal bench --benchmark-options='+RTS -N1'@ to compare with one core.
module Main (main) where

import Check (Check (..))
import Data.Vector.Unboxed qualified as U
import Lint
import Nixon qualified
import Parse (parse)
import Relude hiding (universe)
import Source (mkSource)
import Syntax (universe)
import Test.Tasty (localOption)
import Test.Tasty.Bench

main :: IO ()
main = do
  files <- forM ["lists.nix", "nginx.nix", "all-packages.nix"] $ \name ->
    (name,) . decodeUtf8 <$> readFileBS ("bench/data/" <> name)
  let checks = checksFor False
      largest = maybe "" snd (find ((== "all-packages.nix") . fst) files)
      -- Many smaller files, like a repository.
      repository = concat (replicate 8 (take 2 files))
      each :: (NFData a) => (FilePath -> Text -> a) -> [Benchmark]
      each f = [bench name (nf (f name) text) | (name, text) <- files]
  -- Wall-clock time, as CPU time adds up the time of every core.
  defaultMain
    . map (localOption WallTime)
    $ [ bgroup "nixon" (each (\_ -> either (const 0) (U.length . (.kinds)) . Nixon.parse))
      , bgroup "parse" (each (\_ -> either (const 0) (length . universe) . parse . mkSource))
      , bgroup "lint" (each (\_ -> lintText checks))
      , bgroup "lint without checks" (each (\_ -> lintText []))
      , bgroup "fix" (each (lintFile checks True))
      , bench "lint 16 files" (nf (lintFiles checks False) repository)
      , bench "fix 16 files" (nf (lintFiles checks True) repository)
      , bgroup "each check on all-packages.nix" [bench (toString c.name) (nf (lintText [c]) largest) | c <- checksFor True]
      ]
