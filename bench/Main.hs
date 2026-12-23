-- | How long linting and fixing take, on files from nixpkgs (see licenses/nixpkgs-license.txt).
-- Run @cabal bench@, or @cabal bench --benchmark-options='+RTS -N1'@ to compare with one core.
module Main (main) where

import Check (Check (..))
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
  let checks = checksFor []
      largest = filter ((== "all-packages.nix") . fst) files
      -- Many smaller files, like a repository.
      repository = concat (replicate 8 (take 2 files))
      each :: (NFData a) => (FilePath -> Text -> IO a) -> [Benchmark]
      each f = [bench name (nfIO (f name text)) | (name, text) <- files]
      lint cs fixing name text = run cs fixing [(name, text)]
      run cs fixing inputs = lintFiles fixing [(hintsOf cs, name, text) | (name, text) <- inputs]
  -- Wall-clock time, as CPU time adds up the time of every core.
  defaultMain
    . map (localOption WallTime)
    $ [ bgroup "nixon" (each (\_ -> fmap isRight . Nixon.parse))
      , bgroup "parse" (each (\_ -> fmap (either (const 0) (length . universe . fst)) . parse . mkSource))
      , bgroup "lint" (each (lint checks False))
      , bgroup "lint without checks" (each (lint [] False))
      , bgroup "fix" (each (lint checks True))
      , bench "lint 16 files" (nfIO (run checks False repository))
      , bench "fix 16 files" (nfIO (run checks True repository))
      , bgroup "each check on all-packages.nix" [bench (toString c.name) (nfIO (run [c] False largest)) | c <- checksFor [Nixpkgs, Nixvim]]
      ]
