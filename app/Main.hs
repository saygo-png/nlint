{-# LANGUAGE ApplicativeDo #-}

-- | The nlint command: all the reading, writing and printing.
module Main (main) where

import Data.Text.IO qualified as T
import Lint
import Options.Applicative
import Relude hiding (fix)
import System.IO (hSetEncoding, utf8)

data Options = Options
  { fix :: Bool
  , nixpkgs :: Bool
  , nixvim :: Bool
  , toStdout :: Bool
  , files :: NonEmpty FilePath
  }

-- | The command line, with its help.
parserInfo :: ParserInfo Options
parserInfo =
  info
    (helper <*> options)
    ( progDesc "Lints Nix files, printing the ideas as JSON"
        <> footer "Exits with 1 when an idea is left or a file fails to parse."
    )
  where
    options = do
      fix <- switch (long "fix" <> short 'f' <> help "Fix what can be fixed safely, in place, then print what is left")
      nixpkgs <- switch (long "nixpkgs" <> help "Also run the checks for nixpkgs and NixOS modules")
      nixvim <- switch (long "nixvim" <> help "Also run the checks for nixvim configurations")
      toStdout <- switch (long "stdout" <> help "With --fix, print the fixed file instead of writing it")
      files <- (:|) <$> file <*> many file
      pure Options{..}
    file :: Parser FilePath
    file = strArgument (metavar "FILE..." <> help "Nix files to lint")

-- | Lints the files given on the command line.
main :: IO ()
main = do
  -- Nix files are UTF-8 whatever the locale says.
  traverse_ (`hSetEncoding` utf8) [stdout, stderr]
  opts <- execParser parserInfo
  when (opts.toStdout && (not opts.fix || length opts.files > 1)) $ die "--stdout needs --fix and exactly one file"
  inputs <- forM (toList opts.files) $ \path -> (path,) . decodeUtf8 <$> readFileBS path
  let groups = [Nixpkgs | opts.nixpkgs] <> [Nixvim | opts.nixvim]
  linted <- lintFiles (checksFor groups) opts.fix inputs
  results <- forM (zip inputs linted) $ \((path, input), result) ->
    case result of
      Left err -> Nothing <$ T.hPutStrLn stderr err
      Right file -> do
        traverse_ (\note -> T.hPutStrLn stderr (toText path <> ": " <> note)) (notes file)
        if
          | opts.toStdout -> putText file.text
          | file.text /= input -> writeFileBS path (encodeUtf8 file.text)
          | otherwise -> pass
        pure (Just (map (path,) file.ideas))
  let ideas = concat (catMaybes results)
  unless opts.toStdout (putLBSLn (ideasJSON ideas))
  when (any isNothing results || not (null ideas)) exitFailure
