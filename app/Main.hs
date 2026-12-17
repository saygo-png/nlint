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
  results <- forM (zip inputs (lintFiles (checksFor opts.nixvim) opts.fix inputs)) $ \((path, input), result) ->
    case result of
      Left err -> Nothing <$ T.hPutStrLn stderr err
      Right linted -> do
        traverse_ (\note -> T.hPutStrLn stderr (toText path <> ": " <> note)) linted.notes
        if
          | opts.toStdout -> putText linted.text
          | linted.text /= input -> writeFileBS path (encodeUtf8 linted.text)
          | otherwise -> pass
        pure (Just (map (path,) linted.ideas))
  let ideas = concat (catMaybes results)
  unless opts.toStdout (putLBSLn (ideasJSON ideas))
  when (any isNothing results || not (null ideas)) exitFailure
