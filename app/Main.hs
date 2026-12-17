{-# LANGUAGE ApplicativeDo #-}

-- | The nlint command.
module Main (main) where

import Data.Text.IO qualified as T
import Lint
import Options.Applicative
import Options.Applicative.Types (readerAsk)
import Path
import Relude hiding (fix)
import System.IO (hSetEncoding, utf8)

-- | Reads a relative or absolute file path.
parsePath :: ReadM (SomeBase File)
parsePath = do
  pathStr <- readerAsk
  case parseSomeFile pathStr of
    Left e -> readerAbort . ErrorMsg $ show e
    Right a -> pure a

-- | The command line, with its help.
parserInfo :: ParserInfo Options
parserInfo =
  info
    (helper <*> parseOptions)
    ( progDesc "Lints Nix files, printing the ideas as JSON"
        <> footer "Exits with 1 when an idea is left or a file fails to parse."
    )

-- | The flags and the files.
parseOptions :: Parser Options
parseOptions = do
  fix <- switch (long "fix" <> short 'f' <> help "Fix what can be fixed safely, in place, then print what is left")
  nixvim <- switch (long "nixvim" <> help "Also run the checks for nixvim configurations")
  toStdout <- switch (long "stdout" <> help "With --fix, print the fixed file instead of writing it")
  files <- (:|) <$> file <*> many file
  pure Options{..}
  where
    file = argument parsePath (metavar "FILE..." <> help "Nix files to lint")

-- | Lints the files given on the command line.
main :: IO ()
main = do
  -- Nix files are UTF-8 whatever the locale says.
  traverse_ (`hSetEncoding` utf8) [stdout, stderr]
  options <- execParser parserInfo
  when (options.toStdout && (not options.fix || length options.files > 1)) $ do
    T.hPutStrLn stderr "--stdout needs --fix and exactly one file"
    exitFailure
  lint options
