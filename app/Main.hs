{-# LANGUAGE ApplicativeDo #-}

-- | The nlint command: all the reading, writing and printing.
module Main (main) where

import Data.Text.IO qualified as T
import GHC.Clock (getMonotonicTime)
import Lint
import Options.Applicative
import Pretty (ideasPretty)
import Relude hiding (fix)
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath (takeExtension, takeFileName, (</>))
import System.IO (hIsTerminalDevice, hSetEncoding, utf8)

data Options = Options
  { fix :: Bool
  , nixpkgs :: Bool
  , nixvim :: Bool
  , toStdout :: Bool
  , json :: Bool
  , files :: NonEmpty FilePath
  }

-- | The command line, with its help.
parserInfo :: ParserInfo Options
parserInfo =
  info
    (helper <*> options)
    ( progDesc "Lints Nix files, printing the ideas"
        <> footer "Exits with 1 when an idea is left or a file fails to parse."
    )
  where
    options = do
      fix <- switch (long "fix" <> short 'f' <> help "Fix what can be fixed safely, in place, then print what is left")
      nixpkgs <- switch (long "nixpkgs" <> help "Also run the checks for nixpkgs and NixOS modules")
      nixvim <- switch (long "nixvim" <> help "Also run the checks for nixvim configurations")
      toStdout <- switch (long "stdout" <> help "With --fix, print the fixed file instead of writing it")
      json <- switch (long "json" <> help "Print the ideas as JSON, on one line")
      files <- (:|) <$> file <*> many file
      pure Options{..}
    file :: Parser FilePath
    file = strArgument (metavar "PATH..." <> help "Nix files to lint, or directories to lint every .nix file in")

-- | The path itself if it is a file, otherwise every @.nix@ file under the
-- directory, sorted. Hidden entries and symlinked directories are skipped.
expandPath :: FilePath -> IO [FilePath]
expandPath path =
  doesDirectoryExist path >>= \case
    False -> pure [path]
    True -> do
      entries <- sort . filter (not . isHidden) <$> listDirectory path
      concat <$> traverse (expandEntry . (path </>)) entries
  where
    expandEntry entry = do
      isDir <- doesDirectoryExist entry
      isLink <- pathIsSymbolicLink entry
      if
        | isDir && isLink -> pure []
        | isDir -> expandPath entry
        | takeExtension entry == ".nix" -> pure [entry]
        | otherwise -> pure []
    isHidden name = "." `isPrefixOf` takeFileName name

-- | Lints the files given on the command line.
main :: IO ()
main = do
  -- Nix files are UTF-8 whatever the locale says.
  traverse_ (`hSetEncoding` utf8) [stdout, stderr]
  opts <- execParser parserInfo
  start <- getMonotonicTime
  paths <- concat <$> traverse expandPath (toList opts.files)
  when (opts.toStdout && (not opts.fix || length paths /= 1)) $ die "--stdout needs --fix and exactly one file"
  inputs <- forM paths $ \path -> (path,) . decodeUtf8 <$> readFileBS path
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
  unless opts.toStdout
    $ if opts.json
      then putLBSLn (ideasJSON ideas)
      else do
        -- Colors only for a terminal, and not if NO_COLOR is set (https://no-color.org).
        color <- (&&) <$> hIsTerminalDevice stdout <*> (maybe True null <$> lookupEnv "NO_COLOR")
        putText (ideasPretty color ideas)
  -- After a directory, say how much was linted: the ideas alone do not tell.
  whenM (anyM doesDirectoryExist (toList opts.files)) $ do
    end <- getMonotonicTime
    let count = length paths
        ms = round ((end - start) * 1000) :: Int
    T.hPutStrLn stderr ("linted " <> show count <> (if count == 1 then " file" else " files") <> " in " <> show ms <> "ms")
  when (any isNothing results || not (null ideas)) exitFailure
