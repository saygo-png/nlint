{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The nlint command: all the reading, writing and printing.
module Main (main) where

import Config
import Data.ByteString qualified as B
import Data.ByteString.Builder (Builder, byteString, toLazyByteString)
import Data.Map.Strict qualified as Map
import Data.Text.IO qualified as T
import GHC.Clock (getMonotonicTime)
import Idea (Idea (..), Severity (Ignore), fixable)
import Lint
import Options.Applicative
import Pretty (ideaPretty, summaryPretty)
import Relude hiding (fix)
import System.Directory.OsPath (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.Exit (ExitCode (..))
import System.IO (hIsTerminalDevice, hSetEncoding, utf8)
import System.OsPath (OsPath, decodeFS, encodeFS, osp, takeExtension, unpack, unsafeFromChar, (</>))
import System.Posix.Process (exitImmediately)

data Options = Options
  { fix :: Bool
  , nixpkgs :: Bool
  , nixvim :: Bool
  , toStdout :: Bool
  , json :: Bool
  , configs :: [FilePath]
  , ignored :: [Text]
  , toDefault :: Bool
  , files :: [FilePath]
  }

-- | What's left of a linted file once its ideas are rendered.
data Report = Report
  { rendered :: ByteString
  -- ^ Its ideas as they're printed.
  , hints :: Map Text Int
  -- ^ How many ideas each check has.
  , fixes :: Int
  -- ^ How many of its ideas --fix can fix.
  , notes :: [Text]
  , output :: Maybe Text
  -- ^ The text to write, if there's any.
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- | The command line, with its help. Checks to ignore are read as given.
parserInfo :: (Text -> Either Text Text) -> ParserInfo Options
parserInfo readCheck =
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
      configs <- many (strOption (long "hint" <> metavar "FILE" <> help "Config file to use instead of .nlint.yaml"))
      ignored <- many (option (eitherReader (first toString . readCheck . toText)) (long "ignore" <> metavar "CHECK" <> help "Ignore a check"))
      toDefault <- switch (long "default" <> help "Print a config file to start from, which ignores the checks that have ideas for the files")
      files <- many file
      pure Options{..}
    file :: Parser FilePath
    file = strArgument (metavar "PATH..." <> help "Nix files to lint, or directories to lint every .nix file in")

-- | The options, or exits with the help or what's wrong with them.
parseArguments :: (Text -> Either Text Text) -> [String] -> IO Options
parseArguments readCheck args = handleParseResult (missing =<< execParserPure defaultPrefs (parserInfo readCheck) args)
  where
    missing opts
      | null opts.files && not opts.toDefault = Failure (parserFailure defaultPrefs (parserInfo readCheck) (ErrorMsg "Missing: PATH...") mempty)
      | otherwise = pure opts

-- | A path to lint, or to look for files to lint in.
data Entry = File OsPath | Directory OsPath

-- | The paths that are files, and in place of each directory every @.nix@ file under it,
-- sorted. Hidden entries and symlinked directories are skipped.
-- There can be many, and an 'OsPath' takes far less memory than a 'FilePath'.
expandPaths :: [OsPath] -> IO [OsPath]
expandPaths = go <=< traverse (\path -> (\isDir -> if isDir then Directory path else File path) <$> doesDirectoryExist path)
  where
    -- A level of directories at a time, so many are read at once.
    go entries
      | null [() | Directory _ <- entries] = pure [path | File path <- entries]
      | otherwise = go . concat =<< concurrently expandEntry entries
    expandEntry = \case
      File path -> pure [File path]
      Directory path -> mapMaybeM (entryOf . (path </>)) . sort . filter (not . isHidden) =<< listDirectory path
    entryOf path =
      doesDirectoryExist path >>= \case
        True -> (\isLink -> if isLink then Nothing else Just (Directory path)) <$> pathIsSymbolicLink path
        False -> pure (if takeExtension path == [osp|.nix|] then Just (File path) else Nothing)
    isHidden name = listToMaybe (unpack name) == Just (unsafeFromChar '.')

-- | Lints the files given on the command line.
main :: IO ()
main = do
  -- Nix files are UTF-8 whatever the locale says.
  traverse_ (`hSetEncoding` utf8) [stdout, stderr]
  args <- getArgs
  -- Which config to read is an argument, and the config has arguments too, and checks to name in them.
  given <- parseArguments Right args
  (root, config) <- either (die . toString) pure =<< loadConfig given.configs
  opts <- if null config.arguments && null given.ignored then pure given else parseArguments (knownCheck (ruleNames config)) (map toString config.arguments <> args)
  start <- getMonotonicTime
  roots <- traverse encodeFS opts.files
  paths <- expandPaths roots
  when (opts.toStdout && (not opts.fix || length paths /= 1)) $ die "--stdout needs --fix and exactly one file"
  let groups = [Nixpkgs | opts.nixpkgs] <> [Nixvim | opts.nixvim]
      lintsOf = lintsFor (config <> mempty{rules = [Rule Ignore opts.ignored Nothing Nothing | not (null opts.ignored)]}) groups
      -- What to look for in any file, if the config doesn't look at paths. Working that out for
      -- each file takes a while, and so does resolving symlinks.
      sameLints = lintsOf ""
  -- Colors only for a terminal, and not if NO_COLOR is set (https://no-color.org).
  color <- (&&) <$> hIsTerminalDevice stdout <*> (maybe True null <$> lookupEnv "NO_COLOR")
  let render path idea
        | opts.toDefault || opts.toStdout = []
        | opts.json = [ideaJSON path idea]
        | otherwise = [byteString (encodeUtf8 (ideaPretty color path idea <> "\n"))]
      together :: [Builder] -> ByteString
      -- Copied, as it can hold on to a much larger buffer.
      together pieces = B.copy (toStrict (toLazyByteString (mconcat (if opts.json then intersperse "," pieces else pieces))))
  -- Each file goes from reading to rendering before the next, so only a few are in memory at once.
  results <- flip concurrently paths $ \osPath -> do
    path <- decodeFS osPath
    lints <- if any (isJust . (.within)) config.rules then lintsOf <$> relativeTo root path else pure sameLints
    input <- decodeUtf8 <$> readFileBS path
    linted <- lintFile (opts.fix && not opts.toDefault) lints path input
    forM linted $ \file ->
      evaluateNF
        Report
          { rendered = together (concatMap (render path) file.ideas)
          , hints = Map.fromListWith (+) [(idea.hint, 1) | idea <- file.ideas]
          , fixes = length (filter fixable file.ideas)
          , notes = notes file
          , output = if opts.toStdout || file.text /= input then Just file.text else Nothing
          }
  forM_ (zip paths results) $ \case
    (_, Left err) -> T.hPutStrLn stderr err
    (osPath, Right file) -> do
      path <- decodeFS osPath
      traverse_ (\note -> T.hPutStrLn stderr (toText path <> ": " <> note)) file.notes
      traverse_ (if opts.toStdout then putText else writeFileBS path . encodeUtf8) file.output
  let reports = rights results
      rendered = filter (not . B.null) (map (.rendered) reports)
      hints = Map.unionsWith (+) (map (.hints) reports)
      count = sum hints
  if
    | opts.toDefault -> putText (defaultYaml hints)
    | opts.toStdout -> pass
    | opts.json -> traverse_ putBS (["["] <> intersperse "," rendered <> ["]\n"])
    | otherwise -> traverse_ putBS rendered *> putText (summaryPretty color count (sum (map (.fixes) reports)))
  -- After a directory, say how much was linted: the ideas alone do not tell.
  whenM (anyM doesDirectoryExist roots) $ do
    end <- getMonotonicTime
    let files = length paths
        ms = round ((end - start) * 1000) :: Int
    T.hPutStrLn stderr ("linted " <> show files <> (if files == 1 then " file" else " files") <> " in " <> show ms <> "ms")
  let code = if any isLeft results || (count > 0 && not opts.toDefault) then ExitFailure 1 else ExitSuccess
  -- Exiting as usual first collects garbage and stops every thread, which takes about half a millisecond,
  -- a lot next to a small file. The price: +RTS -s and -p have nothing to say.
  traverse_ hFlush [stdout, stderr]
  exitImmediately code
