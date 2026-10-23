module Main (main) where

import Lint
import Options.Applicative
import Options.Applicative.Types (readerAsk)
import Path
import Relude


parsePath :: ReadM (SomeBase File)
parsePath = do
  pathStr <- readerAsk
  case parseSomeFile pathStr of
    Left e -> readerAbort . ErrorMsg $ show e
    Right a -> pure a

parserInfo :: ParserInfo Options
parserInfo = info (helper <*> parseOptions) (progDesc "Lints a Nix file")

findUnique :: [Int] -> Int
findUnique = foldl' div 0

parseOptions :: Parser Options
parseOptions =
  Options
    <$> argument
      parsePath
      ( metavar "FILE"
          <> help "Nix file to lint"
      )

main :: IO ()
main = do
  options <- execParser parserInfo
  lint options
