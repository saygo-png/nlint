{-# LANGUAGE DeriveAnyClass #-}

-- | Linting and fixing files. Pure: reading and writing them is up to the caller.
module Lint (lintText, lintFile, lintFiles, Linted (..), checksFor, ideasJSON) where

import Check (Check, context, runChecks)
import Checks
import Control.Parallel.Strategies (parList, parListChunk, rdeepseq, withStrategy)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Encode.Pretty (Config (..), Indent (..), defConfig, encodePretty')
import Data.Containers.ListUtils (nubOrdOn)
import Data.Text qualified as T
import Fix
import Idea
import Parse (parse)
import Relude hiding (universe)
import Source (mkSource, position)
import Syntax (universe)

-- | The checks to run, with the nixvim ones or not.
checksFor :: Bool -> [Check]
checksFor nixvim = defaultChecks <> (if nixvim then nixvimChecks else [])

-- | Lints the text of a Nix file, or says why it doesn't parse, a line per error.
lintText :: [Check] -> Text -> Either Text [Idea]
lintText checks txt = do
  let src = mkSource txt
      located (offset, message) = let p = position src offset in show p.line <> ":" <> show p.column <> ": " <> message
  ast <- first (T.intercalate "\n" . map located) (parse src)
  let ideasAt = runChecks (context src ast) checks
  pure
    . sortOn (\i -> (i.begin, i.end))
    -- A check can find the same thing from more than one node.
    . nubOrdOn (\i -> (i.hint, i.begin, i.end, i.to))
    . concat
    . withStrategy (parListChunk 64 rdeepseq)
    $ map ideasAt (universe ast)

-- | A linted file.
data Linted = Linted
  { text :: Text
  -- ^ Its text, fixed if it was fixed.
  , ideas :: [Idea]
  -- ^ The ideas left in it.
  , notes :: [Text]
  -- ^ What fixing did, and why it stopped early.
  }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- | Lints the file at the path, fixing it if asked, or says why it doesn't parse.
lintFile :: [Check] -> Bool -> FilePath -> Text -> Either Text Linted
lintFile checks fixing path input = do
  ideas <- first (T.intercalate "\n" . map ((toText path <> ":") <>) . lines) (lintText checks input)
  pure
    $ if not fixing
      then Linted input ideas []
      else
        -- Fixing lints again after each round of fixes.
        let r = fixText (lintText checks) input ideas
            n = length r.applied
         in Linted r.text r.remaining (maybeToList r.problem <> ["fixed " <> show n <> (if n == 1 then " idea" else " ideas") | n > 0])

-- | 'lintFile' for each file, in parallel.
lintFiles :: [Check] -> Bool -> [(FilePath, Text)] -> [Either Text Linted]
lintFiles checks fixing = withStrategy (parList rdeepseq) . map (uncurry (lintFile checks fixing))

-- | The ideas of the files as JSON.
ideasJSON :: [(FilePath, Idea)] -> LByteString
ideasJSON = encodePretty' defConfig{confIndent = Spaces 2} . map (uncurry ideaJSON)

-- | An idea in a file, as it's printed.
ideaJSON :: FilePath -> Idea -> Value
ideaJSON file i =
  object
    [ "file" .= file
    , "severity" .= ("Hint" :: Text)
    , "hint" .= i.hint
    , "startLine" .= i.begin.line
    , "startColumn" .= i.begin.column
    , "endLine" .= i.end.line
    , "endColumn" .= i.end.column
    , "from" .= i.from
    , "to" .= i.to
    , "why" .= i.why
    , "fixable" .= fixable i
    ]
