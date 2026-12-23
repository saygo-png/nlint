-- | The ideas printed for people to read, in the style of hlint, with colors
-- made from plain ANSI escape codes.
module Pretty (ideaPretty, summaryPretty) where

import Data.Text qualified as T
import Idea
import Relude

-- | How many ideas there are, given how many there are and how many of them can be fixed. In color if asked.
summaryPretty :: Bool -> Int -> Int -> Text
summaryPretty _ 0 _ = "No ideas\n"
summaryPretty color count fixes =
  sgr color bold (show count <> (if count == 1 then " idea" else " ideas"))
    <> (if fixes > 0 then ", " <> sgr color green (show fixes <> " fixable with --fix") else "")
    <> "\n"

-- | An idea in a file for people to read, in the style of hlint: where it is, the check,
-- why, and the code before and after. In color if asked.
ideaPretty :: Bool -> FilePath -> Idea -> Text
ideaPretty color file i =
  T.unlines
    $ [ sgr color bold (toText file <> ":" <> range <> ":")
          <> " "
          <> sgr color (if i.severity == Error then red else yellow) (show i.severity <> ": " <> i.hint)
          <> (if fixable i then sgr color green " (fixable)" else "")
      , i.why
      , "Found:"
      , indent red i.from
      ]
    <> maybe [] (\to -> ["Perhaps:", indent green to]) i.to
  where
    pos p = show p.line <> ":" <> show p.column
    range = pos i.begin <> "-" <> pos i.end
    -- Each line is colored on its own, so a pager showing part of it still colors it.
    indent code = T.intercalate "\n" . map (("  " <>) . sgr color code) . T.splitOn "\n"

-- | Wraps the text in an ANSI escape code and a reset, if colors are on.
sgr :: Bool -> Text -> Text -> Text
sgr color code t
  | color && not (T.null t) = "\ESC[" <> code <> "m" <> t <> "\ESC[0m"
  | otherwise = t

bold, red, green, yellow :: Text
bold = "1"
red = "31"
green = "32"
yellow = "33"
