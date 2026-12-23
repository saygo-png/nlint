-- | The ideas printed for people to read, in the style of hlint, with colors
-- made from plain ANSI escape codes.
module Pretty (ideasPretty) where

import Data.Text qualified as T
import Idea
import Relude

-- | The ideas of the files for people to read: each with where it is, the check,
-- why, and the code before and after, then how many there are. In color if asked.
ideasPretty :: Bool -> [(FilePath, Idea)] -> Text
ideasPretty _ [] = "No ideas\n"
ideasPretty color ideas = T.unlines (map (uncurry (ideaPretty color)) ideas) <> summary
  where
    count = length ideas
    fixes = length (filter (fixable . snd) ideas)
    summary =
      sgr color bold (plural count "idea")
        <> (if fixes > 0 then ", " <> sgr color green (show fixes <> " fixable with --fix") else "")
        <> "\n"
    plural n word = show n <> " " <> word <> (if n == 1 then "" else "s")

-- | An idea in a file, in the style of hlint.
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
