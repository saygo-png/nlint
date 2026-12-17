-- | The pure part of fixing: the edits of ideas, applied to the source.
-- "Lint" runs the rounds of fixes, as each parses its result.
module Fix (attempts, applyEdits) where

import Data.Char (isSpace)
import Data.Text qualified as T
import Data.Text.Unsafe (dropWord8, lengthWord8, takeWord8)
import Idea
import Relude hiding (span)

-- | The texts to try in a round of fixes, best first, with the ideas each one fixes:
-- every fixable idea whose edits don't overlap another's, then each on its own,
-- as one of them may make the file fail to parse. None when no idea can be fixed.
attempts :: Text -> [Idea] -> [([Idea], Text)]
attempts txt ideas
  | null fixes = []
  | otherwise = [(chosen, applyEdits txt (concatMap (.edits) chosen)) | chosen <- pickNonOverlapping fixes : map one fixes]
  where
    fixes = map (tidyIdea txt) (filter fixable ideas)

-- | Applies edits, which must not overlap.
applyEdits :: Text -> [Edit] -> Text
applyEdits txt = T.concat . go 0 . sortOn (.begin)
  where
    go pos [] = [dropWord8 pos txt]
    go pos (e : es) = slice pos e.begin : e.replacement : go e.end es
    slice a b = takeWord8 (b - a) (dropWord8 a txt)

-- | Greedily keeps fixable ideas whose edits don't overlap the ones kept before.
-- Earlier ideas win, outer ones before inner ones that start at the same place.
pickNonOverlapping :: [Idea] -> [Idea]
pickNonOverlapping = reverse . snd . foldl' step ([], []) . sortOn key
  where
    key i = (foldl' min maxBound (map (.begin) i.edits), Down (foldl' max 0 (map (.end) i.edits)))
    step (taken, kept) i
      | any (\e -> any (overlaps e) taken) i.edits = (taken, kept)
      | otherwise = (i.edits <> taken, i : kept)
    overlaps a b = (a.begin < b.end && b.begin < a.end) || a.begin == b.begin

-- | Tidies the deletions of the idea, see 'tidyDeletion'.
tidyIdea :: Text -> Idea -> Idea
tidyIdea txt i = if overlapping tidied then i else i{edits = tidied}
  where
    tidied = map (tidyDeletion txt) i.edits
    -- Deleting two things a space apart would take the space twice.
    overlapping edits = let sorted = sortOn (.begin) edits in or (zipWith (\a b -> a.end > b.begin) sorted (drop 1 sorted))

-- | Deleting something should not leave a blank line or a double space behind.
tidyDeletion :: Text -> Edit -> Edit
tidyDeletion txt e
  | not (T.null e.replacement) = e
  | ownLine = Edit lineStart (min (lengthWord8 txt) (lineEnd + 1)) e.replacement
  | T.all isHorizontal rest = Edit (e.begin - lengthWord8 (T.takeWhileEnd isHorizontal before)) lineEnd e.replacement
  | precededBySpace = Edit e.begin (e.end + lengthWord8 (T.takeWhile isHorizontal after)) e.replacement
  | otherwise = e
  where
    -- Offsets are bytes.
    before = takeWord8 e.begin txt
    after = dropWord8 e.end txt
    indent = T.takeWhileEnd isHorizontal before
    lineStart = e.begin - lengthWord8 indent
    rest = T.takeWhile (/= '\n') after
    lineEnd = e.end + lengthWord8 rest
    ownLine = (T.null (T.dropWhileEnd isHorizontal before) || T.isSuffixOf "\n" (T.dropWhileEnd isHorizontal before)) && T.all isSpace rest
    precededBySpace = T.null before || maybe False (isSpace . snd) (T.unsnoc before)
    isHorizontal c = c == ' ' || c == '\t'
