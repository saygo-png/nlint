-- | The pure part of fixing: the edits of ideas, applied to the source.
-- "Lint" runs the rounds of fixes, as each parses its result.
module Fix (attempts, applyEdits) where

import Data.Char (isSpace)
import Data.List (partition)
import Data.Text qualified as T
import Idea
import Relude hiding (span)
import Source (byteLength, dropBytes, takeBytes)

-- | The texts to try in a round of fixes, best first, with the ideas each one fixes:
-- every fixable idea whose edits don't overlap another's, then each on its own,
-- as one of them may make the file fail to parse. None when no idea can be fixed.
-- Ideas that add names go first and without the others, which could remove
-- what binds a name because nothing used it yet.
attempts :: Text -> [Idea] -> [([Idea], Text)]
attempts txt ideas
  | null fixes = []
  | otherwise = [(chosen, applyEdits txt (concatMap (.edits) chosen)) | chosen <- filter (not . null) [pickNonOverlapping adding, pickNonOverlapping others] <> map one fixes]
  where
    fixes = map (tidyIdea txt) (filter fixable ideas)
    (adding, others) = partition (.addsNames) fixes

-- | Applies edits, which must not overlap.
applyEdits :: Text -> [Edit] -> Text
applyEdits txt = T.concat . go 0 . sortOn (.begin)
  where
    go pos [] = [dropBytes pos txt]
    go pos (e : es) = slice pos e.begin : e.replacement : go e.end es
    slice a b = takeBytes (b - a) (dropBytes a txt)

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

-- | Deleting something should not leave a blank line, a double space or a space before a @;@ behind.
tidyDeletion :: Text -> Edit -> Edit
tidyDeletion txt e
  | not (T.null e.replacement) = e
  | ownLine = Edit lineStart (min (byteLength txt) (lineEnd + 1)) e.replacement
  | T.all isHorizontal rest = Edit (e.begin - byteLength (T.takeWhileEnd isHorizontal before)) lineEnd e.replacement
  | ";" `T.isPrefixOf` after && not afterLineComment = Edit (e.begin - byteLength (T.takeWhileEnd isSpace before)) e.end e.replacement
  | precededBySpace = Edit e.begin (e.end + byteLength (T.takeWhile isHorizontal after)) e.replacement
  | otherwise = e
  where
    -- Offsets are bytes.
    before = takeBytes e.begin txt
    after = dropBytes e.end txt
    indent = T.takeWhileEnd isHorizontal before
    lineStart = e.begin - byteLength indent
    rest = T.takeWhile (/= '\n') after
    lineEnd = e.end + byteLength rest
    ownLine = (T.null (T.dropWhileEnd isHorizontal before) || T.isSuffixOf "\n" (T.dropWhileEnd isHorizontal before)) && T.all isSpace rest
    precededBySpace = T.null before || maybe False (isSpace . snd) (T.unsnoc before)
    -- Joining the lines would put the ; in the comment. A string with a # counts as one too, which only leaves the space.
    afterLineComment = "\n" `T.isInfixOf` T.takeWhileEnd isSpace before && "#" `T.isInfixOf` T.takeWhileEnd (/= '\n') (T.dropWhileEnd isSpace before)
    isHorizontal c = c == ' ' || c == '\t'
