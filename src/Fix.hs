-- | Applying the edits of ideas to the source.
module Fix (fixText, FixResult (..), applyEdits) where

import Data.Char (isSpace)
import Data.Text qualified as T
import Data.Text.Unsafe (dropWord8, lengthWord8, takeWord8)
import Idea
import Relude hiding (span)

-- | What fixing a file did.
data FixResult = FixResult
  { text :: Text
  -- ^ The fixed text. Always parses.
  , applied :: [Idea]
  -- ^ The ideas that were fixed, in the order they were applied.
  , remaining :: [Idea]
  -- ^ The ideas in the fixed text.
  , problem :: Maybe Text
  -- ^ Why fixing stopped before every fixable idea was fixed.
  }

-- | Fixes the text until no fixable idea is left, starting from the text's ideas.
-- Each round applies every fixable idea whose edits don't overlap, then lints again,
-- as a fix can make another fixable (removing the last inherit of a let leaves an empty let)
-- and ideas that overlapped get fixed against the new text.
fixText :: (Text -> Either Text [Idea]) -> Text -> [Idea] -> FixResult
fixText lintText = go (100 :: Int) []
  where
    go rounds applied txt ideas
      | null fixes = done Nothing
      -- Only fixes that keep making new work get here, which is a bug in a check.
      | rounds <= 0 = done (Just "Gave up: fixes keep producing more fixes")
      | otherwise = case firstThatParses (pickNonOverlapping fixes : map one fixes) of
          Right (chosen, txt', ideas') -> go (rounds - 1) (applied <> chosen) txt' ideas'
          Left err -> done (Just ("Fixing would make the file fail to parse: " <> err))
      where
        fixes = map (tidyIdea txt) (filter fixable ideas)
        done = FixResult txt applied ideas

        -- If the fixes together break the file, try them on their own: one may be at fault.
        firstThatParses = \case
          [] -> Left "no fix left to try"
          chosen : rest ->
            let txt' = applyIdeas txt chosen
             in case lintText txt' of
                  Right ideas' -> Right (chosen, txt', ideas')
                  Left err -> if null rest then Left err else firstThatParses rest

-- | Applies the edits of the ideas, which must not overlap.
applyIdeas :: Text -> [Idea] -> Text
applyIdeas txt = applyEdits txt . concatMap (.edits)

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
