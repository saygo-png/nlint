-- | The text of a file, and positions in it. Offsets are UTF-8 bytes,
-- which slice a 'Text' without reading what comes before.
module Source (
  Source (..),
  Range (..),
  Pos (..),
  mkSource,
  position,
  slice,
  skipTrivia,
  byteLength,
) where

import Data.ByteString qualified as B
import Data.Char (isSpace)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Unsafe qualified as T
import Idea (Pos (..))
import Relude

-- | From the offset 'begin' up to 'end'.
data Range = Range {begin :: Int, end :: Int}
  deriving stock (Show, Eq)

-- | The text of a file, with where its lines start.
data Source = Source
  { text :: Text
  , lineStarts :: Map Int Int
  -- ^ The offset of the first character of each line, to its number.
  }

-- | Indexes the text.
mkSource :: Text -> Source
mkSource text = Source{text, lineStarts = Map.fromDistinctAscList (zip (0 : map (+ 1) (B.elemIndices 10 (encodeUtf8 text))) [1 ..])}

-- | The line and column of an offset, counting from 1. A column is a character.
position :: Source -> Int -> Pos
position src offset = Pos{line, column = T.length (slice src lineStart offset) + 1}
  where
    (lineStart, line) = fromMaybe (0, 1) (Map.lookupLE offset src.lineStarts)

-- | The text from the first offset up to the second.
slice :: Source -> Int -> Int -> Text
slice src begin end = T.takeWord8 (end - max 0 begin) (T.dropWord8 (max 0 begin) src.text)

-- | The length of the text in bytes, as offsets count.
byteLength :: Text -> Int
byteLength = T.lengthWord8

-- | Skips whitespace and comments from an offset.
skipTrivia :: Source -> Int -> Int
skipTrivia src offset = offset + go (T.dropWord8 offset src.text)
  where
    go t
      | Just (c, _) <- T.uncons t, isSpace c = let (space, rest) = T.span isSpace t in byteLength space + go rest
      | "#" `T.isPrefixOf` t = let (comment, rest) = T.break (== '\n') t in byteLength comment + go rest
      | Just inside <- T.stripPrefix "/*" t =
          let (comment, rest) = T.breakOn "*/" inside
           in if T.null rest then 0 else 4 + byteLength comment + go (T.drop 2 rest)
      | otherwise = 0
