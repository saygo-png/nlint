{-# LANGUAGE DeriveAnyClass #-}

-- | The text of a file, and positions in it. Offsets are UTF-8 bytes,
-- which slice a 'Text' without reading what comes before.
module Source (
  Source (..),
  Range (..),
  Pos (..),
  mkSource,
  position,
  slice,
  sliceToken,
  skipTrivia,
  byteLength,
  takeBytes,
  dropBytes,
) where

import Data.Array.ST (newArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, bounds, (!))
import Data.ByteString qualified as B
import Data.Char (isSpace)
import Data.Text qualified as T
import Data.Text.Foreign qualified as F
import Data.Text.Unsafe qualified as T
import Idea (Pos (..))
import Relude

-- | From the offset 'begin' up to 'end'.
data Range = Range {begin :: Int, end :: Int}
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | The text of a file, with where its lines start.
data Source = Source
  { text :: Text
  , lineStarts :: ~(UArray Int Int)
  -- ^ The offset of the first character of each line, by its number. Only worked out for a file with ideas.
  }
  deriving stock (Show, Eq)

-- | Indexes the text.
mkSource :: Text -> Source
mkSource text = Source{text, lineStarts}
  where
    lineStarts = runSTUArray $ do
      starts <- newArray (1, 1 + B.count newline bytes) 0
      let go line offset = for_ (B.elemIndex newline (B.drop offset bytes)) $ \i -> do
            writeArray starts line (offset + i + 1)
            go (line + 1) (offset + i + 1)
      go 2 0
      pure starts
    bytes = encodeUtf8 text
    newline = 10 :: Word8

-- | The line and column of an offset, counting from 1. A column is a character.
position :: Source -> Int -> Pos
position src offset = Pos{line, column = T.length (slice src lineStart offset) + 1}
  where
    lineStart = src.lineStarts ! line
    line = uncurry search (bounds src.lineStarts)
    -- The last line that starts at the offset or before it, which is between these.
    search low high
      | low >= high = low
      | src.lineStarts ! middle <= offset = search middle high
      | otherwise = search low (middle - 1)
      where
        middle = (low + high + 1) `div` 2

-- | The text from the first offset up to the second.
slice :: Source -> Int -> Int -> Text
slice src begin end = takeBytes (end - max 0 begin) (dropBytes (max 0 begin) src.text)

-- | The same, but from the start of a token to the end of one, inside the text. Checks nothing.
sliceToken :: Source -> Int -> Int -> Text
sliceToken src begin end = T.takeWord8 (end - begin) (T.dropWord8 begin src.text)

-- | The length of the text in bytes, as offsets count.
byteLength :: Text -> Int
byteLength = T.lengthWord8

-- | The first bytes of the text. Never splits a character: it takes all of the last one.
takeBytes :: Int -> Text -> Text
takeBytes n = F.takeWord8 (fromIntegral n)

-- | The text without its first bytes. Never splits a character: it drops all of the last one.
dropBytes :: Int -> Text -> Text
dropBytes n = F.dropWord8 (fromIntegral n)

-- | Skips whitespace and comments from an offset.
skipTrivia :: Source -> Int -> Int
skipTrivia src offset = offset + go (dropBytes offset src.text)
  where
    go t
      | Just (c, _) <- T.uncons t, isSpace c = let (space, rest) = T.span isSpace t in byteLength space + go rest
      | "#" `T.isPrefixOf` t = let (comment, rest) = T.break (== '\n') t in byteLength comment + go rest
      | Just inside <- T.stripPrefix "/*" t =
          let (comment, rest) = T.breakOn "*/" inside
           in if T.null rest then 0 else 4 + byteLength comment + go (T.drop 2 rest)
      | otherwise = 0
