-- | The text of a file, and conversions between hnix positions and offsets into it.
module Source (Source (..), mkSource, posToOffset, offsetToPos, lineColumn, slice, sliceSpan, skipTrivia) where

import Data.Char (isSpace)
import Data.List (elemIndex)
import Data.Text qualified as T
import Data.Vector.Unboxed qualified as U
import Nix (NPos (..), NSourcePos (..), SrcSpan (..))
import Nix.Utils (Path)
import Relude hiding (span)
import Text.Megaparsec.Pos (defaultTabWidth, mkPos, unPos)

data Source = Source
  { text :: Text
  , lineStarts :: U.Vector Int
  -- ^ Offset of the first character of each line.
  }

mkSource :: Text -> Source
mkSource text = Source{text, lineStarts = U.fromList (0 : [i + 1 | (i, '\n') <- zip [0 ..] (toString text)])}

lineColumn :: NSourcePos -> (Int, Int)
lineColumn (NSourcePos _ (NPos line) (NPos col)) = (unPos line, unPos col)

-- | Offset of a position, or Nothing if it is not in the text.
-- Columns count like megaparsec's: a tab moves to the next tab stop.
posToOffset :: Source -> NSourcePos -> Maybe Int
posToOffset src pos = do
  let (line, col) = lineColumn pos
  lineStart <- src.lineStarts U.!? (line - 1)
  let lineText = toString (T.takeWhile (/= '\n') (T.drop lineStart src.text))
  (lineStart +) <$> elemIndex col (scanl nextColumn 1 lineText)

-- | The position of an offset, the inverse of 'posToOffset'.
offsetToPos :: Source -> Path -> Int -> Maybe NSourcePos
offsetToPos src name offset = do
  guard (offset >= 0 && offset <= T.length src.text)
  let line = U.length (U.takeWhile (<= offset) src.lineStarts)
      col = T.foldl' nextColumn 1 (slice src (src.lineStarts U.! (line - 1)) offset)
  pure $ NSourcePos name (NPos (mkPos line)) (NPos (mkPos col))

nextColumn :: Int -> Char -> Int
nextColumn col c = if c == '\t' then col + tab - ((col - 1) `rem` tab) else col + 1
  where
    tab = unPos defaultTabWidth

slice :: Source -> Int -> Int -> Text
slice src begin end = T.take (end - begin) (T.drop begin src.text)

sliceSpan :: Source -> SrcSpan -> Maybe Text
sliceSpan src span = slice src <$> posToOffset src span.getSpanBegin <*> posToOffset src span.getSpanEnd

-- | Skips whitespace and comments from an offset.
skipTrivia :: Source -> Int -> Int
skipTrivia src offset = offset + go (T.drop offset src.text)
  where
    go t
      | Just (c, rest) <- T.uncons t, isSpace c = 1 + go rest
      | Just rest <- T.stripPrefix "#" t =
          let (comment, rest') = T.break (== '\n') rest in 1 + T.length comment + go rest'
      | Just rest <- T.stripPrefix "/*" t =
          let (comment, rest') = T.breakOn "*/" rest
           in if T.null rest' then 0 else 4 + T.length comment + go (T.drop 2 rest')
      | otherwise = 0
