-- | The text of a file, and conversions between hnix positions and offsets into it.
module Source (Source (..), mkSource, posToOffset, offsetToPos, slice, sliceSpan, skipTrivia) where

import Data.Char (isSpace)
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
mkSource text = Source{text, lineStarts = U.fromList . reverse . snd $ T.foldl' step (0, [0]) text}
  where
    step (!i, acc) c = (i + 1, if c == '\n' then i + 1 : acc else acc)

-- | Offset of a position, or Nothing if it is not in the text.
-- Columns count like megaparsec's: a tab moves to the next tab stop.
posToOffset :: Source -> NSourcePos -> Maybe Int
posToOffset src pos = do
  lineStart <- src.lineStarts U.!? (unPos (coerce pos.getSourceLine) - 1)
  let lineText = T.takeWhile (/= '\n') (T.drop lineStart src.text)
      target = unPos (coerce pos.getSourceColumn)
      go !col !i rest
        | col == target = Just (lineStart + i)
        | col > target = Nothing
        | otherwise = case T.uncons rest of
            Nothing -> Nothing
            Just (c, rest') ->
              go (nextColumn col c) (i + 1) rest'
  go 1 0 lineText

slice :: Source -> Int -> Int -> Text
slice src begin end = T.take (end - begin) (T.drop begin src.text)

sliceSpan :: Source -> SrcSpan -> Maybe Text
sliceSpan src span = slice src <$> posToOffset src span.getSpanBegin <*> posToOffset src span.getSpanEnd

-- | The position of an offset, the inverse of 'posToOffset'.
offsetToPos :: Source -> Path -> Int -> Maybe NSourcePos
offsetToPos src name offset = do
  guard (offset >= 0 && offset <= T.length src.text)
  let line = U.length (U.takeWhile (<= offset) src.lineStarts)
  lineStart <- src.lineStarts U.!? (line - 1)
  let col = T.foldl' (\c ch -> nextColumn c ch) 1 (slice src lineStart offset)
  pure $ NSourcePos name (NPos (mkPos line)) (NPos (mkPos col))

nextColumn :: Int -> Char -> Int
nextColumn col c = if c == '\t' then col + tab - ((col - 1) `rem` tab) else col + 1
  where
    tab = unPos defaultTabWidth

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
