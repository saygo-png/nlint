-- | The text of a file, and conversions between hnix positions and offsets into it.
module Source (
  Source (..),
  Range (..),
  SetPattern (..),
  mkSource,
  posToOffset,
  offsetToPos,
  lineColumn,
  slice,
  sliceSpan,
  skipTrivia,
  setPattern,
) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (elemIndex)
import Data.Text qualified as T
import Data.Vector.Unboxed qualified as U
import Nix (NPos (..), NSourcePos (..), SrcSpan (..))
import Nix.Utils (Path)
import Relude hiding (span)
import Text.Megaparsec.Pos (defaultTabWidth, mkPos, unPos)

-- | From the offset 'begin' up to 'end'.
data Range = Range {begin :: Int, end :: Int}
  deriving stock (Show, Eq)

-- | The text of a file, indexed for converting positions to offsets.
data Source = Source
  { text :: Text
  -- ^ The whole file.
  , lineStarts :: U.Vector Int
  -- ^ Offset of the first character of each line.
  }

-- | Indexes the text.
mkSource :: Text -> Source
mkSource text = Source{text, lineStarts = U.fromList (0 : [i + 1 | (i, '\n') <- zip [0 ..] (toString text)])}

-- | The line and column of a position, counting from 1.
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

-- | The column after the character. A tab moves to the next tab stop.
nextColumn :: Int -> Char -> Int
nextColumn col c = if c == '\t' then col + tab - ((col - 1) `rem` tab) else col + 1
  where
    tab = unPos defaultTabWidth

-- | The text from the first offset up to the second.
slice :: Source -> Int -> Int -> Text
slice src begin end = T.take (end - begin) (T.drop begin src.text)

-- | The text in the span, or Nothing if it is not in the text.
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

-- | Where the parts of a set pattern like @args\@{ a, b ? 1, ... }@ are.
data SetPattern = SetPattern
  { whole :: Range
  -- ^ From @args\@@ or @{@ to @}@ or @\@args@.
  , names :: [Range]
  -- ^ Each formal's name.
  , removals :: [Range]
  -- ^ What to remove to remove each formal: it, its default and a comma.
  , args :: Maybe Range
  -- ^ @args\@@ or @\@args@.
  }

-- | Reads the set pattern starting at the offset, given the formals with
-- where their defaults end. Nothing if the source doesn't match them.
setPattern :: Source -> Int -> [(Text, Maybe Int)] -> Maybe SetPattern
setPattern src start formals = do
  (prefix, open) <- if at start "{" then Just (Nothing, start) else argsBefore
  (items, close) <- go (open + 1) formals
  let (suffix, end) = argsAfter (close + 1)
  pure
    SetPattern
      { whole = Range start end
      , names = map fst items
      , removals = removals (map snd items)
      , args = prefix <|> suffix
      }
  where
    at i token = slice src i (i + T.length token) == token
    identifierLength i = T.length (T.takeWhile (\c -> isAlphaNum c || c `elem` ("_'-" :: String)) (T.drop i src.text))

    argsBefore = do
      let n = identifierLength start
          atSign = skipTrivia src (start + n)
          open = skipTrivia src (atSign + 1)
      guard (n > 0 && at atSign "@" && at open "{")
      pure (Just (Range start open), open)

    argsAfter afterClose =
      let atSign = skipTrivia src afterClose
          name = skipTrivia src (atSign + 1)
          n = identifierLength name
       in if at atSign "@" && n > 0 then (Just (Range afterClose (name + n)), name + n) else (Nothing, afterClose)

    -- Each formal as (its name, its end and the comma after it), and where the `}` is.
    go i = \case
      [] -> do
        let dots = skipTrivia src i
            close = if at dots "..." then skipTrivia src (dots + 3) else dots
        guard (at close "}")
        pure ([], close)
      (name, defaultEnd) : rest -> do
        let nameBegin = skipTrivia src i
            nameEnd = nameBegin + T.length name
            itemEnd = fromMaybe nameEnd defaultEnd
            next = skipTrivia src itemEnd
            comma = if at next "," then Just next else Nothing
        guard (at nameBegin name && identifierLength nameBegin == T.length name)
        (items, close) <- go (maybe next (+ 1) comma) rest
        pure ((Range nameBegin nameEnd, (nameBegin, itemEnd, comma)) : items, close)

    -- With the comma after it, or else the one before it.
    removals items = zipWith removal (Nothing : map (\(_, _, c) -> c) items) items
    removal before (begin, end, after) = case (after, before) of
      (Just comma, _) -> Range begin (comma + 1)
      (Nothing, Just comma) -> Range comma end
      (Nothing, Nothing) -> Range begin end
