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
  charAt,
  from,
  trim,
  skipTrivia,
  setPattern,
) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (elemIndex)
import Data.Text qualified as T
import Data.Vector.Unboxed qualified as U
import Nix (NPos (..), NSourcePos (..))
import Nix.Utils (Path)
import Relude hiding (span)
import Text.Megaparsec.Pos (defaultTabWidth, mkPos, unPos)

-- | From the offset 'begin' up to 'end'.
data Range = Range {begin :: Int, end :: Int}
  deriving stock (Show, Eq)

-- | The text of a file, indexed for converting positions to offsets.
-- An array, as finding the nth character of a 'Text' means reading the n before it.
data Source = Source
  { chars :: U.Vector Char
  , lineStarts :: U.Vector Int
  -- ^ Offset of the first character of each line.
  }

-- | Indexes the text.
mkSource :: Text -> Source
mkSource text = Source{chars, lineStarts = U.cons 0 (U.map (+ 1) (U.elemIndices '\n' chars))}
  where
    chars = U.fromList (toString text)

-- | The line and column of a position, counting from 1.
lineColumn :: NSourcePos -> (Int, Int)
lineColumn (NSourcePos _ (NPos line) (NPos col)) = (unPos line, unPos col)

-- | Offset of a position, or Nothing if it is not in the text.
-- Columns count like megaparsec's: a tab moves to the next tab stop.
posToOffset :: Source -> NSourcePos -> Maybe Int
posToOffset src pos = do
  let (line, col) = lineColumn pos
  lineStart <- src.lineStarts U.!? (line - 1)
  let before = U.take (col - 1) (U.drop lineStart src.chars)
      -- Without tabs, a column is a character.
      untabbed = lineStart + col - 1 <$ guard (U.length before == col - 1 && U.all (\c -> c /= '\t' && c /= '\n') before)
  untabbed <|> (lineStart +) <$> elemIndex col (scanl nextColumn 1 (takeWhile (/= '\n') (from src lineStart)))

-- | The position of an offset, the inverse of 'posToOffset'.
offsetToPos :: Source -> Path -> Int -> Maybe NSourcePos
offsetToPos src name offset = do
  guard (offset >= 0 && offset <= U.length src.chars)
  let line = U.length (U.takeWhile (<= offset) src.lineStarts)
      lineStart = src.lineStarts U.! (line - 1)
      col = foldl' nextColumn 1 (take (offset - lineStart) (from src lineStart))
  pure $ NSourcePos name (NPos (mkPos line)) (NPos (mkPos col))

-- | The column after the character. A tab moves to the next tab stop.
nextColumn :: Int -> Char -> Int
nextColumn col c = if c == '\t' then col + tab - ((col - 1) `rem` tab) else col + 1
  where
    tab = unPos defaultTabWidth

-- | The text from the first offset up to the second.
slice :: Source -> Int -> Int -> Text
slice src begin end = toText (take (end - begin) (from src begin))

-- | The character at the offset.
charAt :: Source -> Int -> Maybe Char
charAt src offset = src.chars U.!? offset

-- | The characters from the offset to the end, read as they're needed.
from :: Source -> Int -> String
from src offset = U.toList (U.drop (max 0 offset) src.chars)

-- | The range without the whitespace at its start and end.
trim :: Source -> Range -> Range
trim src r = Range begin (max begin end)
  where
    spaceAt i = maybe False isSpace (src.chars U.!? i)
    begin = r.begin + length (takeWhile spaceAt [r.begin .. r.end - 1])
    end = r.end - length (takeWhile spaceAt [r.end - 1, r.end - 2 .. r.begin])

-- | Skips whitespace and comments from an offset.
skipTrivia :: Source -> Int -> Int
skipTrivia src offset = offset + go (from src offset)
  where
    go = \case
      c : rest | isSpace c -> 1 + go rest
      '#' : rest -> let (comment, rest') = break (== '\n') rest in 1 + length comment + go rest'
      '/' : '*' : rest -> maybe 0 (\n -> 2 + n + go (drop n rest)) (commentEnd rest)
      _ -> 0
    -- The length of a block comment after its @/*@, up to and with its @*/@.
    commentEnd :: String -> Maybe Int
    commentEnd = \case
      '*' : '/' : _ -> Just 2
      _ : rest -> (1 +) <$> commentEnd rest
      [] -> Nothing

-- | Where the parts of a set pattern like @args\@{ a, b ? 1, ... }@ are.
data SetPattern = SetPattern
  { whole :: Range
  -- ^ From @args\@@ or @{@ to @}@ or @\@args@.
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
      , removals = removals items
      , args = prefix <|> suffix
      }
  where
    at i token = slice src i (i + T.length token) == token
    identifierLength i = length (takeWhile (\c -> isAlphaNum c || c `elem` ("_'-" :: String)) (from src i))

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

    -- Each formal as (its start, its end and the comma after it), and where the `}` is.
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
        pure ((nameBegin, itemEnd, comma) : items, close)

    -- With the comma after it, or else the one before it.
    removals items = zipWith removal (Nothing : map (\(_, _, c) -> c) items) items
    removal before (begin, end, after) = case (after, before) of
      (Just comma, _) -> Range begin (comma + 1)
      (Nothing, Just comma) -> Range comma end
      (Nothing, Nothing) -> Range begin end
