{-# LANGUAGE CApiFFI #-}

-- | Nixon, a Nix parser written in Rust, through its C library.
-- It gives a lossless syntax tree: every token, whitespace and comments included.
module Nixon (
  Tree (..),
  Kind,
  parse,
  children,
  isTrivia,
) where

import Data.Array.IO (IOUArray, freeze, newArray_, writeArray)
import Data.Array.Unboxed (UArray, (!))
import Data.Text.Foreign qualified as T
import Foreign (Ptr, alloca, allocaBytes, castPtr, peek, peekByteOff)
import Foreign.C (CSize (..))
import Relude
import System.IO.Unsafe (unsafePerformIO)

-- | A syntax tree, as arrays indexed by element: every node and token.
-- The root is element 0. Offsets are UTF-8 bytes.
data Tree = Tree
  { kinds :: UArray Int Kind
  , starts :: UArray Int Int
  , ends :: UArray Int Int
  , firstChild :: UArray Int Int
  -- ^ -1 for none.
  , nextSibling :: UArray Int Int
  -- ^ -1 for none.
  }

-- | What an element is, one of nixon.h's @NIXON_SYNTAX_@ constants.
type Kind = Word8

data Document

foreign import capi unsafe "nixon.h nixon_parse" nixonParse :: Ptr Word8 -> CSize -> Ptr (Ptr Document) -> IO Word8

foreign import capi unsafe "nixon.h nixon_document_free" nixonFree :: Ptr Document -> IO ()

foreign import capi unsafe "nixon.h nixon_document_element_count" elementCount :: Ptr Document -> IO CSize

foreign import capi unsafe "nixon.h nixon_document_element" element :: Ptr Document -> Word32 -> Ptr () -> IO Word8

foreign import capi unsafe "nixon.h nixon_document_diagnostic_count" diagnosticCount :: Ptr Document -> IO CSize

foreign import capi unsafe "nixon.h nixon_document_diagnostic" diagnostic :: Ptr Document -> CSize -> Ptr () -> IO Word8

-- | The tree of the source, or its syntax errors as byte offsets and messages.
-- Nixon's other diagnostics, like undefined variables, aren't errors here.
parse :: Text -> Either [(Int, Text)] Tree
parse text = unsafePerformIO . T.withCStringLen text $ \(source, len) -> alloca $ \out -> do
  status <- nixonParse (castPtr source) (fromIntegral len) out
  if status /= 0
    then pure (Left [(0, "nixon could not parse this, status " <> show status)])
    else do
      doc <- peek out
      result <- read doc
      nixonFree doc
      pure result
  where
    read doc = do
      errors <- filter isSyntaxError <$> diagnostics doc
      if null errors then Right <$> tree doc else pure (Left [(offset, message) | (_, offset, message) <- errors])
    -- Unexpected tokens, end of file, invalid tokens, trailing input, too deep, and disabled features.
    isSyntaxError (kind, _, _) = kind <= 5

diagnostics :: Ptr Document -> IO [(Word8, Int, Text)]
diagnostics doc = do
  n <- fromIntegral <$> diagnosticCount doc :: IO Int
  allocaBytes 32 $ \d -> forM [0 .. n - 1] $ \i -> do
    _ <- diagnostic doc (fromIntegral i) d
    kind <- peekByteOff d 0
    start <- peekByteOff d 4 :: IO Word32
    message <- peekByteOff d 16
    len <- peekByteOff d 24 :: IO CSize
    text <- T.peekCStringLen (message, fromIntegral len)
    pure (kind, fromIntegral start, text)

tree :: Ptr Document -> IO Tree
tree doc = do
  n <- fromIntegral <$> elementCount doc
  kinds <- newArray_ (0, n - 1) :: IO (IOUArray Int Kind)
  starts <- newArray_ (0, n - 1) :: IO (IOUArray Int Int)
  ends <- newArray_ (0, n - 1) :: IO (IOUArray Int Int)
  firstChild <- newArray_ (0, n - 1) :: IO (IOUArray Int Int)
  nextSibling <- newArray_ (0, n - 1) :: IO (IOUArray Int Int)
  let link :: Word32 -> Int
      link i = if i == maxBound then -1 else fromIntegral i
  allocaBytes 24 $ \el -> for_ [0 .. n - 1] $ \i -> do
    _ <- element doc (fromIntegral i) el
    writeArray kinds i =<< peekByteOff el 0
    writeArray starts i . fromIntegral =<< (peekByteOff el 4 :: IO Word32)
    writeArray ends i . fromIntegral =<< (peekByteOff el 8 :: IO Word32)
    writeArray firstChild i . link =<< peekByteOff el 16
    writeArray nextSibling i . link =<< peekByteOff el 20
  Tree <$> freeze kinds <*> freeze starts <*> freeze ends <*> freeze firstChild <*> freeze nextSibling

-- | The elements right inside the element, tokens included.
children :: Tree -> Int -> [Int]
children t i = go (t.firstChild ! i)
  where
    go c = if c < 0 then [] else c : go (t.nextSibling ! c)

-- | Whitespace and comments.
isTrivia :: Kind -> Bool
isTrivia k = k >= 2 && k <= 5
