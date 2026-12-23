{-# LANGUAGE CApiFFI #-}

-- | Nixon, a Nix parser written in Rust, through its C library.
-- It gives a lossless syntax tree: every token, whitespace and comments included.
-- The layout of its structs and its constants come from nixon.h, through hsc2hs.
module Nixon (
  Tree (..),
  Kind,
  parse,
  children,
  firstChildOf,
  nextSiblingOf,
  startOf,
  endOf,
  isTrivia,
) where

import Control.Exception (finally)
import Data.Array.Base (unsafeFreeze, unsafeWrite)
import Data.Array.IO (IOUArray, newArray_)
import Data.Array.Unboxed (UArray, (!))
import Data.Text.Foreign qualified as T
import Foreign (Ptr, alloca, allocaBytes, castPtr, peek, peekByteOff)
import Foreign.C (CSize (..))
import Relude

#include "nixon.h"

-- | A syntax tree, as arrays indexed by element: every node and token.
-- The root is element 0. Offsets are UTF-8 bytes.
data Tree = Tree
  { kinds :: UArray Int Kind
  , starts :: UArray Int Int32
  , ends :: UArray Int Int32
  , firstChild :: UArray Int Int32
  -- ^ -1 for none.
  , nextSibling :: UArray Int Int32
  -- ^ -1 for none.
  }

-- | What an element is, one of nixon.h's @NIXON_SYNTAX_@ constants.
type Kind = Word8

data Document

-- Unsafe calls hold up garbage collection on the other threads, but safe ones take longer to make,
-- longer than parsing most files does.
foreign import capi safe "nixon.h nixon_parse" nixonParseLarge :: Ptr Word8 -> CSize -> Ptr (Ptr Document) -> IO Word8

foreign import capi unsafe "nixon.h nixon_parse" nixonParseSmall :: Ptr Word8 -> CSize -> Ptr (Ptr Document) -> IO Word8

foreign import capi unsafe "nixon.h nixon_document_free" nixonFree :: Ptr Document -> IO ()

foreign import capi unsafe "nixon.h nixon_document_element_count" elementCount :: Ptr Document -> IO CSize

foreign import capi unsafe "nixon.h nixon_document_element" element :: Ptr Document -> Word32 -> Ptr () -> IO Word8

foreign import capi unsafe "nixon.h nixon_document_diagnostic_count" diagnosticCount :: Ptr Document -> IO CSize

foreign import capi unsafe "nixon.h nixon_document_diagnostic" diagnostic :: Ptr Document -> CSize -> Ptr () -> IO Word8

-- | The tree of the source, with the problems Nix would reject it for but that don't stop parsing,
-- like a duplicate attribute, from where to where, and why. Or the syntax errors in it, where and why.
parse :: Text -> IO (Either [(Int, Text)] (Tree, [(Int, Int, Text)]))
parse text = T.withCStringLen text $ \(source, len) -> alloca $ \out -> do
  status <- (if len > 65536 then nixonParseLarge else nixonParseSmall) (castPtr source) (fromIntegral len) out
  if status /= #{const NIXON_STATUS_OK}
    then pure (Left [(0, "nixon could not parse this, status " <> show status)])
    else do
      doc <- peek out
      read doc `finally` nixonFree doc
  where
    read doc = do
      found <- diagnostics doc
      let errors = [(begin, message) | (kind, begin, _, message) <- found, kind <= #{const NIXON_DIAGNOSTIC_EXPERIMENTAL_FEATURE_DISABLED}]
          problems = [(begin, end, message) | (kind, begin, end, message) <- found, kind `elem` rejected]
      if null errors then Right . (,problems) <$> tree doc else pure (Left errors)
    -- Not URL literals, which a check is for, nor dynamic attributes in a let, which Nix accepts,
    -- nor undefined variables, as nixon sees one in @\"$${x}\"@.
    rejected :: [Word8]
    rejected =
      [ #{const NIXON_DIAGNOSTIC_INTEGER_OVERFLOW}
      , #{const NIXON_DIAGNOSTIC_FLOAT_OUT_OF_RANGE}
      , #{const NIXON_DIAGNOSTIC_TRAILING_SLASH_PATH}
      , #{const NIXON_DIAGNOSTIC_DUPLICATE_FORMAL}
      , #{const NIXON_DIAGNOSTIC_DUPLICATE_ATTRIBUTE}
      , #{const NIXON_DIAGNOSTIC_CONFLICTING_ATTRIBUTE}
      , #{const NIXON_DIAGNOSTIC_DYNAMIC_ATTRIBUTE_IN_INHERIT}
      ]

diagnostics :: Ptr Document -> IO [(Word8, Int, Int, Text)]
diagnostics doc = do
  n <- fromIntegral <$> diagnosticCount doc :: IO Int
  allocaBytes #{size NixonDiagnostic} $ \d -> forM [0 .. n - 1] $ \i -> do
    _ <- diagnostic doc (fromIntegral i) d
    kind <- #{peek NixonDiagnostic, kind} d
    start <- #{peek NixonDiagnostic, start} d :: IO Word32
    end <- #{peek NixonDiagnostic, end} d :: IO Word32
    message <- #{peek NixonDiagnostic, message.data} d
    len <- #{peek NixonDiagnostic, message.len} d :: IO CSize
    text <- T.peekCStringLen (message, fromIntegral len)
    pure (kind, fromIntegral start, fromIntegral end, text)

tree :: Ptr Document -> IO Tree
tree doc = do
  n <- fromIntegral <$> elementCount doc
  kinds <- newArray_ (0, n - 1) :: IO (IOUArray Int Kind)
  starts <- newArray_ (0, n - 1) :: IO (IOUArray Int Int32)
  ends <- newArray_ (0, n - 1) :: IO (IOUArray Int Int32)
  firstChild <- newArray_ (0, n - 1) :: IO (IOUArray Int Int32)
  nextSibling <- newArray_ (0, n - 1) :: IO (IOUArray Int Int32)
  allocaBytes #{size NixonElement} $ \el -> for_ [0 .. n - 1] $ \i -> do
    _ <- element doc (fromIntegral i) el
    unsafeWrite kinds i =<< #{peek NixonElement, kind} el
    unsafeWrite starts i . fromIntegral =<< (#{peek NixonElement, start} el :: IO Word32)
    unsafeWrite ends i . fromIntegral =<< (#{peek NixonElement, end} el :: IO Word32)
    unsafeWrite firstChild i . link =<< #{peek NixonElement, first_child} el
    unsafeWrite nextSibling i . link =<< #{peek NixonElement, next_sibling} el
  -- Nothing writes to them from here on.
  Tree <$> unsafeFreeze kinds <*> unsafeFreeze starts <*> unsafeFreeze ends <*> unsafeFreeze firstChild <*> unsafeFreeze nextSibling
  where
    link :: Word32 -> Int32
    link i = if i == #{const NIXON_ELEMENT_NONE} then -1 else fromIntegral i

-- | The elements right inside the element, tokens included.
children :: Tree -> Int -> [Int]
children t i = go (firstChildOf t i)
  where
    go c = if c < 0 then [] else c : go (nextSiblingOf t c)

-- | The first element right inside the element, -1 for none.
firstChildOf :: Tree -> Int -> Int
firstChildOf t i = fromIntegral (t.firstChild ! i)

-- | The element after the element in the same one, -1 for none.
nextSiblingOf :: Tree -> Int -> Int
nextSiblingOf t i = fromIntegral (t.nextSibling ! i)

-- | The offset the element starts at.
startOf :: Tree -> Int -> Int
startOf t i = fromIntegral (t.starts ! i)

-- | The offset the element ends at.
endOf :: Tree -> Int -> Int
endOf t i = fromIntegral (t.ends ! i)

-- | Whitespace and comments.
isTrivia :: Kind -> Bool
isTrivia k = k >= #{const NIXON_SYNTAX_WHITESPACE} && k <= #{const NIXON_SYNTAX_DOC_COMMENT}
