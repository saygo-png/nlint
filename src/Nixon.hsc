{-# LANGUAGE CApiFFI #-}

-- | Nixon, a Nix parser written in Rust, through its C library.
-- It gives a lossless syntax tree: every token, whitespace and comments included.
-- The layout of its structs and its constants come from nixon.h, through hsc2hs.
module Nixon (
  Tree,
  Kind,
  parse,
  kindOf,
  firstChildOf,
  nextSiblingOf,
  startOf,
  endOf,
) where

import Control.Exception (finally)
import Data.Array.Base (unsafeAt, unsafeFreeze, unsafeRead, unsafeWrite)
import Data.Array.IO (IOUArray, newArray_)
import Data.Array.Unboxed (UArray)
import Data.Text.Foreign qualified as T
import Foreign (Ptr, alloca, allocaBytes, castPtr, peek, peekByteOff)
import Foreign.C (CSize (..))
import Relude

#include "nixon.h"

-- | A syntax tree, as arrays indexed by element: every node and token, but for whitespace and comments.
-- Those have an index too, but no element leads to them, and a node starts at its first token,
-- while nixon's starts with the whitespace before that. The root is element 0. Offsets are UTF-8 bytes.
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
  let -- The element nixon links to, or if it's whitespace or a comment, the next that isn't.
      solid :: Word32 -> IO Int32
      solid i
        | i == #{const NIXON_ELEMENT_NONE} = pure (-1)
        | otherwise = do
            kind <- unsafeRead kinds (fromIntegral i)
            if isTrivia kind then unsafeRead nextSibling (fromIntegral i) else pure (fromIntegral i)
      -- From the last element to the first, as nixon only links to later ones.
      copy el i = when (i >= 0) $ do
        _ <- element doc (fromIntegral i) el
        child <- solid =<< #{peek NixonElement, first_child} el
        start <- if child < 0 then fromIntegral <$> (#{peek NixonElement, start} el :: IO Word32) else unsafeRead starts (fromIntegral child)
        unsafeWrite kinds i =<< #{peek NixonElement, kind} el
        unsafeWrite starts i start
        unsafeWrite ends i . fromIntegral =<< (#{peek NixonElement, end} el :: IO Word32)
        unsafeWrite firstChild i child
        unsafeWrite nextSibling i =<< solid =<< #{peek NixonElement, next_sibling} el
        copy el (i - 1)
  allocaBytes #{size NixonElement} $ \el -> copy el (n - 1)
  -- Nothing writes to them from here on.
  Tree <$> unsafeFreeze kinds <*> unsafeFreeze starts <*> unsafeFreeze ends <*> unsafeFreeze firstChild <*> unsafeFreeze nextSibling

-- | Whitespace and comments.
isTrivia :: Kind -> Bool
isTrivia k = k >= #{const NIXON_SYNTAX_WHITESPACE} && k <= #{const NIXON_SYNTAX_DOC_COMMENT}

-- Checking the bounds of the arrays on each look takes a while. The elements asked for come from
-- the tree itself, so they're always in it.

-- | What the element is.
kindOf :: Tree -> Int -> Kind
kindOf t = unsafeAt t.kinds

-- | The first element right inside the element, -1 for none.
firstChildOf :: Tree -> Int -> Int
firstChildOf t i = fromIntegral (unsafeAt t.firstChild i)

-- | The element after the element in the same one, -1 for none.
nextSiblingOf :: Tree -> Int -> Int
nextSiblingOf t i = fromIntegral (unsafeAt t.nextSibling i)

-- | The offset the element starts at.
startOf :: Tree -> Int -> Int
startOf t i = fromIntegral (unsafeAt t.starts i)

-- | The offset the element ends at.
endOf :: Tree -> Int -> Int
endOf t i = fromIntegral (unsafeAt t.ends i)
