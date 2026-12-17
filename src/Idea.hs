{-# LANGUAGE DeriveAnyClass #-}

module Idea (Idea (..), Severity (..), Edit (..), fixable) where

import Nix.Expr.Types.Annotated
import Relude hiding (span)

data Severity = Hint | Warning
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

-- | Replace the characters from 'begin' up to 'end' with 'replacement'.
-- Offsets are into the text the idea was found in.
data Edit = Edit {begin :: Int, end :: Int, replacement :: Text}
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

data Idea = Idea
  { severity :: Severity
  , hint :: Text
  -- ^ The name of the check that found it, e.g. @\"negatedBool\"@.
  , span :: SrcSpan
  , from :: Text
  -- ^ The source code in 'span'.
  , to :: Maybe Text
  -- ^ What 'from' would be after the suggestion, if there is one.
  , why :: Text
  , edits :: [Edit]
  -- ^ What --fix does, applied together. Empty when the idea can't be fixed safely.
  }
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

fixable :: Idea -> Bool
fixable = not . null . (.edits)
