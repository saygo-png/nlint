{-# LANGUAGE DeriveAnyClass #-}

module Idea (Idea (..), Severity (..), Edit (..), fixable) where

import Nix.Expr.Types.Annotated
import Relude hiding (span)

data Severity = Hint | Warning
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Replace the characters from 'begin' up to 'end' with 'replacement'.
-- Offsets are into the text the idea was found in.
data Edit = Edit
  { begin :: Int
  , end :: Int
  , replacement :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

data Idea = Idea
  { severity :: Severity
  -- ^ The severity of the idea, e.g. 'Warning'.
  , hint :: Text
  -- ^ The name of the hint that generated the idea, e.g. @\"negatedBool\"@.
  , span :: SrcSpan
  -- ^ The source code the idea relates to.
  , from :: Text
  -- ^ The contents of the source code the idea relates to.
  , to :: Maybe Text
  -- ^ The suggested replacement, for humans.
  , why :: Text
  -- ^ Notes about the effect of applying the replacement.
  , edits :: [Edit]
  -- ^ What --fix does, applied together. Empty when the idea can't be fixed safely.
  }
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

fixable :: Idea -> Bool
fixable = not . null . (.edits)
