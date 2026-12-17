{-# LANGUAGE DeriveAnyClass #-}

-- | What checks find, and the edits that fix it.
module Idea (Idea (..), Edit (..), Pos (..), fixable, severity) where

import Relude

-- | Replace the bytes from @begin@ up to @end@ with @replacement@.
-- Offsets are UTF-8 bytes into the text the idea was found in.
data Edit = Edit {begin :: Int, end :: Int, replacement :: Text}
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

-- | A line and column, counting from 1. A column is a character.
data Pos = Pos {line :: Int, column :: Int}
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData)

-- | Something a check found, with a suggestion and maybe a fix.
data Idea = Idea
  { hint :: Text
  -- ^ The name of the check that found it, e.g. @\"negatedBool\"@.
  , begin :: Pos
  -- ^ Where it starts.
  , end :: Pos
  -- ^ Where it ends.
  , from :: Text
  -- ^ The source code from @begin@ to @end@.
  , to :: Maybe Text
  -- ^ What 'from' would be after the suggestion, if there is one.
  , why :: Text
  -- ^ Why it's an idea, for people to read.
  , edits :: [Edit]
  -- ^ What --fix does, applied together. Empty when the idea can't be fixed safely.
  }
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

-- | Whether --fix can fix it.
fixable :: Idea -> Bool
fixable = not . null . (.edits)

-- | @\"Error\"@ for what Nix rejects, which nixError finds; the rest is advice, a @\"Hint\"@.
severity :: Idea -> Text
severity i = if i.hint == "nixError" then "Error" else "Hint"
