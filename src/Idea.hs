{-# LANGUAGE DeriveAnyClass #-}
{-# OPTIONS_GHC -Wno-missing-deriving-strategies #-}

module Idea (Idea (..), Severity (..)) where

import Data.Vector
import Nix.Expr.Types.Annotated
import Path
import Relude

data Severity = Hint | Warning
  deriving (Show, Generic, NFData)

data Idea = Idea
  { files :: Vector (Either Text (SomeBase File))
  -- ^ The modules the idea is for, usually a singleton.
  , severity :: Severity
  -- ^ The severity of the idea, e.g. 'Warning'.
  , hint :: Text
  -- ^ The name of the hint that generated the idea, e.g. @\"Use reverse\"@.
  , span :: SrcSpan
  -- ^ The source code the idea relates to.
  , from :: Text
  -- ^ The contents of the source code the idea relates to.
  , to :: Maybe Text
  -- ^ The suggested replacement
  , why :: Text
  -- ^ Notes about the effect of applying the replacement.
  }
  deriving (Generic, NFData)
