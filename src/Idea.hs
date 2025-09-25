module Idea (Idea (..), Severity (..)) where

import Data.Fix
import Data.Vector
import Nix (NExpr)
import Nix.Expr.Types.Annotated
import Path
import Relude

data Severity = Hint | Warning
  deriving stock (Show)

data Idea = Idea
  { files :: Vector (Either Text (SomeBase File))
  -- ^ The modules the idea is for, usually a singleton.
  , decl :: Vector NExpr
  -- ^ The declarations the idea is for, usually a singleton, typically the function name, but may be a type name.
  , severity :: Severity
  -- ^ The severity of the idea, e.g. 'Warning'.
  , hint :: Text
  -- ^ The name of the hint that generated the idea, e.g. @\"Use reverse\"@.
  , span :: SrcSpan
  -- ^ The source code the idea relates to.
  , from :: NExprLocF (Fix NExprLocF)
  -- ^ The contents of the source code the idea relates to.
  , to :: Maybe (NExprLocF (Fix NExprLocF))
  -- ^ The suggested replacement
  , why :: Text
  -- ^ Notes about the effect of applying the replacement.
  }
