module Lint (lint, Options (..)) where

import Data.Fix
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix.Expr.Types.Annotated
import Nix.Parser
import Nix.Utils qualified as NU
import Path
import Pretty
import Checks
import Relude hiding (span, universe)

newtype Options = Options
  { file :: SomeBase File
  }

newtype CheckRec = Rec {run :: NExprLoc -> Vector Idea}

universe :: (Foldable f) => Fix f -> Vector (Fix f)
universe x = V.cons x (V.concatMap universe (children x))
  where
    children :: (Foldable f) => Fix f -> Vector (Fix f)
    children = foldr V.cons V.empty . unFix

mkCheckRec :: (NExprLoc -> Vector Idea) -> CheckRec
mkCheckRec base = Rec (V.concatMap base . universe)

lint :: Options -> IO ()
lint x = do
  let path = NU.Path $ fromSomeFile x.file

  ast <-
    parseNixFileLoc path >>= \case
      Right parse -> pure parse
      Left _ -> putStrLn "Failure when parsing" >> exitFailure

  -- print ast
  putTextLn . showIdeasJSON $ (mkCheckRec removeBuiltins).run ast
