module Lint (lint, Options (..)) where

import Checks
import Control.Parallel.Strategies (evalTraversable, rdeepseq, runEval)
import Data.Fix
import Data.MonoTraversable (oconcat)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix.Expr.Types.Annotated
import Nix.Parser
import Nix.Utils qualified as NU
import Path
import Pretty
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

-- mkCheckRec :: (NExprLoc -> Vector Idea) -> CheckRec
-- mkCheckRec base = Rec (V.concatMap base . universe)

parConcatMapVec :: (NFData b) => (a -> V.Vector b) -> V.Vector a -> V.Vector b
parConcatMapVec f v = oconcat . runEval . evalTraversable rdeepseq $ V.map f v

mkCheckRec :: (NExprLoc -> Vector Idea) -> CheckRec
mkCheckRec base = Rec (parConcatMapVec base . universe)

lint :: Options -> IO ()
lint x = do
  let path = NU.Path $ fromSomeFile x.file

  ast <-
    parseNixFileLoc path >>= \case
      Right parse -> pure parse
      Left _ -> putStrLn "Failure when parsing" >> exitFailure

  -- print ast
  putTextLn . showIdeasJSON $ (mkCheckRec removeBuiltins).run ast
