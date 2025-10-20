module Lint (lint, Options (..)) where

import Checks
import Control.Parallel.Strategies (evalTraversable, rdeepseq, runEval)
import Data.Fix
import Data.MonoTraversable (oconcat)
import Data.Text.IO (hPutStrLn)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix.Expr.Types.Annotated
import Nix.Parser
import Nix.Utils qualified as NU
import Path
import Pretty
import Relude hiding (span, universe)

newtype Options = Options {file :: SomeBase File}

newtype CheckRec = Rec {run :: NExprLoc -> Vector (Either Text (Vector Idea))}

universe :: (Foldable f) => Fix f -> Vector (Fix f)
universe x = V.cons x (V.concatMap universe (children x))
  where
    children :: (Foldable f) => Fix f -> Vector (Fix f)
    children = foldr V.cons V.empty . unFix

parConcatMapVec :: (NFData b) => (a -> V.Vector b) -> V.Vector a -> V.Vector b
parConcatMapVec f v = oconcat . runEval . evalTraversable rdeepseq $ V.map f v

combineChecks :: Vector AnyCheck -> NExprLoc -> Vector (Either Text (Vector Idea))
combineChecks checks expr =
  V.concatMap
    ( \case
        SCheck x -> V.singleton . Right $ V.concatMap (maybe V.empty V.singleton) (x expr)
        ECheck x -> case x expr of
          Left t -> V.singleton (Left t)
          Right ideas -> V.singleton . Right $ V.concatMap (maybe V.empty V.singleton) ideas
    )
    checks

mkCombinedRec :: (NExprLoc -> Vector (Either Text (Vector Idea))) -> CheckRec
mkCombinedRec base = Rec (parConcatMapVec base . universe)

lint :: Options -> IO ()
lint x = do
  let path = NU.Path $ fromSomeFile x.file
      recursiveChecks = (.run) . mkCombinedRec $ combineChecks allChecks

  ast <-
    parseNixFileLoc path >>= \case
      Right parse -> pure parse
      Left _ -> putStrLn "Failure when parsing" >> exitFailure

  ideas <-
    oconcat
      <$> V.mapM
        ( \case
            Left t -> hPutStrLn stderr t >> pure V.empty
            Right i -> pure i
        )
        (recursiveChecks ast)

  putTextLn $ showIdeasJSON ideas
