module Lint (lint, Options (..)) where

import Data.Fix
import Data.Sequences qualified as MT
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix (NExpr)
import Nix.Expr.Types.Annotated
import Nix.Parser
import Nix.Utils qualified as NU
import Path
import Pretty
import Utils
import Relude hiding (span, universe)

newtype Options = Options
  { file :: SomeBase File
  }

newtype CheckRec = Rec {run :: NExprLoc -> Vector Idea}

mkHint :: NExprLocF (Fix NExprLocF) -> Vector NExpr -> Text -> Maybe (NExprLocF (Fix NExprLocF)) -> Text -> Idea
mkHint from@(AnnF span _) decl hint to why =
  Idea
    { files = V.singleton $ toFile span
    , -- \^ The modules the idea is for, usually a singleton.
      decl = decl
    , -- \^ The declarations the idea is for, usually a singleton, typically the function name, but may be a type name.
      severity = Hint
    , -- \^ The severity of the idea, e.g. 'Warning'.
      hint = hint
    , -- \^ The name of the hint that generated the idea, e.g. @\"Use reverse\"@.
      span = span
    , -- \^ The source code the idea relates to.
      from = from
    , -- \^ The contents of the source code the idea relates to.
      to = to
    , -- \^ The suggested replacement
      why = why
    }

universe :: (Foldable f) => Fix f -> [Fix f]
universe x = x : concatMap universe (children x)
  where
    children :: (Foldable f) => Fix f -> [Fix f]
    children = foldr (:) [] . unFix

checkEmptyLet :: NExprLoc -> Vector Idea
checkEmptyLet e =
  case unFix e of
    wholeExpr@(NLetAnnF _ [] (Fix innerExpr)) ->
      V.singleton
        $ mkHint wholeExpr V.empty "emptyLet" (Just innerExpr) "An empty let in does nothing"
    _ -> V.empty

mkCheckRec :: (NExprLoc -> Vector Idea) -> CheckRec
mkCheckRec base = Rec (V.concatMap base . V.fromList . universe)

lint :: Options -> IO ()
lint x = do
  let path = NU.Path $ fromSomeFile x.file

  ast <-
    parseNixFileLoc path >>= \case
      Right parse -> pure parse
      Left _ -> putStrLn "Failure when parsing" >> exitFailure

  putText . MT.unlines . MT.cons "" . V.map showIdeaJSON $ (mkCheckRec checkEmptyLet).run ast
