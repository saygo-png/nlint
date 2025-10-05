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
import Relude hiding (span, universe)
import Utils

newtype Options = Options
  { file :: SomeBase File
  }

newtype CheckRec = Rec {run :: NExprLoc -> Vector Idea}

mkHint :: NExprLocF (Fix NExprLocF) -> Text -> Maybe (NExprLocF (Fix NExprLocF)) -> Text -> Idea
mkHint from@(AnnF span _) hint to why =
  Idea
    { files = V.singleton $ toFile span
    , -- \^ The modules the idea is for, usually a singleton.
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

universe :: (Foldable f) => Fix f -> Vector (Fix f)
universe x = V.cons x (V.concatMap universe (children x))
  where
    children :: (Foldable f) => Fix f -> Vector (Fix f)
    children = foldr V.cons V.empty . unFix

checkEmptyLet :: NExprLoc -> Vector Idea
checkEmptyLet e =
  case unFix e of
    wholeExpr@(NLetAnnF _ [] (Fix innerExpr)) ->
      V.singleton
        $ mkHint wholeExpr "emptyLet" (Just innerExpr) "An empty let in does nothing"
    _ -> V.empty

mkCheckRec :: (NExprLoc -> Vector Idea) -> CheckRec
mkCheckRec base = Rec (V.concatMap base . universe)

lint :: Options -> IO ()
lint x = do
  let path = NU.Path $ fromSomeFile x.file

  ast <-
    parseNixFileLoc path >>= \case
      Right parse -> pure parse
      Left _ -> putStrLn "Failure when parsing" >> exitFailure

  putTextLn . showIdeasJSON $ (mkCheckRec checkEmptyLet).run ast
