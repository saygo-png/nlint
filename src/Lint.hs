module Lint (lint, Options (..)) where

import Checks
import Data.MonoTraversable (oconcat)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix hiding (Options, ($>))
import Path
import Pretty
import Relude hiding (head, span, universe)
import Relude.Unsafe
import Utils

newtype Options = Options {file :: SomeBase File}

newtype CheckRec = Rec {run :: NExprLoc -> Vector (Either Text (Vector Idea))}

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
  fileContent <- T.readFile $ fromSomeFile x.file

  -- ast <-
  --   parseNixTextLoc fileContent & \case
  --     Right parse -> pure parse
  --     Left _ -> putStrLn "Failure when parsing" >> exitFailure

  -- ideas <- collectIdeas ast

  -- putTextLn $ showIdeasJSON ideas

  putText =<< fixLint fileContent
  where
    recursiveChecks = (.run) . mkCombinedRec $ combineChecks allChecks
    collectIdeas ast =
      oconcat
        <$> V.mapM
          ( \case
              Left t -> T.hPutStrLn stderr t $> V.empty
              Right i -> pure i
          )
          (recursiveChecks ast)

    fixLint :: Text -> IO Text
    fixLint input = do
      ast <-
        parseNixTextLoc input & \case
          Right parse -> pure parse
          Left _ -> putStrLn "Failure when parsing" >> exitFailure

      ideas <- collectIdeas ast

      let (useRawIdeas, _) = V.partition ((==) "useRaw" . (.hint)) ideas

      bool
        ( let
            newText = replaceSpan (V.head useRawIdeas).span (fromJust (V.head useRawIdeas).to) input
           in
            fixLint newText
        )
        (pure input)
        (null useRawIdeas)

replaceSpan :: SrcSpan -> Text -> Text -> Text
replaceSpan span newText content =
  let startOffset = positionToOffset content span.getSpanBegin
      endOffset = positionToOffset content span.getSpanEnd
      (before, rest) = T.splitAt startOffset content
      after = T.drop (endOffset - startOffset) rest
   in before <> newText <> after

positionToOffset :: Text -> NSourcePos -> Int
positionToOffset content (NSourcePos _ ln' col') =
  let ln = unPos $ coerce ln'
      col = unPos $ coerce col'
      contentLines = T.lines content
      -- Sum lengths of all lines before target line (including newlines)
      beforeLines = take (ln - 1) contentLines
      offsetBeforeTargetLine = sum $ map (\l -> T.length l + 1) beforeLines
      -- Add column offset within target line (subtract 1 since columns are 1-indexed)
      offsetInLine = col - 1
   in offsetBeforeTargetLine + offsetInLine
