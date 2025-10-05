module Pretty (showIdeasJSON) where

import Data.Fix
import Data.MonoTraversable (Element, MonoPointed (opoint), oconcatMap, ointercalate)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix (prettyNix)
import Nix.Expr.Types
import Nix.Expr.Types.Annotated
import Path (fromSomeFile)
import Relude hiding (span)

-- This does not escape control characters.
escapeJSON :: Text -> Text
escapeJSON = oconcatMap escape
  where
    escape :: Element Text -> Text
    escape i
      | i == '\"' = "\\\""
      | i == '\\' = "\\\\"
      | i == '\b' = "\\b"
      | i == '\f' = "\\f"
      | i == '\n' = "\\n"
      | i == '\r' = "\\r"
      | i == '\t' = "\\t"
      | otherwise = opoint i

showIdeasJSON :: Vector Idea -> Text
showIdeasJSON vec = listLn $ V.map showIdeaJSON vec
  where
    listLn :: Vector Text -> Text
    listLn v = "[\n" <> ointercalate ",\n" v <> "\n]"

showIdeaJSON :: Idea -> Text
showIdeaJSON Idea{..} =
  dict
    $ V.fromList
      [ ("files", list $ serializeFiles files)
      , ("decl", list $ V.map (str . showExpr') decl)
      , ("severity", str $ show severity)
      , ("hint", str hint)
      , ("startLine", showNPos span.getSpanBegin.getSourceLine)
      , ("startColumn", showNPos span.getSpanBegin.getSourceColumn)
      , ("endLine", showNPos span.getSpanEnd.getSourceLine)
      , ("endColumn", showNPos span.getSpanEnd.getSourceColumn)
      , ("from", str $ showExpr from)
      , ("to", maybe "null" (str . showExpr) to)
      , ("why", str why)
      ]
  where
    showNPos :: NPos -> Text
    showNPos = show . unPos . coerce

    serializeFiles = V.map . either id $ str . fromString . fromSomeFile
    str = quote . escapeJSON
    list xs = "[" <> ointercalate "," xs <> "]"

    dict :: Vector (Text, Text) -> Text
    dict vec = wrapInBraces $ delimit (V.map mkKeyValuePair vec)
      where
        delimit :: Vector Text -> Text
        delimit = ointercalate ",\n"
        wrapInBraces t = "  {\n" <> t <> "\n  }"
        mkKeyValuePair (k, v) = "    " <> quote k <> ": " <> v

showExpr :: NExprLocF (Fix NExprLocF) -> Text
showExpr = show . prettyNix . stripAnnotation . Fix

quote :: Text -> Text
quote t = "\"" <> t <> "\""

showExpr' :: NExpr -> Text
showExpr' = show . prettyNix
