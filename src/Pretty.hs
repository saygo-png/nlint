module Pretty (showIdeasJSON, quote, quoteC) where

import Data.MonoTraversable (Element, MonoPointed (opoint), oconcatMap, ointercalate)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Idea
import Nix.Expr.Types
import Nix.Expr.Types.Annotated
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

showIdeasJSON :: Vector (FilePath, Idea) -> Text
showIdeasJSON vec = listLn $ V.map (uncurry showIdeaJSON) vec
  where
    listLn :: Vector Text -> Text
    listLn v = "[\n" <> ointercalate ",\n" v <> "\n]"

showIdeaJSON :: FilePath -> Idea -> Text
showIdeaJSON file Idea{..} =
  dict
    $ V.fromList
      [ ("file", str (toText file))
      , ("severity", str $ show severity)
      , ("hint", str hint)
      , ("startLine", showNPos span.getSpanBegin.getSourceLine)
      , ("startColumn", showNPos span.getSpanBegin.getSourceColumn)
      , ("endLine", showNPos span.getSpanEnd.getSourceLine)
      , ("endColumn", showNPos span.getSpanEnd.getSourceColumn)
      , ("from", str from)
      , ("to", maybe "null" str to)
      , ("why", str why)
      , ("fixable", if null edits then "false" else "true")
      ]
  where
    showNPos :: NPos -> Text
    showNPos = show . unPos . coerce

    str = quote . escapeJSON

    dict :: Vector (Text, Text) -> Text
    dict vec = wrapInBraces $ delimit (V.map mkKeyValuePair vec)
      where
        delimit :: Vector Text -> Text
        delimit = ointercalate ",\n"
        wrapInBraces t = "  {\n" <> t <> "\n  }"
        mkKeyValuePair (k, v) = "    " <> quote k <> ": " <> v

quote :: Text -> Text
quote t = "\"" <> t <> "\""

quoteC :: Text -> Text
quoteC t = "`" <> t <> "`"
