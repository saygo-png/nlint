{-# LANGUAGE PatternSynonyms #-}

-- | Patterns for the Nix syntax tree that hide hnix's location wrappers.
-- They only match. To make code, write its text.
module Syntax (
  pattern Sym,
  pattern Bool,
  pattern Null,
  pattern Str,
  pattern List,
  pattern Set,
  pattern RecSet,
  pattern Let,
  pattern Not,
  pattern Select,
  pattern Bind,
  node,
  spanOf,
  bindingsOf,
  universe,
  boundNames,
) where

import Data.Fix
import Data.Set qualified as Set
import Nix
import Nix.Atoms (NAtom (NBool, NNull))
import Relude hiding (span, universe)

-- | A variable, `x`.
pattern Sym :: Text -> NExprLoc
pattern Sym name <- (node -> NSym (VarName name))

pattern Bool :: Bool -> NExprLoc
pattern Bool b <- (node -> NConstant (NBool b))

pattern Null :: NExprLoc
pattern Null <- (node -> NConstant NNull)

-- | A string without interpolation, `"text"` or `''text''`.
pattern Str :: Text -> NExprLoc
pattern Str text <- (node -> NStr (plainString -> Just text))

pattern List :: [NExprLoc] -> NExprLoc
pattern List items <- (node -> NList items)

-- | An attribute set, recursive or not.
pattern Set :: [Binding NExprLoc] -> NExprLoc
pattern Set bindings <- (node -> NSet _ bindings)

pattern RecSet :: [Binding NExprLoc] -> NExprLoc
pattern RecSet bindings <- (node -> NSet Recursive bindings)

-- | `let bindings in body`.
pattern Let :: [Binding NExprLoc] -> NExprLoc -> NExprLoc
pattern Let bindings body <- (node -> NLet bindings body)

-- | `!e`.
pattern Not :: NExprLoc -> NExprLoc
pattern Not e <- (node -> NUnary NNot e)

-- | `e.a.b` with a path of plain names and no `or` default.
pattern Select :: NExprLoc -> [Text] -> NExprLoc
pattern Select e path <- (node -> NSelect Nothing e (staticPath -> Just path))

-- | `a.b = value;` with a path of plain names.
pattern Bind :: [Text] -> NExprLoc -> Binding NExprLoc
pattern Bind path value <- NamedVar (staticPath -> Just path) value _

-- | A node without its location.
node :: NExprLoc -> NExprF NExprLoc
node (Fix (AnnF _ e)) = e

spanOf :: NExprLoc -> SrcSpan
spanOf (Fix (AnnF span _)) = span

staticPath :: NAttrPath r -> Maybe [Text]
staticPath = traverse (\case StaticKey (VarName k) -> Just k; DynamicKey _ -> Nothing) . toList

plainString :: NString r -> Maybe Text
plainString = \case
  DoubleQuoted parts -> plain parts
  Indented _ parts -> plain parts
  where
    plain :: [Antiquoted Text r] -> Maybe Text
    plain = fmap mconcat . traverse (\case Plain t -> Just t; EscapedNewline -> Just "\n"; Antiquoted _ -> Nothing)

-- | The bindings of a let or an attribute set.
bindingsOf :: NExprLoc -> [Binding NExprLoc]
bindingsOf = \case
  Let bindings _ -> bindings
  Set bindings -> bindings
  _ -> []

-- | The node and every node inside it.
universe :: NExprLoc -> [NExprLoc]
universe e = e : foldMap universe (node e)

-- | Every name a let, rec set or function argument binds anywhere in the expression.
-- Fixes that could make a name refer to something else check it, as scopes aren't tracked.
boundNames :: NExprLoc -> Set Text
boundNames = foldMap names . universe
  where
    names = \case
      Let bindings _ -> foldMap bindingNames bindings
      RecSet bindings -> foldMap bindingNames bindings
      (node -> NAbs (Param (VarName n)) _) -> one n
      (node -> NAbs (ParamSet name _ params) _) -> Set.fromList (coerce (maybeToList name <> map fst params))
      _ -> mempty
    bindingNames = \case
      NamedVar (StaticKey (VarName k) :| _) _ _ -> one k
      NamedVar{} -> mempty
      Inherit _ inherited _ -> Set.fromList (coerce inherited)
