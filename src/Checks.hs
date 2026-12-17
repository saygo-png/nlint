module Checks (allChecks) where

import Check
import Data.Set qualified as Set
import Nix (Binding (Inherit), NExprLoc)
import Relude hiding (universe)
import Syntax

allChecks :: [Check]
allChecks = [negatedBool, emptyInherit, globalBuiltins, emptyLet, useRaw]

-- Ideas for more checks, from nix-linter:
-- DIYInherit, EtaReduce, FreeLetInFunc, LetInInheritRecset, ListLiteralConcat,
-- SequentialLet, SetLiteralUpdate, UnfortunateArgName, UnneededRec, UnusedArg,
-- UnusedLetBind, UpdateEmptySet, AlphabeticalArgs, AlphabeticalBindings,
-- BetaReduction, EmptyVariadicParamSet, UnneededAntiquote.

-- | `!true` is `false`.
negatedBool :: Check
negatedBool = Check "negatedBool" $ \case
  e@(Not (Bool b)) -> replace e new ("`" <> new <> "` is clearer")
    where
      new = bool "true" "false" b
  _ -> pass

-- | `builtins.map` is `map`.
globalBuiltins :: Check
globalBuiltins = Check "globalBuiltins" $ \case
  e@(Select (Sym "builtins") [name]) | name `Set.member` alwaysInScope -> do
    builtinsRebound <- isBound "builtins"
    shadowed <- isBound name
    unless builtinsRebound
      . fixOnlyIf (not shadowed)
      $ replace e name ("`builtins` not needed because `" <> name <> "` is in the global scope")
  _ -> pass

-- https://github.com/NixOS/nix/blob/eea6d75783e10e6057a097af29741c9a47cbb7e0/doc/manual/source/language/builtins-prefix.md
alwaysInScope :: Set Text
alwaysInScope =
  Set.fromList
    . words
    $ "derivation derivationStrict abort baseNameOf break dirOf false fetchGit fetchMercurial fetchTarball \
      \fetchTree fromTOML import isNull map null placeholder removeAttrs scopedImport throw toString true"

-- | `let in x` is `x`.
emptyLet :: Check
emptyLet = Check "emptyLet" $ \case
  e@(Let [] body) -> unwrap e body "An empty let in does nothing"
  _ -> pass

-- | `inherit (x);` does nothing.
emptyInherit :: Check
emptyInherit = Check "emptyInherit" $ \e ->
  for_ (bindingsOf e) $ \case
    b@(Inherit _ [] _) -> delete b "An empty inherit does nothing"
    _ -> pass

-- | Nixvim drops nulls and empty tables from `settings` when it generates Lua.
useRaw :: Check
useRaw = Check "useRaw" $ \case
  Set bindings -> for_ [b | Bind ["settings"] value <- bindings, Set nested <- universe value, b <- nested] $ \case
    b@(Bind [key] (filtered -> Just (attr, new))) ->
      replace b (key <> "." <> attr <> " = " <> new) "This gets filtered during Lua generation"
    _ -> pass
  _ -> pass
  where
    filtered :: NExprLoc -> Maybe (Text, Text)
    filtered = \case
      List [] -> Just ("__empty", "{}")
      Set [] -> Just ("__empty", "{}")
      Str "nil" -> Just ("__raw", "\"nil\"")
      Null -> Just ("__raw", "\"nil\"")
      _ -> Nothing
