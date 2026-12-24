-- | Checks for nixvim configurations, with @--nixvim@.
module Checks.Nixvim (nixvimChecks) where

import Check
import Relude hiding (universe)
import Syntax

-- | For nixvim configurations, where they're right. Elsewhere they'd break things,
-- like NixOS modules, where @settings.x = null@ means something.
nixvimChecks :: [Check]
nixvimChecks = [useRaw]

-- | Nixvim drops nulls and empty tables from @settings@ when it generates Lua.
useRaw :: Check
useRaw = Check "useRaw" [SetNode] $ \case
  Set bindings -> forEach [b | Bind ["settings"] value <- bindings, Set nested <- universe value, b <- nested] $ \b -> do
    Bind [key] (filtered -> Just (attr, new)) <- pure b
    replace b (key <> "." <> attr <> " = " <> new <> ";") "This gets filtered during Lua generation"
  _ -> pass
  where
    filtered :: Expr -> Maybe (Text, Text)
    filtered = \case
      List [] -> Just ("__empty", "{}")
      Set [] -> Just ("__empty", "{}")
      Str "nil" -> Just ("__raw", "\"nil\"")
      Null -> Just ("__raw", "\"nil\"")
      _ -> Nothing
