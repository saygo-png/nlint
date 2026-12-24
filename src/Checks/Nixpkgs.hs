-- | Checks for nixpkgs and NixOS modules, with @--nixpkgs@. They know nixpkgs' names,
-- like @lib.optional@ and @mkOption@, so elsewhere they could be wrong.
module Checks.Nixpkgs (nixpkgsChecks) where

import Check
import Data.Set qualified as Set
import Data.Text qualified as T
import Relude hiding (universe)
import Syntax

-- | The checks for nixpkgs and NixOS modules.
nixpkgsChecks :: [Check]
nixpkgsChecks =
  [ moduleFunction
  , optionalIf
  , mkIfConfig
  , nativeBuildInputs
  , finalAttrs
  , sriHash
  , pname
  , mkEnableOptionText
  , deprecatedLib
  , optionWithoutType
  , fuseLibMap
  , manualLast
  , manualReplicate
  , manualMax
  ]

-- | A module that takes nothing from its arguments can be the set itself:
-- @_: { ... }@ and @{ ... }: { ... }@ are @{ ... }@. Modules are the file's expression,
-- and what @imports@ lists.
moduleFunction :: Check
moduleFunction = Check "moduleFunction" (AbsNode : bindingNodes) $ \e -> do
  root <- isRoot e
  forEach ([e | root] <> [m | Bind ["imports"] (List ms) <- bindingsOf e, m <- ms]) $ \case
    m@(SetLambda [] True Nothing body) | isSetLiteral body -> unwrap m body why
    m@(Lambda arg body) | isSetLiteral body && not (body `uses` arg) -> unwrap m body why
    _ -> pass
  where
    why :: Text
    why = "A module that takes nothing can be the set itself"

-- | @if c then [ x ] else [ ]@ is @lib.optional c x@, and likewise for
-- @lib.optionals@, @lib.optionalAttrs@ and @lib.optionalString@.
-- Not the @config@ of a module, which mkIfConfig is for, nor in the file that defines the
-- function: @optional = cond: elem: if cond then [ elem ] else [ ]@ must stay as it is.
optionalIf :: Check
optionalIf = Check "optionalIf" parentNodes $ \parent -> do
  let configs = [value.range | Bind ["config"] value <- bindingsOf parent]
  forEach [e | e <- children parent, e.range `notElem` configs] $ \case
    e@(If c (List [x]) (List [])) -> optionalIn e "optional" c x
    e@(If c xs (List [])) -> optionalIn e "optionals" c xs
    e@(If c attrs (Set [])) -> optionalIn e "optionalAttrs" c attrs
    e@(If c s (Str "")) -> optionalIn e "optionalString" c s
    _ -> pass
  where
    optionalIn e function c x = do
      defining <- isDefined function
      guard (not defining)
      new <- (\cCode xCode -> "lib." <> function <> " " <> cCode <> " " <> xCode) <$> atomCode c <*> atomCode x
      libBound <- isBound "lib"
      fixOnlyIf libBound $ replace e new ("This is what " <> code ("lib." <> function) <> " is for")

-- | @config = if c then { ... } else { };@ in a module is @config = lib.mkIf c { ... };@.
-- An @if@ there makes the module system evaluate @c@ to see which options there are,
-- and @c@ usually needs the config, which is infinite recursion.
mkIfConfig :: Check
mkIfConfig = Check "mkIfConfig" [SetNode] $ \case
  Set bindings -> forEach bindings $ \b -> do
    Bind ["config"] value@(If c yes no) <- pure b
    let why = code "lib.mkIf" <> " avoids infinite recursion in the module system"
    case no of
      Set [] -> do
        new <- (\cCode yesCode -> "lib.mkIf " <> cCode <> " " <> yesCode) <$> atomCode c <*> atomCode yes
        libBound <- isBound "lib"
        fixOnlyIf libBound $ replace value new why
      _ -> report value why
  _ -> pass

-- | Tools that run while building, like @pkg-config@, in @buildInputs@ instead of @nativeBuildInputs@.
nativeBuildInputs :: Check
nativeBuildInputs = Check "nativeBuildInputs" bindingNodes $ \e ->
  forEach [x | Bind ["buildInputs"] (List xs) <- bindingsOf e, x <- xs] $ \case
    x@(Sym tool) | tool `Set.member` buildTools -> report x (code tool <> " runs while building, so it goes in " <> code "nativeBuildInputs")
    _ -> pass
  where
    buildTools =
      Set.fromList
        . words
        $ "pkg-config cmake meson ninja makeWrapper autoreconfHook installShellFiles \
          \wrapGAppsHook3 wrapGAppsHook4 wrapQtAppsHook copyDesktopItems"

-- | @stdenv.mkDerivation rec { ... }@: nixpkgs prefers @(finalAttrs: { ... })@,
-- which overrides see, where @rec@ fixes the values before them.
finalAttrs :: Check
finalAttrs = Check "finalAttrs" [AppNode] $ \case
  App f set@(RecSet _) | isLib "mkDerivation" f -> report (tokenAt set "rec") ("nixpkgs prefers " <> code "finalAttrs: { ... }" <> " to " <> code "rec")
  _ -> pass

-- | @sha256 = "sha256-...";@ is @hash = "sha256-...";@, as fetchers take the hash as it's written.
sriHash :: Check
sriHash = Check "sriHash" [SetNode] $ \case
  Set bindings -> forEach bindings $ \b -> do
    Bind ["sha256"] (Str value) <- pure b
    guard ("sha256-" `T.isPrefixOf` value && not (bindings `defines` "hash"))
    let key = tokenAt b "sha256"
    suggest key (code "hash" <> " is for hashes like this one") [key `becomes` "hash"]
  _ -> pass

-- | @name = "foo-${version}";@ could be @pname = "foo";@, as mkDerivation adds the version.
pname :: Check
pname = Check "pname" [SetNode] $ \e -> case e of
  _ | isSetLiteral e -> forEach (bindingsOf e) $ \b -> do
    Bind ["name"] value@Expr{node = NStr Nothing [Sym "version"]} <- pure b
    written <- sourceOf value
    Just base <- pure (T.stripPrefix "\"" =<< T.stripSuffix "-${version}\"" written)
    report b (code ("pname = \"" <> base <> "\";") <> " lets mkDerivation make the name")
  _ -> pass

-- | @mkEnableOption "Enable foo"@ reads "Whether to enable Enable foo". It's @mkEnableOption "foo"@.
mkEnableOptionText :: Check
mkEnableOptionText = Check "mkEnableOptionText" [AppNode] $ \case
  App f text@(Str s) | isLib "mkEnableOption" f -> do
    written <- sourceOf text
    guard ("\"" `T.isPrefixOf` written)
    Just rest <- pure (asum [T.stripPrefix p s | p <- ["Whether to enable ", "Enable ", "enable "]])
    replace text ("\"" <> rest <> "\"") (code "mkEnableOption" <> " starts the description with \"Whether to enable\"")
  _ -> pass

-- | What nixpkgs' lib has deprecated: @lib.mdDoc x@ is @x@, @literalExample@ is @literalExpression@,
-- @stdenv.lib@ is @lib@, and @types.string@ is @types.str@.
deprecatedLib :: Check
deprecatedLib = Check "deprecatedLib" [VarNode, AppNode, SelectNode] $ \case
  e@(App f x) | isLib "mdDoc" f -> unwrap e x (code "mdDoc" <> " is gone, descriptions are Markdown")
  e | isLib "literalExample" e -> renamed e "literalExample" "literalExpression"
  e@(Select (Sym "stdenv") ("lib" : _)) -> do
    Just rest <- T.stripPrefix "stdenv." <$> sourceOf e
    libBound <- isBound "lib"
    fixOnlyIf libBound $ replace e rest (code "stdenv.lib" <> " is gone, use " <> code "lib")
  -- Not fixed: types.string merges definitions by joining them, types.str doesn't.
  e@(Select (Sym "types") ["string"]) -> withoutFix $ renamed e "string" "str"
  e@(Select _ ["types", "string"]) -> withoutFix $ renamed e "string" "str"
  _ -> pass
  where
    renamed e old new = do
      written <- sourceOf e
      Just start <- pure (T.stripSuffix old written)
      replace e (start <> new) (code old <> " is deprecated, use " <> code new)

-- | @mkOption { default = ...; }@ without a @type@ or @description@.
optionWithoutType :: Check
optionWithoutType = Check "optionWithoutType" [AppNode] $ \case
  App f (Set bindings) | isLib "mkOption" f -> do
    let names = bindingNames bindings
        missing = ["type" | "type" `Set.notMember` names] <> ["description" | "description" `Set.notMember` names && "internal" `Set.notMember` names]
    guard (not (null missing))
    report f (code "mkOption" <> " without a " <> T.intercalate " or " (map code missing))
  _ -> pass

-- | @lib.concatStrings (map f xs)@ is @lib.concatMapStrings f xs@, and likewise for
-- @concatStringsSep@, and @attrValues@ of @mapAttrs@.
fuseLibMap :: Check
fuseLibMap = Check "fuseLibMap" [AppNode] $ \case
  e@(App (App f separator) (App (App g h) xs)) | isLib "concatStringsSep" f && isLib "map" g -> call e "concatMapStringsSep" [separator, h, xs]
  e@(App f (App (App g h) xs))
    | isLib "concatStrings" f && isLib "map" g -> call e "concatMapStrings" [h, xs]
    | isLib "attrValues" f && isLib "mapAttrs" g -> call e "mapAttrsToList" [h, xs]
  _ -> pass

-- | @lib.head (lib.reverseList xs)@ is @lib.last xs@.
manualLast :: Check
manualLast = Check "manualLast" [AppNode] $ \case
  e@(App f (App g xs)) | isLib "head" f && isLib "reverseList" g -> call e "last" [xs]
  _ -> pass

-- | @lib.genList (_: x) n@ is @lib.replicate n x@.
manualReplicate :: Check
manualReplicate = Check "manualReplicate" [AppNode] $ \case
  e@(App (App f (Lambda i x)) n) | isLib "genList" f && not (x `uses` i) -> call e "replicate" [n, x]
  _ -> pass

-- | @if a > b then a else b@ is @lib.max a b@, and likewise for the other comparisons and @lib.min@.
manualMax :: Check
manualMax = Check "manualMax" [IfNode] $ \case
  e@(If (Binary op a b) yes no) -> do
    aFirst <- (&&) <$> sameCode a yes <*> sameCode b no
    bFirst <- (&&) <$> sameCode a no <*> sameCode b yes
    guard (aFirst /= bFirst)
    -- In this order they give the same one when neither is larger, like 1 and 1.0.
    case (op, aFirst) of
      (">", True) -> call e "max" [a, b]
      (">", False) -> call e "min" [b, a]
      ("<", True) -> call e "min" [a, b]
      ("<", False) -> call e "max" [b, a]
      (">=", True) -> call e "max" [b, a]
      (">=", False) -> call e "min" [a, b]
      ("<=", True) -> call e "min" [b, a]
      ("<=", False) -> call e "max" [a, b]
      _ -> pass
  _ -> pass

-- | Suggests writing the node being visited as a call of @lib.function@, but not where the function is defined.
call :: Expr -> Text -> [Expr] -> Lint ()
call e function arguments = do
  defining <- isDefined function
  guard (not defining)
  argumentsCode <- traverse atomCode arguments
  libBound <- isBound "lib"
  fixOnlyIf libBound
    $ rewrite e (map (.range) arguments) 2 (T.unwords (("lib." <> function) : argumentsCode)) ("This is what " <> code ("lib." <> function) <> " is for")

-- | Whether the node is @name@ or something ending in @.name@, like @lib.name@.
isLib :: Text -> Expr -> Bool
isLib name = \case
  Sym n -> n == name
  Select _ path -> viaNonEmpty last path == Just name
  _ -> False

isSetLiteral :: Expr -> Bool
isSetLiteral = \case
  Set _ -> True
  RecSet _ -> True
  _ -> False
