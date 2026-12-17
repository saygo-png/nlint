-- | The checks nlint runs.
module Checks (defaultChecks) where

import Check
import Data.Char (isSpace)
import Data.List (groupBy, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Relude hiding (universe)
import Source (Range (..), byteLength)
import Syntax

-- | The checks nix-linter and statix enable by default, and some of our own.
defaultChecks :: [Check]
defaultChecks =
  [ negatedBool
  , emptyLet
  , emptyInherit
  , globalBuiltins
  , unusedLetBind
  , unusedArg
  , unneededRec
  , listLiteralConcat
  , setLiteralUpdate
  , updateEmptySet
  , etaReduce
  , freeLetInFunc
  , letInInheritRecset
  , diyInherit
  , unfortunateArgName
  , sequentialLet
  , boolComparison
  , boolSimplification
  , deprecatedToPath
  , emptyListConcat
  , emptyPattern
  , redundantPatternBind
  , legacyLet
  , manualInheritFrom
  , repeatedKeys
  , unquotedUri
  , uselessHasAttr
  , uselessParens
  , uselessWith
  , mergeInherits
  , boolIf
  , impureFetch
  ]

-- | @!true@ is @false@.
negatedBool :: Check
negatedBool = Check "negatedBool" $ \case
  e@(Not (Bool b)) -> replace e new (code new <> " is clearer")
    where
      new = bool "true" "false" b
  _ -> pass

-- | @let in x@ is @x@.
emptyLet :: Check
emptyLet = Check "emptyLet" $ \case
  e@(Let [] body) -> unwrap e body "An empty let in does nothing"
  _ -> pass

-- | @inherit (x);@ does nothing.
emptyInherit :: Check
emptyInherit = Check "emptyInherit" $ \e ->
  forEach (bindingsOf e) $ \case
    b@(Inherit _ [] _) -> delete b "An empty inherit does nothing"
    _ -> pass

-- | @builtins.map@ is @map@.
globalBuiltins :: Check
globalBuiltins = Check "globalBuiltins" $ \e -> do
  name <- builtin e
  guard (name `Set.member` alwaysInScope)
  shadowed <- isBound name
  fixOnlyIf (not shadowed) $ replace e name (code "builtins" <> " not needed because " <> code name <> " is in the global scope")

-- | The builtins Nix also puts in the global scope, as listed in
-- <https://github.com/NixOS/nix/blob/eea6d75783e10e6057a097af29741c9a47cbb7e0/doc/manual/source/language/builtins-prefix.md>.
alwaysInScope :: Set Text
alwaysInScope =
  Set.fromList
    . words
    $ "derivation derivationStrict abort baseNameOf break dirOf false fetchGit fetchMercurial fetchTarball \
      \fetchTree fromTOML import isNull map null placeholder removeAttrs scopedImport throw toString true"

-- | @let x = 1; in 2@.
unusedLetBind :: Check
unusedLetBind = Check "unusedLetBind" $ \case
  Let bindings body -> do
    let usedByBody = uses body
    forEach (withOthers (\b -> usedByBindings [b] <> bindingNames [b]) bindings) $ \(binding, inOthers) -> do
      Bind [name] _ <- pure binding
      guard (not (usedByBody name) && not (inOthers name))
      delete binding (code name <> " is never used")
  _ -> pass

-- | @x: 1@, @{ x }: 1@ and @args\@{ ... }: 1@.
unusedArg :: Check
unusedArg = Check "unusedArg" $ \case
  e@(Lambda arg body) -> do
    guard (unused (freeVars body) arg)
    replace (tokenAt e arg) "_" (code arg <> " is never used")
  e@(SetLambda formals variadic args body) -> do
    let unused' = unused (freeVars body <> foldMap freeVars (mapMaybe snd formals))
    forEach formals $ \(name, _) -> do
      guard (unused' name)
      -- Without `...`, calling it with the argument would become an error.
      fixOnlyIf variadic $ suggest (parameters e) (code name <> " is never used") [remove (formal e name)]
    forEach (maybeToList args) $ \name -> do
      guard (unused' name)
      suggest (parameters e) (code name <> " is never used") [remove (argsPattern e)]
  _ -> pass
  where
    unused used name = not ("_" `T.isPrefixOf` name) && name `Set.notMember` used

-- | @rec { a = 1; }@.
unneededRec :: Check
unneededRec = Check "unneededRec" $ \case
  e@(RecSet bindings) -> do
    guard (Set.disjoint (bindingNames bindings) (usedByBindings bindings))
    delete (tokenAt e "rec") "Nothing in the set refers to the set's own names"
  _ -> pass

-- | @[ a ] ++ [ b ]@ is @[ a b ]@.
listLiteralConcat :: Check
listLiteralConcat = Check "listLiteralConcat" $ \case
  e@(Concat a@(List (_ : _)) b@(List (_ : _))) -> mergeLiterals e a b "Two list literals can be one"
  _ -> pass

-- | @{ a = 1; } \/\/ { b = 2; }@ is @{ a = 1; b = 2; }@.
setLiteralUpdate :: Check
setLiteralUpdate = Check "setLiteralUpdate" $ \case
  e@(Update a@(Set as@(_ : _)) b@(Set bs@(_ : _))) ->
    -- Merged, a name both define would be an error, and nested names would merge instead of being replaced.
    fixOnlyIf (Set.disjoint (bindingNames as) (bindingNames bs) && all hasStaticName (as <> bs))
      $ mergeLiterals e a b "Two set literals can be one"
  e@(Update a b) | isSetLiteral a && isSetLiteral b -> report e "Two set literals could be one"
  _ -> pass
  where
    isSetLiteral = \case
      Set (_ : _) -> True
      RecSet (_ : _) -> True
      _ -> False
    hasStaticName = \case
      Bind _ _ -> True
      Inherit{} -> True
      _ -> False

-- | @x \/\/ {}@ is @x@.
updateEmptySet :: Check
updateEmptySet = Check "updateEmptySet" $ \case
  e@(Update x (Set [])) -> unwrap e x "Updating with an empty set does nothing"
  e@(Update (Set []) x) -> unwrap e x "Updating an empty set does nothing"
  _ -> pass

-- | @x: f x@ is @f@.
etaReduce :: Check
etaReduce = Check "etaReduce" $ \case
  e@(Lambda x (App f (Sym x')))
    | x == x' && not (f `uses` x) ->
        -- `builtins.functionArgs`, which callPackage uses, sees the difference.
        withoutFix $ unwrap e f ("The function only passes " <> code x <> " on to another")
  _ -> pass

-- | @x: let a = 1; in a@ is @let a = 1; in x: a@, which defines a once.
freeLetInFunc :: Check
freeLetInFunc = Check "freeLetInFunc" $ \case
  e@(Lambda x letIn@(Let bindings body)) -> do
    guard (x `Set.notMember` usedByBindings bindings && x `Set.notMember` bindingNames bindings)
    suggest
      (e `upTo` body)
      ("The let doesn't use " <> code x <> ", so it can be outside the function")
      [remove (e `upTo` letIn), insertBefore body (x <> ": ")]
  _ -> pass

-- | @let a = 1; in rec { inherit a; }@ could be @rec { a = 1; }@.
letInInheritRecset :: Check
letInInheritRecset = Check "letInInheritRecset" $ \case
  Let bindings body -> do
    let usesInBody = usesCount body
        recSets = [set | RecSet set <- universe body]
    forEach (withOthers (\b -> usedByBindings [b]) bindings) $ \(binding, usedByOthers) -> do
      Bind [name] value <- pure binding
      guard (not (usedByOthers name) && usesInBody name == 1)
      forEach recSets $ \set ->
        when (name `Set.member` plainInherits set && Set.disjoint (freeVars value) (bindingNames set))
          $ report binding (code name <> " is only inherited by a rec set, it could be defined there")
  _ -> pass

-- | @{ x = x; }@ is @{ inherit x; }@.
diyInherit :: Check
diyInherit = Check "diyInherit" $ \e ->
  forEach (bindingsOf e) $ \binding -> do
    Bind [name] (Sym value) <- pure binding
    guard (name == value)
    case e of
      Set _ -> replace binding ("inherit " <> name <> ";") "This is what inherit is for"
      _ -> report binding ("This refers to itself, " <> code ("inherit " <> name <> ";") <> " would take it from outside")

-- | @x: { name = x; }@ could be @name: { inherit name; }@.
unfortunateArgName :: Check
unfortunateArgName = Check "unfortunateArgName" $ \case
  Lambda arg body -> forEach (concatMap bindingsOf (universe body)) $ \binding -> do
    Bind [name] (Sym value) <- pure binding
    -- Renamed, the argument must not take the place of something else called that.
    guard (value == arg && name /= arg && name `Set.notMember` (freeVars body <> boundNames body))
    report binding ("Calling the argument " <> code name <> " would allow " <> code ("inherit " <> name <> ";"))
  _ -> pass

-- | @let a = 1; in let b = 2; in c@ is @let a = 1; b = 2; in c@.
sequentialLet :: Check
sequentialLet = Check "sequentialLet" $ \case
  Let outer inner@(Let innerBindings _) -> do
    lastBinding : _ <- pure (reverse outer)
    let inLet = tokenAfter lastBinding "in" `through` tokenAt inner "let"
        -- Merged, the outer bindings would see the inner ones.
        safe =
          Set.disjoint (bindingNames outer) (bindingNames innerBindings)
            && Set.disjoint (bindingNames innerBindings) (usedByBindings outer)
    fixOnlyIf safe $ suggest inLet "One let can define all of these" [removeKeepingComments inLet]
  _ -> pass

-- | @x == true@ is @x@.
boolComparison :: Check
boolComparison = Check "boolComparison" $ \case
  e@(Equal x (Bool b)) -> compared e x b
  e@(Equal (Bool b) x) -> compared e x b
  e@(NotEqual x (Bool b)) -> compared e x (not b)
  e@(NotEqual (Bool b) x) -> compared e x (not b)
  _ -> pass
  where
    -- Unless x is a bool. A null option, say, isn't true, but it's not false either.
    compared e x True = withoutFix $ unwrap e x "Comparing with a bool literal does nothing"
    compared e x False = do
      negated <- ("!" <>) <$> atomCode x
      withoutFix $ replace e negated ("Comparing with a bool literal is a roundabout " <> code "!")

-- | @!(a == b)@ is @(a != b)@.
boolSimplification :: Check
boolSimplification = Check "boolSimplification" $ \case
  e@(Not inner@(Equal a _)) ->
    suggest e (code "!=" <> " says it directly") [remove (e `upTo` inner), tokenAfter a "==" `becomes` "!="]
  _ -> pass

-- | @builtins.toPath@ is deprecated.
deprecatedToPath :: Check
deprecatedToPath = Check "deprecatedToPath" $ \e -> do
  "toPath" <- builtin e
  report e (code "builtins.toPath" <> " is deprecated, " <> code "/. + s" <> " makes a path of a string")

-- | @[ ] ++ x@ is @x@.
emptyListConcat :: Check
emptyListConcat = Check "emptyListConcat" $ \case
  e@(Concat (List []) x) -> unwrap e x "Concatenating an empty list does nothing"
  e@(Concat x (List [])) -> unwrap e x "Concatenating an empty list does nothing"
  _ -> pass

-- | @{ ... }: 1@ is @\_: 1@, but not for modules, where @{ ... }:@ is the custom.
emptyPattern :: Check
emptyPattern = Check "emptyPattern" $ \case
  e@(SetLambda [] True Nothing body) | not (isModule body) -> replace (parameters e) "_" (code "_" <> " says the argument is ignored")
  _ -> pass
  where
    isModule = \case
      Set bindings -> "imports" `Set.member` bindingNames bindings
      _ -> False

-- | @args\@{ ... }: args@ is @args: args@.
redundantPatternBind :: Check
redundantPatternBind = Check "redundantPatternBind" $ \case
  e@(SetLambda [] True (Just args) _) -> replace (parameters e) args "The pattern takes nothing out of the argument"
  _ -> pass

-- | The undocumented @let { body = x; }@ is @rec { body = x; }.body@.
legacyLet :: Check
legacyLet = Check "legacyLet" $ \case
  e@(LegacyLet _) ->
    suggest
      e
      (code "let { }" <> " is undocumented, a " <> code "rec" <> " set does the same")
      [tokenAt e "let" `becomes` "rec", insertAfter e ".body"]
  _ -> pass

-- | @{ a = x.a; }@ is @{ inherit (x) a; }@.
manualInheritFrom :: Check
manualInheritFrom = Check "manualInheritFrom" $ \e ->
  forEach (bindingsOf e) $ \binding -> do
    -- Quoted names aren't plain, so they all can be written in an inherit.
    Bind [name] (Select scope path) <- pure binding
    Just (scopePath, key) <- pure (unsnoc path)
    guard (key == name)
    scopeCode <-
      if null scopePath
        then sourceOf scope
        else (<> foldMap ("." <>) scopePath) <$> sourceOf (extent scope)
    replace binding ("inherit (" <> scopeCode <> ") " <> name <> ";") "This is what inherit is for"

-- | @{ a.x = 1; a.y = 2; a.z = 3; }@ could be @{ a = { x = 1; y = 2; z = 3; }; }@.
repeatedKeys :: Check
repeatedKeys = Check "repeatedKeys" $ \case
  Set bindings -> forEach (Map.toList (Map.fromListWith (flip (<>)) [(key, [(b, rest)]) | b@(Bind (key : rest) _) <- bindings])) $ \(key, same) -> do
    (firstBinding, _ : _) : _ <- pure same
    guard (length same >= 3)
    report firstBinding (code key <> " is set " <> show (length same) <> " times, " <> code (key <> " = { ... };") <> " would say it once")
  _ -> pass

-- | @github:a\/b@ is @\"github:a\/b\"@, see https://github.com/NixOS/rfcs/blob/master/rfcs/0045-deprecate-url-syntax.md.
unquotedUri :: Check
unquotedUri = Check "unquotedUri" $ \case
  e@(Uri uri) -> replace e ("\"" <> uri <> "\"") "URLs without quotes are deprecated"
  _ -> pass

-- | @if x ? a then x.a else y@ is @x.a or y@.
uselessHasAttr :: Check
uselessHasAttr = Check "uselessHasAttr" $ \case
  e@(If (HasAttr set path) value@(Select _ _) fallback) -> do
    setCode <- sourceOf (extent set)
    selected <- sourceOf value
    guard (selected == setCode <> foldMap ("." <>) path)
    fallbackCode <- atomCode fallback
    replace e (selected <> " or " <> fallbackCode) ("This is what " <> code "or" <> " is for")
  _ -> pass

-- | @f (x)@, @a = (f x);@ and @let in (f x)@.
uselessParens :: Check
uselessParens = Check "uselessParens" $ \e -> do
  let atoms = filter isAtom (children e)
      values = [value | NamedVar _ value _ <- bindingsOf e] <> [body | Let _ body <- [e]]
  forEach (atoms <> values) $ \x -> do
    guard (hasParens x)
    -- @(x.a) or b@ is @x.a@ applied to a function called @or@.
    Nothing <- optional (tokenAfter x "or")
    suggest x "These parentheses do nothing" [removeParens x]

-- | @with lib; 1@ is @1@: nothing in the body could come from the @with@.
uselessWith :: Check
uselessWith = Check "uselessWith" $ \case
  e@(With _ body) | Set.null (freeVars body) -> unwrap e body "Nothing in the body could come from the with"
  _ -> pass

-- | @inherit (lib) a; inherit (lib) b;@ is @inherit (lib) a b;@, for inherits next to each other.
-- The names go into the first, one a line if it has them one a line.
mergeInherits :: Check
mergeInherits = Check "mergeInherits" $ \e -> do
  -- Empty ones are emptyInherit's.
  scoped <- forM (bindingsOf e) $ \case
    b@(Inherit scope (_ : _) _) -> Just . (,b) <$> traverse sourceOf scope
    _ -> pure Nothing
  forEach (groupBy ((==) `on` fmap fst) scoped) $ \case
    Just (_, kept) : rest@(_ : _) -> do
      written <- sourceOf kept
      let r = bindingRange kept
          -- Before the whitespace and the ; after its last name.
          afterNames = r.begin + byteLength (T.dropWhileEnd isSpace (T.dropEnd 1 written))
          indent = T.takeWhile isSpace (T.drop 1 (snd (T.breakOn "\n" written)))
          separator = if "\n" `T.isInfixOf` written then "\n" <> indent else " "
          names = [name | Just (_, Inherit _ inherited _) <- rest, name <- inherited]
      suggest kept "One inherit can take all of these" (Range afterNames afterNames `becomes` foldMap (separator <>) names : [remove b | Just (_, b) <- rest])
    _ -> pass

-- | @if c then true else false@ is @c@, and @if c then false else true@ is @!c@.
boolIf :: Check
boolIf = Check "boolIf" $ \case
  -- Unless c is a bool, which the if would complain about.
  e@(If c (Bool True) (Bool False)) -> do
    condition <- sourceOf c
    withoutFix $ replace e condition "This is the condition itself"
  e@(If c (Bool False) (Bool True)) -> do
    negated <- ("!" <>) <$> atomCode c
    withoutFix $ replace e negated ("This is the condition, negated with " <> code "!")
  _ -> pass

-- | @fetchTarball url@ and @fetchurl url@ without a hash, @fetchGit@ without a @rev@,
-- and @import <nixpkgs>@ depend on more than the file: what's online now, or NIX_PATH.
impureFetch :: Check
impureFetch = Check "impureFetch" $ \case
  e@(App (Sym "import") (SearchPath path)) -> report e (code ("import " <> path) <> " depends on NIX_PATH")
  e@(App f arg) -> do
    name <- builtin f <|> globalFetch f
    case (name, arg) of
      ("fetchGit", Set bindings) | "rev" `Set.member` bindingNames bindings -> pass
      ("fetchGit", _) -> report e (code "fetchGit" <> " without a " <> code "rev" <> " fetches whatever the branch has now")
      (_, Set bindings) | not (Set.disjoint (bindingNames bindings) (one "sha256" <> one "hash")) -> pass
      _ | name `elem` ["fetchTarball", "fetchurl"] -> report e (code name <> " without a hash fetches whatever is there now")
      _ -> pass
  _ -> pass
  where
    -- fetchTarball and fetchGit are in the global scope too.
    globalFetch f = do
      Sym name <- pure f
      guard (name `elem` ["fetchTarball", "fetchGit"])
      shadowed <- isBound name
      guard (not shadowed)
      pure name

-- | The two list or set literals as one, laid out like the first.
mergeLiterals :: Expr -> Expr -> Expr -> Text -> Lint ()
mergeLiterals e a b why = do
  left <- sourceOf a
  right <- sourceOf b
  let leftItems = T.dropWhileEnd isSpace (T.dropEnd 1 left)
      leftSpace = T.drop (T.length leftItems) (T.dropEnd 1 left)
      rightInside = T.dropEnd 1 (T.drop 1 right)
      rightItems = T.strip rightInside
      close = T.takeEnd 1 left
      indent = T.takeWhile isSpace (snd (T.breakOnEnd "\n" leftItems))
      merged
        -- One item a line: the right ones go on lines of their own too.
        | "\n" `T.isInfixOf` leftSpace = leftItems <> "\n" <> indent <> rightItems <> leftSpace <> close
        | otherwise = leftItems <> " " <> rightItems <> T.takeWhileEnd isSpace rightInside <> close
  replace e merged why

-- | Each item, with whether a name is among the names of the others.
-- The names are counted once, so it takes linear time.
withOthers :: (a -> Set Text) -> [a] -> [(a, Text -> Bool)]
withOthers namesOf items = [(x, \name -> count name > bool 0 1 (name `Set.member` own)) | (x, own) <- zip items sets]
  where
    sets = map namesOf items
    counts = Map.fromListWith (+) [(name, 1 :: Int) | set <- sets, name <- toList set]
    count name = Map.findWithDefault 0 name counts
