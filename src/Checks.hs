-- | The checks nlint runs.
module Checks (defaultChecks) where

import Check
import Data.Char (isSpace)
import Data.List (groupBy, lookup, unsnoc)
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
  , avoidWith
  , doubleNegation
  , sameBranches
  , nestedIf
  , emptyLength
  , singletonElem
  , anyEqual
  , hoistNot
  , identityMap
  , fuseConcatMap
  , concatListLiterals
  , manualFold
  , elemAtZero
  ]

-- | @!true@ is @false@.
negatedBool :: Check
negatedBool = Check "negatedBool" [UnaryNode] $ \case
  e@(Not (Bool b)) -> replace e new (code new <> " is clearer")
    where
      new = bool "true" "false" b
  _ -> pass

-- | @let in x@ is @x@.
emptyLet :: Check
emptyLet = Check "emptyLet" [LetNode] $ \case
  e@(Let [] body) -> unwrap e body "An empty let in does nothing"
  _ -> pass

-- | @inherit (x);@ does nothing.
emptyInherit :: Check
emptyInherit = Check "emptyInherit" bindingNodes $ \e ->
  forEach (bindingsOf e) $ \case
    b@(Inherit _ [] _) -> delete b "An empty inherit does nothing"
    _ -> pass

-- | @builtins.map@ is @map@.
globalBuiltins :: Check
globalBuiltins = Check "globalBuiltins" [SelectNode] $ \e -> do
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

-- | @let x = 1; in 2@ and @let inherit (x) a; in 2@.
unusedLetBind :: Check
unusedLetBind = Check "unusedLetBind" [LetNode] $ \case
  Let bindings body -> do
    let names = bindingNames bindings
        usedByBody = usedOf [body] names
        usedBy binding = usedOf (toList binding) names
    forEach (withOthers (\b -> usedBy b <> bindingNames [b]) bindings) $ \(binding, inOthers) -> do
      let unused name = name `Set.notMember` usedByBody && not (inOthers name)
          why name = code name <> " is never used"
      case binding of
        Bind [name] _ | unused name -> delete binding (why name)
        Inherit _ [(name, _)] _ | unused name -> delete binding (why name)
        Inherit _ inherited _ -> forEach inherited $ \(name, place) -> do
          -- The other names could need it for their scope.
          guard (unused name && name `Set.notMember` usedBy binding)
          delete place (why name)
        _ -> pass
  _ -> pass

-- | @x: 1@, @{ x }: 1@ and @args\@{ ... }: 1@.
unusedArg :: Check
unusedArg = Check "unusedArg" [AbsNode] $ \case
  e@(Lambda arg body) -> do
    guard (named arg && not (body `uses` arg))
    replace (tokenAt e arg) "_" (code arg <> " is never used")
  e@(SetLambda formals variadic args body) -> do
    let names = Set.fromList (filter named (toList args <> map fst formals))
        used = usedOf (body : mapMaybe snd formals) names
        unused name = named name && name `Set.notMember` used
    forEach formals $ \(name, _) -> do
      guard (unused name)
      -- Without `...`, calling it with the argument would become an error.
      fixOnlyIf variadic $ suggest (parameters e) (code name <> " is never used") [remove (formal e name)]
    forEach (maybeToList args) $ \name -> do
      guard (unused name)
      suggest (parameters e) (code name <> " is never used") [remove (argsPattern e)]
  _ -> pass
  where
    named name = not ("_" `T.isPrefixOf` name)

-- | @rec { a = 1; }@.
unneededRec :: Check
unneededRec = Check "unneededRec" [SetNode] $ \case
  e@(RecSet bindings) -> do
    guard (not (inBindings bindings `useAny` bindingNames bindings))
    delete (tokenAt e "rec") "Nothing in the set refers to the set's own names"
  _ -> pass

-- | @[ a ] ++ [ b ]@ is @[ a b ]@.
listLiteralConcat :: Check
listLiteralConcat = Check "listLiteralConcat" [BinaryNode] $ \case
  e@(Concat a@(List (_ : _)) b@(List (_ : _))) -> mergeLiterals e a b "Two list literals can be one"
  _ -> pass

-- | @{ a = 1; } \/\/ { b = 2; }@ is @{ a = 1; b = 2; }@.
setLiteralUpdate :: Check
setLiteralUpdate = Check "setLiteralUpdate" [BinaryNode] $ \case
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
updateEmptySet = Check "updateEmptySet" [BinaryNode] $ \case
  e@(Update x (Set [])) -> unwrap e x "Updating with an empty set does nothing"
  e@(Update (Set []) x) -> unwrap e x "Updating an empty set does nothing"
  _ -> pass

-- | @x: f x@ is @f@.
etaReduce :: Check
etaReduce = Check "etaReduce" [AbsNode] $ \case
  e@(Lambda x (App f (Sym x')))
    | x == x' && not (f `uses` x) ->
        -- `builtins.functionArgs`, which callPackage uses, sees the difference.
        withoutFix $ unwrap e f ("The function only passes " <> code x <> " on to another")
  _ -> pass

-- | @x: let a = 1; in a@ is @let a = 1; in x: a@, which defines a once.
freeLetInFunc :: Check
freeLetInFunc = Check "freeLetInFunc" [AbsNode] $ \case
  e@(Lambda x letIn@(Let bindings body)) -> do
    guard (not (inBindings bindings `useAny` one x) && not (bindings `defines` x))
    suggest
      (e `upTo` body)
      ("The let doesn't use " <> code x <> ", so it can be outside the function")
      [remove (e `upTo` letIn), insertBefore body (x <> ": ")]
  _ -> pass

-- | @let a = 1; in rec { inherit a; }@ could be @rec { a = 1; }@.
letInInheritRecset :: Check
letInInheritRecset = Check "letInInheritRecset" [LetNode] $ \case
  Let bindings body -> do
    let recSets = overNodes withInherits [] body
        names = bindingNames bindings
    guard (not (null recSets))
    forEach (withOthers (\b -> usedOf (toList b) names) bindings) $ \(binding, usedByOthers) -> do
      Bind [name] value <- pure binding
      guard (any (Set.member name . snd) recSets && not (usedByOthers name) && usesCount body name == 1)
      forEach recSets $ \(set, inherited) ->
        when (name `Set.member` inherited && not ([value] `useAny` bindingNames set))
          $ report binding (code name <> " is only inherited by a rec set, it could be defined there")
  _ -> pass
  where
    withInherits found = \case
      RecSet set | inherited <- plainInherits set, not (null inherited) -> (set, inherited) : found
      _ -> found

-- | @{ x = x; }@ is @{ inherit x; }@.
diyInherit :: Check
diyInherit = Check "diyInherit" bindingNodes $ \e ->
  forEach (bindingsOf e) $ \binding -> do
    Bind [name] (Sym value) <- pure binding
    guard (name == value)
    case e of
      Set _ -> replace binding ("inherit " <> name <> ";") "This is what inherit is for"
      _ -> report binding ("This refers to itself, " <> code ("inherit " <> name <> ";") <> " would take it from outside")

-- | @x: { name = x; }@ could be @name: { inherit name; }@.
unfortunateArgName :: Check
unfortunateArgName = Check "unfortunateArgName" [AbsNode] $ \case
  Lambda arg body -> do
    let found = bindingsTo arg body
        -- Renamed, the argument must not take the place of something else called that.
        taken = usedOf [body] (Set.fromList (map fst found)) <> Set.fromList (boundNames body)
    forEach found $ \(name, binding) -> do
      guard (name /= arg && name `Set.notMember` taken)
      report binding ("Calling the argument " <> code name <> " would allow " <> code ("inherit " <> name <> ";"))
  _ -> pass
  where
    -- Every lambda looks for these in all of its body, and most have none.
    bindingsTo arg = reverse . overNodes (\found e -> foldl' (bindingTo arg) found (bindingsOf e)) []
    bindingTo arg found = \case
      binding@(Bind [name] (Sym value)) | value == arg -> (name, binding) : found
      _ -> found

-- | @let a = 1; in let b = 2; in c@ is @let a = 1; b = 2; in c@.
sequentialLet :: Check
sequentialLet = Check "sequentialLet" [LetNode] $ \case
  Let outer inner@(Let innerBindings _) -> do
    lastBinding : _ <- pure (reverse outer)
    let inLet = tokenAfter lastBinding "in" `through` tokenAt inner "let"
        -- Merged, the outer bindings would see the inner ones.
        safe =
          Set.disjoint (bindingNames outer) (bindingNames innerBindings)
            && not (inBindings outer `useAny` bindingNames innerBindings)
    fixOnlyIf safe $ suggest inLet "One let can define all of these" [removeKeepingComments inLet]
  _ -> pass

-- | @x == true@ is @x@.
boolComparison :: Check
boolComparison = Check "boolComparison" [BinaryNode] $ \case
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

-- | @!(a == b)@ is @(a != b)@, and likewise for the other comparisons. Nix itself reads @a <= b@ as @!(b < a)@.
boolSimplification :: Check
boolSimplification = Check "boolSimplification" [UnaryNode] $ \case
  e@(Not inner@(Binary op a _)) -> do
    Just opposite <- pure (lookup op opposites)
    suggest e (code opposite <> " says it directly") [remove (e `upTo` inner), tokenAfter a op `becomes` opposite]
  _ -> pass
  where
    opposites :: [(Text, Text)]
    opposites = [("==", "!="), ("!=", "=="), ("<", ">="), (">=", "<"), (">", "<="), ("<=", ">")]

-- | @builtins.toPath@ is deprecated.
deprecatedToPath :: Check
deprecatedToPath = Check "deprecatedToPath" [SelectNode] $ \e -> do
  "toPath" <- builtin e
  report e (code "builtins.toPath" <> " is deprecated, " <> code "/. + s" <> " makes a path of a string")

-- | @[ ] ++ x@ is @x@.
emptyListConcat :: Check
emptyListConcat = Check "emptyListConcat" [BinaryNode] $ \case
  e@(Concat (List []) x) -> unwrap e x "Concatenating an empty list does nothing"
  e@(Concat x (List [])) -> unwrap e x "Concatenating an empty list does nothing"
  _ -> pass

-- | @{ ... }: 1@ is @\_: 1@, but not for modules, where @{ ... }:@ is the custom.
emptyPattern :: Check
emptyPattern = Check "emptyPattern" [AbsNode] $ \case
  e@(SetLambda [] True Nothing body) | not (isModule body) -> replace (parameters e) "_" (code "_" <> " says the argument is ignored")
  _ -> pass
  where
    isModule = \case
      Set bindings -> bindings `defines` "imports"
      _ -> False

-- | @args\@{ ... }: args@ is @args: args@.
redundantPatternBind :: Check
redundantPatternBind = Check "redundantPatternBind" [AbsNode] $ \case
  e@(SetLambda [] True (Just args) _) -> replace (parameters e) args "The pattern takes nothing out of the argument"
  _ -> pass

-- | The undocumented @let { body = x; }@ is @rec { body = x; }.body@.
legacyLet :: Check
legacyLet = Check "legacyLet" [LegacyLetNode] $ \case
  e@(LegacyLet _) ->
    suggest
      e
      (code "let { }" <> " is undocumented, a " <> code "rec" <> " set does the same")
      [tokenAt e "let" `becomes` "rec", insertAfter e ".body"]
  _ -> pass

-- | @{ a = x.a; }@ is @{ inherit (x) a; }@.
manualInheritFrom :: Check
manualInheritFrom = Check "manualInheritFrom" bindingNodes $ \e ->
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
repeatedKeys = Check "repeatedKeys" [SetNode] $ \case
  Set bindings -> do
    let dotted = Set.fromList [key | Bind (key : _ : _) _ <- bindings]
        byKey = Map.fromListWith (flip (<>)) [(key, [(b, rest)]) | not (null dotted), b@(Bind (key : rest) _) <- bindings, key `Set.member` dotted]
    forEach (Map.toList byKey) $ \(key, same) -> do
      (firstBinding, _ : _) : _ <- pure same
      guard (length same >= 3)
      report firstBinding (code key <> " is set " <> show (length same) <> " times, " <> code (key <> " = { ... };") <> " would say it once")
  _ -> pass

-- | @github:a\/b@ is @\"github:a\/b\"@, see https://github.com/NixOS/rfcs/blob/master/rfcs/0045-deprecate-url-syntax.md.
unquotedUri :: Check
unquotedUri = Check "unquotedUri" [UriNode] $ \case
  e@(Uri uri) -> replace e ("\"" <> uri <> "\"") "URLs without quotes are deprecated"
  _ -> pass

-- | @if x ? a then x.a else y@ is @x.a or y@.
uselessHasAttr :: Check
uselessHasAttr = Check "uselessHasAttr" [IfNode] $ \case
  e@(If (HasAttr set path) value@(Select _ _) fallback) -> do
    setCode <- sourceOf (extent set)
    selected <- sourceOf value
    guard (selected == setCode <> foldMap ("." <>) path)
    fallbackCode <- atomCode fallback
    replace e (selected <> " or " <> fallbackCode) ("This is what " <> code "or" <> " is for")
  _ -> pass

-- | @f (x)@, @a = (f x);@, @let a = (f x); in (f x)@, @if (a == b) then (f x) else y@, @x: (f x)@,
-- @with (f x); y@ and @(f x) y@.
uselessParens :: Check
uselessParens = Check "uselessParens" parentNodes $ \e -> do
  -- Most nodes stop here.
  guard (foldl' (\found x -> found || hasParens x) False e.node)
  let atoms = [x | x <- children e, isAtom x]
      values = [value | NamedVar _ value _ <- bindingsOf e]
      delimited =
        values <> case e of
          Let _ body -> [body]
          If c yes no -> [c, yes, no]
          With scope body -> [scope, body]
          Expr{node = NAbs _ body} -> [body]
          App f@(App _ _) _ -> [f]
          _ -> []
  -- An atom can be delimited too, which gives the same idea twice, and only one is kept.
  forEach (atoms <> delimited) $ \x -> do
    guard (hasParens x)
    -- @(x.a) or b@ is @x.a@ applied to a function called @or@.
    Nothing <- optional (tokenAfter x "or")
    suggest x "These parentheses do nothing" [removeParens x]

-- | @with lib; 1@ is @1@: nothing in the body could come from the @with@.
uselessWith :: Check
uselessWith = Check "uselessWith" [WithNode] $ \case
  e@(With _ body) | isClosed body -> unwrap e body "Nothing in the body could come from the with"
  _ -> pass

-- | @inherit (lib) a; inherit (lib) b;@ is @inherit (lib) a b;@, for inherits next to each other.
-- The names go into the first, one a line if it has them one a line.
mergeInherits :: Check
mergeInherits = Check "mergeInherits" bindingNodes $ \e -> do
  forEach (inheritsInARow (bindingsOf e)) $ \inherits -> do
    scoped <- forM inherits $ \b -> (,b) <$> traverse sourceOf (scopeOf b)
    forEach (groupBy ((==) `on` fst) scoped) $ \case
      (_, kept) : rest@(_ : _) -> do
        written <- sourceOf kept
        let r = bindingRange kept
            -- Before the whitespace and the ; after its last name.
            afterNames = r.begin + byteLength (T.dropWhileEnd isSpace (T.dropEnd 1 written))
            indent = T.takeWhile isSpace (T.drop 1 (snd (T.breakOn "\n" written)))
            separator = if "\n" `T.isInfixOf` written then "\n" <> indent else " "
        -- As written, as some may be quoted.
        names <- traverse sourceOf [place | (_, Inherit _ inherited _) <- rest, (_, place) <- inherited]
        suggest kept "One inherit can take all of these" (Range afterNames afterNames `becomes` foldMap (separator <>) names : [remove b | (_, b) <- rest])
      _ -> pass
  where
    -- Without the empty ones, which are emptyInherit's.
    inheritsInARow bindings = case dropWhile (not . isInherit) bindings of
      [] -> []
      found -> let (inherits, rest) = span isInherit found in [inherits | _ : _ : _ <- [inherits]] <> inheritsInARow rest
    isInherit = \case
      Inherit _ (_ : _) _ -> True
      _ -> False
    scopeOf = \case
      Inherit scope _ _ -> scope
      NamedVar{} -> Nothing

-- | @if c then true else false@ is @c@, @if c then true else x@ is @c || x@, and likewise for @&&@ and @!c@.
boolIf :: Check
boolIf = Check "boolIf" [IfNode] $ \case
  -- Unless c is a bool, which the if would complain about.
  e@(If c (Bool True) (Bool False)) -> fixOnlyIf (isBool c) $ unwrap e c "This is the condition itself"
  e@(If c (Bool False) (Bool True)) -> do
    (negated, binds) <- negation c
    fixOnlyIf (isBool c) $ rewrite e [c.range] binds negated ("This is the condition, negated with " <> code "!")
  If _ (Bool _) (Bool _) -> pass
  e@(If c (Bool True) x) -> (,precedence c) <$> sourceOf c >>= combined e c "||" x
  e@(If c x (Bool False)) -> (,precedence c) <$> sourceOf c >>= combined e c "&&" x
  e@(If c (Bool False) x) -> negation c >>= combined e c "&&" x
  e@(If c x (Bool True)) -> negation c >>= combined e c "||" x
  _ -> pass
  where
    negation = \case
      Not x -> (,precedence x) <$> sourceOf x
      x -> (,precedenceOf "!") . ("!" <>) <$> operand (precedenceOf "!") x
    combined e c op x (condition, binds) = do
      guard (isBool x || couldBeBool x)
      xCode <- operand (precedenceOf op - 1) x
      let new = (if binds <= precedenceOf op then condition else "(" <> condition <> ")") <> " " <> op <> " " <> xCode
      -- An operator would complain about an x that isn't a bool.
      fixOnlyIf (isBool x) $ rewrite e [c.range, x.range] (precedenceOf op) new ("This is what " <> code op <> " is for" <> (if isBool x then "" else ", if the other branch is a bool"))
    couldBeBool = \case
      Null -> False
      Sym _ -> True
      Expr{node = NSelect{}} -> True
      App (Sym "throw") _ -> False
      App (Sym "abort") _ -> False
      App _ _ -> True
      _ -> False

-- | @fetchTarball url@ and @fetchurl url@ without a hash, @fetchGit@ without a @rev@,
-- and @import <nixpkgs>@ depend on more than the file: what's online now, or NIX_PATH.
impureFetch :: Check
impureFetch = Check "impureFetch" [AppNode] $ \case
  e@(App (Sym "import") (SearchPath path)) -> report e (code ("import " <> path) <> " depends on NIX_PATH")
  e@(App f arg) -> do
    name <- builtin f <|> globalFetch f
    case (name, arg) of
      ("fetchGit", Set bindings) | bindings `defines` "rev" -> pass
      ("fetchGit", _) -> report e (code "fetchGit" <> " without a " <> code "rev" <> " fetches whatever the branch has now")
      (_, Set bindings) | any (bindings `defines`) ["sha256", "hash"] -> pass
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

-- | @with lib; x@ hides where the names in @x@ come from.
avoidWith :: Check
avoidWith = Check "avoidWith" [WithNode] $ \case
  e@(With scope _) ->
    report
      (tokenAt e "with" `through` scope)
      ("A " <> code "with" <> " makes it unclear where names come from, " <> code "inherit" <> " them or write the set they're in")
  _ -> pass

-- | @!(!x)@ is @x@.
doubleNegation :: Check
doubleNegation = Check "doubleNegation" [UnaryNode] $ \case
  -- Unless x isn't a bool, which ! would complain about.
  e@(Not (Not x)) -> do
    called <- optional (callsPredicate x)
    fixOnlyIf (isBool x || isJust called) $ unwrap e x "Negating twice does nothing"
  _ -> pass
  where
    -- What anyEqual and hoistNot leave after a !.
    callsPredicate x = do
      App (App f _) _ <- pure x
      asum [function name f | name <- ["any", "all", "elem"]]

-- | @if c then x else x@ is @x@.
sameBranches :: Check
sameBranches = Check "sameBranches" [IfNode] $ \case
  e@(If _ yes no) -> do
    equal <- sameCode yes no
    guard equal
    -- The condition could throw.
    withoutFix $ unwrap e yes "Both branches are the same"
  _ -> pass

-- | @if a then x else if b then x else y@ is @if a || b then x else y@,
-- and @if a then if b then x else y else y@ is @if a && b then x else y@.
nestedIf :: Check
nestedIf = Check "nestedIf" [IfNode] $ \case
  e@(If a x inner@(If b x' y)) -> do
    equal <- sameCode x x'
    different <- not <$> sameCode x' y
    guard (equal && different)
    joined e a "||" b [Range a.extent.end x.extent.end, Range x'.extent.end inner.range.end]
  e@(If a inner@(If b x y) y') -> do
    equal <- sameCode y y'
    different <- not <$> sameCode x y
    guard (equal && different)
    joined e a "&&" b [Range a.extent.end inner.extent.begin, x.extent, Range inner.extent.end e.range.end]
  _ -> pass
  where
    -- The ranges are what goes after the condition.
    joined e a op b rest = do
      condition <- (\aCode bCode -> aCode <> " " <> op <> " " <> bCode) <$> operand (precedenceOf op) a <*> operand (precedenceOf op - 1) b
      restCode <- T.concat <$> traverse sourceOf rest
      rewrite e (a.range : b.range : rest) loosest ("if " <> condition <> restCode) "One if can check both conditions"

-- | @builtins.length x == 0@ is @x == [ ]@.
emptyLength :: Check
emptyLength = Check "emptyLength" [BinaryNode] $ \case
  e@(Binary op a b) -> compared e op a b <|> (flipped op >>= \op' -> compared e op' b a)
  _ -> pass
  where
    compared e op a b = do
      App f x <- pure a
      _ <- function "length" f
      number <- sourceOf b
      Just new <- pure (lookup (op, number) comparisons)
      xCode <- operand (precedenceOf "<") x
      rewrite e [x.range] (precedenceOf new) (xCode <> " " <> new <> " [ ]") "Comparing with an empty list says it directly"
    comparisons :: [((Text, Text), Text)]
    comparisons = [(("==", "0"), "=="), (("<", "1"), "=="), (("<=", "0"), "=="), (("!=", "0"), "!="), ((">", "0"), "!="), ((">=", "1"), "!=")]
    flipped op = do
      Just op' <- pure (lookup op [("==", "=="), ("!=", "!="), ("<", ">"), (">", "<"), ("<=", ">="), (">=", "<=")])
      pure op'

-- | @builtins.elem x [ y ]@ is @x == y@.
singletonElem :: Check
singletonElem = Check "singletonElem" [AppNode] $ \case
  e@(App (App f x) (List [y])) -> do
    _ <- function "elem" f
    new <- (\xCode yCode -> xCode <> " == " <> yCode) <$> operand (precedenceOf "<") x <*> operand (precedenceOf "<") y
    rewrite e [x.range, y.range] (precedenceOf "==") new ("With one element this is " <> code "==")
  _ -> pass

-- | @builtins.any (x: x == y)@ is @builtins.elem y@, and @builtins.all (x: x != y) xs@ is @!builtins.elem y xs@.
anyEqual :: Check
anyEqual = Check "anyEqual" [AppNode] $ \case
  e@(App f (Lambda x (Equal a b))) -> do
    named <- function "any" f
    y <- other x a b
    yCode <- atomCode y
    rewrite e [y.range] 2 (named "elem" <> " " <> yCode) why
  e@(App (App f (Lambda x (NotEqual a b))) xs) -> do
    named <- function "all" f
    y <- other x a b
    yCode <- atomCode y
    xsCode <- sourceOf xs.extent
    rewrite e [y.range, xs.range] (precedenceOf "!") ("!" <> named "elem" <> " " <> yCode <> " " <> xsCode) why
  _ -> pass
  where
    why = "This is what " <> code "elem" <> " is for"
    -- What x is compared with.
    other x a b = do
      y : _ <- pure ([b | Sym x' <- [a], x == x'] <> [a | Sym x' <- [b], x == x'])
      guard (not (y `uses` x))
      pure y

-- | @builtins.any (x: !p x) xs@ is @!builtins.all (x: p x) xs@, and the other way round.
hoistNot :: Check
hoistNot = Check "hoistNot" [AppNode] $ \case
  e@(App (App f (Lambda x (Not p))) xs) -> do
    (named, opposite) <- ((,"all") <$> function "any" f) <|> ((,"any") <$> function "all" f)
    pCode <- sourceOf p
    xsCode <- sourceOf xs.extent
    rewrite
      e
      [p.range, xs.range]
      (precedenceOf "!")
      ("!" <> named opposite <> " (" <> x <> ": " <> pCode <> ") " <> xsCode)
      ("One " <> code "!" <> " outside does the same")
  _ -> pass

-- | @map (x: x) xs@ is @xs@, and likewise for @mapAttrs@. @concatMap (x: x)@ is @concatLists@.
identityMap :: Check
identityMap = Check "identityMap" [AppNode] $ \case
  e@(App (App f g) xs) | isIdentity g -> function "map" f *> unwrap e xs why
  e@(App (App f (Lambda _ g)) xs) | isIdentity g -> function "mapAttrs" f *> unwrap e xs why
  e@(App f g) | isIdentity g -> do
    named <- function "concatMap" f
    rewrite e [] 0 (named "concatLists") ("This is what " <> code "concatLists" <> " is for")
  _ -> pass
  where
    why :: Text
    why = "Mapping to the same thing does nothing"

-- | @builtins.concatLists (map f xs)@ is @builtins.concatMap f xs@.
fuseConcatMap :: Check
fuseConcatMap = Check "fuseConcatMap" [AppNode] $ \case
  e@(App f (App (App g h) xs)) -> do
    named <- function "concatLists" f
    _ <- function "map" g
    new <- (\hCode xsCode -> named "concatMap" <> " " <> hCode <> " " <> xsCode) <$> sourceOf h.extent <*> sourceOf xs.extent
    rewrite e [h.extent, xs.extent] 2 new ("This is what " <> code "concatMap" <> " is for")
  _ -> pass

-- | @builtins.concatLists [ a b ]@ is @a ++ b@.
concatListLiterals :: Check
concatListLiterals = Check "concatListLiterals" [AppNode] $ \case
  e@(App f (List [a, b])) -> do
    _ <- function "concatLists" f
    new <- (\aCode bCode -> aCode <> " ++ " <> bCode) <$> operand (precedenceOf "++" - 1) a <*> operand (precedenceOf "++") b
    rewrite e [a.range, b.range] (precedenceOf "++") new (code "++" <> " joins two lists")
  _ -> pass

-- | @builtins.foldl' (acc: x: acc ++ f x) [ ]@ is @builtins.concatMap (x: f x)@, which doesn't copy the list
-- for every element, and likewise @&&@ and @||@ are @all@ and @any@.
manualFold :: Check
manualFold = Check "manualFold" [AppNode] $ \case
  e@(App (App f (Lambda a (Lambda b (Binary op l r)))) initial) -> do
    -- What each element adds: the right side in a left fold and the left side in a right fold.
    (named, acc, x, soFar, item) <-
      ((,a,b,l,r) <$> (function "foldl'" f <|> function "foldl" f)) <|> ((,b,a,r,l) <$> function "foldr" f)
    Sym acc' <- pure soFar
    guard (acc == acc' && acc /= x && not (item `uses` acc))
    name <- case (op, initial) of
      ("++", List []) -> pure "concatMap"
      ("&&", Bool True) -> pure "all"
      ("||", Bool False) -> pure "any"
      _ -> empty
    itemCode <- sourceOf item
    let concatenated = name == "concatMap" && isSym x item
        new = if concatenated then named "concatLists" else named name <> " (" <> x <> ": " <> itemCode <> ")"
    rewrite e [item.range] (if concatenated then 0 else 2) new ("This is what " <> code (if concatenated then "concatLists" else name) <> " is for")
  _ -> pass

-- | @builtins.elemAt xs 0@ is @builtins.head xs@.
elemAtZero :: Check
elemAtZero = Check "elemAtZero" [AppNode] $ \case
  e@(App (App f xs) index) -> do
    named <- function "elemAt" f
    "0" <- sourceOf index
    xsCode <- sourceOf xs.extent
    rewrite e [xs.extent] 2 (named "head" <> " " <> xsCode) ("This is what " <> code "head" <> " is for")
  _ -> pass

-- | Matches the builtin, written @builtins.name@, @lib.name@ as nixpkgs' lib has it too, or only @name@ if it's
-- in the global scope. Gives how to write another one the same way.
--
-- > named <- function "concatLists" f  -- for lib.concatLists, named "concatMap" is lib.concatMap
function :: Text -> Expr -> Lint (Text -> Text)
function name = \case
  Select (Sym "lib") [name'] | name == name' -> do
    -- Not where lib itself is defined, like nixpkgs' lib/lists.nix.
    defining <- isDefined name
    guard (not defining)
    pure ("lib." <>)
  Sym name' | name == name' && name `Set.member` alwaysInScope -> do
    shadowed <- isBound name
    guard (not shadowed)
    pure ("builtins." <>)
  f -> do
    name' <- builtin f
    guard (name == name')
    pure ("builtins." <>)

isSym :: Text -> Expr -> Bool
isSym name = \case
  Sym name' -> name == name'
  _ -> False

-- | Whether the node is @x: x@ or @lib.id@.
isIdentity :: Expr -> Bool
isIdentity = \case
  Lambda x body -> isSym x body
  Select (Sym "lib") ["id"] -> True
  _ -> False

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
