{ lib, a, b, c, f, p, x, xs, ys, ... }:
{
  # boolSimplification
  notNotEqual = !(a != b);
  notLess = !(a < b);
  notAtLeast = !(a /* keep */ >= b);
  notMore = !(a > b);
  notAtMost = !(a <= b);

  # doubleNegation
  twice = !(!a);
  twiceBool = !(!(a == b)) && !!(x ? y);

  # boolIf
  condition = if a == b then true else false;
  negated = if a == b then false else true;
  or = if a then true else b == c;
  and = if a || b then c != a else false;
  notAnd = if a then false else x ? y;
  notOr = if !(f a) then !b else true;
  maybeBool = if a then b else false;
  neverBool = if a then "b" else false;
  assertion = if a then true else throw "a";
  operand = 1 == (if a then true else b == c) && c;

  # sameBranches
  same = if a then f x else f x;

  # nestedIf
  either = if a then x else if b == c then x else xs;
  both = if a then (if b || c then x else xs) else xs;
  multiLine =
    if a
    then f x # keep
    else if b
    then f x
    # keep
    else xs;
  loseComment = if a then x else /* why */ if b then x else xs;

  # emptyLength
  lengths = [
    (builtins.length xs == 0)
    (0 == lib.length xs)
    (builtins.length (xs ++ ys) < 1)
    (builtins.length (f xs) != 0)
    (builtins.length xs > 0)
    (0 < builtins.length xs)
    (1 <= builtins.length xs)
    (builtins.length xs == 1)
  ];
  lengthOperand = a == builtins.length xs > 0;
  lengthNested = builtins.length xs > 0 && c;

  # singletonElem
  one = builtins.elem a [ "b" ];
  notOne = !builtins.elem (f a) [ (x: x) ];
  loose = lib.elem (a && b) [ c ];

  # anyEqual
  equal = builtins.any (y: y == a) xs;
  unequal = lib.all (y: f a != y) xs;
  notUnequal = !builtins.all (y: f a != y) xs;
  usesIt = builtins.any (y: y == f y) xs;

  # hoistNot
  anyNot = builtins.any (y: !p y) xs;
  allNot = lib.all (y: !(p y || a)) (f xs);
  notAnyNot = !builtins.any (y: !p y) xs;

  # identityMap
  mapped = map (y: y) (f xs);
  mappedLib = lib.map lib.id xs;
  mappedAttrs = builtins.mapAttrs (_: v: v) x;
  concatenated = builtins.concatMap (y: y) xs;

  # fuseConcatMap
  fused = builtins.concatLists (map (y: [ y ]) xs);
  fusedLib = lib.concatLists (map f (f xs)) ++ xs;

  # concatListLiterals
  joined = builtins.concatLists [ xs (f ys) ];
  joinedOperand = builtins.concatLists [ (xs ++ ys) xs ] ++ ys;
  three = builtins.concatLists [ xs ys xs ];

  # manualFold
  folded = builtins.foldl' (acc: y: acc ++ [ y ]) [ ] xs;
  foldedLists = lib.foldl' (acc: y: acc ++ y) [ ] xs;
  foldedRight = lib.foldr (y: acc: f y ++ acc) [ ] xs;
  foldedAll = builtins.foldl' (acc: y: acc && p y) true xs;
  foldedAny = builtins.foldl' (acc: y: acc || y) false xs;
  reversed = builtins.foldl' (acc: y: [ y ] ++ acc) [ ] xs;
  startsWith = builtins.foldl' (acc: y: acc ++ [ y ]) ys xs;
  usesAcc = builtins.foldl' (acc: y: acc ++ f acc) [ ] xs;

  # elemAtZero
  first = builtins.elemAt (f xs) 0;
  second = lib.elemAt xs 1;

  # uselessParens
  parens = if (a == b) then (f x) else (f a);
  function = (f a) b;
  body = y: (f y);
  bodyNoSpace = y:(f y);
  atomNoSpace = y:(y);
  scope = with (f x); (f a);
  needed = (f a b).c + (a.b or f) x;
}
