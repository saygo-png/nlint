{
  lists = [ 1 2 ] ++ [ 3 ];
  emptyList = [ ] ++ [ 1 ];
  multiline = [
    1
  ] ++ [
    2
  ];
  oneALine = [
    1
    2
  ]
  ++ [ 3 ];
  sets = { a = 1; } // { b = 2; };
  # The right one wins, merged it would be an error.
  overlapping = { a = 1; } // { a = 2; };
  # Shallow update, merged `x.a` and `x.b` would both be kept.
  nested = { x.a = 1; } // { x.b = 2; };
  recursive = rec { a = 1; } // { b = 2; };
  updateEmpty = x: x // { };
  emptyUpdated = x: { } // x;
  # The parentheses stay, without them `||` would take the `==` apart.
  keepsParens = a: b: a == { } // (a || b);
  # The comment stays, and no line is left blank.
  commentedConcat =
    f: x:
    [ ]
    # what follows
    ++ f x
    ++ f x;
}
