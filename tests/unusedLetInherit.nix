x: {
  one = let inherit (x) a; b = 1; in b;
  first = let inherit (x) a b; in b;
  last = let inherit (x) a b; in a;
  middle = let inherit (x) a b c; in [ a c ];
  allOfThem = let inherit (x) a b c; d = 1; in d;
  unscoped = let inherit x; y = 1; in y;
  lines = let
    inherit (x)
      a
      b # About b.
      c
      ;
    inherit (x) d
      # About e.
      e;
    inherit (x) f
      g;
  in [ a d f ];
  usedByOther = let
    inherit (x) a b;
    c = a;
    inherit (b) d;
  in [ c d ];
  # The b needs the lib.
  usedByScope = let inherit (lib) lib b; in b;
  quoted = let inherit (x) "a" b "c-d"; in a;
}
