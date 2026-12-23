{
  a = !(!true);
  b = map (x: let a = 1; in a + x) [ ];
  c = (x: x) + (y);
  d = ((!false));
  e = let
    s = (y 1);
    t.u = (y);
    kept = (y 1) + 2;
  in (s + t.u + kept);
}
