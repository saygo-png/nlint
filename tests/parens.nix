{
  a = !(!true);
  b = map (x: let a = 1; in a + x) [ ];
  c = (x: x) + (y);
  d = ((!false));
}
