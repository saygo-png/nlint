{
  eta = f: x: f x;
  notEta = x: x x;
  freeLet = x: let a = 1; in a + x;
  usesArg = x: let a = x; in a;
  parenthesized = map (x: (let a = 1; in a + x));
  shadows = x: let x = 1; in x;
  name = x: { name = x; };
  taken = name: x: { name = x; };
}
