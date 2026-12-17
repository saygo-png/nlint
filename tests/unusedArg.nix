{
  simple = x: 1;
  used = x: x;
  ignored = _x: 1;
  variadic = { a, b, ... }: a;
  closed = { a, b }: a;
  defaultUses = { a, b ? a, ... }: b;
  multiline =
    {
      a,
      b ? 2,
      c,
      ...
    }:
    a + c;
  last = { a, b, ... }@args: a;
  args = args@{ a, ... }: a;
}
