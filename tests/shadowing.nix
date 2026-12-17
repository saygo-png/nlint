let
  map = f: xs: f xs;
in {
  # `map` is bound above, so this must not become `map`.
  a = builtins.map;
  # `toString` isn't bound, so this is safe.
  b = toString;
  c = map;
}
