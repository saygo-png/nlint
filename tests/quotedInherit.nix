x: {
  # Not empty, though the names are quoted.
  a = { inherit (x) "foo"; };
  b = { inherit (x) "q-r" s; };
  # Merged, they stay quoted.
  c = {
    inherit (x) a;
    inherit (x) "b-c" or;
  };
  # Uses the function's argument.
  d = y: { inherit "y"; };
}
