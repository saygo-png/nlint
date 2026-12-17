{
  unneeded = rec { a = 1; b = 2; };
  needed = rec { a = 1; b = a; };
  selfNeeded = rec { f = x: f x; };
  # `inherit a;` takes `a` from outside, not from the set.
  plainInherit = a: rec { inherit a; b = 1; };
  scopeNeeded = rec { s = { x = 1; }; inherit (s) x; };
}
