# lib is only in scope in some of these, and only those are fixed.
{ c, ... }: {
  other = { lib }: lib.x;
  none = if c then [ 1 ] else [ ];
  argument = { lib, ... }: if c then [ 1 ] else [ ];
  argument2 = lib: { a = if c then [ 1 ] else [ ]; };
  args = { ... }@lib: if c then [ 1 ] else [ ];
  letIn = let inherit (c) lib; in if c then [ 1 ] else [ ];
  letBinding = let lib = c.lib; x = if c then [ 1 ] else [ ]; in x;
  # Using lib to define lib doesn't end.
  itself = let lib = if c then { } else { }; in lib;
  itself2 = let lib = c.lib // { a = if c then [ 1 ] else [ ]; }; in lib;
  itself3 = { lib ? { a = if c then [ 1 ] else [ ]; } }: lib;
  recSet = rec { lib = c.lib; x = if c then [ 1 ] else [ ]; };
  plainSet = { lib = c.lib; x = if c then [ 1 ] else [ ]; };
  # It could come from the with, or not.
  withs = with c; [ (if c then [ 1 ] else [ ]) ];
  # Here it has to, as it's used already.
  used = with c; lib.head (lib.reverseList c);
  used2 = with c; if c then [ lib.x ] else [ ];
  # But not here.
  usedInside = if c then [ (with c; lib.x) ] else [ ];
  module.config = if c then { a = 1; } else { };
  modules = { lib, ... }: { config = if c then { a = 1; } else { }; };
  stdenvLib = [ stdenv.lib.x ({ lib }: stdenv.lib.x) ];
}
