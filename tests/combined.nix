{lib, ...}: {
  # Fixes that only exist after another fix, and several on one line.
  a = let inherit (lib); in !(!true);
  b = let inherit (lib) /* ; */ ; x = !false; in x;
  c = let
    # just a comment
  in
    builtins.isNull null;
  d = {
    inherit (lib);
    inherit (lib) mkIf;
  };
}
