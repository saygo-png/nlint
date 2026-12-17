{ pkgs, x, set, config, f, other, ... }:
{
  # boolComparison
  a = x == true;
  b = false != x;
  c = x == false;
  d = (f x) != true;
  e = x.y || set.z == false;

  # boolSimplification
  f = !(x == set);
  g = x && !(x == 1);

  # deprecatedToPath
  h = builtins.toPath "/etc";

  # emptyListConcat
  i = [ ] ++ x;
  j = x ++ [];

  # emptyPattern
  k = { ... }: 1;
  module = { ... }: { imports = [ ]; };

  # redundantPatternBind
  l = args@{ ... }: args.a;
  m = { ... } @ args: args.a;

  # legacyLet
  n = let { body = o; o = 1; };

  # manualInheritFrom
  p = pkgs.p;
  inherited = {
    q = pkgs.haskellPackages.q;
    r = (f x).r;
    s = (f x).nested.s;
    "quoted-key" = pkgs."quoted-key";
    t = pkgs.t or null;
  };

  # repeatedKeys
  keys = {
    u.a = 1;
    u.b = 2;
    u.c = 3;
    v.a = 1;
    v.b = 2;
  };

  # unquotedUri
  url = github:NixOS/nixpkgs;
  quoted = "github:NixOS/nixpkgs";

  # uselessHasAttr
  w = if set ? w then set.w else null;
  y = if set ? a.b then set.a.b else x + 1;
  z = if config.services ? foo then config.services.foo else { };
  notSame = if set ? a then other.a else null;

  # uselessParens
  parens = (x + 1);
  list = [ (x) (f x) ("s") ];
  call = f(x) (set.a);
  noSpace = map(x)set;
  inheritScope = { inherit (set) a; };
  orApp = (set.a) or null;
  negative = f (-1);
  comment = f (/* keep */ x);
  letBody = let a = 1; in (a + 1);
}
