{ lib, stdenv, pkgs, enabled, ... }: {
  nested = lib.mkIf (a || b) (lib.mkIf c.d { });
  nestedInCall = f (lib.mkIf a (lib.mkIf (x: x) (y z)));

  # Its names stay, in strings too.
  each = map (item: "${item.name}-${toString item}") [ 1 2 ];
  partly = map (item: item);
  global = builtins.map (n: n + 1) xs;

  # f would lose the parameter it uses.
  eta = g: a: h a;
  notEta = g: a: a.f a;

  overlay = self: super: { };
  # Only reported, as self would be gone.
  overlay2 = self: super: self.x;

  bound = bind (1 + 1) (x: x);
  # Its result would be another one.
  captured = bind result g;
  comment = bind /* lost */ v f;

  system = pkgs.stdenv.system;
  system2 = inputs.a.pkgs.stdenv.system.foo;
  oldLib = stdenv.lib.maintainers.me;
  oldLib2 = f stdenv . lib . x stdenv.lib;

  computed = [ packages.${pkgs.system} (packages.${"a"}) packages.a ];
  renamed = oldName;

  string = "${x + y}";
  notOnly = "a${x}";
  literal = [ "${"a"}" "${./a}" ];
  call = f "${x}";
  commented = [ (a # "b"
    ++ a) ];
  same = [ (a.b ++ a.b) (a.b ++ (a . b)) (a.b ++ b) ];
  orNull = if a.b == null then 1 else a.b;
  orNull2 = if a == null then a else a;
  numbers = [ (sleep 5) (sleep 0.5) (sleep ./5) (sleep x) ];

  drv = mkDerivation {
    src = ./.;
    name = "a";
  };
  drv2 = mkDerivation { pname = "a"; };
  programs.git = { enable = true; };
  programs.hg = { enable = true; package = 1; };
  module = { pkgs, lib, ... }: 1;
  module2 = { pkgs, lib }: 1;

  channels = import <nixpkgs> { };
  home = [ ''/home/me'' "/home/me" "/home/you" ];
  forced = lib.mkForce (lib.mkForce 1);
  inherit (lib) mkIf mkForce;
  inherit (builtins) fetchTarball trace;
  inherit (other) mkForce2;
  fetched = [ (fetchTarball "a") (builtins.fetchTarball "b") (builtins.trace 1 2) ];
  fine = allowed;

  # toString is another one here.
  shadowed = toString: "${lib.x}";
}
