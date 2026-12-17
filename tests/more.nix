{ lib, x, c, fetchGit, ... }:
{
  # uselessWith
  withNothing = with lib; 1;
  withComment = with lib; /* keep */ [ 1 ];
  withUsed = with lib; mkIf;

  # mergeInherits
  merged = {
    inherit (lib) a;
    inherit (lib) b;
    inherit x;
    inherit c;
    inherit (lib.types) str;
  };
  multiLine = {
    inherit (lib)
      mkIf
      mkOption
      ;
    inherit (lib) types;
  };
  # Not next to each other, so they stay apart.
  apart = {
    inherit x;
    y = 1;
    inherit c;
  };

  # boolIf
  same = if c then true else false;
  negated = if x.y then false else true;
  notBool = if c then false else false;

  # impureFetch
  tarball = builtins.fetchTarball "https://example.com/a.tar.gz";
  pinnedTarball = builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "0000"; };
  git = builtins.fetchGit { url = "https://example.com/a.git"; };
  pinnedGit = builtins.fetchGit { url = "https://example.com/a.git"; rev = "abc"; };
  # Bound here, so not the builtin.
  ownFetchGit = fetchGit { url = "x"; };
  url = builtins.fetchurl "https://example.com/a";
  nixpkgs = import <nixpkgs> { };

  # nixError: Nix rejects these, though they parse.
  twice = { a = 1; a = 2; };
  trailing = ./a/;
}
