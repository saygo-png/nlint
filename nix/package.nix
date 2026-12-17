{
  niceHaskell,
  doCheck ? false,
  doBenchmark ? false,
  ...
}:
niceHaskell.mkPackageNoIFD {
  src = ./..;
  cabal2nix = ./cabal.nix;
  compiler = "ghc912";
  inherit doCheck doBenchmark;
}
