{
  niceHaskell,
  nixon,
  doCheck ? false,
  doBenchmark ? false,
  ...
}:
niceHaskell.mkPackageNoIFD {
  src = ./..;
  cabal2nix = ./cabal.nix;
  compiler = "ghc912";
  inherit doCheck doBenchmark;
  # cabal2nix names the C library after the `extra-libraries` of the cabal file.
  dependencies.nixon_ffi = nixon;
}
