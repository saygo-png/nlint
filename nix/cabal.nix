{ mkDerivation, array, base, bytestring, containers, directory
, filepath, lib, microaeson, nixon_ffi, optparse-applicative
, parallel, relude, tasty, tasty-bench, tasty-golden, tasty-hunit
, tasty-quickcheck, text
}:
mkDerivation {
  pname = "nlint";
  version = "0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    array base bytestring containers microaeson parallel relude text
  ];
  librarySystemDepends = [ nixon_ffi ];
  executableHaskellDepends = [
    base directory filepath optparse-applicative relude
  ];
  testHaskellDepends = [
    filepath relude tasty tasty-golden tasty-hunit tasty-quickcheck
    text
  ];
  benchmarkHaskellDepends = [ relude tasty tasty-bench ];
  description = "Linter for Nix files";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
  mainProgram = "nlint";
}
