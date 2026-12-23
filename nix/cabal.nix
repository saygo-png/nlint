{ mkDerivation, array, base, bytestring, containers, directory
, filepath, filepattern, HsYAML, lib, microaeson, nixon_ffi
, optparse-applicative, parallel, relude, tasty, tasty-bench
, tasty-golden, tasty-hunit, tasty-quickcheck, temporary, text
}:
mkDerivation {
  pname = "nlint";
  version = "0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    array base bytestring containers directory filepath filepattern
    HsYAML microaeson parallel relude text
  ];
  librarySystemDepends = [ nixon_ffi ];
  executableHaskellDepends = [
    base bytestring containers directory filepath optparse-applicative
    relude
  ];
  testHaskellDepends = [
    directory filepath relude tasty tasty-golden tasty-hunit
    tasty-quickcheck temporary text
  ];
  benchmarkHaskellDepends = [ relude tasty tasty-bench ];
  description = "Linter for Nix files";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
  mainProgram = "nlint";
}
