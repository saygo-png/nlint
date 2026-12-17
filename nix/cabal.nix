{ mkDerivation, aeson, aeson-pretty, base, bytestring, containers
, filepath, lib, nixon_ffi, optparse-applicative, parallel, relude
, tasty, tasty-bench, tasty-golden, tasty-hunit, tasty-quickcheck
, text, vector
}:
mkDerivation {
  pname = "nlint";
  version = "0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson aeson-pretty base bytestring containers parallel relude text
    vector
  ];
  librarySystemDepends = [ nixon_ffi ];
  executableHaskellDepends = [ base optparse-applicative relude ];
  testHaskellDepends = [
    filepath relude tasty tasty-golden tasty-hunit tasty-quickcheck
    text
  ];
  benchmarkHaskellDepends = [ relude tasty tasty-bench vector ];
  description = "Linter for Nix files";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
  mainProgram = "nlint";
}
