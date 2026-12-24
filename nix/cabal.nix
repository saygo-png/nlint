{ mkDerivation, array, base, bytestring, containers, directory
, filepath, filepattern, HsYAML, lib, nixon_ffi
, optparse-applicative, relude, tasty, tasty-bench, tasty-golden
, tasty-hunit, tasty-quickcheck, temporary, text, unix
}:
mkDerivation {
  pname = "nlint";
  version = "0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    array base bytestring containers directory filepath filepattern
    HsYAML relude text
  ];
  librarySystemDepends = [ nixon_ffi ];
  executableHaskellDepends = [
    base bytestring containers directory filepath optparse-applicative
    relude unix
  ];
  testHaskellDepends = [
    bytestring directory filepath relude tasty tasty-golden tasty-hunit
    tasty-quickcheck temporary text
  ];
  benchmarkHaskellDepends = [ relude tasty tasty-bench ];
  description = "Linter for Nix files";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
  mainProgram = "nlint";
}
