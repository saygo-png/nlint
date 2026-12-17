{ mkDerivation, aeson, aeson-pretty, base, containers, data-fix
, filepath, hnix, lib, megaparsec, optparse-applicative, parallel
, path, relude, tasty, tasty-golden, tasty-hunit, tasty-quickcheck
, vector
}:
mkDerivation {
  pname = "nlint";
  version = "0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson aeson-pretty base containers data-fix hnix megaparsec
    parallel path relude vector
  ];
  executableHaskellDepends = [
    base optparse-applicative path relude
  ];
  testHaskellDepends = [
    filepath hnix relude tasty tasty-golden tasty-hunit
    tasty-quickcheck
  ];
  description = "Linter for Nix files";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
  mainProgram = "nlint";
}
