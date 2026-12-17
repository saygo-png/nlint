{ mkDerivation, base, containers, data-fix, directory, filepath
, hnix, lib, megaparsec, mono-traversable, optparse-applicative
, parallel, path, relude, vector
}:
mkDerivation {
  pname = "nlint";
  version = "0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base containers data-fix hnix megaparsec mono-traversable parallel
    path relude vector
  ];
  executableHaskellDepends = [ optparse-applicative path relude ];
  testHaskellDepends = [ directory filepath hnix megaparsec relude ];
  description = "Linter for Nix files";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
  mainProgram = "nlint";
}
