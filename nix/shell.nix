{pkgs ? import <nixpkgs> {}}:
pkgs.mkShell {
  packages = with pkgs; [
    pkg-config
    libsodium
    zlib
    haskell.compiler.ghc948
    (haskell-language-server.override {supportedGhcVersions = ["948"];})
  ];
  shellHook = ''
    export CABAL_DIR="$XDG_CONFIG_HOME/cabal"
  '';
}
