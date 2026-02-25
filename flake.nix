{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.05";
    treefmt-nix.url = "github:numtide/treefmt-nix";
  };

  outputs = {
    nixpkgs,
    systems,
    ...
  } @ inputs: let
    pkgsFor = nixpkgs.lib.genAttrs (import systems) (system:
      import nixpkgs {
        inherit system;
      });
    eachSystem = f: nixpkgs.lib.genAttrs (import systems) (system: f pkgsFor.${system});
    treefmtEval = eachSystem (pkgs: inputs.treefmt-nix.lib.evalModule pkgs ./nix/treefmt.nix);
  in {
    formatter = eachSystem (pkgs: treefmtEval.${pkgs.system}.config.build.wrapper);
    packages = eachSystem (pkgs: rec {
      nlint = pkgs.callPackage ./nix/package.nix {};
      default = nlint;
    });
    devShells = eachSystem (pkgs: {
      default = pkgs.mkShell {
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
      };
    });
  };
}
