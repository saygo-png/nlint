{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    niceHaskell = {
      url = "github:saygo-png/nice-nixpkgs-haskell";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    systems = {
      url = "path:./nix/systems.nix";
      flake = false;
    };
  };

  outputs = {
    nixpkgs,
    niceHaskell,
    systems,
    ...
  } @ inputs: let
    pkgsFor = nixpkgs.lib.genAttrs (import systems) (system: import nixpkgs {inherit system;});
    eachSystem = f: nixpkgs.lib.genAttrs (import systems) (system: f system pkgsFor.${system});
    treefmtEval = eachSystem (pkgs: inputs.treefmt-nix.lib.evalModule pkgs ./nix/treefmt.nix);
  in {
    formatter = eachSystem (system: _: treefmtEval.${system}.config.build.wrapper);
    packages = eachSystem (system: pkgs: rec {
      nlint = pkgs.callPackage ./nix/package.nix {niceHaskell = niceHaskell.outputs.niceHaskell.${system};};
      default = nlint;
    });
    devShells = eachSystem (_: pkgs: {
      default = pkgs.mkShell {
        packages = [
          pkgs.pkg-config
          pkgs.libsodium
          pkgs.zlib
          pkgs.haskellPackages.ghc
          pkgs.haskell-language-server
        ];
      };
    });
  };
}
