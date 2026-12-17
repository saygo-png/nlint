{
  inputs = {
    treefmt-nix.url = "github:numtide/treefmt-nix";
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-compat.follows = "";
      };
    };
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
    # The parser, a Rust library with a C API.
    nixon = {
      url = "github:manic-systems/nixon";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = {
    nixpkgs,
    systems,
    niceHaskell,
    treefmt-nix,
    git-hooks,
    nixon,
    self,
    ...
  }: let
    pkgsFor = nixpkgs.lib.genAttrs (import systems) (system: import nixpkgs {inherit system;});
    eachSystem = f: nixpkgs.lib.genAttrs (import systems) (system: f system pkgsFor.${system});
    nixonFor = pkgs: pkgs.callPackage "${nixon}/nix/package.nix" {};
  in {
    lib.packagesFor = pkgs: let
      nlint = pkgs.callPackage ./nix/package.nix {
        niceHaskell = niceHaskell.lib.forPkgs pkgs;
        nixon = nixonFor pkgs;
      };
    in {
      inherit nlint;
      default = nlint;
    };

    packages = eachSystem (_system: self.lib.packagesFor);

    checks = eachSystem (system: pkgs: {
      nlint = pkgs.callPackage ./nix/package.nix {
        niceHaskell = niceHaskell.lib.forPkgs pkgs;
        nixon = nixonFor pkgs;
        # Builds the benchmarks too, which also puts their dependencies in the dev shell.
        doCheck = true;
        doBenchmark = true;
      };
      pre-commit-check = git-hooks.lib.${system}.run {
        package = pkgs.prek;
        src = ./.;
        hooks.custom-treefmt = {
          enable = true;
          entry = "${self.formatter.${system}}/bin/treefmt";
          excludes = ["nix/cabal.nix"];
          require_serial = true;
          package = self.formatter.${system};
        };
      };
    });

    formatter = eachSystem (_system: pkgs: (treefmt-nix.lib.evalModule pkgs ./nix/treefmt.nix).config.build.wrapper);

    devShells = eachSystem (system: pkgs: let
      generate-cabal2nix = pkgs.writeShellApplication {
        name = "generate-cabal2nix";
        runtimeInputs = [pkgs.cabal2nix];
        text = "cabal2nix . > nix/cabal.nix";
      };
    in {
      default = pkgs.mkShell {
        inputsFrom = [self.checks.${system}.nlint.env];
        packages = [
          self.formatter.${system}
          pkgs.cabal-install # Uses pkgs as Cabal don't care about ghc and its cached in nixpkgs.
          pkgs.haskell-language-server
          generate-cabal2nix
        ];
        shellHook = ''
          ${self.checks.${system}.pre-commit-check.shellHook}
          echo "generate-cabal2nix: regenerate nix/cabal.nix after changing nlint.cabal"
        '';
      };
    });
  };
}
