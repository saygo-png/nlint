{ lib, stdenv, cmake, pkg-config, openssl, cfg, version, ... }:
{
  # optionalIf
  one = if cfg.enable then [ openssl ] else [ ];
  many = if cfg.enable then cfg.packages else [ ];
  attrs = if cfg.enable then { a = 1; } else { };
  string = if cfg.enable then "--with-foo" else "";
  notEmpty = if cfg.enable then [ openssl ] else [ cmake ];

  # mkIfConfig
  module = {
    config = if cfg.enable then { services.foo.enable = true; } else { };
  };
  moduleElse = {
    config = if cfg.enable then { a = 1; } else { b = 2; };
  };

  # moduleFunction
  imports = {
    imports = [ (_: { a = 1; }) ({ ... }: { b = 2; }) ({ config, ... }: { c = config.x; }) ];
  };

  # nativeBuildInputs, finalAttrs, sriHash, pname
  package = stdenv.mkDerivation rec {
    name = "foo-${version}";
    inherit version;
    src = {
      sha256 = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
    };
    oldHash = {
      sha256 = "0000000000000000000000000000000000000000000000000000";
    };
    nativeBuildInputs = [ cmake ];
    buildInputs = [ pkg-config openssl ];
  };

  # mkEnableOptionText, optionWithoutType
  options = {
    enable = lib.mkEnableOption "Enable the foo service";
    good = lib.mkEnableOption "the foo service";
    untyped = lib.mkOption { default = 1; };
    typed = lib.mkOption { type = lib.types.int; default = 1; description = "A number."; };
  };

  # deprecatedLib
  described = lib.mdDoc "A thing.";
  example = lib.literalExample "pkgs.foo";
  oldLib = stdenv.lib.optional true 1;
  oldType = lib.types.string;
}
