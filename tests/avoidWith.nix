{ lib, pkgs, ... }:
{
  a = with lib; mkIf true { };
  b = with pkgs.python3.pkgs; with lib.types; [ numpy str ];
  c = with (import ./x.nix { }); y;
  d = with lib; 1;
  e = lib.mkIf true { };
}
