{ lib, a, b, f, n, xs, ... }:
{
  # fuseLibMap
  strings = lib.concatStrings (map f xs);
  separated = lib.concatStringsSep ", " (map (x: "${x}") (f xs));
  builtin = builtins.concatStringsSep "," (builtins.map f xs);
  values = builtins.attrValues (builtins.mapAttrs (name: value: name) a);

  # manualLast
  end = lib.head (lib.reverseList (f xs));

  # manualReplicate
  repeated = builtins.genList (_: f a) (n + 1);
  indexed = builtins.genList (i: f i) n;

  # manualMax
  bigger = [
    (if a > b then a else b)
    (if a > b then b else a)
    (if a < b then a else b)
    (if a < b then b else a)
    (if a >= b then a else b)
    (if a >= b then b else a)
    (if a <= b then a else b)
    (if a <= b then b else a)
    (if a <= b then b else n)
  ];
}
