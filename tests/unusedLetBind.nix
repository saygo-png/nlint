let
  unused = 1;
  usedByBody = 2;
  usedByOther = 3;
  other = usedByOther;
  # Only refers to itself.
  selfish = [ selfish ];
  # Used through an inherit's scope.
  scope = { a = 1; };
  inherit (scope) a;
  # Defined twice, removing one would change it.
  twice = { x = 1; };
  twice.y = 2;
in [ usedByBody other a ]
