x: let
  own = own;
in {
  inherit own;
  x = x;
  set = rec { y = y; };
  inner = let
    b = 1;
  in let
    c = b;
  in c;
  clash = let
    d = 1;
  in let
    d = 2;
  in d;
  recSet = let
    e = 1;
  in rec { inherit e; f = e; };
}
