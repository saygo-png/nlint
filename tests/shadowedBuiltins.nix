# `builtins` itself is rebound in this file, so `builtins.throw` may not be the global one.
{
  a = builtins.throw;
  c = {builtins}: builtins.throw;
}
