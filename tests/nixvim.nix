                  {
                    foo = {};

                    bar = {
                      a = "";
                    };

                    settings = {
                      foo1 = "nil";
                      bar1 = let
                        settings = { foo = []; };
                        in {};

                      baz1 = [];

                      foo' = "abc";
                      bar' = {a = "b";};
                      baz' = ["abc"];
                    };
                  }
