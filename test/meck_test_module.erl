-module(meck_test_module).
-tag(foobar).
-export([a/0, b/0, c/2]).

-spec ?MODULE:a() -> a | b.
a() -> a.
b() -> b.

c(A, B) ->
    {A, B}.
