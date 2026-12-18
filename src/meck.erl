%%%============================================================================
%%% Copyright 2010-2017 Adam Lindberg, 2010-2011 Erlang Solutions Ltd
%%%
%%% Licensed under the Apache License, Version 2.0 (the "License");
%%% you may not use this file except in compliance with the License.
%%% You may obtain a copy of the License at
%%%
%%% http://www.apache.org/licenses/LICENSE-2.0
%%%
%%% Unless required by applicable law or agreed to in writing, software
%%% distributed under the License is distributed on an "AS IS" BASIS,
%%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%%% See the License for the specific language governing permissions and
%%% limitations under the License.
%%%============================================================================

-module(meck).
-moduledoc "Module mocking library for Erlang.".

%% API
-export_type([meck_mfa/0]).
-export_type([stack_trace/0]).
-export_type([history/0]).
-export_type([matcher/0]).
-export_type([args_spec/0]).
-export_type([ret_spec/0]).
-export_type([func_clause_spec/0]).

%% Interface exports
-export([new/1]).
-export([new/2]).
-export([expect/3]).
-export([expect/4]).
-export([sequence/4]).
-export([loop/4]).
-export([delete/3]).
-export([delete/4]).
-export([expects/1]).
-export([expects/2]).
-export([exception/2]).
-export([passthrough/1]).
-export([history/1]).
-export([history/2]).
-export([validate/1]).
-export([unload/0]).
-export([unload/1]).
-export([called/3]).
-export([called/4]).
-export([num_calls/3]).
-export([num_calls/4]).
-export([reset/1]).
-export([capture/5]).
-export([capture/6]).
-export([wait/4]).
-export([wait/5]).
-export([wait/6]).
-export([mocked/0]).

%% Syntactic sugar
-export([loop/1]).
-export([seq/1]).
-export([val/1]).
-export([raise/2]).
-export([passthrough/0]).
-export([exec/1]).
-export([is/1]).

%%%============================================================================
%%% Types
%%%============================================================================

-doc "Module, function, and arguments that the mock module was called with.".
-type meck_mfa() :: {Mod :: atom(), Func :: atom(), Args :: [any()]}.

-doc "Erlang stack trace.".
-type stack_trace() :: [
    {Mod :: atom(), Func :: atom(), AriOrArgs :: byte() | [any()]}
    | {
        Mod :: atom(),
        Func :: atom(),
        AriOrArgs :: byte() | [any()],
        Location :: [{atom(), any()}]
    }
    | {
        Fun :: fun(),
        AriOrArgs :: byte() | [any()],
        Location :: [{atom(), any()}]
    }
].

-doc """
List of either successful function calls with a returned result or function
calls that resulted in an exception with a class, reason, and stack trace.

Each tuple begins with the pid of the process that made the call.
""".
-type history() :: [
    {CallerPid :: pid(), meck_mfa(), Result :: any()}
    | {
        CallerPid :: pid(),
        meck_mfa(),
        Class :: throw | error | exit,
        Reason :: any(),
        stack_trace()
    }
].

-doc """
Matcher entity used to check that a value meets some criteria.

Matchers are used when defining expectations where Erlang patterns are not
enough, such as checking that a numeric value is within bounds. Instances of
`t:matcher/0` can be created by `is/1` from either a predicate function or a
Hamcrest matcher (see `is/1` for details). An instance of this type may be
specified in any or all positions of an `t:args_spec/0`.
""".
-opaque matcher() :: meck_matcher:matcher().

-doc """
Argument specification used to specify argument patterns throughout Meck.

In particular, it is used in expectation clauses in `expect/3` and `expect/4`,
and in history functions `num_calls/3` and `called/3`, to specify what
arguments of a function call should look like.

An argument specification can be given as an argument pattern list or as a
non-negative integer that represents the function clause or call arity.

If an argument specification is given as an argument pattern, every pattern
element corresponds to a function argument at the respective position. `'_'` is
a wildcard that matches any value and can be used at any level in a term (for
example, `{1, [blah, {'_', "bar", 2} | '_'], 3}`). A `t:matcher/0` created by
`is/1` can also be used in place of a value pattern.

If an argument specification is given as an arity, it is equivalent to a
pattern list of that length consisting solely of wildcards (for example, `3` is
equivalent to `['_', '_', '_']`).
""".
-type args_spec() :: [any() | '_' | matcher()] | non_neg_integer().

-doc """
Opaque data structure specifying a value or set of values to be returned by a
mock stub function defined by `expect/3` or `expect/4`.

Values of `t:ret_spec/0` are constructed by `seq/1`, `loop/1`, `val/1`,
`exec/1`, and `raise/2`. They are used to specify return values in `expect/3`
and `expect/4`, and as the parameter of the `stub_all` option of `new/2`.

Note that any Erlang term `X` is a valid `t:ret_spec/0` equivalent to
`meck:val(X)`.
""".
-type ret_spec() :: any().

-doc """
Function clause specification used in `expect/3` and `expect/4` to define a
clause of a multi-clause expectation.
""".
-type func_clause_spec() :: {args_spec(), ret_spec()}.

%%%============================================================================
%%% Interface exports
%%%============================================================================

-doc #{equiv => "new(Mod, [])"}.
-spec new(Mods) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom().
new(Mod) when is_atom(Mod) -> new(Mod, []);
new(Mod) when is_list(Mod) ->
    lists:foreach(fun new/1, Mod),
    ok.

-doc """
Creates new mocked module(s).

This replaces the current version (if any) of the modules in `Mods` with an
empty module.

Since this library is intended for use from test code, this function links a
process for each mock to the calling process.

Valid options:

- `passthrough` - Retains the original functions if not mocked by meck. If used
  along with `stub_all`, `stub_all` is ignored.
- `no_link` - Does not link the meck process to the caller process (needed for
  using meck in RPC calls).
- `unstick` - Unsticks the module to be mocked (for example, needed for mocking
  `kernel` and `stdlib` modules).
- `no_passthrough_cover` - If `cover` is enabled on the module to be mocked,
  meck continues to capture coverage on passthrough calls. This option disables
  that feature if it causes problems.
- `{spawn_opt, list()}` - Specifies Erlang process spawn options, typically
  non-default garbage collection options.
- `no_history` - Does not store history of meck calls. With this option
  enabled:
  - `history/1` and `history/2` return `[]`
  - `called/3` and `called/4` return `false`
  - `num_calls/3` and `num_calls/4` return `0`
  - `capture/5` and `capture/6` fail with `error:not_found`
  - `wait/4`, `wait/5`, and `wait/6` only count calls made after waiting starts
  - `reset/1` leaves `no_history` enabled
- `non_strict` - Allows setting expectations on functions that do not exist in
  the mocked module, and allows mocking non-existing modules.
- `{stub_all, RetSpec}` - Stubs all functions exported from the mocked module.
  The stubs return whatever is defined by `RetSpec` (a `t:ret_spec/0`)
  regardless of the arguments passed in. If specified as just `stub_all`, stubs
  return `ok`. If used along with `passthrough`, `stub_all` is ignored.
- `merge_expects` - Merges expectations for the same function/arity signature
  with existing ones instead of replacing them. Expectations are added to the
  end of the function clause list, so pattern matching runs in the order the
  expectations were added.

Possible exceptions:

- `error:{undefined_module, Mod}` - The module to be mocked does not exist.
  This error prevents mocking misspelled module names. Use `non_strict` to
  bypass it.
- `error:{module_is_sticky, Mod}` - The module to be mocked resides in a sticky
  directory. Use `unstick` to unstick and mock it.
- `error:{abstract_code_not_found, Mod}` - The `passthrough` option was used,
  but the original module has no abstract code. Compile the module with
  `debug_info`.
""".
-spec new(Mods, Options) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Options :: [proplists:property()].
new(Mod, Options) when is_atom(Mod), is_list(Options) ->
    meck_proc:start(Mod, Options);
new(Mod, Options) when is_list(Mod) ->
    lists:foreach(fun(M) -> new(M, Options) end, Mod),
    ok.

-doc """
Adds an expectation for a function `Func` to the mocked module(s) `Mods`.

An expectation is either of the following:

- `function()` - A stub function executed whenever `Func` is called. The arity
  of the function identifies which `Func` variant the expectation applies to
  (for example, a function of arity 2 creates an expectation for `Func/2`).
- `[func_clause_spec()]` - A list of `{ArgsSpec, RetSpec}` (`t:args_spec/0` and
  `t:ret_spec/0`) pairs (see `t:func_clause_spec/0`). Whenever `Func` is
  called, the arguments are matched against each `t:args_spec/0` in order, and
  the value defined by the first matching `t:ret_spec/0` is returned.

This affects the validation status of the mocked module(s). If an expectation
is called with the wrong number of arguments or invalid arguments, the mock
module(s) are invalidated. They are also invalidated if an unexpected exception
occurs.

If `Mod` is an existing module that is not mocked yet, a passthrough mock is
created implicitly. Implicitly created mocks are not linked to the calling
process and stay loaded until explicitly unloaded with `unload/0` or
`unload/1`.
""".
-spec expect(Mods, Func, Expectation) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Expectation :: function() | [func_clause_spec()].
expect(Mod, Func, Expectation) when is_list(Mod) ->
    lists:foreach(fun(M) -> expect(M, Func, Expectation) end, Mod),
    ok;
expect(_Mod, _Func, []) ->
    erlang:error(empty_clause_list);
expect(Mod, Func, Expectation) when is_atom(Mod), is_atom(Func) ->
    Expect = meck_expect:new(Func, Expectation),
    check_expect_result(meck_proc:set_expect(Mod, Expect)).

-doc """
Adds an expectation with the supplied arity and return value.

This creates an expectation with the single clause `{ArgsSpec, RetSpec}`.
""".
-doc #{equiv => "expect(Mods, Func, [{ArgsSpec, RetSpec}])"}.
-spec expect(Mods, Func, ArgsSpec, RetSpec) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    ArgsSpec :: args_spec(),
    RetSpec :: ret_spec().
expect(Mod, Func, ArgsSpec, RetSpec) when is_list(Mod) ->
    lists:foreach(fun(M) -> expect(M, Func, ArgsSpec, RetSpec) end, Mod),
    ok;
expect(Mod, Func, ArgsSpec, RetSpec) when is_atom(Mod), is_atom(Func) ->
    Expect = meck_expect:new(Func, ArgsSpec, RetSpec),
    check_expect_result(meck_proc:set_expect(Mod, Expect)).

-doc #{
    equiv => "expect(Mods, Func, Ari, seq(Sequence))",
    deprecated =>
        "Use expect/3 or expect/4 with ret_spec() generated by seq/1"
}.
-spec sequence(Mods, Func, Ari, Sequence) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Ari :: byte(),
    Sequence :: [any()].
sequence(Mod, Func, Ari, Sequence) when
    is_atom(Mod), is_atom(Func), is_integer(Ari), Ari >= 0
->
    Expect = meck_expect:new(Func, Ari, meck_ret_spec:seq(Sequence)),
    check_expect_result(meck_proc:set_expect(Mod, Expect));
sequence(Mod, Func, Ari, Sequence) when is_list(Mod) ->
    lists:foreach(fun(M) -> sequence(M, Func, Ari, Sequence) end, Mod),
    ok.

-doc #{
    equiv => "expect(Mods, Func, Ari, loop(Loop))",
    deprecated =>
        "Use expect/3 or expect/4 with ret_spec() generated by loop/1"
}.
-spec loop(Mods, Func, Ari, Loop) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Ari :: byte(),
    Loop :: [any()].
loop(Mod, Func, Ari, Loop) when
    is_atom(Mod), is_atom(Func), is_integer(Ari), Ari >= 0
->
    Expect = meck_expect:new(Func, Ari, meck_ret_spec:loop(Loop)),
    check_expect_result(meck_proc:set_expect(Mod, Expect));
loop(Mod, Func, Ari, Loop) when is_list(Mod) ->
    lists:foreach(fun(M) -> loop(M, Func, Ari, Loop) end, Mod),
    ok.

-doc """
Deletes an expectation.

Deletes the expectation for the function `Func` with arity `Ari`. If `Force` is
`true`, the function is deleted even if it is a passthrough.
""".
-spec delete(Mods, Func, Ari, Force) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Ari :: byte(),
    Force :: boolean().
delete(Mod, Func, Ari, Force) when
    is_atom(Mod), is_atom(Func), Ari >= 0
->
    meck_proc:delete_expect(Mod, Func, Ari, Force);
delete(Mod, Func, Ari, Force) when is_list(Mod) ->
    lists:foreach(fun(M) -> delete(M, Func, Ari, Force) end, Mod),
    ok.

-doc """
Deletes an expectation.

Deletes the expectation for the function `Func` with arity `Ari`. If the mock
has `passthrough` enabled, this function restores the expectation to the
original function. See `delete/4`.
""".
-spec delete(Mods, Func, Ari) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Ari :: byte().
delete(Mod, Func, Ari) ->
    delete(Mod, Func, Ari, false).

-doc """
Returns the list of expectations.

Returns the list of MFAs that were replaced by expectations. If
`ExcludePassthrough` is `true`, only expectations that are not direct
passthroughs are returned.
""".
-spec expects(Mods, ExcludePassthrough) -> [{Mod, Func, Ari}] when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Ari :: byte(),
    ExcludePassthrough :: boolean().
expects(Mod, ExcludePassthrough) when is_atom(Mod) ->
    meck_proc:list_expects(Mod, ExcludePassthrough);
expects(Mods, ExcludePassthrough) when is_list(Mods) ->
    [Expect || Mod <- Mods, Expect <- expects(Mod, ExcludePassthrough)].

-doc """
Returns the list of expectations.

Returns the list of MFAs that were replaced by expectations.
""".
-spec expects(Mods) -> [{Mod, Func, Ari}] when
    Mods :: Mod | [Mod],
    Mod :: atom(),
    Func :: atom(),
    Ari :: byte().
expects(Mod) ->
    expects(Mod, false).

-doc """
Throws an expected exception inside an expect fun.

This exception is thrown without invalidating the mocked module. That is, the
code using the mocked module is expected to handle this exception.

*Note: this function should only be used inside an expect fun.*
""".
-spec exception(Class, Reason) -> no_return() when
    Class :: throw | error | exit,
    Reason :: any().
exception(Class, Reason) when Class == throw; Class == error; Class == exit ->
    erlang:throw(meck_ret_spec:raise(Class, Reason)).

-doc """
Calls the original function (if existing) inside an expectation fun.

*Note: this function should only be used inside an expect fun.*
""".
-spec passthrough(Args) -> Result when
    Args :: [any()],
    Result :: any().
passthrough(Args) when is_list(Args) ->
    {Mod, Func} = meck_code_gen:get_current_call(),
    erlang:apply(meck_util:original_name(Mod), Func, Args).

-doc """
Validates the state of the mock module(s).

Returns `true` if the mocked module(s) have been used according to their
expectations, and `false` if a call has failed in some way. Reasons for failure
are wrong number of arguments or non-existing function (`undef`), wrong
arguments (`function_clause`), or unexpected exceptions.

Validation can detect:

- When a function was called with the wrong argument types (`function_clause`)
- When an exception was thrown
- When an exception was thrown and expected (via `exception/2`), which still
  results in `true` being returned

Validation cannot detect:

- When a function was not called
- When a function was called with the wrong number of arguments (`undef`)
- When an undefined function was called (`undef`)

Meck cannot detect these cases because of how it is implemented. Meck replaces
the module with a mock and a process that maintains the mock. Everything Meck
observes goes through that mock module. Meck does not insert itself at the
caller level (in your module or test case), so it cannot know that a module was
not called.

Use `history/1` or `history/2` to analyze errors.
""".
-spec validate(Mods) -> boolean() when
    Mods :: Mod | [Mod],
    Mod :: atom().
validate(Mod) when is_atom(Mod) ->
    meck_proc:validate(Mod);
validate(Mod) when is_list(Mod) ->
    not lists:member(false, [validate(M) || M <- Mod]).

-doc "Returns the call history of the mocked module for all processes.".
-doc #{equiv => "history(Mod, '_')"}.
-spec history(Mod) -> history() when
    Mod :: atom().
history(Mod) when is_atom(Mod) -> meck_history:get_history('_', Mod).

-doc """
Returns the call history of the mocked module for the specified process.

Returns a list of calls to the mocked module and their results for
`OptCallerPid` (or `'_'` for all processes). Results can be either normal
Erlang terms or exceptions that occurred.

See also `history/1`, `called/3`, `called/4`, `num_calls/3`, and `num_calls/4`.
""".
-spec history(Mod, OptCallerPid) -> history() when
    Mod :: atom(),
    OptCallerPid :: '_' | pid().
history(Mod, OptCallerPid) when
    is_atom(Mod), is_pid(OptCallerPid) orelse OptCallerPid == '_'
->
    meck_history:get_history(OptCallerPid, Mod).

-doc """
Unloads all mocked modules from memory.

Returns the list of mocked modules that were unloaded in the process.
""".
-spec unload() -> Unloaded when
    Unloaded :: [Mod],
    Mod :: atom().
unload() ->
    fold_mocks(
        fun(Mod, Acc) ->
            try
                unload(Mod),
                [Mod | Acc]
            catch
                error:{not_mocked, Mod} ->
                    Acc
            end
        end,
        []
    ).

-doc """
Unloads a mocked module or a list of mocked modules.

Purges and deletes the module(s) from the Erlang virtual machine. If the mocked
module(s) replaced an existing module, that module remains in the Erlang load
path and can be loaded manually or when called.
""".
-spec unload(Mods) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom().
unload(Mod) when is_atom(Mod) ->
    meck_proc:stop(Mod),
    wait_for_exit(Mod);
unload(Mods) when is_list(Mods) ->
    lists:foreach(fun unload/1, Mods),
    ok.

-doc "Returns whether `Mod:OptFun` has been called with `OptArgsSpec`.".
-doc #{equiv => "called(Mod, OptFun, OptArgsSpec, '_')"}.
-spec called(Mod, OptFun, OptArgsSpec) -> boolean() when
    Mod :: atom(),
    OptFun :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec().
called(Mod, OptFun, OptArgsSpec) ->
    meck_history:num_calls('_', Mod, OptFun, OptArgsSpec) > 0.

-doc """
Returns whether `OptCallerPid` has called `Mod:OptFun` with `OptArgsSpec`.

Checks the history for `Mod` to determine whether process `OptCallerPid` called
`OptFun` with arguments matching `OptArgsSpec`. Returns `true` if so, otherwise
`false`.

Wildcards can be used at any level in any term using the underscore atom `'_'`.

See also `called/3`.
""".
-spec called(Mod, OptFun, OptArgsSpec, OptCallerPid) -> boolean() when
    Mod :: atom(),
    OptFun :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec(),
    OptCallerPid :: '_' | pid().
called(Mod, OptFun, OptArgsSpec, OptPid) ->
    meck_history:num_calls(OptPid, Mod, OptFun, OptArgsSpec) > 0.

-doc "Returns the number of times `Mod:OptFun` has been called with `OptArgsSpec`.".
-doc #{equiv => "num_calls(Mod, OptFun, OptArgsSpec, '_')"}.
-spec num_calls(Mod, OptFun, OptArgsSpec) -> non_neg_integer() when
    Mod :: atom(),
    OptFun :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec().
num_calls(Mod, OptFun, OptArgsSpec) ->
    meck_history:num_calls('_', Mod, OptFun, OptArgsSpec).

-doc """
Returns the number of times process `OptCallerPid` has called `Mod:OptFun` with
`OptArgsSpec`.

Checks the history for `Mod` to determine how many times process `OptCallerPid`
called `OptFun` with arguments matching `OptArgsSpec`.

See also `num_calls/3`.
""".
-spec num_calls(Mod, OptFun, OptArgsSpec, OptCallerPid) ->
    non_neg_integer()
when
    Mod :: atom(),
    OptFun :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec(),
    OptCallerPid :: '_' | pid().
num_calls(Mod, OptFun, OptArgsSpec, OptPid) ->
    meck_history:num_calls(OptPid, Mod, OptFun, OptArgsSpec).

-doc """
Blocks until either `Mod:OptFunc` is called at least once with arguments
matching `OptArgsSpec`, or `Timeout` has elapsed.

If `Timeout` elapses, the call fails with `error:timeout`.

Calls are counted starting from the most recent call to `reset/1` on the mock
or from mock creation, whichever occurred later. If a matching call has already
occurred, the function returns `ok` immediately.

On a mock created with `no_history`, only calls made after `wait` starts are
counted.
""".
-doc #{equiv => "wait(1, Mod, OptFunc, OptArgsSpec, '_', Timeout)"}.
-spec wait(Mod, OptFunc, OptArgsSpec, Timeout) -> ok when
    Mod :: atom(),
    OptFunc :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec(),
    Timeout :: non_neg_integer().
wait(Mod, OptFunc, OptArgsSpec, Timeout) ->
    wait(1, Mod, OptFunc, OptArgsSpec, '_', Timeout).

-doc """
Blocks until either `Mod:OptFunc` is called at least `Times` times with
arguments matching `OptArgsSpec`, or `Timeout` has elapsed.

If `Timeout` elapses, the call fails with `error:timeout`.

Calls are counted starting from the most recent call to `reset/1` on the mock
or from mock creation, whichever occurred later. If `Times` matching calls have
already occurred, the function returns `ok` immediately.

On a mock created with `no_history`, only calls made after `wait` starts are
counted.
""".
-doc #{equiv => "wait(Times, Mod, OptFunc, OptArgsSpec, '_', Timeout)"}.
-spec wait(Times, Mod, OptFunc, OptArgsSpec, Timeout) -> ok when
    Times :: pos_integer(),
    Mod :: atom(),
    OptFunc :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec(),
    Timeout :: non_neg_integer().
wait(Times, Mod, OptFunc, OptArgsSpec, Timeout) ->
    wait(Times, Mod, OptFunc, OptArgsSpec, '_', Timeout).

-doc """
Blocks until either `Mod:OptFunc` is called at least `Times` times with
arguments matching `OptArgsSpec` by process `OptCallerPid`, or `Timeout` has
elapsed.

If `Timeout` elapses, the call fails with `error:timeout`.

Calls are counted starting from the most recent call to `reset/1` on the mock
or from mock creation, whichever occurred later. If `Times` matching calls have
already occurred, the function returns `ok` immediately.

On a mock created with `no_history`, only calls made after `wait` starts are
counted.
""".
-spec wait(Times, Mod, OptFunc, OptArgsSpec, OptCallerPid, Timeout) -> ok when
    Times :: pos_integer(),
    Mod :: atom(),
    OptFunc :: '_' | atom(),
    OptArgsSpec :: '_' | args_spec(),
    OptCallerPid :: '_' | pid(),
    Timeout :: non_neg_integer().
wait(0, _Mod, _OptFunc, _OptArgsSpec, _OptCallerPid, _Timeout) ->
    ok;
wait(Times, Mod, OptFunc, OptArgsSpec, OptCallerPid, Timeout) when
    is_integer(Times) andalso Times > 0 andalso
        is_integer(Timeout) andalso Timeout >= 0
->
    ArgsMatcher = meck_args_matcher:new(OptArgsSpec),
    meck_proc:wait(Mod, Times, OptFunc, ArgsMatcher, OptCallerPid, Timeout).

-doc """
Erases the call history for a mocked module or a list of mocked modules.

Erases all calls made so far from the history of the specified modules. This
prevents cluttering test results with calls to mocked modules made during test
setup.

On a mock created with `no_history`, this function has no effect and leaves
history disabled.
""".
-spec reset(Mods) -> ok when
    Mods :: Mod | [Mod],
    Mod :: atom().
reset(Mod) when is_atom(Mod) ->
    meck_proc:reset(Mod);
reset(Mods) when is_list(Mods) ->
    lists:foreach(fun reset/1, Mods).

-doc """
Converts a list of terms into a `t:ret_spec/0` defining a loop of values.

Intended for constructing clause specs for `expect/3`. Calls to an expect
created with the returned `t:ret_spec/0` return one element at a time from
`Loop` and restart at the first element when the end is reached.
""".
-spec loop(Loop) -> ret_spec() when
    Loop :: [ret_spec()].
loop(Loop) -> meck_ret_spec:loop(Loop).

-doc """
Converts a list of terms into a `t:ret_spec/0` defining a sequence of values.

Intended for constructing clause specs for `expect/3`. Calls to an expect
created with the returned `t:ret_spec/0` exhaust `Sequence` in order until the
last value is reached, and return that last value for all subsequent calls.
""".
-spec seq(Sequence) -> ret_spec() when
    Sequence :: [ret_spec()].
seq(Sequence) -> meck_ret_spec:seq(Sequence).

-doc """
Converts a term into a `t:ret_spec/0` defining an individual value.

Intended for constructing clause specs for `expect/3`.
""".
-spec val(Value) -> ret_spec() when
    Value :: any().
val(Value) -> meck_ret_spec:val(Value).

-doc """
Creates a `t:ret_spec/0` that defines an exception.

Calls to an expect created with the returned `t:ret_spec/0` raise the specified
exception.
""".
-spec raise(Class, Reason) -> ret_spec() when
    Class :: throw | error | exit,
    Reason :: term().
raise(Class, Reason) -> meck_ret_spec:raise(Class, Reason).

-doc """
Creates a `t:ret_spec/0` that calls the original module function.

Calls to an expect created with the returned `t:ret_spec/0` are forwarded to
the original function.
""".
-spec passthrough() -> ret_spec().
passthrough() -> meck_ret_spec:passthrough().

-doc """
Creates a `t:ret_spec/0` from a function.

Calls to an expect created with the returned `t:ret_spec/0` are forwarded to
the specified function.
""".
-spec exec(fun()) -> ret_spec().
exec(Fun) -> meck_ret_spec:exec(Fun).

-doc """
Creates a `t:matcher/0` instance from either `Predicate` or `HamcrestMatcher`.

- `Predicate` - A single-parameter function. If it returns `true`, the argument
  passed to it matches; otherwise it does not.
- `HamcrestMatcher` - A matcher created by the
  [Hamcrest-Erlang](https://github.com/hyperthunk/hamcrest-erlang) library.
""".
-spec is(MatcherImpl) -> matcher() when
    MatcherImpl :: Predicate | HamcrestMatcher,
    Predicate :: fun((any()) -> any()),
    HamcrestMatcher :: tuple().
is(MatcherImpl) ->
    meck_matcher:new(MatcherImpl).

-doc """
Returns the value of an argument as it was passed to a particular function call
made by a particular process.

Fails with `not_found` if no matching call was made.

Retrieves the value of the argument at position `ArgNum` passed to `Mod:Func`
with arguments matching `OptArgsSpec`, made by process `OptCallerPid`, at the
`Occur`-th occurrence according to the call history.

Atoms `first` and `last` can be used in place of the occurrence number to
retrieve the argument value passed on the first or last matching call.

If an occurrence irrespective of the calling process is needed, `'_'` can be
passed as `OptCallerPid`, or `capture/5` can be used instead.
""".
-spec capture(Occur, Mod, Func, OptArgsSpec, ArgNum, OptCallerPid) ->
    ArgValue
when
    Occur :: first | last | pos_integer(),
    Mod :: atom(),
    Func :: atom(),
    OptArgsSpec :: '_' | args_spec(),
    ArgNum :: pos_integer(),
    OptCallerPid :: '_' | pid(),
    ArgValue :: any().
capture(Occur, Mod, Func, OptArgsSpec, ArgNum, OptCallerPid) ->
    meck_history:capture(Occur, OptCallerPid, Mod, Func, OptArgsSpec, ArgNum).

-doc """
Returns the value of an argument as it was passed to a particular function call.

Fails with `not_found` if no matching call was made.

Retrieves the value of the argument at position `ArgNum` passed to `Mod:Func`
with arguments matching `OptArgsSpec` at the `Occur`-th occurrence according to
the call history.

Atoms `first` and `last` can be used in place of the occurrence number to
retrieve the argument value passed on the first or last matching call.
""".
-doc #{equiv => "capture(Occur, Mod, Func, OptArgsSpec, ArgNum, '_')"}.
-spec capture(Occur, Mod, Func, OptArgsSpec, ArgNum) -> ArgValue when
    Occur :: first | last | pos_integer(),
    Mod :: atom(),
    Func :: atom(),
    OptArgsSpec :: '_' | args_spec(),
    ArgNum :: pos_integer(),
    ArgValue :: any().
capture(Occur, Mod, Func, OptArgsSpec, ArgNum) ->
    meck_history:capture(Occur, '_', Mod, Func, OptArgsSpec, ArgNum).

-doc "Returns the currently mocked modules.".
-spec mocked() -> list(atom()).
mocked() ->
    fold_mocks(fun(M, Acc) -> [M | Acc] end, []).

%%%============================================================================
%%% Internal functions
%%%============================================================================

-spec wait_for_exit(Mod :: atom()) -> ok.
wait_for_exit(Mod) ->
    MonitorRef = erlang:monitor(process, meck_util:proc_name(Mod)),
    receive
        {'DOWN', MonitorRef, _Type, _Object, _Info} -> ok
    end.

-spec fold_mocks(Fun, Acc) -> Acc when
    Fun :: fun((Elem :: module(), Acc) -> Acc).
fold_mocks(Fun, Acc0) when is_function(Fun, 2) ->
    lists:foldl(
        fun(Mod, Acc) ->
            ModName = atom_to_list(Mod),
            case lists:split(max(length(ModName) - 5, 0), ModName) of
                {Name, "_meck"} -> Fun(erlang:list_to_existing_atom(Name), Acc);
                _Else -> Acc
            end
        end,
        Acc0,
        erlang:registered()
    ).

-spec check_expect_result(ok | {error, Reason :: any()}) -> ok.
check_expect_result(ok) -> ok;
check_expect_result({error, Reason}) -> erlang:error(Reason).
