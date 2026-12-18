%%=============================================================================
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%% http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%=============================================================================

%% Module containing functions needed by meck to integrate with cover.

-module(meck_cover).
-moduledoc false.

%% Interface exports
-export([compile_beam/2]).
-export([snapshot/1]).
-export([restore/2]).
-export([backup_remote/2]).

-export_type([cover_data/0]).

-type cover_data() :: [{tuple(), non_neg_integer()}].

-define(COLLECTION_TABLE, cover_collected_remote_data_table).

%% cover:compile_beams/1 is a private function of cover, exported at runtime
%% by alter_cover/0.
-ignore_xref({cover, compile_beams, 1}).
% elp:ignore W0048 (no_dialyzer_attribute)
-dialyzer({no_missing_calls, [alter_cover/0]}).

%%=============================================================================
%% Interface exports
%%=============================================================================

%% Enable cover on `<name>_meck_original`.
compile_beam(OriginalMod, Bin) ->
    CompileBeams = alter_cover(),
    [{ok, _}] = CompileBeams([{OriginalMod, Bin}]).

%% Flush and snapshot coverage counters for `Mod` from cover's collection table.
-spec snapshot(module()) -> cover_data().
snapshot(Mod) ->
    case cover:analyse(Mod, calls, module) of
        {ok, _} ->
            ets:match_object(
                ?COLLECTION_TABLE, {{bump, Mod, '_', '_', '_', '_'}, '_'}
            );
        {error, _} ->
            []
    end.

%% Restore previously snapshotted coverage counters under `Mod` without
%% polluting cover's imported-files state.
-spec restore(module(), cover_data()) -> ok.
restore(Mod, CoverData) ->
    lists:foreach(
        fun({Bump, Val}) ->
            Key = setelement(2, Bump, Mod),
            _ = ets:update_counter(?COLLECTION_TABLE, Key, {2, Val}, {Key, 0})
        end,
        CoverData
    ).

%% Flush coverage on this node to `MainNode` and return the cover-compiled
%% BEAM binary for `Mod` from `MainNode`.
-spec backup_remote(module(), node()) -> {ok, binary()} | error.
backup_remote(Mod, MainNode) ->
    % elp:ignore W0014 (cross_node_eval)
    case rpc:call(MainNode, ets, lookup, [cover_binary_code_table, Mod]) of
        [{Mod, Bin}] when is_binary(Bin) ->
            % elp:ignore W0014 (cross_node_eval)
            _ = rpc:call(MainNode, cover, flush, [[node()]]),
            {ok, Bin};
        _ ->
            error
    end.

%%=============================================================================
%% Internal functions
%%=============================================================================

%% Alter the cover BEAM module to export `compile_beams/1`, which allows
%% passing a binary directly without creating temporary files.
alter_cover() ->
    case lists:member({compile_beams, 1}, cover:module_info(exports)) of
        true ->
            ok;
        false ->
            Beam = meck_code:beam_file(cover),
            AbsCode = meck_code:abstract_code(Beam),
            Exports = [{compile_beams, 1}],
            AbsCode2 = meck_code:add_exports(Exports, AbsCode),
            _Bin = meck_code:compile_and_load_forms(AbsCode2),
            ok
    end,
    % elp:ignore W0026 (unexported_function)
    fun cover:compile_beams/1.
