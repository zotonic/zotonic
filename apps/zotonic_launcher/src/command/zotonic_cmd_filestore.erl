%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Manage storage locations and media relocation for a site.
%% @end

%% Copyright 2026 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(zotonic_cmd_filestore).
-export([info/0, run/1]).

info() -> "Convert legacy storage, move media or show progress.".

run([Site, "convert-legacy", Name]) ->
    ok = request(Site, {convert_legacy, list_to_binary(Name)}),
    io:format("Converted legacy storage to ~s. Files remain in place.~n", [Name]);
run([Site, "move", From, To]) ->
    move(Site, From, To, false);
run([Site, "move", From, To, "--delete-source"]) ->
    move(Site, From, To, true);
run([Site, "status"]) ->
    case request(Site, status) of
        #{phase := idle} -> io:format("No recent move.~n");
        #{phase := Phase, from := From, to := To, moved := M, failed := F, total := T} = Job ->
            io:format("~s -> ~s (~p)  moved ~B of ~B, failed ~B~n", [From, To, Phase, M, T, F]),
            case maps:find(reason, Job) of
                {ok, Reason} -> fail(Reason);
                error -> ok
            end
    end;
run(_) ->
    io:format(standard_error,
        "Usage: zotonic filestore SITE convert-legacy NAME~n"
        "       zotonic filestore SITE move FROM TO [--delete-source]~n"
        "       zotonic filestore SITE status~n"
        "Use location names or legacy. Originals are retained unless deletion is requested.~n", []),
    halt(1).

move(Site, From, To, Delete) ->
    {ok, Count} = request(Site, {move, list_to_binary(From), list_to_binary(To), Delete}),
    io:format("Started move of ~B files. Check progress with zotonic filestore ~s status~n", [Count, Site]).

request(Site, Request) ->
    case zotonic_command:net_start() of
        ok ->
            case zotonic_command:rpc(filestore_move, cli, [list_to_atom(Site), Request]) of
                {error, Reason} -> fail(Reason);
                Result -> Result
            end;
        Error -> zotonic_command:format_error(Error)
    end.

fail(Reason) ->
    io:format(standard_error, "Filestore error: ~p~n", [Reason]),
    halt(1).
