%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Manage a site's manual maintenance hold. Transfer holds are independent.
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

-module(zotonic_cmd_maintenance).
-export([info/0, run/1]).

info() -> "Manage site maintenance (status, on, offline, off).".

run([Site, Command | Args]) ->
    {Mode, Reason, Timeout, Json} = try
        M = case Command of
            "on" -> read_only;
            "offline" -> offline;
            "off" -> off;
            "status" -> status
        end,
        options(Args, M, <<"Manual maintenance">>, 300, false)
    catch error:_ -> usage()
    end,
    case zotonic_command:net_start() of
        ok ->
            case zotonic_command:rpc(z_maintenance, cli, [list_to_atom(Site), Mode, Reason, Timeout*1000]) of
                Status when is_map(Status), Json -> io:format("~s~n", [z_json:encode(Status)]);
                Status when is_map(Status) ->
                    zotonic_cmd_config:pretty_print_value(<<>>, Status),
                    io:nl();
                {error, Error} ->
                    io:format(standard_error, "Maintenance failed (~p). Check maintenance status.~n", [Error]),
                    halt(1)
            end;
        Error -> zotonic_command:format_error(Error)
    end;
run(_) -> usage().

options([], M, R, T, J) when T >= 0 -> {M, R, T, J};
options(["--json"|Args], M, R, T, _) -> options(Args, M, R, T, true);
options(["--reason", R|Args], M, _, T, J) -> options(Args, M, unicode:characters_to_binary(R), T, J);
options(["--timeout", T|Args], M, R, _, J) -> options(Args, M, R, list_to_integer(T), J).

usage() ->
    io:format(standard_error, "Usage: zotonic maintenance SITE status|on|offline|off [--json] [--reason TEXT] [--timeout SECONDS]~n", []),
    halt(1).
