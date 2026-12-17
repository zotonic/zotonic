%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Shared checks for uploads. Server code supplies the temporary path.
%% A client filename, MIME type or PID is never proof of file ownership.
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

-module(z_upload).
-include_lib("zotonic.hrl").
-include_lib("kernel/include/file.hrl").
-export([monitored_new/0, validate/1, size/1, read_file/2, read_import/1, import_limit/0, attach/1, detach/1,
         decode_term/1]).
-compile({no_auto_import, [size/1]}).

%% Bind request uploads to their server-created monitor for its lifetime.
%% Internal conversions and mail spool files have no request monitor.
-spec monitored_new() -> {ok, {pid(), file:filename_all()}}.
monitored_new() ->
    {ok, {Pid, File}} = Result = z_tempfile:monitored_new(),
    true = gproc:reg_other({n, l, {?MODULE, File}}, Pid),
    Result.

is_monitor(#upload{tmpmonitor=Pid, tmpfile=File}) ->
    is_pid(Pid) andalso gproc:lookup_local_name({?MODULE, File}) =:= Pid.

-spec validate(term()) -> ok | {error, term()}.
validate(Upload) ->
    case size(Upload) of
        {ok, _} -> ok;
        Error -> Error
    end.

-spec size(term()) -> {ok, non_neg_integer()} | {error, term()}.
size(#upload{data=Data, tmpfile=undefined, tmpmonitor=undefined}) when is_binary(Data) ->
    {ok, byte_size(Data)};
size(#upload{data=undefined, tmpfile=File, tmpmonitor=Monitor} = Upload) when is_binary(File); is_list(File) ->
    try
        true = z_tempfile:is_tempfile(File),
        true = Monitor =:= undefined orelse is_monitor(Upload),
        {ok, #file_info{type=regular, size=Size}} = file:read_link_info(File),
        {ok, Size}
    catch
        error:_ -> {error, upload_not_tempfile}
    end;
size(_) ->
    {error, invalid_upload}.

%% Bound the read itself even if the size changes after the initial check.
-spec read_file(term(), non_neg_integer()) -> {ok, binary()} | {error, term()}.
read_file(Upload, Max) when is_integer(Max), Max >= 0 ->
    case size(Upload) of
        {ok, N} when N > Max -> {error, too_large};
        {ok, _} when is_binary(Upload#upload.data) -> {ok, Upload#upload.data};
        {ok, _} ->
            case file:open(Upload#upload.tmpfile, [read, raw, binary]) of
                {ok, Fd} ->
                    try file:read(Fd, Max + 1) of
                        eof -> {ok, <<>>};
                        {ok, Bin} when byte_size(Bin) > Max -> {error, too_large};
                        Result -> Result
                    after file:close(Fd) end;
                Error -> Error
            end;
        Error -> Error
    end.

-spec attach(#upload{}) -> ok.
attach(#upload{tmpmonitor=Pid} = Upload) ->
    case is_monitor(Upload) of
        true -> z_tempfile:monitored_attach(Pid);
        false -> ok
    end.

-spec detach(#upload{}) -> ok.
detach(#upload{tmpmonitor=Pid} = Upload) ->
    case is_monitor(Upload) of
        true -> z_tempfile:monitored_detach(Pid);
        false -> ok
    end.

%% Legacy exports may be compressed. Limit both the input and declared
%% expanded size, require one complete term and reject runtime objects.
-define(MAX_TERM, 16 * 1024 * 1024).

-spec import_limit() -> pos_integer().
import_limit() -> ?MAX_TERM.

-spec read_import(#upload{}) -> {ok, binary()} | {error, term()}.
read_import(Upload) ->
    read_file(Upload, import_limit()).

-spec decode_term(binary()) -> {ok, term()} | {error, badarg}.
decode_term(<<131, 80, N:32, _/binary>>) when N > ?MAX_TERM ->
    {error, badarg};
decode_term(Bin) when byte_size(Bin) =< ?MAX_TERM ->
    try
        {Term, Used} = binary_to_term(Bin, [safe, used]),
        true = Used =:= byte_size(Bin),
        true = is_plain_term(Term),
        {ok, Term}
    catch
        error:_ -> {error, badarg}
    end;
decode_term(_) -> {error, badarg}.

%% Legacy external terms can represent records as ordinary tuples.
%% Reject server-side uploads anywhere in the term, including map keys.
-spec is_plain_term(term()) -> boolean().
is_plain_term(Term) ->
    plain(Term, 64).

plain(_, 0) -> false;
plain(#upload{}, _) -> false;
plain([], _) -> true;
plain([H|T], D) when is_list(T) -> plain(H, D-1) andalso plain(T, D);
plain(T, D) when is_tuple(T) -> plain(tuple_to_list(T), D);
plain(T, D) when is_map(T) -> plain(maps:to_list(T), D);
plain(T, _) -> is_binary(T) orelse is_atom(T) orelse is_number(T).
