%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2013-2014 Marc Worrell
%%
%% @doc Interface to static files and media storage system.
%% @end

%% Copyright 2013-2014 Marc Worrell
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

-module(z_file_request).

-export([
    remote_exists/2,
    delete_remote/2,
    purge_previews/2,
    lookup_lib/2,
    lookup_file/2,
    lookup_file/4,
    lookup_file/5,
    pause/2,
    stop/2,
    force_stale/2,
    content_encodings/1,
    content_data/2,
    content_stream/2,
    content_stream/3,
    content_file/2,
    cache_file/1,
    is_visible/2,

    %% Exported for cowmachine streaming
    stream_many_parts/2
    ]).

-include_lib("zotonic.hrl").
-include_lib("zotonic_file.hrl").

% Path: request path including optional url resize filters (binary)
% Filters: optional filters to be applied to the original file

%% @doc Check the backend registry without a download. A disabled backend
%% cannot confirm absence on a site that has used remote storage.
-spec remote_exists(binary(), z:context()) -> boolean() | {error, filestore_unavailable}.
remote_exists(Path, Context) ->
    case z_notifier:first(#filestore{action=exists, path=Path}, Context) of
        undefined ->
            case m_config:get_boolean(site, filestore_used, Context) of
                true -> {error, filestore_unavailable};
                false -> false
            end;
        Exists when is_boolean(Exists) -> Exists;
        {error, _} -> {error, filestore_unavailable}
    end.

%% @doc Request remote deletion and report whether all backend work is finished.
%% A missing handler is safe only for sites that have never used a backend.
%% Backends must persist site.filestore_used before accepting any stored files.
-spec delete_remote(Path, Context) -> absent | pending | {error, term()} when
    Path :: binary() | {prefix, binary()},
    Context :: z:context().
delete_remote(Path, Context) ->
    case z_notifier:first(#filestore{action=delete_status, path=Path}, Context) of
        undefined ->
            case m_config:get_boolean(site, filestore_used, Context) of
                true -> {error, filestore_unavailable};
                false -> absent
            end;
        Result -> Result
    end.

%% @doc Queue removal of legacy resizer files in a backend, never archive files.
-spec purge_previews(Before, Context) -> ok | pending | {error, term()} when
    Before :: binary(), Context :: z:context().
purge_previews(Before, Context) ->
    case z_notifier:first(#filestore{action=purge_previews,
            path={prefix, <<"preview/">>}, older_than=Before}, Context) of
        undefined ->
            case m_config:get_boolean(site, filestore_used, Context) of
                true -> {error, filestore_unavailable};
                false -> ok
            end;
        Result -> Result
    end.

lookup_lib(Path, Context) ->
    lookup_file(Path, [lib], undefined, Context).

lookup_file(Path, Context) ->
    lookup_file(Path, [], undefined, Context).

lookup_file(Path, Root, OptFilters, Context) ->
    z_file_sup:ensure_file(z_convert:to_binary(Path), Root, OptFilters, Context).

%% @doc Wait at most Timeout milliseconds; a timeout does not cancel shared work.
-spec lookup_file(binary() | list(), list(), list() | undefined, pos_integer(), z:context()) ->
    {ok, #z_file_info{}} | {error, term()}.
lookup_file(Path, Root, OptFilters, Timeout, Context) ->
    z_file_sup:ensure_file(z_convert:to_binary(Path), Root, OptFilters, Timeout, Context).

stop(Path, Context) ->
    z_file_entry:stop(Path, Context).

pause(Path, Context) ->
    z_file_sup:pause_file(z_convert:to_binary(Path), [], undefined, Context).

force_stale(Path, Context) ->
    z_file_entry:force_stale(Path, Context).

content_encodings(#z_file_info{encodings=Encs}) ->
    [Enc || {Enc,_Parts} <- Encs].


content_file(#z_file_info{encodings=Encs}, Context) ->
    {identity, Parts} = proplists:lookup(identity, Encs),
    content_file_part(Parts, Context).

%% Completed entries move from a short-lived process into the cache index. The
%% stable key closes that handoff race and keeps a process-owned cache reference.
-spec cache_file(Key) -> {ok, {file, non_neg_integer(), file:filename_all()}} | {error, term()}
    when Key :: term().
cache_file(#part_cache{cache_key=undefined,cache_pid=Pid}) -> cache_file(Pid);
cache_file(#part_cache{cache_key=Key}) -> cache_file(Key);
cache_file(Pid) when is_pid(Pid) -> filezcache:lookup_file(Pid, [lock]);
cache_file(Key) ->
    case filezcache:locate_monitor(Key) of
        {ok, {file, _, _}} = Found -> Found;
        {ok, {pid, Pid}} ->
            case filezcache:lookup_file(Pid, [lock]) of
                {ok, {file, _, _}} = Found -> Found;
                {error, enoent} ->
                    %% The entry may have exited after registering its file.
                    case filezcache:locate_monitor(Key) of
                        {ok, {file, _, _}} = Found -> Found;
                        _ -> {error, enoent}
                    end
            end;
        {error, _} = Error -> Error
    end.

content_file_part([#part_missing{}], _Context) ->
    {error, enoent};
content_file_part([#part_file{filepath=File}], _Context) ->
    {ok, File};
content_file_part([#part_cache{} = Part], _Context) ->
    case cache_file(Part) of
        {ok, {file, _Size, File}} ->
            {ok, File};
        {error, _} = Error ->
            Error
    end.

is_visible(#z_file_info{acls=Acls}, Context) ->
    lists:all(fun(Id) when is_integer(Id) ->
                    z_acl:rsc_visible(Id, Context);
                 ({module, Module}) ->
                    not Module:file_forbidden(z_context:get(path, Context), Context)
              end,
              Acls).

content_data(Info, Enc) ->
    concatenate_stream(content_stream(Info, Enc, lookup_file), <<>>).

content_stream(Info, Enc) ->
    content_stream(Info, Enc, lookup).

content_stream(Info, undefined, FzLookup) ->
    content_stream(Info, identity, FzLookup);
content_stream(#z_file_info{encodings=Encs}, ContentEncoding, FzLookup) ->
    CE = z_convert:to_atom(ContentEncoding),
    {CE, Parts} = proplists:lookup(CE, Encs),
    content_stream_parts(Parts, FzLookup).

content_stream_parts([], _FzLookup) ->
    <<>>;
content_stream_parts([Part], FzLookup) ->
    stream_single_part(Part, FzLookup);
content_stream_parts(Parts, FzLookup) ->
    {stream, stream_many_parts(Parts, FzLookup)}.

cache_lookup(Part, lookup_file) -> cache_file(Part);
cache_lookup(#part_cache{cache_key=undefined,cache_pid=Pid}, lookup) -> filezcache:lookup(Pid);
cache_lookup(#part_cache{cache_key=Key}, lookup) -> filezcache:lookup(Key).

stream_single_part(#part_data{data=Data}, _FzLookup) ->
    Data;
stream_single_part(#part_file{filepath=File, size=Size}, _FzLookup) ->
    {file, Size, File};
stream_single_part(#part_cache{} = Part, FzLookup) ->
    case cache_lookup(Part, FzLookup) of
        {ok, Data} ->
            Data;
        Other ->
            ?LOG_WARNING(#{
                text => <<"Unexpected result from the filezcache">>,
                in => zotonic_core,
                result => Other
            }),
            <<>>
    end;
stream_single_part(#part_missing{}, _FzLookup) ->
    <<>>.

stream_many_parts([], _FzLookup) ->
    {<<>>, done};
stream_many_parts([#part_data{data=Data}|Parts], FzLookup) ->
    {Data, fun() -> ?MODULE:stream_many_parts(Parts, FzLookup) end};
stream_many_parts([#part_file{filepath=File, size=Size}|Parts], FzLookup) ->
    {{file, Size, File}, fun() -> ?MODULE:stream_many_parts(Parts, FzLookup) end};
stream_many_parts([#part_cache{} = Part|Parts], FzLookup) ->
    case cache_lookup(Part, FzLookup) of
        {ok, {file, _Size, _File} = FileRef} ->
            {FileRef, fun() -> ?MODULE:stream_many_parts(Parts, FzLookup) end};
        {ok, {device, _DevicePid} = Device} ->
            {Device, fun() -> ?MODULE:stream_many_parts(Parts, FzLookup) end};
        Other ->
            ?LOG_WARNING(#{
                text => <<"Unexpected result from the filezcache">>,
                in => zotonic_core,
                result => Other
            }),
            stream_many_parts(Parts, FzLookup)
    end;
stream_many_parts([#part_missing{}|Parts], FzLookup) ->
    stream_many_parts(Parts, FzLookup).


concatenate_stream(B, Acc) when is_binary(B) ->
    <<Acc/binary, B/binary>>;
concatenate_stream({file, Size, Filename}, Acc) ->
    {ok, Fh} = file:open(Filename, [read,raw,binary]),
    {ok, Data} = file:read(Fh, Size),
    ok = file:close(Fh),
    <<Acc/binary, Data/binary>>;
concatenate_stream({stream, {B, Fun}}, Acc) when is_function(Fun) ->
    concatenate_stream(Fun(), concatenate_stream(B, Acc));
concatenate_stream({B, done}, Acc) ->
    concatenate_stream(B, Acc);
concatenate_stream({B, Fun}, Acc) when is_function(Fun) ->
    concatenate_stream(Fun(), concatenate_stream(B, Acc)).
