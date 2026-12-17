%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Reuse accessible CAFS originals before transferring an upload.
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

-module(z_media_upload).
-export([check/2, materialize/2, validate_args/2, prepare_batch/2, check_batch/2, check_batch/3]).
-include_lib("zotonic.hrl").
-include_lib("zotonic_file.hrl").

%% @doc A miss deliberately does not distinguish private or unavailable content.
-spec check(Payload, Context) -> {ok, map()} when Payload :: map(), Context :: z:context().
check(#{<<"digest">> := Hash, <<"size">> := Size, <<"filename">> := Filename}, Context)
        when is_binary(Hash), byte_size(Hash) =:= 64, is_integer(Size), Size > 0,
             is_binary(Filename), byte_size(Filename) > 0, byte_size(Filename) =< 1024 ->
    case m_cafs:is_enabled(Context) andalso allowed(Filename, Size, Context) of
        true ->
            Rows = matching_sources(Hash, Size, Context),
            case Rows of
                [{Id, Source}|_] ->
                    case available(Hash, Context) of
                        true ->
                            Token = z_crypto:pickle({media_upload, z_acl:user(Context),
                                erlang:system_time(second)+3600, Id, Source, Hash, Size, Filename}, Context),
                            {ok, #{needed => false, media_upload_token => Token}};
                        false -> {ok, #{needed => true}}
                    end;
                [] -> {ok, #{needed => true}}
            end;
        false -> {ok, #{needed => true}}
    end;
check(_, _Context) -> {ok, #{needed => true}}.


%% Older checksummed originals can be adopted on demand. Check visibility before
%% migration and query again afterwards: local bytes may reveal a stale digest.
matching_sources(Hash, Size, Context) ->
    case cafs_sources(Hash, Size, Context) of
        [] ->
            Legacy = z_db:q("select m.id from medium m
                where m.digest=$1 and m.size=$2 and m.is_deletable_file
                    and not exists(select 1 from filename_cafs f where f.filename=m.filename)",
                [Hash, Size], Context),
            promote_match(Legacy, Hash, Size, Context);
        Rows -> Rows
    end.

cafs_sources(Hash, Size, Context) ->
    Rows = z_db:q("select m.id, m.filename from medium m
        join filename_cafs f on f.filename=m.filename
        join cafs c on c.hash=f.hash
        where f.hash=$1 and c.size=$2 and c.state='ready'
            and m.is_deletable_file", [Hash, Size], Context),
    [Row || {Id, _} = Row <- Rows, z_acl:rsc_visible(Id, Context)].

promote_match([], _Hash, _Size, _Context) -> [];
promote_match([{Id}|Rest], Hash, Size, Context) ->
    case z_acl:rsc_visible(Id, Context) of
        true ->
            _ = z_media_cafs_migrate:migrate(Id, Context),
            case cafs_sources(Hash, Size, Context) of
                [] -> promote_match(Rest, Hash, Size, Context);
                Rows -> Rows
            end;
        false -> promote_match(Rest, Hash, Size, Context)
    end.

available(Hash, Context) ->
    Path = m_cafs:path(Hash),
    filelib:is_regular(z_path:files_subdir(Path, Context)) orelse
        z_notifier:first(#filestore{action=exists, path=Path}, Context) =:= true.

allowed(Filename, Size, Context) ->
    z_acl:is_allowed(insert, #acl_media{mime=z_media_identify:guess_mime(Filename), size=Size}, Context).

%% @doc Recheck ownership and visibility at use time. Supply an ordinary upload,
%% so sanitizers, antivirus, observers and destination permissions still run.
-spec materialize(Value, Context) -> {ok, #upload{}} | {error, term()}
    when Value :: map(), Context :: z:context().
materialize(#{<<"media_upload_token">> := Token}, Context) when is_binary(Token), byte_size(Token) < 8192 ->
    Decoded = try z_crypto:depickle(Token, Context) catch _:_ -> invalid end,
    User = z_acl:user(Context),
    Now = erlang:system_time(second),
    case Decoded of
        {media_upload, User, Expires, Id, Source, Hash, Size, Filename} when Expires > Now ->
            case allowed(Filename, Size, Context) andalso z_acl:rsc_visible(Id, Context)
                andalso z_db:q1("select exists(select 1 from medium m
                    join filename_cafs f on f.filename=m.filename
                    join cafs c on c.hash=f.hash
                    where m.id=$1 and m.filename=$2 and f.hash=$3
                        and c.size=$4 and c.state='ready' and m.is_deletable_file)",
                    [Id, Source, Hash, Size], Context)
            of
                true -> copy_upload(Hash, Filename, Context);
                false -> {error, eacces}
            end;
        _ -> {error, eacces}
    end;
materialize(_, _Context) -> {error, unacceptable}.

copy_upload(Hash, Filename, Context) ->
    {ok, {Monitor, Temp}} = z_upload:monitored_new(),
    Result = m_cafs:with_local_file(Hash, fun(File) -> file:copy(File, Temp) end, Context),
    case Result of
        {ok, _} ->
            case z_crypto:hex_sha2_file(Temp) of
                {ok, Hash} -> {ok, #upload{filename=Filename, tmpfile=Temp, tmpmonitor=Monitor}};
                _ -> file:delete(Temp), {error, checksum_mismatch}
            end;
        Error -> file:delete(Temp), Error
    end.

-spec validate_args(Args, Context) -> {ok, list()} | {error, term()}
    when Args :: list(), Context :: z:context().
validate_args(Args, Context) ->
    %% Ordinary query maps can have an unrelated "upload" field.
    case prepare_batch([V || {_, V} <- Args, is_upload_arg(V)], Context) of
        {ok, Sessions} -> materialize_args(Args, Sessions, Context);
        Error -> Error
    end.

is_upload_arg(#upload{}) -> true;
is_upload_arg({fileuploader, _}) -> true;
is_upload_arg(#{<<"media_upload_token">> := _}) -> true;
is_upload_arg(_) -> false.

%% Preflight before copying tokens or consuming upload sessions. Only the
%% server knows file sizes. Count each submitted reference separately.
-spec check_batch(list(), z:context()) -> ok | {error, term()}.
check_batch(Values, Context) ->
    batch_result(prepare_batch(Values, Context)).

%% Keep the worker and byte count from the authorized status call until take.
-spec prepare_batch(list(), z:context()) -> {ok, map()} | {error, term()}.
prepare_batch([], _) -> {ok, #{}};
prepare_batch(Values, Context) when is_list(Values) ->
    prepare_batch(Values, z_multipart_parse:init_config(Context), Context);
prepare_batch(_, _) -> {error, badarg}.

batch_result({ok, _}) -> ok;
batch_result(Error) -> Error.

-spec check_batch(list(), map(), z:context()) -> ok | {error, term()}.
check_batch(Values, Limits, Context) ->
    batch_result(prepare_batch(Values, Limits, Context)).

prepare_batch(Values, Limits, Context) ->
    case within(length(Values), maps:get(max_files, Limits, undefined)) of
        true -> check_sizes(Values, 0, #{}, Limits, Context);
        false -> {error, too_large}
    end.

check_sizes([], _, Sessions, _, _) -> {ok, Sessions};
check_sizes([Value|Rest], Total, Sessions, Limits, Context) ->
    case batch_size(Value, Context) of
        {ok, N, Name, Pid} when not is_map_key(Name, Sessions) ->
            check_size(N, Rest, Total, Sessions#{Name => {Pid, N}}, Limits, Context);
        {ok, _, _, _} -> {error, duplicate_upload};
        {ok, N} -> check_size(N, Rest, Total, Sessions, Limits, Context);
        Error -> Error
    end.

check_size(N, Rest, Total, Sessions, Limits, Context) ->
    case within(N, maps:get(max_file_length, Limits)) andalso
         within(Total + N, maps:get(max_content_length, Limits, undefined)) of
        true -> check_sizes(Rest, Total + N, Sessions, Limits, Context);
        false -> {error, too_large}
    end.

within(_, undefined) -> true;
within(N, Max) -> N =< Max.

batch_size(#upload{} = Upload, _) -> z_upload:size(Upload);
batch_size(#{<<"media_upload_token">> := Token}, Context)
        when is_binary(Token), byte_size(Token) < 8192 ->
    try z_crypto:depickle(Token, Context) of
        {media_upload, _, _, _, _, _, Size, _} when is_integer(Size), Size > 0 -> {ok, Size};
        _ -> {error, eacces}
    catch _:_ -> {error, eacces} end;
batch_size(#{<<"media_upload_token">> := _}, _) -> {error, eacces};
batch_size(#{<<"upload">> := Name}, Context) ->
    batch_size({fileuploader, Name}, Context);
batch_size({fileuploader, Name}, Context) when is_binary(Name), Name =/= <<>> ->
    case z_notifier:first({fileuploader_size, Name}, Context) of
        {ok, Pid, N} when is_pid(Pid), is_integer(N), N > 0 -> {ok, N, Name, Pid};
        {error, _} = Error -> Error;
        _ -> {error, eacces}
    end;
batch_size(_, _) -> {error, eacces}.

materialize_args(Args, Sessions, Context) ->
    lists:foldr(fun
        ({Key, {fileuploader, Name}}, {ok, Acc}) ->
            {ok, [{Key, {fileuploader, Name, maps:get(Name, Sessions)}} | Acc]};
        ({Key, #{<<"media_upload_token">> := _} = Value}, {ok, Acc}) ->
            case materialize(Value, Context) of
                {ok, Upload} -> {ok, [{Key, Upload}|Acc]};
                Error -> Error
            end;
        (Arg, {ok, Acc}) -> {ok, [Arg|Acc]};
        (_, Error) -> Error
    end, {ok, []}, Args).
