%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Publish and stage complete backups on a single offsite storage root.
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

-module(backup_filestore).

-export([publish/3, download/1, local_file/2]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

-spec publish(binary(), map(), z:context()) -> ok | {error, term()}.
publish(Name, Backup, Context) ->
    case destination(Context) of
        {ok, Location, Pinned} ->
            try
                Update = fun(Data) ->
                    case maps:get(Name, Data, undefined) of
                        Backup -> Data#{Name := Backup#{
                            <<"filestore_location">> => Location,
                            <<"is_filestore_uploaded">> => true}};
                        _ -> throw(stale_backup)
                    end
                end,
                %% Reject a superseded generation before publishing any part,
                %% before publishing its index and again under the index lock.
                _ = Update(backup_create:read_admin_file(Context)),
                lists:foreach(fun(Key) ->
                    case maps:get(Key, Backup, undefined) of
                        File when is_binary(File), File =/= <<>> ->
                            upload(File, filename:join(backup_create:dir(Pinned), File), Pinned);
                        _ -> ok
                    end
                end, [<<"database">>, <<"config_files">>, <<"files">>]),
                Data = Update(backup_create:read_admin_file(Context)),
                upload_index(Data, Location, Pinned),
                case backup_create:update_admin_file(Update, Context) of
                    {ok, _} -> ok;
                    Error -> Error
                end
            catch
                throw:stale_backup -> {error, stale_backup};
                throw:upload_failed -> {error, upload_failed}
            end;
        Error -> Error
    end.

destination(Context) ->
    Request = #filestore_credentials_lookup{path = <<"backup/backup.json">>},
    case z_notifier:first(Request, Context) of
        {ok, #filestore_credentials{service = Service, service_url = Root, credentials = C}}
                when is_binary(Service), is_binary(Root), Root =/= <<>> ->
            Location = maps:get(backup_location, C, <<"legacy">>),
            {ok, Location, z_context:set(backup_filestore_root, {Service, Root}, Context)};
        _ -> {error, no_credentials}
    end.

upload_index(Data, Location, Context) ->
    Index = maps:filter(fun(_, Entry) ->
        not maps:is_key(<<"media_rollback">>, Entry)
            andalso maps:get(<<"is_filestore_uploaded">>, Entry, false)
            andalso maps:get(<<"filestore_location">>, Entry, <<"legacy">>) =:= Location
    end, Data),
    Local = z_tempfile:new(".json"),
    try
        ok = file:write_file(Local, z_json:encode(Index)),
        upload(<<"backup.json">>, Local, Context)
    after
        file:delete(Local)
    end.

upload(File, Local, Context) ->
    Remote = <<"backup/", File/binary>>,
    case z_notifier:first(#filestore_request{action = upload, remote = Remote, local = Local}, Context) of
        ok -> ok;
        _ -> throw(upload_failed)
    end.

%% A standby switches generations by renaming backup.json. In particular,
%% a failed download of a reused weekday name cannot damage the live set.
-spec download(z:context()) -> ok | {error, term()}.
download(Context) ->
    case destination(Context) of
        {ok, _, Pinned} -> stage(Pinned);
        Error -> Error
    end.

stage(Context) ->
    Dir = <<"standby-", (z_ids:identifier(24))/binary>>,
    Path = filename:join(backup_create:dir(Context), Dir),
    ok = file:make_dir(Path),
    Result = try
        ok = file:change_mode(Path, 8#700),
        Index = filename:join(Path, <<"backup.json">>),
        fetch(<<"backup.json">>, Index, Context),
        {ok, Remote} = backup_create:read_json_file(Index),
        true = is_map(Remote) andalso map_size(Remote) > 0,
        Current = backup_create:read_admin_file(Context),
        New = maps:map(fun(Name, Entry) ->
            Old = maps:get(Name, Current, #{}),
            stage_entry(Entry, Old, Dir, Context)
        end, Remote),
        Safety = maps:filter(fun(_, E) -> maps:is_key(<<"media_rollback">>, E) end, Current),
        {ok, _} = backup_create:update_admin_file(fun
            (Data) when Data =:= Current -> maps:merge(New, Safety);
            (_) -> error(stale_index)
        end, Context),
        {ok, Current}
    catch
        _:_ ->
            file:del_dir_r(Path),
            {error, incomplete}
    end,
    case Result of
        {ok, Previous} ->
            retire(Previous, Context),
            ok;
        Error -> Error
    end.

stage_entry(#{<<"database">> := Db, <<"timestamp">> := Time} = Entry, Old, Dir, Context)
        when is_binary(Db), Db =/= <<>>, is_integer(Time), not is_map_key(<<"media_rollback">>, Entry) ->
    lists:foreach(fun({Key, HashKey}) ->
        case maps:get(Key, Entry, undefined) of
            File when is_binary(File), File =/= <<>> ->
                true = valid_filename(File),
                Hash = maps:get(HashKey, Entry),
                true = is_binary(Hash) andalso byte_size(Hash) =:= 64,
                Target = filename:join([backup_create:dir(Context), Dir, File]),
                Previous = filename:join(backup_create:dir(Context), local_file(Old, File)),
                Password = case backup_file_crypto:is_encrypted(File) of
                    true -> backup_config:encrypt_password(Context);
                    false -> undefined
                end,
                Reuse = maps:get(Key, Old, undefined) =:= File andalso
                     maps:get(HashKey, Old, undefined) =:= Hash andalso
                     verified(Previous, Hash, Password),
                case Reuse andalso file:make_link(Previous, Target) =:= ok of
                    true -> ok;
                    false ->
                        fetch(File, Target, Context),
                        true = verified(Target, Hash, Password)
                end;
            Empty when Empty =:= undefined; Empty =:= null; Empty =:= <<>> -> ok
        end
    end, [{<<"database">>, <<"database_hash">>}, {<<"config_files">>, <<"config_files_hash">>},
          {<<"files">>, <<"files_hash">>}]),
    Entry#{<<"standby_directory">> => Dir}.

valid_filename(File) ->
    re:run(File, <<"^[a-zA-Z0-9_.-]+\\.(sql|tar)\\.gz(\\.enc)?\\z">>, [{capture, none}]) =:= match.

%% The published digest covers the plaintext, including for older backups.
verified(Path, Hash, Password) ->
    try
        backup_file_crypto:with_plaintext(Path, Password, fun(Plain) ->
            z_crypto:hex_sha2_file(Plain) =:= {ok, Hash}
        end)
    catch _:_ -> false end.

fetch(File, Local, Context) ->
    ok = z_notifier:first(#filestore_request{action = download,
        remote = <<"backup/", File/binary>>, local = Local}, Context).

-spec local_file(map(), binary()) -> binary().
local_file(#{<<"standby_directory">> := Dir}, File) ->
    true = valid_directory(Dir),
    true = valid_filename(File),
    filename:join(Dir, File);
local_file(_, File) -> File.

valid_directory(Dir) ->
    is_binary(Dir) andalso
        re:run(Dir, <<"^standby-[a-z]{24}\\z">>, [{capture, none}]) =:= match.

retire(Previous, Context) ->
    Dirs = lists:usort([D || #{<<"standby_directory">> := D} <- maps:values(Previous),
                             valid_directory(D)]),
    lists:foreach(fun(D) ->
        file:del_dir_r(filename:join(backup_create:dir(Context), D))
    end, Dirs).
