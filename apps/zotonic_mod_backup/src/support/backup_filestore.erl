%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Publish a complete backup to a single offsite storage root.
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

-export([publish/3]).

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
