%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2014-2026 Marc Worrell
%% @doc Start a process to upload a file to a remote storage.
%% @end

%% Copyright 2014-2026 Marc Worrell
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

-module(filestore_uploader).

-export([
    is_upload_running/2,
    upload/5,
    upload_job/5,
    stale_file_entry/2
    ]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").
-include_lib("kernel/include/file.hrl").


is_upload_running(Path, Context) ->
    Name = {?MODULE, Path},
    is_pid(z_proc:whereis(Name, Context)).

upload(_QueueId, Path, {error, Reason}, _MediaInfo, _Context) when Reason =/= enoent ->
    ?LOG_ERROR(#{
        text => <<"Filestore upload error reading file">>,
        in => zotonic_mod_filestore,
        path => Path,
        result => error,
        reason => Reason
    }),
    {error, Reason};
upload(QueueId, Path, Status, MediaInfo, Context) ->
    case is_upload_running(Path, Context) of
        false ->
            case z_sidejob:space() of
                N when N > 0 ->
                    z_sidejob:start(?MODULE, upload_job, [QueueId, Path, Status, MediaInfo], Context);
                _ ->
                    {error, busy}
            end;
        true ->
            {error, running}
    end.

upload_job(QueueId, Path, {ok, _Entry}, MediaInfo, Context) ->
    upload_job_1(QueueId, Path, MediaInfo, Context);
upload_job(QueueId, Path, {error, enoent}, MediaInfo, Context) ->
    upload_job_1(QueueId, Path, MediaInfo, Context).

upload_job_1(QueueId, Path, MediaInfo, Context) ->
    case filestore_config:is_read_only(Context) of
        true -> {error, read_only};
        false -> z_maintenance:run(filestore_upload, fun() ->
            upload_job_writable(QueueId, Path, MediaInfo, Context)
        end, Context)
    end.

upload_job_writable(QueueId, Path, MediaInfo, Context) ->
    % A queued sidejob can start after pool load has increased. Keep its queue
    % entry for the next batch if it cannot run now.
    z_db:run_if_low_load(fun() ->
        %% The destination or global upload policy may have changed since
        %% this job was scheduled. Leave the queue entry intact while paused.
        case filestore_config:upload_enabled(Context) of
            true -> upload_job_2(QueueId, Path, MediaInfo, Context);
            false -> {error, read_only}
        end
    end, Context).

upload_job_2(QueueId, Path, MediaInfo, Context) ->
    z_context:logger_md(Context),
    Name = {?MODULE, Path},
    case z_proc:register(Name, self(), Context) of
        ok ->
            ?LOG_DEBUG(#{
                text => <<"Started uploader">>,
                in => zotonic_mod_filestore,
                src => Path,
                queue_id => QueueId
            }),
            % The lookup passed to upload_job/5 can be stale if this sidejob was
            % waiting to start while another uploader finished the same path.
            case m_cafs:with_path_pin(Path, fun() ->
                %% A delayed sidejob must not resurrect a retired legacy path.
                case z_db:q1("select 1 from filestore_queue where id=$1 and path=$2",
                        [QueueId, Path], Context) of
                    1 -> try_upload(lookup(Path, Context), QueueId, Path, MediaInfo, Context);
                    undefined -> ok
                end
            end, Context) of
                {error, deleting} -> m_filestore:dequeue(QueueId, Context);
                Result -> Result
            end;
        {error, duplicate} ->
            ok
    end.

%%% ------ Support routines --------

lookup(Path, Context) ->
    case m_filestore:lookup(Path, Context) of
        {ok, Entry} -> Entry;
        {error, enoent} -> undefined;
        {error, Reason} -> {error, Reason}
    end.

try_upload({error, Reason}, _QueueId, Path, _MInfo, _Context) ->
    ?LOG_ERROR(#{
        text => <<"Filestore upload error reading file entry">>,
        in => zotonic_mod_filestore,
        path => Path,
        result => error,
        reason => Reason
    }),
    {error, Reason};
try_upload(MaybeEntry, QueueId, Path, MInfo, Context) ->
    case m_filestore:is_upload_ok(MaybeEntry) of
        true ->
            RscId = maps:get(<<"id">>, MInfo, undefined),
            case z_notifier:first(#filestore_credentials_lookup{id=RscId, path=Path}, Context) of
                {ok, #filestore_credentials{} = Cred} ->
                    Mime = maps:get(<<"mime">>, MInfo, undefined),
                    case handle_upload(Path, Mime, Cred, Context) of
                        ok ->
                            % Uploaded, signal backoff to up the batch size.
                            m_filestore:dequeue(QueueId, Context),
                            mod_filestore:update_backoff(success, Context);
                        skip ->
                            % Nothing to do, remove entry, no backoff change.
                            m_filestore:dequeue(QueueId, Context);
                        retry_no_backoff ->
                            ok;
                        retry ->
                            % Failure uploading, backoff.
                            mod_filestore:update_backoff(fail, Context)
                    end;
                undefined ->
                    ?LOG_WARNING(#{
                        text => <<"Filestore no credentials, ignoring queued file">>,
                        in => zotonic_mod_filestore,
                        result => error,
                        reason => no_credentials,
                        src =>  Path,
                        queue_id => QueueId
                    }),
                    m_filestore:dequeue(QueueId, Context),
                    {error, no_credentials}
            end;
        false ->
            case offload_existing(MaybeEntry, Path, Context) of
                ok -> m_filestore:dequeue(QueueId,Context), ok;
                {error,_} -> retry_no_backoff
            end
    end.

%% Retargeted CAFS objects already exist remotely. Do not unlink their local
%% bytes while another pin is hashing/converting them or a file entry uses them.
offload_existing(#{is_move_to_local := true}, _Path, _Context) -> {error,busy};
offload_existing(Entry, Path, Context) ->
    case filestore_config:is_read_only(Context) of
        true -> {error,read_only};
        false -> offload_existing_writable(Entry,Path,Context)
    end.

offload_existing_writable(Entry, Path, Context) ->
    case m_filestore:is_download_ok(Entry) andalso not filestore_config:is_local_keep(Context)
            andalso can_read_existing(Entry, Context) of
        false -> ok;
        true ->
            case m_cafs:path_hash(Path) of
                undefined ->
                    AbsPath = z_path:abspath(Path,Context),
                    pause_file_entry(Path,Context),
                    file:delete(AbsPath),
                    stale_file_entry(Path,Context),
                    ok;
                _ ->
                    case m_cafs:delete_uploaded_file(Path,Context) of
                        ok -> m_filestore:mark_remote(Path,Context);
                        Error -> Error
                    end
            end
    end.


%% Keep the local copy if the registered root is unavailable or access was revoked.
can_read_existing(#{service := Service, location := Url}, Context) ->
    case z_notifier:first(#filestore_credentials_revlookup{service = Service, location = Url}, Context) of
        {ok, #filestore_credentials{credentials = #{allow_read := false}}} -> false;
        {ok, #filestore_credentials{}} -> true;
        _ -> false
    end.

handle_upload(_, _, #filestore_credentials{credentials = #{allow_read := false}}, _) ->
    retry_no_backoff;
handle_upload(Path, Mime, Cred, Context) ->
    case filestore_config:is_read_only(Context) of
        true -> retry_no_backoff;
        false -> handle_upload_writable(Path, Mime, Cred, Context)
    end.

handle_upload_writable(Path, Mime, Cred, Context) ->
    AbsPath = z_path:abspath(Path, Context),
    case file:read_file_info(AbsPath, [raw, {time, universal}]) of
        {ok, #file_info{type=regular, size=0}} ->
            ?LOG_NOTICE(#{
                text => <<"Not uploading empty file">>,
                in => zotonic_mod_filestore,
                src => Path
            }),
            ok;
        {ok, #file_info{type=regular, size=Size}} ->
            Result = filestore_request:do_upload(Cred, {filename, Size, AbsPath}, Mime),
            finish_upload(Result, Path, AbsPath, Size, Cred, Context);
        {ok, #file_info{type=Type}} ->
            ?LOG_ERROR(#{
                text => <<"Not uploading file because of file type">>,
                in => zotonic_mod_filestore,
                result => error,
                reason => filetype,
                src => Path,
                type => Type
            }),
            skip;
        {error, enoent} ->
            ?LOG_INFO(#{
                text => <<"Not uploading file because it is not found">>,
                in => zotonic_mod_filestore,
                src => Path
            }),
            skip
    end.

%% @doc Remember the new location in the m_filestore, move the file to the filezcache and delete the file
finish_upload(ok, Path, AbsPath, Size, #filestore_credentials{service=Service, location=Location}, Context) ->
    ?LOG_INFO(#{
        text => <<"Filestore upload done">>,
        in => zotonic_mod_filestore,
        src => Path,
        dst => Location,
        service => Service,
        result => ok
    }),
    IsLocalKeep = filestore_config:is_local_keep(Context),
    case m_filestore:store(Path, Size, Service, Location, IsLocalKeep, Context) of
        {ok, _} when IsLocalKeep ->
            ok;
        {ok, _} ->
            FzCache = start_empty_cache_entry(Location),
            % Make sure that the file entry is not serving the relocated file from the file system.
            pause_file_entry(Path, Context),
            AbsPathTmp = <<AbsPath/binary, "~">>,
            _ = file:rename(AbsPath, AbsPathTmp),
            % After the file entry is marked stale it will do a new lookup, and will find
            % the file stored in the filecache.
            stale_file_entry(Path, Context),
            % The file entries are waiting for the cache process, which is monitoring the current process
            case FzCache of
                {ok, Pid} ->
                    ok = filezcache_entry:store(Pid, {tmpfile, AbsPathTmp});
                {error, Reason} ->
                    ?LOG_WARNING(#{
                        text => <<"Filestore error moving to cache entry">>,
                        in => zotonic_mod_filestore,
                        result => error,
                        reason => Reason,
                        location => Location,
                        src => Path
                    }),
                    file:delete(AbsPathTmp),
                    ok
            end;
        {error, Reason} ->
            ?LOG_ERROR(#{
                text => <<"Filestore error storing uploaded file entry, will retry">>,
                in => zotonic_mod_filestore,
                result => error,
                reason => Reason,
                location => Location,
                src => Path
            }),
            retry
    end;
finish_upload({error, Reason}, Path, _AbsPath, _Size, #filestore_credentials{service=Service, location=Location}, _Context)
    when Reason =:= enoent; Reason =:= epath ->
    ?LOG_WARNING(#{
        text => <<"Filestore upload remote path error, will retry">>,
        in => zotonic_mod_filestore,
        result => error,
        reason => Reason,
        src => Path,
        dst => Location,
        service => Service
    }),
    retry_no_backoff;
finish_upload({error, Reason}, Path, _AbsPath, _Size, #filestore_credentials{service=Service, location=Location}, _Context) ->
    ?LOG_ERROR(#{
        text => <<"Filestore upload error, will retry">>,
        in => zotonic_mod_filestore,
        result => error,
        reason => Reason,
        src => Path,
        dst => Location,
        service => Service
    }),
    retry.

start_empty_cache_entry(Location) ->
    case filezcache:insert_wait(Location) of
        {ok, _Pid} = OK ->
            OK;
        {error, {already_started, Pid}} ->
            ?LOG_NOTICE(#{
                text => <<"Duplicate cache entry (will stop & restart)">>,
                in => zotonic_mod_filestore,
                location => Location
            }),
            ok = filezcache_entry:delete(Pid),
            start_empty_cache_entry(Location);
        {error, _} = Error ->
            Error
    end.

pause_file_entry(Path, Context) ->
    lists:foreach(fun z_file_entry:pause/1, m_cafs:readers(Path, Context)),
    lists:foreach(fun(P) -> z_file_request:pause(P, Context) end,
        [file_entry_path(Path) | m_cafs:aliases(Path, Context)]).

stale_file_entry(Path, Context) ->
    lists:foreach(fun z_file_entry:force_stale/1, m_cafs:readers(Path, Context)),
    lists:foreach(fun(P) -> z_file_request:force_stale(P, Context) end,
        [file_entry_path(Path) | m_cafs:aliases(Path, Context)]).

file_entry_path(<<"archive/", Path/binary>>) ->
    Path;
file_entry_path(<<"preview/", Path/binary>>) ->
    Path;
file_entry_path(Path) ->
    Path.
