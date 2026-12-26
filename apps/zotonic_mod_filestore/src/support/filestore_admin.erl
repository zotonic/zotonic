%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2014-2025 Marc Worrell
%% @doc Event handling for the filestore admin functions
%% @end

%% Copyright 2014-2025 Marc Worrell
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

-module(filestore_admin).

-export([
    event/2,
    task_file_to_local/1,
    task_file_to_local/3,
    task_file_to_remote/1,
    testcred/1
    ]).

-include_lib("zotonic_core/include/zotonic.hrl").

-include_lib("zotonic_core/include/zotonic_file.hrl").

-define(BATCH_MOVE, 100).

event(#submit{message=filestore_move}, Context) ->
    From = field(<<"from">>, Context),
    To = field(<<"to">>, Context),
    Delete = field(<<"delete_source">>, Context) =:= <<"1">>,
    case filestore_move:start(From, To, Delete, Context) of
        {ok, _} -> location_result(ok, Context);
        {error, already_running} ->
            z_render:growl_error(?__("A storage move is already running.", Context), Context);
        {error, delete_denied} ->
            z_render:growl_error(?__("Allow deletion on the source and enable remote deletion, or keep the originals.", Context), Context);
        {error, _} ->
            z_render:growl_error(?__("Select two distinct locations. Both need read access and the destination needs upload access.", Context), Context)
    end;
event(#submit{message=filestore_location}, Context) ->
    Fields = [<<"url">>, <<"region">>, <<"key">>, <<"secret">>],
    Flags = [<<"edit">>, <<"read">>, <<"upload">>, <<"delete">>],
    Input = maps:from_list([{K, field(K, Context)} || K <- Fields] ++
                          [{K, field(K, Context) =:= <<"1">>} || K <- Flags]),
    Result = filestore_locations:save(field(<<"name">>, Context), Input, Context),
    location_result(Result, Context);
event(#postback{message={filestore_remove, Args}}, Context) ->
    location_result(filestore_locations:remove(proplists:get_value(name, Args), Context), Context);
event(#submit{message=filestore_convert_legacy}, Context) ->
    location_result(filestore_locations:convert_legacy(field(<<"name">>, Context), Context), Context);
event(#submit{message=filestore_defaults}, Context) ->
    Media = field(<<"media">>, Context),
    Backup = field(<<"backup">>, Context),
    case filestore_locations:defaults(Media, Backup, Context) of
        ok ->
            ok = m_config:set_value(mod_filestore, is_upload_enabled, field(<<"is_upload_enabled">>, Context) =:= <<"1">>, Context),
            ok = m_config:set_value(mod_filestore, is_local_keep, field(<<"is_local_keep">>, Context) =:= <<"1">>, Context),
            ok = m_config:set_value(mod_filestore, delete_interval, field(<<"delete_interval">>, Context), Context),
            location_result(ok, Context);
        Error -> location_result(Error, Context)
    end;
event(#postback{message={filestore_unrecoverable, Args}}, Context) ->
    case m_filestore:mark_unrecoverable(proplists:get_value(id, Args), Context) of
        ok ->
            z_render:wire({reload, []}, Context);
        {error, eacces} ->
            z_render:growl_error(?__("Only the admin account (user 1) can mark files unrecoverable.", Context), Context);
        {error, _} ->
            z_render:growl_error(?__("This file no longer has an eligible error older than 24 hours. Reload the page.", Context), Context)
    end;
event(#submit{message=admin_filestore}, Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context) of
        true ->
            case filestore_config:is_config_locked() of
                false ->
                    S3Url = noslash(z_string:trim(z_context:get_q(<<"s3url">>, Context))),
                    S3Key = z_string:trim(z_context:get_q(<<"s3key">>, Context)),
                    S3Secret = z_string:trim(z_context:get_q(<<"s3secret">>, Context)),
                    S3Region = z_string:trim(z_convert:to_binary(z_context:get_q(<<"s3region">>, Context))),
                    Service = url2service(S3Url),
                    IsCreateBucket = z_convert:to_bool(z_context:get_q(<<"is_create_bucket">>, Context)),
                    TLS = filestore_config:tls_options(Context),
                    Cred = filestore_config:credentials(Service, S3Key, S3Secret, S3Region, TLS),
                    % Read-only settings can be saved without a write-based test.
                    TestResult = case {filestore_locations:valid_legacy_root(S3Url, Context),
                                       filestore_config:is_read_only(Context)} of
                        {false, _} -> {error, overlapping_root};
                        {true, true} -> ok;
                        {true, false} -> testcred(Service, S3Url, Cred, IsCreateBucket)
                    end,
                    SaveResult = case TestResult of
                        ok ->
                            m_filestore:config_transaction(fun(C) ->
                                % A conversion could have finished during the remote test.
                                case filestore_locations:valid_legacy_root(S3Url, C) of
                                    true ->
                                        ok = m_config:set_value(mod_filestore, service, Service, C),
                                        ok = m_config:set_value(mod_filestore, s3url, S3Url, C),
                                        ok = m_config:set_value(mod_filestore, s3key, S3Key, C),
                                        ok = m_config:set_value(mod_filestore, s3secret, S3Secret, C),
                                        ok = m_config:set_value(mod_filestore, s3region, S3Region, C);
                                    false -> {error, overlapping_root}
                                end
                            end, Context);
                        Error -> Error
                    end,
                    case SaveResult of
                        ok ->
                            z_render:wire([
                                    {hide, [{target, "s3error"}]},
                                    {hide, [{target, "s3error-queue"}]},
                                    {fade_in, [{target, "s3ok"}]}
                                ], Context);
                        {error, _} ->
                            z_render:wire([
                                    {hide, [{target, "s3ok"}]},
                                    {fade_in, [{target, "s3error"}]}
                                ], Context)
                    end;
                true ->
                    z_render:growl_error(?__("The settings are locked by the system configuration.", Context), Context)
            end;
        false ->
            z_render:growl_error(?__("You are not allowed to change these settings.", Context), Context)
    end;
event(#postback{message={admin_filestore_queue, [{is_to_local, true}]}}, Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context) of
        true ->
            queue_local_all(Context);
        false ->
            z_render:growl_error(?__("You are not allowed to change these settings.", Context), Context)
    end;
event(#postback{message={admin_filestore_queue, [{is_to_cloud, true}]}}, Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context) of
        true ->
            queue_upload_all(Context);
        false ->
            z_render:growl_error(?__("You are not allowed to change these settings.", Context), Context)
    end;
event(#postback{message={admin_filestore_test_credentials, _Args}}, Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context)
        orelse z_acl:is_allowed(use, mod_filestore, Context)
    of
        true ->
            case testcred(Context) of
                ok ->
                    z_render:wire([
                            {hide, [{target, "s3error"}]},
                            {fade_in, [{target, "s3ok"}]}
                        ], Context);
                {error, _Reason} ->
                    z_render:wire([
                            {hide, [{target, "s3ok"}]},
                            {fade_in, [{target, "s3error"}]}
                        ], Context)
            end;
        false ->
            z_render:wire([
                    {hide, [{target, "s3error"}]},
                    {hide, [{target, "s3ok"}]}
                ], Context),
            z_render:growl_error(?__("You are not allowed to use this.", Context), Context)
    end.

field(Key, Context) ->
    case z_context:get_q(Key, Context) of
        Value when Key =:= <<"secret">>, is_binary(Value) -> Value;
        Value when is_binary(Value) -> z_string:trim(Value);
        _ -> <<>>
    end.

location_result(ok, Context) ->
    z_render:wire({reload, []}, Context);
location_result({error, incomplete_legacy}, Context) ->
    z_render:growl_error(?__("Save the legacy URL and credentials before converting.", Context), Context);
location_result({error, external_config}, Context) ->
    z_render:growl_error(?__("Storage settings from configuration files cannot be converted.", Context), Context);
location_result({error, config_save_failed}, Context) ->
    z_render:growl_error(?__("Could not save storage settings.", Context), Context);
location_result({error, in_use}, Context) ->
    z_render:growl_error(?__("Change the defaults and move all registered files before removing a location.", Context), Context);
location_result({error, eacces}, Context) ->
    z_render:growl_error(?__("You are not allowed to change these settings.", Context), Context);
location_result({error, _}, Context) ->
    z_render:growl_error(?__("Check the name, credentials and URL. Storage roots must be distinct and cannot overlap.", Context), Context).

-define(DATA, <<"Geen wolkje aan de lucht.">>).


url2service(<<"https:", _/binary>>) -> <<"s3">>;
url2service(<<"http:", _/binary>>) -> <<"s3">>;
url2service(<<"ftps:", _/binary>>) -> <<"ftp">>;
url2service(<<"ftp:", _/binary>>) -> <<"ftp">>;
url2service(<<"webdavs:", _/binary>>) -> <<"webdav">>;
url2service(<<"webdav:", _/binary>>) -> <<"webdav">>;
url2service(<<"davs:", _/binary>>) -> <<"webdav">>;
url2service(<<"dav:", _/binary>>) -> <<"webdav">>;
url2service(<<>>) -> <<>>.

service2mod(<<"s3">>) -> s3filez;
service2mod(<<"ftp">>) -> ftpfilez;
service2mod(<<"webdav">>) -> webdavfilez.


%% @doc Try to put a file onto the remote server, testing the credentials.
-spec testcred(Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Reason :: term().
testcred(Context) ->
    case filestore_config:is_read_only(Context) of
        true -> {error, read_only};
        false -> testcred_writable(Context)
    end.

testcred_writable(Context) ->
    Service = filestore_config:service(Context),
    S3Url = filestore_config:s3url(Context),
    Cred = filestore_config:credentials(Context),
    testcred(Service, S3Url, Cred, true).

% Try a put, get, and delete sequence
testcred(<<>>, _, _, _) ->
    ok;
testcred(Service, S3Url, Cred, IsCreateBucket) ->
    case testcred_file(Service, S3Url, Cred) of
        ok ->
            ok;
        {error, enoent} when IsCreateBucket ->
            % Bucket might not exist, try creating it
            Mod = service2mod(Service),
            case Mod:create_bucket(Cred, S3Url) of
                ok ->
                    testcred_file(Service, S3Url, Cred);
                {error, Reason} = Error ->
                    ?LOG_ERROR(#{
                        text => <<"S3 could not create bucket">>,
                        in => zotonic_mod_filestore,
                        result => error,
                        reason => Reason,
                        url => S3Url
                    }),
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

testcred_file(Service, S3Url, #{username := S3Key, password := S3Secret} = Cred)
    when is_binary(S3Url), is_binary(S3Key), is_binary(S3Secret) ->
    Url = <<S3Url/binary, $/, "-zotonic-filestore-test-file-">>,
    Data = iolist_to_binary([?DATA, " ", z_ids:identifier()]),
    Mod = service2mod(Service),
    case Mod:put(Cred, Url, {data, Data}) of
        ok ->
            case Mod:get(Cred, Url) of
                {ok, _Mime, Data} ->
                    Mod:delete(Cred, Url);
                {ok, Mime, OtherData} ->
                    ?LOG_WARNING(#{
                        text => <<"Remote filestore get error, non matching data">>,
                        in => zotonic_mod_filestore,
                        result => error,
                        reason => data,
                        service => Service,
                        service_mod => Mod,
                        mime_received => Mime,
                        data_received => OtherData,
                        data_expected => Data,
                        url => Url
                    }),
                    {error, data};
                {error, Reason} = Error ->
                    ?LOG_WARNING(#{
                        text => <<"Remote filestore get error">>,
                        in => zotonic_mod_filestore,
                        service => Service,
                        service_mod => Mod,
                        result => error,
                        reason => Reason,
                        url => Url
                    }),
                    Error
            end;
        {error, Reason} = Error ->
            ?LOG_WARNING(#{
                text => <<"Remote filestore put error">>,
                in => zotonic_mod_filestore,
                service => Service,
                service_mod => Mod,
                result => error,
                reason => Reason,
                url => Url
            }),
            Error
    end;
testcred_file(_, _, _) ->
    {error, filestore_unconfigured}.


noslash(<<>>) ->
    <<>>;
noslash(B) ->
    case binary:last(B) of
        $/ ->
            noslash(binary:part(B, 0, size(B)-1));
        _ ->
            B
    end.


queue_upload_all(Context) ->
    case filestore_config:is_read_only(Context) of
        true -> z_render:growl_error(?__("The cloud file store is read-only.", Context), Context);
        false -> queue_upload_all_writable(Context)
    end.

queue_upload_all_writable(Context) ->
    %% A bulk upload must not test a different backend, or issue a test
    %% deletion when the media location only allows reads and uploads.
    Result = case filestore_locations:for_path(<<"archive/">>, Context) of
        undefined -> {error, no_credentials};
        #filestore_credentials{credentials = #{allow_upload := false}} -> {error, read_only};
        #filestore_credentials{credentials = #{allow_read := false}} -> {error, eacces};
        #filestore_credentials{credentials = #{allow_delete := false}} -> ok;
        #filestore_credentials{service = Service, service_url = Url, credentials = Cred} ->
            testcred_file(Service, Url, Cred)
    end,
    case Result of
        ok ->
            mod_filestore:queue_all(Context),
            z_pivot_rsc:delete_task(?MODULE, task_file_to_local, <<>>, Context),
            z_pivot_rsc:insert_task_after(5, ?MODULE, task_file_to_remote, <<>>, [], Context),
            QueueCt = z_db:q1("select count(*) from filestore_queue", Context),
            z_render:wire([
                    {update, [{target, "s3queue"}, {text, z_convert:to_binary(QueueCt)}]},
                    {hide, [{target, "s3error-queue"}]},
                    {hide, [{target, "s3ok-queue-local"}]},
                    {fade_in, [{target, "s3ok-queue"}]}
                ], Context);
        {error, _} ->
            z_render:wire([
                    {hide, [{target, "s3ok-queue"}]},
                    {hide, [{target, "s3ok-queue-local"}]},
                    {fade_in, [{target, "s3error-queue"}]}
                ], Context)
    end.

queue_local_all(Context) ->
    mod_filestore:queue_all_stop(Context),
    z_pivot_rsc:delete_task(?MODULE, task_file_to_remote, <<>>, Context),
    z_pivot_rsc:insert_task_after(5, ?MODULE, task_file_to_local, <<>>, [], Context),
    QueueCt = z_db:q1("select count(*) from filestore where is_move_to_local and not is_deleted", Context),
    z_render:wire([
            {update, [{target, "s3queue-local"}, {text, z_convert:to_binary(QueueCt)}]},
            {hide, [{target, "s3error-queue"}]},
            {hide, [{target, "s3ok-queue"}]},
            {fade_in, [{target, "s3ok-queue-local"}]}
        ], Context).


%% Keep the upper bound and cursor in the pivot task arguments. This also
%% upgrades already queued tasks, which still call the one-argument function.
task_file_to_local(Context) ->
    MaxId = z_db:q1("select coalesce(max(id), 0) from filestore", Context),
    {delay, 0, [0, MaxId]}.

task_file_to_local(AfterId, MaxId, Context) ->
    case try m_filestore:mark_move_to_local_limit(?BATCH_MOVE, AfterId, MaxId, Context)
    catch
        throw:CatchReason -> CatchReason;
        exit:CatchReason -> {'EXIT', CatchReason};
        error:CatchReason:CatchStack -> {'EXIT', {CatchReason, CatchStack}}
    end of
        {ok, {0, _}} ->
            ok;
        {ok, {N, LastId}} ->
            ?LOG_NOTICE(#{
                text => <<"Marked files for move to local">>,
                in => zotonic_mod_filestore,
                result => ok,
                count => N
            }),
            {delay, 1, [LastId, MaxId]};
        _Other ->
            {delay, 10, [AfterId, MaxId]}
    end.

task_file_to_remote(Context) ->
    case try m_filestore:unmark_move_to_local_limit(?BATCH_MOVE, Context)
    catch
        throw:CatchReason -> CatchReason;
        exit:CatchReason -> {'EXIT', CatchReason};
        error:CatchReason:CatchStack -> {'EXIT', {CatchReason, CatchStack}}
    end of
        {ok, 0} ->
            ok;
        {ok, N} ->
            ?LOG_NOTICE(#{
                text => <<"Unmarked files for move to local">>,
                in => zotonic_mod_filestore,
                result => ok,
                count => N
            }),
            {delay, 1};
        _Other ->
            {delay, 10}
    end.
