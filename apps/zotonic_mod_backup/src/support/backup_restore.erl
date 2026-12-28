%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2025 Marc Worrell
%% @doc Restore a (downloaded) backup. Replaces the database schema,
%% overwrites the archive files and unpacks the config files.
%% @end

%% Copyright 2025 Marc Worrell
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

-module(backup_restore).

-export([
    default_options/0,
    restore_transfer/5,
    has_named_storage/1,
    prepare_copy/3,
    restore_newest_backup/1,
    restore_newest_backup/2,
    restore_backup/2,
    restore_backup/3,
    is_file_missing/2
]).

-type restore_option() :: database
                        | files
                        | security
                        | config
                        | {recovery_password, binary()}.

-type restore_options() :: [ restore_option() ].

-export_type([ restore_option/0, restore_options/0 ]).

-define(DEFAULT_RESTORE_OPTIONS, [ database, files ]).

-include_lib("zotonic_core/include/zotonic.hrl").

-spec default_options() -> [ restore_option() ].
default_options() ->
    ?DEFAULT_RESTORE_OPTIONS.

%% Import into a separate schema first. The live schema stays in place until
%% the destination has accepted the imported data in its own transaction.
-spec restore_transfer(Database, Files, SourceEnv, Mode, Context) -> ok | {error, term()} when
    Database :: binary(),
    Files :: [backup_transfer_media:incoming()],
    SourceEnv :: z:environment(),
    Mode :: copy | move | move_keep_storage,
    Context :: z:context().
restore_transfer(Database, Files, SourceEnv, Mode, Context) ->
    DbOpts = z_db_pool:get_database_options(Context),
    Schema = z_convert:to_binary(proplists:get_value(dbschema, DbOpts)),
    case fetch_sql_schema(Database) of
        {ok, Schema} when Schema =/= <<>> ->
            Operation = case Mode of
                copy -> #backup_post_restore{
                    source_environment = SourceEnv,
                    destination_environment = m_site:environment(Context)
                };
                move -> move;
                move_keep_storage -> move_keep_storage
            end,
            jobs:run(zotonic_singular_job, fun() ->
                Live = quote_schema(Schema),
                Staged = quote_schema(<<"incoming_", (z_ids:id(24))/binary>>),
                Previous = <<"previous_", (z_ids:id(24))/binary>>,
                Old = quote_schema(Previous),
                Options = transfer_options(Live, Staged, Old),
                case import_dump(Database, DbOpts, Options, Context) of
                    ok -> activate_transfer(Live, Staged, Previous, Files, Operation, Context);
                    Error -> Error
                end
            end);
        _ ->
            {error, schema_mismatch}
    end.

%% Reserve the transaction connection before pausing the other pool workers.
%% Leave them paused on success until the site restarts.
activate_transfer(Live, Staged, Previous, Files, Operation, Context) ->
    Old = quote_schema(Previous),
    Result = z_db:transaction(fun(Ctx) ->
        ok = z_db_pool:pause_connections(Ctx),
        z_db:q(rename_schema(Live, Old), Ctx),
        z_db:q(rename_schema(Staged, Live), Ctx),
        z_db:q(["SET LOCAL search_path TO ", Live], Ctx),
        %% The entire config table now belongs to the incoming schema.
        ok = z_db:flush_on_commit(config, Ctx),
        case prepare_transfer(Previous, Operation, Ctx) of
            ok ->
                ok = backup_transfer_media:reset_derivatives(Ctx),
                ok = backup_transfer_media:install(Files, Ctx),
                z_db:q(["DROP SCHEMA ", Old, " CASCADE"], [], Ctx, 60000),
                ok;
            {error, Reason} ->
                {rollback, Reason}
        end
    end, [noretry_on_deadlock], Context),
    case Result of
        ok -> ok;
        _ ->
            z_db_pool:unpause_connections(Context),
            z_db:q(["DROP SCHEMA IF EXISTS ", Staged, " CASCADE"], [], Context, 60000),
            case Result of
                {rollback, missing_named_storage} -> {error, missing_named_storage};
                {rollback, post_restore_failed} -> {error, post_restore_failed};
                _ -> {error, transfer_failed}
            end
    end.

%% A move continues the same site, including its tasks, mail and active
%% modules. Copy-only observers must not sanitize the incoming database.
prepare_transfer(Previous, #backup_post_restore{} = Event, C) ->
    prepare_copy(Previous, Event, C);
prepare_transfer(Previous, Mode, C) when Mode =:= move; Mode =:= move_keep_storage ->
    %% Site applications are tied to the installation. Keep the imported
    %% activation list for regular modules, even when site names differ.
    Source = z_context:get(backup_source_site, C),
    Destination = atom_to_binary(z_context:site(C)),
    case Source of
        Destination -> ok;
        _ when is_binary(Source), Source =/= <<>> ->
            z_db:q("update module set is_active=false where name=$1", [Source], C),
            z_db:q("insert into module(name,is_active) values($1,true)
                    on conflict(name) do update set is_active=true", [Destination], C)
    end,
    case Mode of
        move -> ok;
        move_keep_storage -> keep_storage(Previous, C)
    end.

%% The named locations and both defaults share one secret config row.
%% Check before claiming a move link, then again in the swap transaction.
-define(STORAGE_KEY, " where module='mod_filestore' and key='locations_secret'").

-spec has_named_storage(Context) -> boolean() when Context :: z:context().
has_named_storage(Context) ->
    named_storage(z_db:q1("select value from config" ?STORAGE_KEY, Context)).

keep_storage(Previous, C) ->
    Old = quote_schema(Previous),
    Json = z_db:q1(["select value from ", Old, ".config", ?STORAGE_KEY], C),
    case named_storage(Json) of
        true ->
            z_db:q("delete from config" ?STORAGE_KEY, C),
            1 = z_db:q(["insert into config (module,key,value,props,created,modified) ",
                        "select module,key,value,props,created,modified from ", Old, ".config", ?STORAGE_KEY], C),
            ok;
        false -> {error, missing_named_storage}
    end.

named_storage(Json) when is_binary(Json) ->
    try z_json:decode(Json) of
        #{<<"locations">> := Locations} when is_map(Locations), map_size(Locations) > 0 -> true;
        _ -> false
    catch error:_ -> false end;
named_storage(_) -> false.

%% @doc Restore destination state inside the schema swap transaction.
%% The search path must point to the incoming schema.
-doc false.
-spec prepare_copy(binary(), #backup_post_restore{}, z:context()) -> ok | {error, post_restore_failed}.
prepare_copy(<<"previous_", _/binary>> = Previous, #backup_post_restore{} = Event,
             #context{dbc = Conn} = Context) when is_pid(Conn) ->
    Old = quote_schema(Previous),
    z_db:q(["INSERT INTO config (module, key, value, props, created, modified) ",
            "SELECT module, key, value, props, created, modified FROM ", Old, ".config"], Context),
    %% Schema versions describe the imported tables. A destination-only module
    %% must install its schema on startup, so do not import its old version.
    z_db:q("UPDATE module SET is_active = false WHERE is_active", Context),
    z_db:q(["INSERT INTO module (name, is_active) SELECT name, true FROM ", Old,
            ".module WHERE is_active ON CONFLICT (name) DO UPDATE SET is_active = true"], Context),
    %% Discard any remote tasks even if the sender included them. Preserve
    %% local task ids so callbacks can still refer to the same jobs.
    z_db:q("TRUNCATE pivot_task_queue", Context),
    z_db:q(["INSERT INTO pivot_task_queue (id, module, function, key, due, props, error_count) ",
            "SELECT id, module, function, key, due, props, error_count FROM ", Old, ".pivot_task_queue"], Context),
    z_db:q("SELECT setval(pg_get_serial_sequence('pivot_task_queue','id'),
                   coalesce(max(id), 1), max(id) IS NOT NULL) FROM pivot_task_queue", Context),
    post_restore(Event, Context).

post_restore(Event, Context) ->
    try
        Results = z_notifier:map(Event, Context),
        true = lists:all(fun(R) -> R =:= ok orelse R =:= undefined end, Results),
        ok
    catch
        _:_ -> {error, post_restore_failed}
    end.

%% @doc Restore the newest backup from the backup files. This
%% is called after backups are downloaded.
%% After the database backup is restored, the site is restarted.
-spec restore_newest_backup(Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Reason :: nobackup | incomplete | term().
restore_newest_backup(Context) ->
    restore_newest_backup(?DEFAULT_RESTORE_OPTIONS, Context).

%% @doc Restore the newest backup from the backup files. This
%% is called after backups are downloaded.
%% After the database backup is restored, the site is restarted.
-spec restore_newest_backup(Options, Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Options :: [ restore_option() ],
    Reason :: nobackup | incomplete | term().
restore_newest_backup(Options, Context) ->
    BackupData = backup_create:read_admin_file(Context),
    case newest_backup(BackupData) of
        undefined ->
            {error, nobackup};
        Backup ->
            restore_backup(Backup, Options, Context)
    end.

%% @doc Restore a specific backup from the backup list.
%% After the database is restored, the site is restarted.
-spec restore_backup(Backup, Context) -> ok | {error, Reason} when
    Backup :: binary() | map() | undefined,
    Context :: z:context(),
    Reason :: unknown_backup | incomplete | term().
restore_backup(Backup, Context) ->
    restore_backup(Backup, ?DEFAULT_RESTORE_OPTIONS, Context).

%% @doc Restore a specific backup from the backup list.
%% After the database is restored, the site is restarted.
-spec restore_backup(Backup, Options, Context) -> ok | {error, Reason} when
    Backup :: binary() | map() | undefined,
    Options :: [ restore_option() ],
    Context :: z:context(),
    Reason :: unknown_backup | incomplete | term().
restore_backup(undefined, _Options, _Context) ->
    {error, unknown_backup};
restore_backup(Name, Options, Context) when is_binary(Name) ->
    BackupData = backup_create:read_admin_file(Context),
    restore_backup(maps:get(Name, BackupData, undefined), Options, Context);
restore_backup(Backup, Options, Context) when is_map(Backup) ->
    %% Read the configuration before taking database connections offline.
    try backup_recovery:password(Backup, Options, Context) of
        Password ->
            SafeOptions = proplists:delete(recovery_password, Options),
            restore_paused(Backup, Password, SafeOptions, Context)
    catch error:recovery_password_required -> {error, recovery_password_required} end.

restore_paused(Backup, Password, Options, Context) ->
    ok = z_db_pool:pause_connections(Context),
    Result = try
        restore_backup_do(Backup, Password, Options, Context)
    catch
        _:_ -> {error, restore_failed}
    end,
    case Result of
        ok ->
            ?LOG_NOTICE(#{
                in => zotonic_mod_backup,
                text => <<"Restored database, restarting site">>,
                result => ok,
                backup => maps:get(<<"database">>, Backup, undefined)
            }),
            % Restart site with new database (and config files)
            z_sites_manager:restart(z_context:site(Context));
        {error, Reason} = Error ->
            z_db_pool:unpause_connections(Context),
            ?LOG_ERROR(#{
                in => zotonic_mod_backup,
                text => <<"Restoring database failed">>,
                result => error,
                reason => Reason,
                backup => maps:get(<<"database">>, Backup, undefined)
            }),
            Error
    end.

restore_backup_do(Backup, Password, Options, Context) ->
    jobs:run(zotonic_singular_job, fun() ->
        case Backup of
            _ when is_map_key(<<"standby_directory">>, Backup); is_map_key(<<"media_rollback">>, Backup) ->
                restore_verified(Backup, Password, Options, Context);
            _ ->
                restore_selected(Backup, Options, Context)
        end
    end).

restore_selected(Backup, Options, Context) ->
    steps([
        {files, fun maybe_restore_files_backup/3},
        {database, fun maybe_restore_database_backup/3},
        {security, fun maybe_restore_security_backup/3},
        {config, fun maybe_restore_config_backup/3}
    ], Backup, Options, Context).

%% Validate requested backup components before removing any new media.
%% Decrypted files never outlive the recovery attempt.
restore_verified(Backup, Password, Options, Context) ->
    Media = case maps:get(<<"files">>, Backup, undefined) of
        Name when is_binary(Name), Name =/= <<>> -> [{<<"files">>, <<"files_hash">>, [files]}];
        _ -> []
    end,
    Parts = Media ++ [{<<"database">>, <<"database_hash">>, [database]},
             {<<"config_files">>, <<"config_files_hash">>, [config, security]}],
    Selected = [{Key, Hash} || {Key, Hash, Opts} <- Parts,
        lists:any(fun(Opt) -> proplists:get_bool(Opt, Options) end, Opts)],
    try
        with_verified_files(Selected, Backup, Password, Options, Context)
    catch
        _:_ -> {error, incomplete}
    end.

with_verified_files([], #{<<"media_rollback">> := Rollback} = Backup, Password, Options, Context) ->
    %% Preflight security conflicts before touching media or the database.
    case {proplists:get_bool(security, Options), maps:find(<<"security">>, Rollback)} of
        {true, {ok, Entries}} ->
            Path = filename:join(backup_create:dir(Context), maps:get(<<"config_files">>, Backup)),
            {ok, Archive} = erl_tar:extract(Path, [compressed, memory]),
            case backup_transfer_security:rollback(Entries, Archive, Context) of
                ok -> restore_safety(Backup, Password, proplists:delete(security, Options), Context);
                Error -> Error
            end;
        _ -> restore_safety(Backup, Password, Options, Context)
    end;
with_verified_files([], Backup, _, Options, Context) ->
    restore_selected(Backup, Options, Context);
with_verified_files([{Key, HashKey}|Rest], Backup, Password, Options, Context) ->
    File = backup_filestore:local_file(Backup, maps:get(Key, Backup)),
    Hash = maps:get(HashKey, Backup),
    Path = filename:join(backup_create:dir(Context), File),
    backup_file_crypto:with_plaintext(Path, Password, fun(Plain) ->
        {ok, Hash} = z_crypto:hex_sha2_file(Plain),
        Relative = filename:join(filename:dirname(File), filename:basename(Plain)),
        with_verified_files(Rest, Backup#{Key := Relative}, Password, Options, Context)
    end).

restore_safety(#{<<"media_rollback">> := Rollback} = Backup, Password, Options, Context) ->
    case proplists:get_bool(files, Options) andalso backup_transfer_media:rollback(Rollback, Password, Context) of
        {error, _} = Error -> Error;
        _ -> restore_selected(Backup, proplists:delete(files, Options), Context)
    end.

steps([], _Backup, _Options, _Context) ->
    ok;
steps([ {Opt, Func} | Steps ], Backup, Options, Context) ->
    case proplists:get_bool(Opt, Options) of
        true ->
            case Func(Backup, Options, Context) of
                ok -> steps(Steps, Backup, Options, Context);
                {error, _} = Error -> Error
            end;
        false ->
            steps(Steps, Backup, Options, Context)
    end.

%% @doc Unpack the security files into the zotonic security directory.
%% Overwrites existing files, does not delete files that are not in the archive.
maybe_restore_security_backup(#{ <<"config_files">> := ConfigFile }, _Options, Context) when is_binary(ConfigFile) ->
    case is_file_missing(ConfigFile, Context) of
        true ->
            ?LOG_ERROR(#{
                in => zotonic_mod_backup,
                text => <<"Config backup-file missing">>,
                result => error,
                reason => incomplete,
                files => ConfigFile
            }),
            {error, incomplete};
        false ->
            % Files are there - try to unpack
            BackupPath = filename:join(backup_create:dir(Context), ConfigFile),
            case maybe_decrypt_file(BackupPath, Context) of
                {ok, BackupDecrypted} ->
                    restore_security_backup(BackupDecrypted, Context);
                {error, _} = Error ->
                    Error
            end
    end;
maybe_restore_security_backup(_Backup, _Options, _Context) ->
    ok.

restore_security_backup(BackupDecrypted, Context) ->
    % List all files - save:
    %% - config-sitename/security/...
    % to the zotonic security dir.
    case erl_tar:extract(BackupDecrypted, [ compressed, memory ]) of
        {ok, Files} ->
            Site = z_context:site(Context),
            {ok, SecurityDir} = z_sites_config:security_dir(Site),
            Sitename = atom_to_list(Site),
            Prefix = "config-" ++ Sitename ++ "/security/",
            lists:foldl(fun
                (_, {error, _} = Error) -> Error;
                ({Filename, Content}, ok) ->
                    case string:prefix(Filename, Prefix) of
                        nomatch -> ok;
                        RelPath ->
                            AbsPath = filename:join(SecurityDir, RelPath),
                            case z_filelib:ensure_dir(AbsPath) of
                                ok -> file:write_file(AbsPath, Content);
                                Error -> Error
                            end
                    end
            end, ok, Files);
        {error, Reason} = Error ->
             ?LOG_ERROR(#{
                text => <<"Restore failed: cannot open config tar for security files">>,
                in => zotonic_mod_backup,
                result => error,
                reason => Reason,
                filename => BackupDecrypted
            }),
            Error
    end.



%% @doc Unpack the config files into the site priv and priv/config.d directory.
%% Overwrites existing files, does not delete files that are not in the archive.
maybe_restore_config_backup(#{ <<"config_files">> := ConfigFile }, _Options, Context) when is_binary(ConfigFile) ->
    case is_file_missing(ConfigFile, Context) of
        true ->
            ?LOG_ERROR(#{
                in => zotonic_mod_backup,
                text => <<"Config backup-file missing">>,
                result => error,
                reason => incomplete,
                files => ConfigFile
            }),
            {error, incomplete};
        false ->
            % Files are there - try to unpack
            BackupPath = filename:join(backup_create:dir(Context), ConfigFile),
            case maybe_decrypt_file(BackupPath, Context) of
                {ok, BackupDecrypted} ->
                    restore_config_backup(BackupDecrypted, Context);
                {error, _} = Error ->
                    Error
            end
    end;
maybe_restore_config_backup(_Backup, _Options, _Context) ->
    ok.

restore_config_backup(BackupDecrypted, Context) ->
    % List all files - save:
    % - config-sitename/config/priv/zotonic_site.ext
    % - config-sitename/config/config.d/...
    % to the site priv dir.
    case erl_tar:extract(BackupDecrypted, [ compressed, memory ]) of
        {ok, Files} ->
            Site = z_context:site(Context),
            case z_path:site_dir(Site) of
                {error, Reason} = Error ->
                     ?LOG_ERROR(#{
                        text => <<"Restore failed: no site_dir for site">>,
                        in => zotonic_mod_backup,
                        site => Site,
                        result => error,
                        reason => Reason,
                        filename => BackupDecrypted
                    }),
                    Error;
                SiteDir ->
                    PrivDir = filename:join([ SiteDir, "priv" ]),
                    Sitename = atom_to_list(Site),
                    ConfigFilePrefix = "config-" ++ Sitename ++ "/config/priv/zotonic_site.",
                    ConfigDPrefix = "config-" ++ Sitename ++ "/config/config.d/",
                    lists:foreach(
                        fun({Filename, Content}) ->
                            % Restore config.d
                            case string:prefix(Filename, ConfigDPrefix) of
                                nomatch ->
                                    ok;
                                RelPath ->
                                    % Write the file to the priv/config.d directory
                                    DAbsPath = filename:join([ PrivDir, "config.d", RelPath ]),
                                    ok = z_filelib:ensure_dir(DAbsPath),
                                    case file:write_file(DAbsPath, Content) of
                                        ok ->
                                            ok;
                                        {error, DReason} ->
                                            ?LOG_ERROR(#{
                                                text => <<"Restore partially failed: cannot write config.d file">>,
                                                in => zotonic_mod_backup,
                                                result => error,
                                                reason => DReason,
                                                filename => DAbsPath
                                            })
                                    end
                            end,
                            case string:prefix(Filename, ConfigFilePrefix) of
                                nomatch ->
                                    ok;
                                "in" ->
                                    % Skip "zotonic_site.config.in" files
                                    ok;
                                Extension ->
                                    % Write the file to the priv directory
                                    FAbsPath = filename:join([ PrivDir, "zotonic_site." ++ Extension ]),
                                    case file:write_file(FAbsPath, Content) of
                                        ok ->
                                            ok;
                                        {error, FReason} ->
                                            ?LOG_ERROR(#{
                                                text => <<"Restore partially failed: cannot write zotonic_site config file">>,
                                                in => zotonic_mod_backup,
                                                result => error,
                                                reason => FReason,
                                                filename => FAbsPath
                                            })
                                    end
                            end
                        end,
                        Files)
            end;
        {error, Reason} = Error ->
             ?LOG_ERROR(#{
                text => <<"Restore failed: cannot open config tar for config files">>,
                in => zotonic_mod_backup,
                result => error,
                reason => Reason,
                filename => BackupDecrypted
            }),
            Error
    end.


%% Regular and pre-transfer-link backups use a media archive.
maybe_restore_files_backup(#{ <<"files">> := BackupFile }, _Options, Context) when is_binary(BackupFile) ->
    case is_file_missing(BackupFile, Context) of
        true ->
            ?LOG_ERROR(#{
                in => zotonic_mod_backup,
                text => <<"Files backup-file missing">>,
                result => error,
                reason => incomplete,
                files => BackupFile
            }),
            {error, incomplete};
        false ->
            % Files are there - try to unpack
            BackupPath = filename:join(backup_create:dir(Context), BackupFile),
            case maybe_decrypt_file(BackupPath, Context) of
                {ok, BackupDecrypted} ->
                    restore_files_backup(BackupDecrypted, Context);
                {error, _} = Error ->
                    Error
            end
    end;
maybe_restore_files_backup(_Backup, _Options, _Context) ->
    ok.

restore_files_backup(BackupFile, Context) ->
    case backup_create:command_configuration() of
        {ok, #{ archive := Tar }} ->
            case ensure_archive_dir(Context) of
                {error, _} = Error ->
                    Error;
                ArchiveDir ->
                    Command = unicode:characters_to_list([
                        z_filelib:os_filename(Tar),
                        " -C ", z_filelib:os_filename(ArchiveDir),
                        " -x -z ",
                        " -f ", z_filelib:os_filename(BackupFile)
                    ]),
                    case z_exec:run(Command) of
                        {ok, <<>>} ->
                            ok;
                        {ok, Output} ->
                             ?LOG_ERROR(#{
                                text => <<"Restore failed: tar error">>,
                                in => zotonic_mod_backup,
                                result => error,
                                reason => tar,
                                output => Output,
                                command => unicode:characters_to_binary(Command)
                            }),
                            {error, files_archive};
                        {error, Reason} ->
                             ?LOG_ERROR(#{
                                text => <<"Restore failed: tar error">>,
                                in => zotonic_mod_backup,
                                result => error,
                                reason => Reason,
                                command => unicode:characters_to_binary(Command)
                            }),
                            {error, files_archive}
                    end
            end;
        {error, Reason} = Error ->
             ?LOG_ERROR(#{
                text => <<"Restore failed: tar command missing">>,
                in => zotonic_mod_backup,
                result => error,
                reason => Reason
            }),
            Error
    end.

ensure_archive_dir(Context) ->
    Dir = z_path:media_archive(Context),
    case z_filelib:ensure_dir(filename:join([Dir, ".empty"])) of
        ok -> Dir;
        {error, _} = Error -> Error
    end.

maybe_restore_database_backup(#{ <<"database">> := BackupFile }, _Options, Context) when is_binary(BackupFile) ->
    case is_file_missing(BackupFile, Context) of
        true ->
            ?LOG_ERROR(#{
                in => zotonic_mod_backup,
                text => <<"Database backup file missing">>,
                result => error,
                reason => incomplete,
                files => BackupFile
            }),
            {error, incomplete};
        false ->
            % Files are there - try to unpack
            BackupPath = filename:join(backup_create:dir(Context), BackupFile),
            case maybe_decrypt_file(BackupPath, Context) of
                {ok, BackupDecrypted} ->
                    restore_database_backup_file(BackupDecrypted, Context);
                {error, _} = Error ->
                    Error
            end
    end;
maybe_restore_database_backup(_Status, _Options, _Context) ->
    ok.

restore_database_backup_file(BackupDecrypted, Context) ->
    % 1. Check schema of the DB dump
    case fetch_sql_schema(BackupDecrypted) of
        {ok, BackupSchema} ->
            DbOpts = z_db_pool:get_database_options(Context),
            DbSchema = z_convert:to_binary(proplists:get_value(dbschema, DbOpts)),
            if
                DbSchema =:= BackupSchema ->
                    % 2. Pause all db activity
                    case z_db_pool:get_unpaused_connection(Context) of
                        {ok, ConnPid} ->
                            % 3. Rename the schema
                            Timeout = 60000,
                            TempSchema = <<DbSchema/binary, "_temp">>,
                            {ok, [], []} = z_db_pgsql:squery(
                                ConnPid,
                                iolist_to_binary([
                                    "DROP SCHEMA IF EXISTS \"", TempSchema, "\" CASCADE"
                                ]),
                                Timeout),
                            {ok, [], []} = z_db_pgsql:squery(
                                ConnPid,
                                iolist_to_binary([
                                    "ALTER SCHEMA \"", DbSchema, "\""
                                    "RENAME TO \"", TempSchema, "\""
                                ]),
                                30000),
                            % 4. Import the dump
                            case import_dump(BackupDecrypted, DbOpts, [], Context) of
                                ok ->
                                    % 5. Drop the tmp schema
                                    {ok, [], []} = z_db_pgsql:squery(
                                        ConnPid,
                                        iolist_to_binary([
                                            "DROP SCHEMA IF EXISTS \"", TempSchema, "\" CASCADE"
                                        ]),
                                        Timeout),
                                    ok;
                                {error, _} = Error ->
                                    % Recover previous schema
                                    {ok, [], []} = z_db_pgsql:squery(
                                        ConnPid,
                                        iolist_to_binary([
                                            "DROP SCHEMA IF EXISTS \"", DbSchema, "\" CASCADE"
                                        ]),
                                        Timeout),
                                    {ok, [], []} = z_db_pgsql:squery(
                                        ConnPid,
                                        iolist_to_binary([
                                            "ALTER SCHEMA \"", TempSchema, "\""
                                            "RENAME TO \"", DbSchema, "\""
                                        ]),
                                        30000),
                                    Error
                            end;
                        {error, _} = Error ->
                            Error
                    end;
                true ->
                    {error, schema_mismatch}
            end;
        {error, _} = Error ->
            Error
    end.

%% pg_dump uses the original schema name throughout. Rename it only inside
%% psql's transaction and restore the original name before making it visible.
transfer_options(Live, Staged, Old) ->
    Rename = iolist_to_binary(rename_schema(Live, Old)),
    Stage = iolist_to_binary([rename_schema(Live, Staged), "; ", rename_schema(Old, Live)]),
    [" -1 -v ON_ERROR_STOP=1 -c ", z_filelib:os_filename(Rename),
     " -f - -c ", z_filelib:os_filename(Stage)].

rename_schema(From, To) ->
    ["ALTER SCHEMA ", From, " RENAME TO ", To].

quote_schema(Name) ->
    Quoted = binary:replace(Name, <<"\"">>, <<"\"\"">>, [global]),
    <<$", Quoted/binary, $">>.

import_dump(Filename, DbOpts, Options, Context) ->
    Host = z_db_pgsql:normalize_host(proplists:get_value(dbhost, DbOpts)),
    Port = proplists:get_value(dbport, DbOpts),
    User = proplists:get_value(dbuser, DbOpts),
    Database = proplists:get_value(dbdatabase, DbOpts),
    {ok, PgPass} = backup_create:pg_passfile(DbOpts, Context),
    Cmd = unicode:characters_to_list([
        " ",
        "gunzip -c ", z_filelib:os_filename(Filename), " | ",
        "PGPASSFILE=", z_filelib:os_filename(PgPass), " ",
        "psql -q -X ", Options,
            " -h ", z_filelib:os_filename(Host),
            " -p ", z_convert:to_list(Port),
            " -U ", z_filelib:os_filename(User),
            " -w ",
            z_filelib:os_filename(Database)
    ]),
    case z_exec:run(Cmd) of
        {ok, _} ->
            ok;
        {error, _} = Error ->
            Error
    end.

fetch_sql_schema(Filename) ->
    case file:open(Filename, [ read, raw, binary ]) of
        {ok, Fd} ->
            case file:read(Fd, 5000) of
                {ok, Compressed} ->
                    file:close(Fd),
                    case partial_unzip(Compressed, 10000) of
                        {ok, Data} ->
                            case re:run(Data, <<"CREATE SCHEMA \"(.*?)\"">>, [{capture, all_but_first, binary}]) of
                                {match, [Schema]} ->
                                    {ok, Schema};
                                nomatch ->
                                    {error, no_schema}
                            end;
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    file:close(Fd),
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

partial_unzip(Compressed, MaxLength) ->
    Z = zlib:open(),
    zlib:inflateInit(Z, 16 + 15),
    try
        Uncompressed = unzip_loop(Z, <<>>, zlib:safeInflate(Z, Compressed), MaxLength),
        {ok, Uncompressed}
    catch
        _:_ ->
            {error, gunzip}
    after
        zlib:close(Z)
    end.

unzip_loop(_Z, Acc, _, MaxLength) when size(Acc) >= MaxLength ->
    Acc;
unzip_loop(Z, Acc, {continue, Output}, MaxLength) ->
    Out1 = iolist_to_binary(Output),
    Acc1 = <<Acc/binary, Out1/binary>>,
    Next = try
        zlib:safeInflate(Z, [])
    catch
        _:_ ->
            {finished, <<>>}
    end,
    unzip_loop(Z, Acc1, Next, MaxLength);
unzip_loop(_Z, Acc, {finished, Output}, _MaxLength) ->
    Out1 = iolist_to_binary(Output),
    <<Acc/binary, Out1/binary>>.

newest_backup(BackupStatus) ->
    {Newest, _} = maps:fold(
        fun
            (_, #{<<"media_rollback">> := _}, Acc) -> Acc;
            (_Name, #{ <<"timestamp">> := Tm } = Status, {_, Newest}) when Tm > Newest ->
                {Status, Tm};
            (_Name, _, Acc) ->
                Acc
        end,
        {undefined, 0},
        BackupStatus),
    Newest.

maybe_decrypt_file(Filename, Context) ->
    case backup_file_crypto:is_encrypted(Filename) of
        true ->
            Password = backup_config:encrypt_password(Context),
            backup_file_crypto:password_decrypt(Filename, Password);
        false ->
            {ok, Filename}
    end.

%% @doc Check if a file is missing from the backup directory.
is_file_missing(undefined, _Context) ->
    false;
is_file_missing(<<>>, _Context) ->
    false;
is_file_missing(Filename, Context) ->
    LocalFile = filename:join(backup_create:dir(Context), Filename),
    (not filelib:is_regular(LocalFile)) orelse filelib:file_size(LocalFile) =:= 0.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

newest_excludes_safety_test() ->
    Regular = #{<<"timestamp">> => 1},
    Safety = #{<<"timestamp">> => 2, <<"media_rollback">> => #{}},
    ?assertEqual(Regular, newest_backup(#{backup => Regular, safety => Safety})),
    ?assertEqual(undefined, newest_backup(#{safety => Safety})).
-endif.
