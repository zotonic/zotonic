%% @doc Download-only policy is additive and applies before provider writes.
-module(filestore_read_only_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

backup_post_restore_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Context = z_context:new(zotonic_site_testsandbox),
    ?assertEqual({rollback, checked}, z_db:transaction(fun check_restore/1, Context)).

check_restore(C) ->
    Copy = fun(From, To) ->
        Event = #backup_post_restore{source_environment = From, destination_environment = To},
        ok = mod_filestore:observe_backup_post_restore(Event, C),
        z_db:q1("select value from config where module = 'mod_filestore' and key = 'is_read_only'", C)
    end,
    z_db:q("delete from config where module = 'mod_filestore' and key = 'is_read_only'", C),
    Path = [<<"read_only_after_restore">>],
    ?assertEqual({error, eacces}, m_filestore:m_get(Path, undefined, C)),
    ok = m_config:delete(mod_filestore, read_only_after_restore, C),
    ?assertEqual({ok, {false, []}}, m_filestore:m_get(Path, undefined, z_acl:sudo(C))),
    ?assertEqual(undefined, Copy(production, production)),
    ?assertEqual(undefined, Copy(acceptance, test)),
    ?assertEqual(<<"true">>, Copy(production, acceptance)),
    ?assertEqual({ok, {true, []}}, m_filestore:m_get(Path, undefined, z_acl:sudo(C))),
    ?assertEqual(<<"true">>, Copy(acceptance, production)),
    lists:foreach(fun(Env) ->
        ok = m_config:set_value(mod_filestore, is_read_only, false, C),
        ?assertEqual(<<"true">>, Copy(production, Env))
    end, [development, test, education, backup]),
    {rollback, checked}.

configuration_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    Saved = application:get_env(zotonic_mod_filestore, is_read_only),
    meck:new(m_site, [passthrough, no_link]),
    meck:new(m_config, [passthrough, no_link]),
    try
        application:unset_env(zotonic_mod_filestore, is_read_only),
        meck:expect(m_site, get, fun(mod_filestore, is_read_only, _) -> undefined end),
        meck:expect(m_config, get_value, fun(mod_filestore, _, _) -> undefined end),
        ?assertNot(filestore_config:is_read_only(Context)),
        application:set_env(zotonic_mod_filestore, is_read_only, true),
        meck:expect(m_config, get_value, fun(mod_filestore, _, _) -> false end),
        ?assert(filestore_config:is_read_only(Context)),
        application:set_env(zotonic_mod_filestore, is_read_only, false),
        meck:expect(m_site, get, fun(mod_filestore, is_read_only, _) -> true end),
        ?assert(filestore_config:is_read_only(Context)),
        meck:expect(m_site, get, fun(mod_filestore, is_read_only, _) -> false end),
        meck:expect(m_config, get_value, fun(mod_filestore, _, _) -> <<"true">> end),
        ?assert(filestore_config:is_read_only(Context)),
        ?assertNot(filestore_config:is_upload_enabled(Context)),
        ?assertEqual(<<"false">>, filestore_config:delete_interval(Context))
    after
        meck:unload(m_site),
        meck:unload(m_config),
        restore_env(Saved)
    end.

writes_blocked_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    Saved = application:get_env(zotonic_mod_filestore, is_read_only),
    try
        application:set_env(zotonic_mod_filestore, is_read_only, true),
        ?assertEqual({error, read_only}, filestore_request:upload(<<"missing">>, <<"remote">>, <<"text/plain">>, Context)),
        ?assertEqual({error, read_only}, filestore_request:delete(<<"remote">>, Context)),
        ?assertEqual({error, read_only}, filestore_admin:testcred(Context)),
        ?assertEqual({error, read_only}, mod_filestore:observe_filestore(
            #filestore{action=upload, path= <<"missing">>, mime= <<"text/plain">>}, Context)),
        ?assertEqual({error, read_only}, filestore_uploader:upload_job(
            1, <<"missing">>, {error, enoent}, #{}, Context)),
        lists:foreach(fun(Action) ->
            ?assertEqual({error, read_only}, mod_filestore:observe_filestore(
                #filestore{action=Action, path= <<"archive/legacy">>,
                    target_path= <<"archive/cafs/sha256/target">>}, Context))
        end, [cafs_adopt, cafs_retire]),
        lists:foreach(fun(Service) ->
            Cred = #filestore_credentials{
                service = Service,
                service_url = <<"remote">>,
                location = <<"remote/file">>,
                credentials = #{is_read_only => true}
            },
            ?assertEqual({error, read_only}, filestore_request:do_upload(Cred, {data, <<"test">>}, <<"text/plain">>)),
            ?assertEqual({error, read_only}, filestore_request:do_delete(Cred))
        end, [<<"s3">>, <<"ftp">>, <<"webdav">>])
    after
        restore_env(Saved)
    end.

downloads_allowed_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    Saved = application:get_env(zotonic_mod_filestore, is_read_only),
    Modules = [z_notifier, s3filez, ftpfilez, webdavfilez],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    Filename = filename:join("/tmp", "filestore-readonly-" ++ binary_to_list(z_ids:id())),
    try
        application:set_env(zotonic_mod_filestore, is_read_only, true),
        lists:foreach(fun({Service, Mod}) ->
            meck:expect(z_notifier, first, fun(#filestore_credentials_lookup{}, _) ->
                {ok, #filestore_credentials{
                    service = Service,
                    service_url = <<"remote">>,
                    location = <<"remote/file">>,
                    credentials = #{is_read_only => true}
                }}
            end),
            meck:expect(Mod, stream, fun(_, _, {M, F, A}) ->
                apply(M, F, A ++ [stream_start]),
                apply(M, F, A ++ [<<"downloaded">>]),
                apply(M, F, A ++ [eof]),
                ok
            end),
            ?assertEqual(ok, filestore_request:download(Filename, <<"remote">>, Context)),
            ?assertEqual({ok, <<"downloaded">>}, file:read_file(Filename))
        end, [{<<"s3">>, s3filez}, {<<"ftp">>, ftpfilez}, {<<"webdav">>, webdavfilez}])
    after
        file:delete(Filename),
        lists:foreach(fun meck:unload/1, Modules),
        restore_env(Saved)
    end.

restore_env(undefined) -> application:unset_env(zotonic_mod_filestore, is_read_only);
restore_env({ok, Value}) -> application:set_env(zotonic_mod_filestore, is_read_only, Value).

named_restore_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),
    try
        ?assertEqual({rollback, checked}, z_db:transaction(fun check_named_restore/1, C))
    after
        z_depcache:flush(config, C)
    end.

check_named_restore(C) ->
    Shared = #{<<"service">> => <<"s3">>, <<"url">> => <<"https://bucket.example/Media">>,
               <<"key">> => <<"own-key">>, <<"secret">> => <<"own-secret">>, <<"region">> => <<"eu">>,
               <<"read">> => true, <<"upload">> => true, <<"delete">> => true},
    Local = Shared#{<<"url">> := <<"https://bucket.example/Media-test">>},
    Backup = Local#{<<"url">> := <<"https://bucket.example/backups">>, <<"delete">> := false},
    Locations = #{<<"external">> => Shared, <<"production">> => Local, <<"private">> => Backup},
    Settings = #{<<"locations">> => Locations, <<"media">> => <<"production">>, <<"backup">> => <<"private">>},
    ok = m_config:set_value(mod_filestore, locations_secret, z_json:encode(Settings), C),
    ok = m_config:set_value(mod_filestore, is_read_only, false, C),
    Root = #{<<"service">> => <<"s3">>, <<"url">> => <<"https://BUCKET.example:443/Media/">>},
    Copy = fun(From, To, Roots) ->
        Event = #backup_post_restore{source_environment = From, destination_environment = To},
        Context = z_context:set(backup_source_filestore_locations, Roots, C),
        ok = mod_filestore:observe_backup_post_restore(Event, Context),
        z_json:decode(m_filestore:restore_locations(C))
    end,
    ReadOnly = fun() ->
        z_db:q1("select value from config where module='mod_filestore' and key='is_read_only'", C)
    end,
    ?assertEqual(Settings, Copy(production, production, [Root])),
    ?assertEqual(Settings, Copy(acceptance, production, [Root])),
    Protected = Shared#{<<"upload">> := false, <<"delete">> := false, <<"protected">> => true},
    Expected = Settings#{<<"locations">> := Locations#{<<"external">> := Protected}},
    ?assertEqual(Expected, Copy(production, acceptance, [Root])),
    ?assertEqual(<<"false">>, ReadOnly()),
    ok = m_config:set_value(mod_filestore, is_read_only, true, C),
    ?assertEqual(Expected, Copy(production, development, [Root])),
    ?assertEqual(<<"true">>, ReadOnly()),
    lists:foreach(fun(Roots) ->
        ok = m_config:set_value(mod_filestore, is_read_only, false, C),
        ?assertEqual(Expected, Copy(production, acceptance, Roots)),
        ?assertEqual(<<"true">>, ReadOnly())
    end, [undefined, [], [Root, #{}], [Root#{<<"url">> := <<"https://bucket.example/Media/sub">>}],
          [Root#{<<"url">> := <<"https://user@bucket.example/Media">>}]]),
    {rollback, checked}.
