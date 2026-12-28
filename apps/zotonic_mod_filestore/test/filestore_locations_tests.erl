%% @doc Named roots must keep old objects accessible across default changes.
-module(filestore_locations_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

boundary_test() ->
    Root = <<"https://bucket/media">>,
    ?assert(filestore_locations:matches(Root, <<"https://bucket/media/a%20b">>)),
    ?assertNot(filestore_locations:matches(Root, <<"https://bucket/media-old/x">>)),
    ?assertNot(filestore_locations:matches(Root, <<"https://bucket/media/%2e%2e/x">>)).

locations_test() -> with_config(fun check_locations/1).
location_test_button_test() -> with_config(fun check_location_test/1).
unsaved_connection_test() -> with_config(fun check_unsaved_connection/1).

with_config(Check) ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    T = ets:new(config, [public]),
    ets:insert(T, [{service, <<"s3">>}, {s3url, <<"https://bucket/old">>}, {s3key, <<"key">>},
                   {s3secret, <<"secret">>}, {is_upload_enabled, true}]),
    meck:new(m_config, [passthrough, no_link]),
    try
        meck:expect(m_config, get_value, fun
            (mod_filestore, K, _) -> ets:lookup_element(T, K, 2, undefined);
            (M, K, Context) -> meck:passthrough([M, K, Context])
        end),
        meck:expect(m_config, set_value, fun
            (mod_filestore, K, V, _) -> true = ets:insert(T, {K, V}), ok;
            (M, K, V, Context) -> meck:passthrough([M, K, V, Context])
        end),
        Check(C)
    after
        meck:unload(m_config),
        ets:delete(T)
    end.

check_locations(C) ->
    Media = <<"archive/image.jpg">>,
    Backup = <<"backup/backup.json">>,
    Legacy = filestore_locations:for_path(Media, C),
    ?assertMatch(#filestore_credentials{service_url = <<"https://bucket/old">>}, Legacy),
    ?assertEqual(Legacy, filestore_locations:for_path(Backup, C)),
    Photo = <<"photos">>,
    Copy = <<"copies">>,
    Root = <<"https://bucket/photos">>,
    A = #{<<"key">> => <<"private-key">>, <<"secret">> => <<"private-secret">>,
          <<"url">> => Root, <<"read">> => true, <<"upload">> => true},
    B = A#{<<"url">> := <<"davs://example.org/copies">>, <<"upload">> := false},
    ?assertEqual({error, invalid_location}, filestore_locations:update(Photo, A, C)),
    ok = filestore_locations:insert(Photo, A, C),
    ok = filestore_locations:insert(Copy, B, C),
    ?assertNot(filestore_locations:valid_legacy_root(<<"https://BUCKET:443/photos">>, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:insert(<<"alias">>,
        B#{<<"url">> := <<"webdavs://EXAMPLE.org:443/%63opies/sub">>}, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:insert(Photo, A, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:insert(<<"bad">>,
        A#{<<"url">> := <<Root/binary, "/sub">>}, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:defaults(Photo, <<"unknown">>, C)),
    ?assertEqual(undefined, filestore_locations:manifest(C)),
    ok = filestore_locations:defaults(Photo, Copy, C),
    Manifest = mod_filestore:observe_backup_filestore_locations(backup_filestore_locations, C),
    ?assert(lists:member(#{<<"service">> => <<"s3">>, <<"url">> => Root}, Manifest)),
    ?assert(lists:all(fun(M) -> lists:sort(maps:keys(M)) =:= [<<"service">>, <<"url">>] end, Manifest)),
    ?assertEqual(nomatch, binary:match(z_json:encode(Manifest), <<"private-">>)),
    ?assertEqual({error, in_use}, filestore_locations:remove(Photo, C)),
    ?assertMatch(#filestore_credentials{service_url = Root, credentials = #{allow_delete := false}},
                 filestore_locations:for_path(Media, C)),
    ?assertMatch(#filestore_credentials{service = <<"webdav">>, credentials = #{is_read_only := true}},
                 filestore_locations:for_path(Backup, C)),
    ?assertEqual({error, read_only}, filestore_request:do_delete(filestore_locations:for_path(Media, C))),
    ?assertEqual({error, read_only}, filestore_request:do_upload(
        filestore_locations:for_path(Backup, C), {data, <<"bytes">>}, <<"application/octet-stream">>)),
    ?assert(filestore_config:is_upload_enabled(C)),
    ok = filestore_locations:defaults(<<"local">>, Photo, C),
    ?assertNot(filestore_config:is_upload_enabled(C)),
    ?assertEqual(undefined, filestore_locations:for_path(Media, C)),
    Url = <<Root/binary, "/", Media/binary>>,
    ?assertEqual(undefined, filestore_locations:for_url(<<"ftp">>, Url, C)),
    ?assertEqual(Legacy, filestore_locations:for_url(<<"s3">>, <<"https://bucket/old/a">>, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:update(Photo,
        A#{<<"url">> := <<"https://bucket/other">>}, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:update(Photo, A#{<<"secret">> := <<>>}, C)),
    Updated = A#{<<"read">> := false, <<"secret">> := <<"private-updated">>},
    ok = filestore_locations:update(Photo, Updated, C),
    Path = [<<"location_credentials">>, Photo],
    ?assertEqual({error, eacces}, m_filestore:m_get(Path, undefined, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual({ok, {maps:with([<<"key">>, <<"secret">>], Updated), []}},
                 m_filestore:m_get(Path, undefined, C)),
    ?assertMatch(#filestore_credentials{credentials = #{allow_read := false, password := <<"private-updated">>}},
                 filestore_locations:for_url(<<"s3">>, Url, C)),
    ?assertEqual({error, eacces}, filestore_request:do_download(
        filestore_locations:for_url(<<"s3">>, Url, C), <<"unused">>)),
    ?assertEqual(nomatch, binary:match(z_json:encode(filestore_locations:overview(C)), <<"private-">>)),
    ok = m_config:set_value(mod_filestore, is_read_only, true, C),
    ?assertMatch(#filestore_credentials{credentials = #{is_read_only := true}},
                 filestore_locations:for_path(Backup, C)).

media_destination_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    App = zotonic_mod_filestore,
    Saved = [{K, application:get_env(App, K)} || K <- [is_upload_enabled, is_config_locked]],
    try
        application:set_env(App, is_config_locked, false),
        application:unset_env(App, is_upload_enabled),
        z_test_support:with_config_transaction(fun check_media_destination/1, C)
    after
        lists:foreach(fun
            ({K, undefined}) -> application:unset_env(App, K);
            ({K, {ok, V}}) -> application:set_env(App, K, V)
        end, Saved)
    end.

check_media_destination(C) ->
    App = zotonic_mod_filestore,
    Media = <<"archive/image.jpg">>,
    Backup = <<"backup/backup.json">>,
    Root = <<"https://bucket/legacy">>,
    Name = <<"photos">>,
    Set = fun(K, V) -> ok = m_config:set_value(mod_filestore, K, V, C) end,
    ok = m_config:delete(mod_filestore, locations_secret, C),
    Set(is_read_only, false),
    Set(service, <<"s3">>),
    Set(s3url, Root),
    Set(s3key, <<"key">>),
    Set(s3secret, <<"secret">>),
    Set(is_upload_enabled, true),
    Legacy = filestore_locations:for_path(Media, C),
    ?assertMatch(#filestore_credentials{service_url = Root}, Legacy),
    ?assert(filestore_config:is_upload_enabled(C)),
    Set(is_upload_enabled, false),
    ?assertMatch(#{<<"media">> := <<"local">>, <<"backup">> := <<"legacy">>},
                 filestore_locations:overview(C)),
    ?assertEqual(undefined, filestore_locations:for_path(Media, C)),
    ?assertEqual(Legacy, filestore_locations:for_path(Backup, C)),
    ?assertEqual(Legacy, filestore_locations:for_url(<<"s3">>, <<Root/binary, "/a">>, C)),

    %% Old named defaults also had a separate upload checkbox.
    Location = #{<<"service">> => <<"s3">>, <<"url">> => <<"https://bucket/photos">>,
                 <<"key">> => <<"key">>, <<"secret">> => <<"secret">>, <<"region">> => <<>>,
                 <<"read">> => true, <<"upload">> => true, <<"delete">> => false},
    Old = #{<<"locations">> => #{Name => Location}, <<"media">> => Name, <<"backup">> => Name},
    Set(locations_secret, z_json:encode(Old)),
    ?assertNot(filestore_config:is_upload_enabled(C)),
    ?assertMatch(#{<<"media">> := <<"local">>, <<"backup">> := Name}, filestore_locations:overview(C)),
    ok = filestore_locations:defaults(Name, Name, C),
    ?assert(filestore_config:is_upload_enabled(C)),
    BackupCred = filestore_locations:for_path(Backup, C),
    ?assertMatch(#filestore_credentials{credentials = #{allow_upload := true}}, BackupCred),

    %% A global pause preserves the selection and only affects media.
    Set(is_upload_enabled, true),
    application:set_env(App, is_upload_enabled, false),
    ?assertMatch(#{<<"media">> := Name, <<"upload_enabled">> := false,
                   <<"upload_disabled_globally">> := true}, filestore_locations:overview(C)),
    ?assertMatch(#filestore_credentials{credentials = #{allow_upload := false}},
                 filestore_locations:for_path(Media, C)),
    ?assertEqual(BackupCred, filestore_locations:for_path(Backup, C)),
    ?assertEqual({error, read_only}, mod_filestore:observe_filestore(
        #filestore{action = upload, path = Media, mime = <<"image/jpeg">>}, C)),
    ok = filestore_locations:defaults(<<"legacy">>, Name, C),
    ?assertNot(filestore_config:is_upload_enabled(C)),
    ?assertMatch(#filestore_credentials{credentials = #{allow_upload := false}},
                 filestore_locations:for_path(Media, C)),
    application:set_env(App, is_config_locked, true),
    ?assertNot(filestore_config:is_upload_enabled(C)),
    application:set_env(App, is_config_locked, false),
    application:set_env(App, is_upload_enabled, true),
    ?assert(filestore_config:is_upload_enabled(C)),
    ?assertEqual(Legacy, filestore_locations:for_path(Media, C)),
    ok = filestore_locations:defaults(<<"local">>, Name, C),
    ?assertNot(filestore_config:is_upload_enabled(C)),
    ?assertEqual(BackupCred, filestore_locations:for_path(Backup, C)).

convert_legacy_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    App = zotonic_mod_filestore,
    Saved = [{K, application:get_env(App, K)} || K <- [is_config_locked, is_local_keep | filestore_config:legacy_keys()]],
    try
        application:set_env(App, service, "s3"),
        application:set_env(App, s3url, ""),
        application:set_env(App, is_config_locked, true),
        ?assertEqual({error, eacces}, m_filestore:m_get([<<"location_credentials">>, <<"store">>], undefined, C)),
        ?assertEqual({error, eacces}, filestore_locations:convert_legacy(<<"store">>, C)),
        application:set_env(App, is_config_locked, false),
        application:set_env(App, s3url, "https://bucket/global"),
        ?assertEqual({error, external_config}, filestore_locations:convert_legacy(<<"store">>, C)),
        application:set_env(App, s3url, ""),
        z_test_support:with_config_transaction(fun check_conversion/1, C),
        z_test_support:with_config_transaction(fun check_override_conversion/1, C)
    after
        lists:foreach(fun
            ({K, undefined}) -> application:unset_env(App, K);
            ({K, {ok, V}}) -> application:set_env(App, K, V)
        end, Saved)
    end.

check_override_conversion(C) ->
    App = zotonic_mod_filestore,
    Name = <<"sitefiles">>,
    Root = <<"https://bucket/site">>,
    Global = <<"ftps://server/{{site}}">>,
    lists:foreach(fun({K, V}) -> application:set_env(App, K, V) end, [
        {service, <<"ftp">>}, {s3url, Global}, {s3key, <<"server-key">>},
        {s3secret, <<"server-secret">>}, {s3region, <<"eu-west-1">>}, {is_local_keep, true}
    ]),
    #filestore_credentials{service_url = ServerUrl} = filestore_locations:by_name(<<"legacy">>, C),
    Set = fun(K, V) -> ok = m_config:set_value(mod_filestore, K, V, C) end,
    Set(service, <<"s3">>),
    Set(s3url, Root),
    Set(s3key, <<"site-key">>),
    Set(s3region, <<>>),
    ?assertMatch(#{<<"legacy_external">> := true}, filestore_locations:overview(C)),
    ?assertEqual({error, external_config}, filestore_locations:convert_legacy(Name, C)),
    Set(s3secret, <<"site-secret">>),
    ?assertMatch(#{<<"legacy_external">> := false}, filestore_locations:overview(C)),
    ok = filestore_locations:defaults(<<"legacy">>, <<"legacy">>, C),
    ok = filestore_locations:convert_legacy(Name, C),
    ?assertMatch(#{<<"media">> := Name, <<"backup">> := Name}, filestore_locations:settings(C)),
    #filestore_credentials{service_url = Root, credentials = Cred} =
        filestore_locations:for_path(<<"archive/a">>, C),
    ?assertMatch(#{username := <<"site-key">>, password := <<"site-secret">>}, Cred),
    ?assertNot(maps:is_key(region, Cred)),
    ?assertEqual(undefined, filestore_locations:by_name(<<"legacy">>, C)),
    ?assertEqual(undefined, filestore_locations:for_url(<<"ftp">>, ServerUrl, C)),
    ?assertEqual(<<>>, filestore_config:s3key(C)),
    ?assertEqual(<<>>, filestore_config:s3secret(C)),
    ?assertEqual(<<>>, filestore_config:s3region(C)),
    ?assert(filestore_config:is_local_keep(C)),
    application:set_env(App, is_config_locked, true),
    ?assertEqual(ServerUrl, filestore_config:s3url(C)),
    application:set_env(App, is_config_locked, false),
    application:set_env(App, s3url, <<"ftps://new-server/{{site}}">>),
    ok = filestore_locations:defaults(<<"local">>, Name, C),
    ?assertEqual(<<>>, filestore_config:s3url(C)),
    Set(service, <<"ftp">>),
    Set(s3url, <<"ftps://another/site">>),
    ?assertEqual(undefined, filestore_locations:by_name(<<"legacy">>, C)),
    Set(s3key, <<"new-key">>),
    Set(s3secret, <<"new-secret">>),
    ?assertMatch(#filestore_credentials{service_url = <<"ftps://another/site">>},
                 filestore_locations:by_name(<<"legacy">>, C)).

check_conversion(C) ->
    Name = <<"production">>,
    Root = <<"https://bucket/old">>,
    Backup = <<"backup/backup.json">>,
    Set = fun(K, V) -> ok = m_config:set_value(mod_filestore, K, V, C) end,
    Set(service, <<"s3">>),
    Set(s3url, Root),
    Set(s3key, <<"key">>),
    Set(s3secret, <<"secret">>),
    Set(s3region, <<"eu-west-1">>),
    Set(is_read_only, true),
    ok = filestore_locations:defaults(<<"local">>, <<"legacy">>, C),
    lists:foreach(fun(N) ->
        ?assertEqual({error, invalid_location}, filestore_locations:convert_legacy(N, C))
    end, [<<"local">>, <<"legacy">>, <<"Bad Name">>]),
    ?assertEqual(Root, filestore_config:s3url(C)),
    ok = filestore_locations:convert_legacy(Name, C),
    ?assertEqual(undefined, filestore_locations:by_name(<<"legacy">>, C)),
    ?assertEqual(undefined, filestore_locations:for_path(<<"archive/a">>, C)),
    ?assertEqual({error, incomplete_legacy}, filestore_locations:convert_legacy(Name, C)),
    #filestore_credentials{credentials = Cred} = Location =
        filestore_locations:for_url(<<"s3">>, <<Root/binary, "/archive/a">>, C),
    ?assertEqual(Location, filestore_locations:for_path(Backup, C)),
    ?assertMatch(#{username := <<"key">>, password := <<"secret">>, region := <<"eu-west-1">>,
                   signature_version := v4, allow_read := true, allow_upload := false,
                   allow_delete := false, is_read_only := true}, Cred),
    ?assertNot(maps:is_key(backup_location, Cred)),
    ?assertEqual(nomatch, binary:match(z_json:encode(filestore_locations:overview(C)), <<"secret">>)),
    Set(is_read_only, false),
    Set(s3url, <<"https://bucket/other">>),
    Set(s3key, <<"another">>),
    Set(s3secret, <<"different">>),
    ok = filestore_locations:defaults(<<"legacy">>, <<"legacy">>, C),
    ?assertEqual({error, invalid_location}, filestore_locations:convert_legacy(Name, C)),
    #filestore_credentials{credentials = #{backup_location := Id}} = filestore_locations:for_path(Backup, C),
    ok = filestore_locations:convert_legacy(<<"other">>, C),
    ?assertMatch(#{<<"media">> := <<"other">>, <<"backup">> := <<"other">>}, filestore_locations:settings(C)),
    ?assertMatch(#filestore_credentials{credentials = #{backup_location := Id, allow_upload := true}},
                 filestore_locations:for_path(Backup, C)).

check_location_test(C) ->
    Name = <<"probe">>,
    Input = #{<<"key">> => <<"probe-key">>, <<"secret">> => <<"secret">>,
              <<"url">> => <<"https://bucket/probe">>, <<"read">> => true,
              <<"upload">> => true, <<"delete">> => true},
    Root = maps:get(<<"url">>, Input),
    Test = fun() -> filestore_admin:test_location(Name, undefined, C) end,
    Confirm = fun() -> filestore_admin:test_location(Name, Root, C) end,
    ?assertEqual({error, filestore_unconfigured}, Test()),
    ok = filestore_locations:insert(Name, Input, C),
    meck:new(s3filez, [no_link]),
    try
        ?assertEqual({error, eacces}, filestore_admin:test_location(Name, Root, z_context:new(zotonic_site_testsandbox))),
        ok = m_config:set_value(mod_filestore, is_read_only, true, C),
        ?assertEqual({error, eacces}, Confirm()),
        ok = m_config:set_value(mod_filestore, is_read_only, false, C),
        lists:foreach(fun(Permission) ->
            ok = filestore_locations:update(Name, Input#{Permission := false}, C),
            ?assertEqual({confirm, Root}, Test())
        end, [<<"read">>, <<"upload">>, <<"delete">>]),
        ?assertEqual({error, filestore_unconfigured}, filestore_admin:test_location(Name, <<"https://bucket/old">>, C)),
        ?assertEqual([], meck:history(s3filez)),
        meck:expect(s3filez, put, fun(#{username := <<"probe-key">>}, Url, {data, Data}) ->
            <<"https://bucket/probe/-zotonic-filestore-test-file-", _, _/binary>> = Url,
            put(probe_object, {Url, Data}),
            ok
        end),
        mock_probe_read_delete(),
        ?assertEqual(ok, Confirm()),
        ?assertEqual(undefined, get(probe_object)),
        ?assertEqual({confirm, Root}, Test()),
        ok = filestore_locations:update(Name, Input, C),
        ?assertEqual(ok, Test()),
        ?assertEqual(undefined, get(probe_object)),
        meck:expect(s3filez, get, fun(_, _) -> {ok, <<"text/plain">>, <<"wrong">>} end),
        ?assertEqual({error, read}, Test()),
        ?assertEqual(undefined, get(probe_object)),
        meck:expect(s3filez, get, fun(_, _) -> meck:exception(error, timeout) end),
        ?assertEqual({error, read}, Test()),
        ?assertEqual(undefined, get(probe_object)),
        meck:expect(s3filez, delete, fun(_, _) -> {error, denied} end),
        ?assertEqual({error, delete}, Test()),
        meck:expect(s3filez, put, fun(_, _, _) -> {error, enoent} end),
        ?assertEqual({error, {upload, enoent}}, Test()),
        ?assertEqual(5, meck:num_calls(s3filez, delete, 2)),
        ?assert(meck:validate(s3filez))
    after
        erase(probe_object),
        meck:unload(s3filez)
    end.

check_unsaved_connection(C) ->
    Before = filestore_locations:settings(C),
    Input = #{<<"url">> => <<"https://bucket/new/">>, <<"region">> => <<"eu-west-1">>,
              <<"key">> => <<"new-key">>, <<"secret">> => <<"new-secret">>},
    Test = fun(Fields) ->
        filestore_admin:event(#postback{message = filestore_test_connection}, z_context:set_q(Fields, C))
    end,
    meck:new(s3filez, [no_link]),
    try
        ?assertEqual({error, eacces}, filestore_locations:test_credentials(Input, z_context:new(zotonic_site_testsandbox))),
        ok = m_config:set_value(mod_filestore, is_read_only, true, C),
        ?assertEqual({error, eacces}, filestore_locations:test_credentials(Input, C)),
        ok = m_config:set_value(mod_filestore, is_read_only, false, C),
        Empty = Test(#{}),
        Script = iolist_to_binary(z_render:get_script(Empty)),
        ?assertEqual(nomatch, binary:match(Script, <<"z_growl">>)),
        ?assertNotEqual(nomatch, binary:match(Script, <<"z_queue_postback">>)),
        Test(Input#{<<"url">> := <<"https://bucket/old/overlap">>}),
        Test(Input#{<<"secret">> := <<>>}),
        ?assertEqual([], meck:history(s3filez)),
        meck:expect(s3filez, put, fun(#{username := <<"new-key">>, password := <<"new-secret">>,
                                       region := <<"eu-west-1">>, signature_version := v4}, Url, {data, Data}) ->
            <<"https://bucket/new/-zotonic-filestore-test-file-", _, _/binary>> = Url,
            put(probe_object, {Url, Data}),
            ok
        end),
        mock_probe_read_delete(),
        Test(Input),
        ?assertEqual([put, get, delete], [F || {_, {s3filez, F, _}, _} <- meck:history(s3filez)]),
        ?assert(meck:validate(s3filez)),
        ?assertEqual(Before, filestore_locations:settings(C)),
        ?assertNot(meck:called(m_config, set_value, [mod_filestore, locations_secret, '_', '_']))
    after
        erase(probe_object),
        meck:unload(s3filez)
    end.

mock_probe_read_delete() ->
    meck:expect(s3filez, get, fun(_, Url) ->
        {Url, Data} = get(probe_object),
        {ok, <<"text/plain">>, Data}
    end),
    meck:expect(s3filez, delete, fun(_, Url) ->
        {Url, _} = erase(probe_object),
        ok
    end).
