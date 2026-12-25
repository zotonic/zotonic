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

locations_test() ->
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
        meck:expect(m_config, set_value, fun(mod_filestore, K, V, _) ->
            true = ets:insert(T, {K, V}), ok
        end),
        check_locations(C)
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
    ok = filestore_locations:save(Photo, A, C),
    ok = filestore_locations:save(Copy, B, C),
    ?assertNot(filestore_locations:valid_legacy_root(<<"https://BUCKET:443/photos">>, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:save(<<"alias">>,
        B#{<<"url">> := <<"webdavs://EXAMPLE.org:443/%63opies/sub">>}, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:save(Photo, A, C)),
    ?assertEqual({error, invalid_location}, filestore_locations:save(<<"bad">>,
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
    ok = filestore_locations:save(Photo, #{<<"edit">> => true, <<"url">> => Root, <<"upload">> => true}, C),
    ?assertMatch(#filestore_credentials{credentials = #{allow_read := false, password := <<"private-secret">>}},
                 filestore_locations:for_url(<<"s3">>, Url, C)),
    ?assertEqual({error, eacces}, filestore_request:do_download(
        filestore_locations:for_url(<<"s3">>, Url, C), <<"unused">>)),
    ?assertEqual(nomatch, binary:match(z_json:encode(filestore_locations:overview(C)), <<"private-">>)),
    ok = m_config:set_value(mod_filestore, is_read_only, true, C),
    ?assertMatch(#filestore_credentials{credentials = #{is_read_only := true}},
                 filestore_locations:for_path(Backup, C)).
