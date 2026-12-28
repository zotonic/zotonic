-module(backup_filestore_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

publication_test_() ->
    z_test_support:isolated({timeout, 30, fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = file:make_dir(Dir),
        try publication(Dir)
        after file:del_dir_r(Dir) end
    end}).

location(Url) ->
    #{service => s3, url => Url, key => <<"key">>, secret => <<"secret">>, region => <<>>,
      read => true, upload => true, delete => false}.

publication(Dir) ->
    C = #context{site = standby},
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end,
        [z_notifier, m_config, filestore_config, z_media_identify, s3filez, z_path, jobs]),
    meck:expect(jobs, run, fun(_, F) -> F() end),
    meck:expect(z_path, files_subdir_ensure, fun(_, _) -> Dir end),
    meck:expect(z_media_identify, guess_mime, fun(_) -> <<"application/octet-stream">> end),
    meck:expect(filestore_config, is_read_only, fun(_) -> false end),
    meck:expect(filestore_config, is_config_locked, fun() -> false end),
    meck:expect(filestore_config, s3url, fun(_) -> <<>> end),
    meck:expect(filestore_config, credentials, fun(_, _, _, _, _) -> #{} end),
    meck:expect(filestore_config, tls_options, fun(_) -> [] end),
    meck:expect(m_config, get_value, fun(mod_filestore, locations_secret, _) -> get(settings) end),
    meck:expect(z_notifier, first, fun
        (#filestore_credentials_lookup{} = R, X) -> mod_filestore:observe_filestore_credentials_lookup(R, X);
        (#filestore_request{} = R, X) -> mod_filestore:observe_filestore_request(R, X)
    end),
    A = location(<<"https://a.example/media">>),
    B = location(<<"https://b.example/media">>),
    Settings = #{version => 2, backup => a, media => b, locations => #{a => A, b => B}},
    Name = <<"site-1">>,
    Db = <<"site.sql.gz">>,
    Config = <<"config.tar.gz">>,
    Media = <<"site.tar.gz">>,
    Files = [Db, Config, Media],
    lists:foreach(fun(F) -> ok = file:write_file(filename:join(Dir, F), F) end, Files),
    Entry = #{<<"database">> => Db, <<"config_files">> => Config, <<"files">> => Media,
              <<"is_filestore_uploaded">> => false},
    Index = filename:join(Dir, <<"backup.json">>),
    meck:expect(s3filez, put, fun(_, Url, {filename, _, Path}, _) ->
        <<"https://a.example/media/backup/", File/binary>> = Url,
        {ok, Bytes} = file:read_file(Path),
        put(uploads, [{File, Bytes} | get(uploads)]),
        case File of
            Db -> put(settings, get(next_settings));
            _ -> ok
        end,
        ok
    end),
    Reset = fun(Next) ->
        put(settings, z_json:encode(Settings)),
        put(next_settings, z_json:encode(Next)),
        put(uploads, []),
        ok = file:write_file(Index, z_json:encode(#{Name => Entry}))
    end,
    Reset(Settings#{backup := b}),
    ?assertEqual(ok, backup_filestore:publish(Name, Entry, C)),
    [{<<"backup.json">>, RemoteIndex}, {Media, Media}, {Config, Config}, {Db, Db}] = get(uploads),
    ?assertEqual(backup_create:read_admin_file(C), z_json:decode(RemoteIndex)),
    ?assertMatch(#{Name := #{<<"is_filestore_uploaded">> := true}}, z_json:decode(RemoteIndex)),
    ?assertEqual({error, stale_backup}, backup_filestore:publish(Name, Entry, C)),
    lists:foreach(fun(Locations) ->
        Reset(Settings#{backup := b, locations := Locations}),
        ?assertEqual({error, upload_failed}, backup_filestore:publish(Name, Entry, C)),
        ?assertEqual([{Db, Db}], get(uploads)),
        ?assertEqual(#{Name => Entry}, backup_create:read_admin_file(C))
    end, [#{b => B}, #{a => A#{upload := false}, b => B}]).
