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
    meck:expect(s3filez, stream, fun(_, <<"https://a.example/media/backup/backup.json">>, {M, F, Args}) ->
        apply(M, F, Args ++ [{error, enoent}]),
        {error, enoent}
    end),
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
    %% WebDAV reports a missing first catalog as a bare callback reason.
    meck:new(webdavfilez, [non_strict]),
    meck:expect(webdavfilez, stream, fun(_, _, {M, F, Args}) ->
        apply(M, F, Args ++ [enoent]),
        {error, enoent}
    end),
    ?assertEqual({error, enoent}, filestore_request:do_download(
        #filestore_credentials{service = <<"webdav">>, service_url = <<"webdav://a.example">>,
                               location = <<"webdav://a.example/backup/backup.json">>,
                               credentials = #{}}, filename:join(Dir, <<"missing.json">>))),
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

standby_test_() ->
    z_test_support:isolated({timeout, 45, fun() ->
        lists:foreach(fun(M) -> meck:new(M, [non_strict]) end,
            [z_notifier, z_path, jobs, backup_config]),
        meck:expect(jobs, run, fun(_, F) -> F() end),
        meck:expect(backup_config, encrypt_password, fun(_) -> get(password) end),
        meck:expect(z_notifier, first, fun
            (#filestore_credentials_lookup{}, _) ->
                {ok, #filestore_credentials{service = <<"s3">>, service_url = <<"https://a.example">>,
                                            location = <<"https://a.example/backup/backup.json">>,
                                            credentials = #{}}};
            (#filestore_request{action = download, remote = <<"backup/", F/binary>>, local = Path}, _) ->
                case get({remote, F}) of
                    undefined -> {error, enoent};
                    Bytes -> file:write_file(Path, Bytes)
                end
        end),
        lists:foreach(fun(Encrypted) ->
            Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
            ok = file:make_dir(Dir),
            meck:expect(z_path, files_subdir_ensure, fun(_, _) -> Dir end),
            try clean_standby(Encrypted, Dir)
            after file:del_dir_r(Dir) end
        end, [false, true])
    end}).

clean_standby(Encrypted, Dir) ->
    C = #context{site = standby},
    Password = <<"standby backup password">>,
    put(password, Password),
    Part = fun(Name, Bytes) ->
        File = case Encrypted of
            true ->
                Path = filename:join(Dir, Name),
                ok = file:write_file(Path, Bytes),
                {ok, Enc} = backup_file_crypto:password_encrypt(Path, Password),
                {ok, Ciphertext} = file:read_file(Enc),
                ok = file:delete(Path),
                ok = file:delete(Enc),
                put({remote, filename:basename(Enc)}, Ciphertext),
                filename:basename(Enc);
            false ->
                put({remote, Name}, Bytes),
                Name
        end,
        {File, z_crypto:hex_sha2(Bytes)}
    end,
    {Db, DbHash} = Part(<<"site-1.sql.gz">>, <<"old database">>),
    {Config, ConfigHash} = Part(<<"config-site-1.tar.gz">>, <<"configuration">>),
    {Media, MediaHash} = Part(<<"site-1.tar.gz">>, <<"media">>),
    Entry = #{database => Db, database_hash => DbHash, timestamp => 1,
              config_files => Config, config_files_hash => ConfigHash,
              files => Media, files_hash => MediaHash, is_encrypted => Encrypted},
    Publish = fun(E) -> put({remote, <<"backup.json">>}, z_json:encode(#{site => E})) end,
    Publish(Entry),
    Original = erase({remote, Media}),
    ?assertEqual({error, incomplete}, backup_filestore:download(C)),
    ?assertEqual({ok, []}, file:list_dir(Dir)),
    put({remote, Media}, Original),
    case Encrypted of
        true ->
            put(password, <<"wrong">>),
            ?assertEqual({error, incomplete}, backup_filestore:download(C)),
            put(password, Password);
        false -> ok
    end,
    ?assertEqual(ok, backup_filestore:download(C)),
    #{<<"site">> := Old} = Index = backup_create:read_admin_file(C),
    Read = fun(Status) ->
        Local = filename:join(Dir, backup_filestore:local_file(Status, Db)),
        Key = case Encrypted of true -> Password; false -> undefined end,
        backup_file_crypto:with_plaintext(Local, Key, fun file:read_file/1)
    end,
    ?assertEqual({ok, <<"old database">>}, Read(Old)),
    {Db, NewHash} = Part(<<"site-1.sql.gz">>, <<"new database">>),
    New = Entry#{timestamp := 2, database_hash := NewHash},
    Publish(New#{files_hash := z_crypto:hex_sha2(<<"wrong">>)}),
    ?assertEqual({error, incomplete}, backup_filestore:download(C)),
    ?assertEqual(Index, backup_create:read_admin_file(C)),
    ?assertEqual({ok, <<"old database">>}, Read(Old)),
    Publish(New),
    ?assertEqual(ok, backup_filestore:download(C)),
    #{<<"site">> := Latest} = backup_create:read_admin_file(C),
    ?assertEqual({ok, <<"new database">>}, Read(Latest)),
    {Alternate, AlternateHash} = Part(<<"site-1.b.sql.gz">>, <<"alternate">>),
    Publish(New#{timestamp := 3, database := Alternate, database_hash := AlternateHash}),
    ?assertEqual(ok, backup_filestore:download(C)),
    #{<<"site">> := Staged} = backup_create:read_admin_file(C),
    ?assertEqual(Db, maps:get(<<"database">>, Staged)),
    ?assertEqual({ok, <<"alternate">>}, Read(Staged)).

rotation_test_() ->
    with_storage(fun rotation/1).

ftp_catalog_read_failure_test_() ->
    with_storage(fun ftp_catalog_read_failure/1).

legacy_catalog_test_() ->
    with_storage(fun legacy_catalog/1).

with_storage(Test) ->
    z_test_support:isolated({timeout, 45, fun() ->
        Root = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = file:make_dir(Root),
        try
            lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, [z_notifier, z_path, jobs]),
            meck:expect(jobs, run, fun(_, F) -> F() end),
            meck:expect(z_path, files_subdir_ensure, fun(_, #context{site = Site}) ->
                filename:join(Root, atom_to_binary(Site))
            end),
            meck:expect(z_notifier, first, fun storage/2),
            Source = #context{site = source},
            ok = file:make_dir(backup_create:dir(Source)),
            Test(Source)
        after
            file:del_dir_r(Root)
        end
    end}).

storage(#filestore_credentials_lookup{}, _) ->
    {ok, #filestore_credentials{service = <<"s3">>, service_url = <<"https://a.example">>,
                                location = <<"https://a.example/backup/backup.json">>, credentials = #{}}};
storage(#filestore_request{action = download, remote = <<"backup/", File/binary>>, local = Path}, _) ->
    case get({remote, File}) of
        undefined -> {error, enoent};
        {error, _} = Error -> Error;
        Bytes -> file:write_file(Path, Bytes)
    end;
storage(#filestore_request{action = upload, remote = <<"backup/", File/binary>>, local = Path}, _) ->
    {ok, Bytes} = file:read_file(Path),
    put(puts, [File | get(puts)]),
    case get(fail) of
        File -> {error, timeout};
        _ ->
            put({remote, File}, Bytes),
            case get(fail) of
                {lost_ack, File} -> {error, timeout};
                _ -> ok
            end
    end.

slot(Name, Time, Context) ->
    Db = <<Name/binary, ".sql.gz">>,
    Config = <<"config-", Name/binary, ".tar.gz">>,
    Media = <<Name/binary, ".tar.gz">>,
    Bytes = integer_to_binary(Time),
    lists:foreach(fun(File) ->
        ok = file:write_file(filename:join(backup_create:dir(Context), File), Bytes)
    end, [Db, Config, Media]),
    Hash = z_crypto:hex_sha2(Bytes),
    Entry = #{<<"timestamp">> => Time, <<"database">> => Db, <<"database_hash">> => Hash,
              <<"config_files">> => Config, <<"config_files_hash">> => Hash,
              <<"files">> => Media, <<"files_hash">> => Hash, <<"is_filestore_uploaded">> => false},
    {ok, _} = backup_create:update_admin_file(fun(Index) -> Index#{Name => Entry} end, Context),
    Entry.

cold_standby(Expected) ->
    Context = #context{site = cold},
    Dir = backup_create:dir(Context),
    ok = file:make_dir(Dir),
    try
        ?assertEqual(ok, backup_filestore:download(Context)),
        Index = backup_create:read_admin_file(Context),
        ?assertEqual(map_size(Expected), map_size(Index)),
        maps:foreach(fun(Name, Time) ->
            Entry = maps:get(Name, Index),
            ?assertEqual(Time, maps:get(<<"timestamp">>, Entry)),
            ?assertEqual(<<Name/binary, ".sql.gz">>, maps:get(<<"database">>, Entry)),
            lists:foreach(fun(Key) ->
                File = backup_filestore:local_file(Entry, maps:get(Key, Entry)),
                ?assertEqual({ok, integer_to_binary(Time)}, file:read_file(filename:join(Dir, File)))
            end, [<<"database">>, <<"config_files">>, <<"files">>])
        end, Expected)
    after
        file:del_dir_r(Dir)
    end.

ftp_catalog_read_failure(Context) ->
    meck:expect(z_notifier, first, fun
        (#filestore_credentials_lookup{}, _) ->
            {ok, #filestore_credentials{service = <<"ftp">>, service_url = <<"ftp://a.example">>,
                location = <<"ftp://a.example/backup/backup.json">>, credentials = #{}}};
        (Request, Ctx) -> storage(Request, Ctx)
    end),
    Mon = <<"site-1">>,
    Index = {remote, <<"backup.json">>},
    put(Index, <<"{}">>),
    put(puts, []),
    ok = backup_filestore:publish(Mon, slot(Mon, 1, Context), Context),
    New = slot(Mon, 8, Context),
    First = put(Index, {error, epath}),
    put(puts, []),
    ?assertEqual({error, upload_failed}, backup_filestore:publish(Mon, New, Context)),
    ?assertEqual([], get(puts)),
    ?assertEqual(New, maps:get(Mon, backup_create:read_admin_file(Context))),
    put(Index, First),
    cold_standby(#{Mon => 1}),
    ok = backup_filestore:publish(Mon, New, Context),
    cold_standby(#{Mon => 8}).

legacy_catalog(Context) ->
    Mon = <<"site-1">>,
    Tue = <<"site-2">>,
    Wed = <<"site-3">>,
    Index = {remote, <<"backup.json">>},
    put(puts, []),
    ok = backup_filestore:publish(Mon, slot(Mon, 1, Context), Context),
    #{Mon := Published} = z_json:decode(get(Index)),
    Pending = slot(Tue, 2, Context),
    put(Index, z_json:encode(#{Tue => Pending})),
    Cold = #context{site = cold},
    ok = file:make_dir(backup_create:dir(Cold)),
    ?assertEqual({error, incomplete}, backup_filestore:download(Cold)),
    ok = file:del_dir(backup_create:dir(Cold)),
    Legacy = maps:remove(<<"is_filestore_uploaded">>, Published),
    put(Index, z_json:encode(#{Mon => Legacy, Tue => Pending})),
    cold_standby(#{Mon => 1}),
    ok = backup_filestore:publish(Wed, slot(Wed, 3, Context), Context),
    ?assertNot(maps:is_key(Tue, z_json:decode(get(Index)))),
    cold_standby(#{Mon => 1, Wed => 3}),
    ok = backup_filestore:publish(Tue, Pending, Context),
    cold_standby(#{Mon => 1, Tue => 2, Wed => 3}).

rotation(Context) ->
    Mon = <<"site-1">>,
    Tue = <<"site-2">>,
    Index = {remote, <<"backup.json">>},
    put(puts, []),
    ok = backup_filestore:publish(Mon, slot(Mon, 1, Context), Context),
    ok = backup_filestore:publish(Tue, slot(Tue, 2, Context), Context),
    First = get(Index),
    ?assertEqual(<<"1">>, get({remote, <<"site-1.sql.gz">>})),
    New = slot(Mon, 8, Context),
    lists:foreach(fun(Failure) ->
        put(fail, Failure),
        ?assertEqual({error, upload_failed}, backup_filestore:publish(Mon, New, Context)),
        ?assertEqual(First, get(Index)),
        ?assertEqual(New, maps:get(Mon, backup_create:read_admin_file(Context))),
        cold_standby(#{Mon => 1, Tue => 2})
    end, [<<"site-1.b.sql.gz">>, <<"config-site-1.b.tar.gz">>, <<"site-1.b.tar.gz">>, <<"backup.json">>]),
    %% Publishing another slot must not drop Monday while its retry is pending.
    erase(fail),
    ok = backup_filestore:publish(Tue, slot(Tue, 9, Context), Context),
    cold_standby(#{Mon => 1, Tue => 9}),
    put(fail, {lost_ack, <<"backup.json">>}),
    ?assertEqual({error, upload_failed}, backup_filestore:publish(Mon, New, Context)),
    Second = get(Index),
    cold_standby(#{Mon => 8, Tue => 9}),
    %% A reader that already fetched the previous catalog can still finish.
    put(Index, First),
    cold_standby(#{Mon => 1, Tue => 2}),
    erase(fail),
    put(puts, []),
    lists:foreach(fun(Bad) ->
        put(Index, Bad),
        ?assertMatch({error, _}, backup_filestore:publish(Mon, New, Context)),
        ?assertEqual([], get(puts))
    end, [{error, timeout}, {error, eacces}, <<"broken">>]),
    put(Index, Second),
    ok = backup_filestore:publish(Mon, New, Context),
    ?assertEqual([], get(puts)),
    ok = backup_filestore:publish(Mon, slot(Mon, 15, Context), Context),
    ?assertEqual([<<"backup.json">>, <<"site-1.tar.gz">>, <<"config-site-1.tar.gz">>,
                  <<"site-1.sql.gz">>], get(puts)),
    cold_standby(#{Mon => 15, Tue => 9}),
    put(Index, Second),
    cold_standby(#{Mon => 8, Tue => 9}).
