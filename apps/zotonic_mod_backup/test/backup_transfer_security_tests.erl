-module(backup_transfer_security_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("public_key/include/public_key.hrl").
-include_lib("kernel/include/file.hrl").

security_test_() ->
    z_test_support:isolated({timeout, 45, fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        Mods = [z_sites_config, z_dispatcher, z_email, z_path, m_site],
        try
            ok = file:make_dir(Dir),
            ok = file:change_mode(Dir, 8#700),
            lists:foreach(fun(M) -> meck:new(M, [passthrough]) end, Mods),
            meck:expect(z_sites_config, security_dir, fun(S) -> {ok, filename:join(Dir, S)} end),
            meck:expect(z_path, site_dir, fun(_) -> Dir end),
            meck:expect(z_dispatcher, hostname, fun(_) -> <<"site.example">> end),
            meck:expect(z_dispatcher, dispatchinfo, fun(_) -> {ok, #{hostalias => []}} end),
            meck:expect(z_email, email_domain, fun(_) -> <<"mail.example">> end),
            meck:expect(m_site, get, fun(backup_transfer_security_files, _) -> [<<"custom/id">>] end),
            check(Dir)
        after
            meck:unload(Mods),
            file:del_dir_r(Dir)
        end
    end}).

check(Dir) ->
    Source = #context{site=source},
    Destination = #context{site=destination},
    All = [tls, dkim, dns, extra],
    Write = fun(Name, Data) ->
        File = filename:join([Dir, <<"source">>, Name]),
        ok = filelib:ensure_dir(File),
        ok = file:write_file(File, Data)
    end,
    {Cert, Key, Pub} = pair([]),
    Write(<<"ca/source.crt">>, Cert),
    Write(<<"ca/source.key">>, Key),
    Write(<<"dkim/dkim.key">>, Key),
    Write(<<"dkim/dkim.pub">>, Pub),
    Write(<<"letsencrypt/dns.json">>, <<"{}">>),
    Write(<<"letsencrypt/letsencrypt_api.key">>, <<"excluded">>),
    Write(<<"custom/id">>, <<"selected">>),
    Write(<<"unrelated">>, <<"excluded">>),
    ?assertEqual(ok, backup_transfer_security:check_options(source, All, Source)),
    ?assertEqual(ok, backup_transfer_security:check_options(destination, All, Destination)),
    ?assertEqual({#{}, #{}}, backup_transfer_security:offer([], Dir, Source)),
    {Identity, Bundles} = backup_transfer_security:offer(All, Dir, Source),
    ?assertEqual(4, map_size(Bundles)),
    Infos = maps:map(fun(_, {_, Info}) -> Info end, Bundles),
    Fetch = fun(Action, _, _) -> element(1, maps:get(Action, Bundles)) end,
    Download = fun(Id, Options) ->
        Manifest = z_json:decode(z_json:encode(Infos#{<<"security">> => Id})),
        backup_transfer_security:download(Manifest, Options, Dir, Fetch, Destination)
    end,
    ?assertEqual({[], []}, Download(Identity, [])),
    {_, [dkim]} = Download(Identity#{<<"hostname">> => <<"other.example">>}, All),
    {_, [dkim]} = Download(Identity#{<<"aliases">> => [<<"other.example">>]}, All),
    {_, [ca]} = Download(Identity#{<<"mail">> => <<"other.example">>}, [tls, dkim]),
    {Default, [dkim, ca]} = Download(Identity, [tls, dkim]),
    ?assertEqual(4, length(Default)),
    {Files, _} = Download(Identity, All),
    ok = backup_transfer_security:install(Files),
    ?assertEqual(6, length(Files)),
    lists:foreach(fun({{Root, Name}, Bytes}) ->
        P = filename:join(Root, Name),
        {ok, Bytes} = file:read_file(P),
        {ok, #file_info{mode = Mode}} = file:read_file_info(P),
        ?assertEqual(8#600, Mode band 8#777)
    end, Files),
    %% Swap a parent after validation. A later failure must unwind earlier
    %% writes, including newly created files, without touching the link target.
    Root = filename:join(Dir, <<"destination">>),
    Custom = filename:join(Root, <<"custom">>),
    Saved = filename:join(Root, <<"saved">>),
    ok = file:rename(Custom, Saved),
    ok = file:make_symlink(Saved, Custom),
    ?assertError(security_install_failed, backup_transfer_security:install([
        {{Root, <<"saved/id">>}, <<"changed">>},
        {{Root, <<"saved/new">>}, <<"created">>},
        {{Root, <<"custom/id">>}, <<"redirected">>}
    ])),
    ?assertEqual({ok, <<"selected">>}, file:read_file(filename:join(Saved, <<"id">>))),
    ?assertEqual({error, enoent}, file:read_file(filename:join(Saved, <<"new">>))),
    ok = file:delete(Custom),
    ok = file:rename(Saved, Custom),
    HardLink = filename:join(Dir, <<"source/custom/alias">>),
    ok = file:make_link(filename:join(Dir, <<"source/custom/id">>), HardLink),
    ?assertEqual({error, invalid_security_files}, backup_transfer_security:check_options(source, All, Source)),
    ok = file:delete(HardLink),
    %% A symlink in the target directory must never redirect a key write.
    Target = filename:join(Dir, <<"destination/ca/site.key">>),
    ok = file:delete(Target),
    ok = file:make_symlink(filename:join(Dir, <<"source/ca/source.key">>), Target),
    ?assertError(invalid_security_files, Download(Identity, [tls])),
    ok = file:delete(Target),
    %% A different key, expired certificate or wrong SAN must abort the move.
    {Expired, OtherKey, _} = pair([{validity, {{2018,1,1}, {2019,1,1}}}]),
    Write(<<"ca/source.key">>, OtherKey),
    ?assertError(invalid_security_files, transfer_tls(Dir, Source, Destination)),
    Write(<<"ca/source.crt">>, Expired),
    ?assertError(invalid_security_files, transfer_tls(Dir, Source, Destination)),
    meck:expect(z_dispatcher, hostname, fun(_) -> <<"different.example">> end),
    ?assertError(invalid_security_files, Download(Identity#{<<"hostname">> => <<"different.example">>}, [tls])),
    meck:expect(m_site, get, fun(backup_transfer_security_files, _) -> [<<"../other">>] end),
    ?assertEqual({error, invalid_security_files}, backup_transfer_security:check_options(source, All, Source)),
    ?assertError(security_export_failed, backup_transfer_security:offer([extra], Dir, Source)).

transfer_tls(Dir, Source, Destination) ->
    Tmp = filename:join(Dir, z_ids:id()),
    ok = file:make_dir(Tmp),
    {Identity, #{<<"security-ca">> := {Path, Info}}} = backup_transfer_security:offer([tls], Tmp, Source),
    M = #{<<"security">> => Identity, <<"security-ca">> => Info},
    backup_transfer_security:download(z_json:decode(z_json:encode(M)), [tls], Tmp, fun(_, _, _) -> Path end, Destination).

pair(Options) ->
    San = #'Extension'{extnID = ?'id-ce-subjectAltName', critical = false,
                       extnValue = [{dNSName, "site.example"}]},
    #{cert := Der, key := Key} = public_key:pkix_test_root_cert("Site",
        [{key, {rsa, 2048, 65537}}, {extensions, [San]} | Options]),
    #'RSAPrivateKey'{modulus = N, publicExponent = E} = Key,
    Pub = #'RSAPublicKey'{modulus = N, publicExponent = E},
    {public_key:pem_encode([{'Certificate', Der, not_encrypted}]),
     public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', Key)]),
     public_key:pem_encode([public_key:pem_entry_encode('SubjectPublicKeyInfo', Pub)])}.
