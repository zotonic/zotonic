%% @doc Exercise the actual registry transaction with a corrupt and a valid copy.
-module(filestore_move_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

move_test_() ->
    {timeout, 30, fun move/0}.

move() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    ok = m_filestore:install(install, C),
    ?assertEqual({error, eacces}, filestore_move:start(<<"a">>, <<"b">>, false,
        z_context:new(zotonic_site_testsandbox))),
    Modules = [filestore_locations, filestore_config, filestore_request],
    meck:new(Modules, [passthrough, no_link]),
    try
        meck:expect(filestore_config, is_read_only, fun(_) -> false end),
        meck:expect(filestore_config, delete_interval, fun(_) -> <<"0">> end),
        meck:expect(filestore_locations, by_name, fun(Name, _) ->
            Root = <<"https://test.invalid/", Name/binary>>,
            #filestore_credentials{service = <<"s3">>, service_url = Root, location = Root,
                credentials = #{allow_read => true, allow_upload => Name =:= <<"b">>,
                                allow_delete => Name =:= <<"a">>}}
        end),
        ?assertEqual({error, overlapping_locations}, filestore_move:start(<<"a">>, <<"a">>, false, C)),
        ?assertEqual({error, overlapping_locations}, filestore_move:start(<<"%62/sub">>, <<"b">>, false, C)),
        ?assertEqual({error, read_only}, filestore_move:start(<<"b">>, <<"a">>, false, C)),
        ?assertEqual({error, delete_denied}, filestore_move:start(<<"c">>, <<"b">>, true, C)),
        ?assertEqual({rollback, checked}, z_db:transaction(fun check_move/1, C))
    after
        z_depcache:flush(filestore_move, C),
        meck:unload(Modules)
    end.

check_move(C) ->
    Root = <<"https://test.invalid/a">>,
    Old = <<Root/binary, "/file.txt">>,
    Path = <<"archive/move-test.txt">>,
    {ok, Id} = m_filestore:store(Path, 4, <<"s3">>, Old, true, C),
    {1, Id} = m_filestore:move_range(<<"s3">>, Root, C),
    {ok, [Before]} = m_filestore:move_batch(<<"s3">>, Root, 0, Id, C),
    Job = #{from => <<"a">>, to => <<"b">>, root => Root, target => <<"https://test.invalid/b">>,
            service => <<"s3">>, last => Id, total => 1, moved => 0, failed => 0,
            phase => running, delete => true},
    meck:expect(filestore_request, do_upload, fun(_, {filename, 4, Temp}, _) ->
        {ok, <<"good">>} = file:read_file(Temp),
        ok
    end),
    meck:expect(filestore_request, do_download, fun(#filestore_credentials{location = Url}, File) ->
        file:write_file(File, case Url of Old -> <<"good">>; _ -> <<"oops">> end)
    end),
    ok = filestore_move:run(Job, C),
    ?assertMatch(#{failed := 1, reason := checksum_mismatch}, filestore_move:status(C)),
    ?assertMatch({ok, #{location := Old}}, m_filestore:lookup(Path, C)),
    meck:expect(filestore_request, do_download, fun(_, File) -> file:write_file(File, <<"good">>) end),
    ok = filestore_move:run(Job, C),
    ?assertMatch(#{moved := 1, failed := 0}, filestore_move:status(C)),
    ?assertMatch({ok, #{id := Id, location := <<"https://test.invalid/b/moved/", _/binary>>,
                        is_local := true}}, m_filestore:lookup(Path, C)),
    ?assertEqual({0, 0}, m_filestore:move_range(<<"s3">>, Root, C)),
    ?assertEqual(true, z_db:q1("select is_deleted from filestore where location=$1", [Old], C)),
    ?assertEqual({error, changed}, m_filestore:move_commit(Before, <<"s3">>, Old, false, C)),
    {rollback, checked}.
