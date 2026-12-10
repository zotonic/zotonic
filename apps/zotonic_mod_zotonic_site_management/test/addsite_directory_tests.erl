-module(addsite_directory_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

local_directory_test() ->
    with_directory(fun(Root, Apps) ->
        Local = filename:join(Root, "local"),
        ok = file:make_dir(Local),
        {ok, {batch_local_test, Options}} = create(<<"batch_local_test">>, [{site_dir, Local}]),
        Link = filename:join(Apps, "batch_local_test"),
        ?assertEqual({ok, Local}, file:read_link(Link)),
        ?assertEqual(Local, proplists:get_value(created_site_dir, Options)),
        ?assertEqual(Link, proplists:get_value(site_link, Options)),
        ?assert(filelib:is_file(filename:join(Local, "src/batch_local_test.erl")))
    end).

umbrella_directory_test() ->
    with_directory(fun(Root, Apps) ->
        Local = filename:join(Root, "local"),
        ok = file:make_dir(Local),
        {ok, {batch_umbrella_test, Options}} = create(<<"batch_umbrella_test">>,
            [{site_dir, Local}, {umbrella, true}]),
        SiteDir = filename:join([Local, "apps", "batch_umbrella_test"]),
        ?assertEqual(SiteDir, proplists:get_value(created_site_dir, Options)),
        ?assertEqual({ok, Local}, file:read_link(filename:join(Apps, "batch_umbrella_test"))),
        ?assert(filelib:is_file(filename:join(SiteDir, "src/batch_umbrella_test.erl")))
    end).

default_directory_test() ->
    with_directory(fun(_Root, Apps) ->
        {ok, {batch_default_test, Options}} = create(<<"batch_default_test">>, []),
        ?assertEqual(filename:join(Apps, "batch_default_test"), proplists:get_value(created_site_dir, Options)),
        ?assertEqual(undefined, proplists:get_value(site_link, Options))
    end).

nonempty_directory_test() ->
    with_directory(fun(Root, Apps) ->
        Local = filename:join(Root, "local"),
        ok = file:make_dir(Local),
        File = filename:join(Local, "keep.txt"),
        ok = file:write_file(File, <<"keep">>),
        ?assertMatch({error, _}, create(<<"batch_nonempty_test">>, [{site_dir, Local}])),
        ?assertEqual({ok, <<"keep">>}, file:read_file(File)),
        ?assertEqual({error, enoent}, file:read_link(filename:join(Apps, "batch_nonempty_test")))
    end).

local_git_directory_test() ->
    with_directory(fun(Root, Apps) ->
        Repository = filename:join(Root, "repository"),
        Local = filename:join(Root, "local"),
        ok = file:make_dir(Repository),
        ok = file:make_dir(Local),
        RepoArg = z_filelib:os_filename(Repository),
        [] = os:cmd("git init -q " ++ RepoArg),
        [] = os:cmd("git -C " ++ RepoArg ++ " -c commit.gpgsign=false -c user.name=Test -c user.email=test@example.com commit -q --allow-empty -m Fixture"),
        {ok, {batch_git_test, Options}} = create(<<"batch_git_test">>,
            [{site_dir, Local}, {git, Repository}]),
        ?assertEqual(Local, proplists:get_value(created_site_dir, Options)),
        ?assert(filelib:is_dir(filename:join(Local, ".git"))),
        ?assertEqual({ok, Local}, file:read_link(filename:join(Apps, "batch_git_test")))
    end).

existing_site_test() ->
    with_directory(fun(Root, Apps) ->
        Local = filename:join(Root, "local"),
        ok = file:make_dir(Local),
        Existing = filename:join(Apps, "batch_existing_test"),
        ok = file:make_dir(Existing),
        ?assertMatch({error, _}, create(<<"batch_existing_test">>, [{site_dir, Local}])),
        ?assertEqual({ok, []}, file:list_dir(Local)),
        ?assert(filelib:is_dir(Existing))
    end).

create(Name, Options) ->
    zotonic_status_addsite:addsite(Name,
        [{skeleton, <<"nodb">>}, {hostname, <<"localhost">>}, {admin_password, <<"test">>} | Options],
        #context{}).

with_directory(Fun) ->
    Root = filename:join("/tmp", "zotonic-addsite-" ++ integer_to_list(erlang:unique_integer([positive]))),
    Apps = filename:join(Root, "apps_user"),
    ok = filelib:ensure_dir(filename:join(Apps, "placeholder")),
    ok = meck:new(z_path, [passthrough, no_link]),
    ok = meck:expect(z_path, zotonic_apps, fun() -> Apps end),
    Previous = put(is_zotonic_command, true),
    try Fun(Root, Apps)
    after
        put(is_zotonic_command, Previous),
        meck:unload(z_path),
        file:del_dir_r(Root)
    end.
