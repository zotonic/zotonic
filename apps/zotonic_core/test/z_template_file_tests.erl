-module(z_template_file_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").
-include_lib("kernel/include/file.hrl").

refresh_test_() ->
    z_test_support:isolated({timeout, 30, fun refresh/0}).

refresh() ->
    Dir = filename:join(os:getenv("TMPDIR", "/tmp"), "zotonic-template-file-" ++ os:getpid()),
    ok = file:make_dir(Dir),
    Modules = [z_context, z_module_indexer, z_notifier, m_config, z_cafs_preview, z_proc],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    {ok, _} = application:ensure_all_started(template_compiler),
    {ok, _} = application:ensure_all_started(mimetypes),
    {ok, MTimePid} = z_file_mtime:start_link(true),
    try
        Context = #context{site=template_file_test, language=[en]},
        meck:expect(z_context, new, fun(template_file_test) -> Context end),
        meck:expect(z_context, logger_md, fun(_) -> ok end),
        meck:expect(z_module_indexer, index_ref, fun(_) -> stable_index end),
        meck:expect(z_module_indexer, find, fun(Type, Name, _) ->
            Path = unicode:characters_to_binary(filename:join(Dir, Name)),
            case filelib:is_regular(Path) of
                true -> {ok, #module_index{filepath=Path,
                    key=#module_index_key{site=template_file_test, type=Type, name=Name}}};
                false -> {error, enoent}
            end
        end),
        meck:expect(z_notifier, get_observers, fun(_, _) -> [] end),
        meck:expect(z_notifier, notify, fun(_, _) -> ok end),
        meck:expect(m_config, get_boolean, fun(_, _, _) -> false end),
        meck:expect(z_cafs_preview, expired, fun(_, _) -> false end),
        meck:expect(z_proc, unregister, fun(_, _) -> ok end),
        write(Dir, "manifest.json.tpl", <<"{% extends \"base.tpl\" %}{% block body %}{% include \"part.tpl\" %}{% endblock %}">>, 1),
        write(Dir, "base.tpl", <<"[{% block body %}{% endblock %}]">>, 1),
        write(Dir, "part.tpl", <<"1">>, 1),
        {ok, Pid} = gen_statem:start_link(z_file_entry,
            [locate, <<"manifest.json">>, [lib], undefined, false, template_file_test], []),
        try
            ?assertEqual(<<"[1]">>, body(Pid)),
            ?assertEqual(<<"[1]">>, body(Pid)),
            write(Dir, "part.tpl", <<"2">>, 2),
            timer:sleep(2100),
            ?assertEqual(<<"[2]">>, body(Pid)),
            write(Dir, "base.tpl", <<"{ {% block body %}{% endblock %} }">>, 3),
            timer:sleep(2100),
            ?assertEqual(<<"{ 2 }">>, body(Pid)),
            write(Dir, "manifest.json.tpl", <<"3">>, 4),
            timer:sleep(2100),
            ?assertEqual(<<"3">>, body(Pid))
        after
            gen_statem:stop(Pid)
        end
    after
        gen_server:stop(MTimePid),
        lists:foreach(fun meck:unload/1, Modules),
        file:del_dir_r(Dir)
    end.

write(Dir, Name, Data, Second) ->
    Path = filename:join(Dir, Name),
    ok = file:write_file(Path, Data),
    ok = file:write_file_info(Path, #file_info{mtime={{2030, 1, 1}, {0, 0, Second}}}, [{time, universal}]),
    ok = z_file_mtime:modified(Path).

body(Pid) ->
    {ok, #z_file_info{encodings=Encodings}} = z_file_entry:lookup(Pid),
    [#part_data{data=Data, template_dependencies=Deps}] = proplists:get_value(identity, Encodings),
    ?assertNotEqual([], Deps),
    iolist_to_binary(Data).
