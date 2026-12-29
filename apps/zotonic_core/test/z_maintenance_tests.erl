-module(z_maintenance_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

maintenance_test_() ->
    z_test_support:isolated(fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = z_config:set(data_dir, Dir),
        C = #context{site = maintenance_test, acl = admin},
        try
            {ok, Service} = z_maintenance:start_link(maintenance_test),
            Parent = self(),
            Pid = spawn(fun() ->
                z_maintenance:run(task, fun() ->
                    Parent ! admitted,
                    receive done -> ok end
                end, C)
            end),
            receive admitted -> ok after 1000 -> error(timeout) end,
            Ticket = z_maintenance:run(filestore, fun() ->
                z_maintenance:delegate(filestore_delete, C)
            end, C),
            Sender = spawn(fun() -> receive stop -> ok end end),
            z_maintenance:run(email_dispatch, fun() ->
                z_maintenance:delegate(email, Sender, C)
            end, C),
            {ok, Pause} = z_maintenance:temporary_read_only(<<"Copy">>, C),
            ?assertEqual({error, busy}, z_maintenance:temporary_read_only(<<"Second">>, C)),
            {Pid2, MRef} = spawn_monitor(fun() -> ok = z_maintenance:release_temporary(C) end),
            receive {'DOWN', MRef, process, Pid2, normal} -> ok after 1000 -> error(timeout) end,
            ?assertMatch(#{holds := #{temporary := _}}, z_maintenance:status(C)),
            ok = z_maintenance:enter(#{mode => read_only}, C),
            ok = z_maintenance:release_temporary(C),
            demonitor(Pause, [flush]),
            ?assertEqual(draining, z_maintenance:state(C)),
            ?assertEqual({error, timeout}, z_maintenance:await_ready(0, C)),
            ?assertEqual(false, z_acl:is_allowed(update, 1, C)),
            ?assertEqual({error, maintenance}, z_maintenance:run(email, fun() -> error(sent) end, C)),
            Pid ! done,
            ?assertEqual(draining, z_maintenance:state(C)),
            ok = z_maintenance:callback(Ticket, true, fun() -> ok end, C),
            ?assertEqual({error, stale_operation}, z_maintenance:callback(Ticket, true, fun() -> error(stale) end, C)),
            ?assertMatch(#{active_operations := #{email := 1}}, z_maintenance:status(C)),
            exit(Sender, kill),
            ok = z_maintenance:await_ready(2000, C),
            H = #{mode => offline, private => <<"secret">>},
            {ok, Watch} = z_maintenance:temporary_read_only(<<"Copy">>, C),
            ok = z_maintenance:change(transfer, undefined, H, C),
            ok = z_maintenance:leave(manual, C),
            ?assertEqual(offline, z_maintenance:state(C)),
            ok = gen_server:stop(Service),
            receive {'DOWN', Watch, process, Service, normal} -> ok after 1000 -> error(timeout) end,
            {ok, _} = z_maintenance:start_link(maintenance_test),
            ?assertEqual(offline, z_maintenance:state(C)),
            ?assertEqual(nomatch, binary:match(term_to_binary(z_maintenance:status(C)), <<"secret">>)),
            ?assertEqual({error, stale_operation}, z_maintenance:change(transfer, undefined, H, C)),
            ok = z_maintenance:change(transfer, H, undefined, C),
            ?assertEqual(normal, z_maintenance:state(C))
        after
            file:del_dir_r(Dir)
        end
    end).
