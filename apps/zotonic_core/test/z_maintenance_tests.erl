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

database_admission_test_() ->
    z_test_support:isolated(fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = z_config:set(data_dir, Dir),
        Site = maintenance_database,
        Context = #context{site = Site},
        Other = maintenance_other,
        Write = fun() -> write end,
        Read = fun() -> read end,
        try
            {ok, _} = z_maintenance:start_link(Site),
            {ok, _} = z_maintenance:start_link(Other),
            %% Use the real site status lookup in this isolated node.
            Status = ets:new(sites_manager_sites_status, [set, named_table]),
            true = ets:insert(Status, [{Site, running}, {Other, running}]),
            %% Return values cannot be confused with admission decisions.
            lists:foreach(fun(Result) ->
                ?assertEqual(Result, z_maintenance:database(fun() -> Result end, Read, Context))
            end, [{error, maintenance}, {result, ok}, denied, standalone, undefined]),
            ?assertError(badarg, z_maintenance:database(fun() -> error(badarg) end, Read, Context)),
            ?assertEqual(#{}, maps:get(active_operations, z_maintenance:status(Site))),

            ok = z_maintenance:enter(#{mode => read_only}, Other),
            ok = z_maintenance:database(fun() ->
                ok = z_maintenance:enter(#{mode => read_only}, Site),
                ?assertMatch(#{state := draining, active_operations := #{database := 1}},
                    z_maintenance:status(Site)),
                %% The context and site atom share a scope, another site does not.
                ?assertEqual(write, z_maintenance:database(Write, Read, Site)),
                ?assertEqual(read, z_maintenance:database(Write, Read, Other))
            end, Read, Context),
            ok = z_maintenance:await_ready(2000, Site),
            ?assertEqual(read, z_maintenance:database(Write, Read, Context)),
            ?assertEqual({error, maintenance}, z_maintenance:run(database, Write, Site)),
            true = ets:insert(Status, {Site, starting}),
            ?assertEqual(write, z_maintenance:database(Write, Read, Context)),
            true = ets:insert(Status, {Site, running}),
            ok = z_maintenance:enter(#{mode => offline}, Context),
            ?assertEqual(read, z_maintenance:database(Write, Read, Context)),
            ?assertEqual(write, z_maintenance:restore(fun() ->
                z_maintenance:database(Write, Read, Context)
            end, Context)),
            ?assertEqual(read, z_maintenance:database(Write, Read, Site)),
            ok = z_maintenance:leave(manual, Site),
            ?assertEqual(write, z_maintenance:database(Write, Read, Site))
        after
            file:del_dir_r(Dir)
        end
    end).

concurrent_admission_test_() ->
    z_test_support:isolated({timeout, 30, fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = z_config:set(data_dir, Dir),
        Site = maintenance_concurrency,
        try
            {ok, Server} = z_maintenance:start_link(Site),
            check_fast_path(Server, Site),
            check_drain(Site),
            check_contention(Site),
            check_restart(Server, Site)
        after
            file:del_dir_r(Dir)
        end
    end}).

%% Admission and completion must work even when the server cannot
%% process messages. User exceptions must never be treated as ETS errors.
check_fast_path(Server, Site) ->
    ok = sys:suspend(Server),
    Parent = self(),
    try
        spawn_link(fun() ->
            ok = z_maintenance:run(http, fun() ->
                z_maintenance:database(fun() -> ok end, fun() -> error(read_only) end, Site)
            end, Site),
            Parent ! completed
        end),
        receive completed -> ok after 2000 -> error(serial_admission) end,
        ?assertEqual({message_queue_len, 0}, process_info(Server, message_queue_len))
    after
        ok = sys:resume(Server)
    end,
    ?assertError(badarg, z_maintenance:run(task, fun() -> error(badarg) end, Site)),
    ?assertThrow(abort, z_maintenance:run(task, fun() -> throw(abort) end, Site)),
    ?assertEqual(#{}, maps:get(active_operations, z_maintenance:status(Site))).

hold_worker(Site) ->
    Parent = self(),
    Pid = spawn(fun() ->
        ok = z_maintenance:run(task, fun() ->
            Parent ! {started, self()},
            receive
                finish -> ok;
                nested ->
                    ok = z_maintenance:run(database, fun() -> ok end, Site),
                    Parent ! {nested, self()},
                    receive finish -> ok end
            end
        end, Site),
        Parent ! {finished, self()},
        receive stop -> ok end
    end),
    receive {started, Pid} -> Pid after 2000 -> error(no_worker) end.

finish_worker(Pid) ->
    Pid ! finish,
    receive {finished, Pid} -> ok after 2000 -> error(worker_stuck) end.

check_drain(Site) ->
    [First, Second | Others] = [hold_worker(Site) || _ <- lists:seq(1, 32)],
    ?assertMatch(#{active_operations := #{task := 32}}, z_maintenance:status(Site)),
    ok = z_maintenance:enter(#{mode => read_only}, Site),
    ?assertEqual(draining, z_maintenance:state(Site)),
    ?assertEqual({error, maintenance}, z_maintenance:run(task, fun() -> error(started) end, Site)),
    First ! nested,
    receive {nested, First} -> ok after 2000 -> error(nested_denied) end,
    %% Cancel while waiting, then close again with the same workers alive.
    ok = z_maintenance:leave(manual, Site),
    ok = z_maintenance:run(task, fun() -> ok end, Site),
    ok = z_maintenance:enter(#{mode => offline}, Site),
    lists:foreach(fun(P) -> exit(P, kill) end, Others),
    finish_worker(First),
    ?assertEqual({error, timeout}, z_maintenance:await_ready(100, Site)),
    exit(Second, kill),
    ok = z_maintenance:await_ready(2000, Site),
    ?assertEqual(offline, z_maintenance:state(Site)),
    ?assertEqual(#{}, maps:get(active_operations, z_maintenance:status(Site))),
    First ! stop,
    ok = z_maintenance:leave(manual, Site).

%% Race admission against repeated closures. No worker may observe a ready
%% barrier inside its scope, even when it yields after entering.
check_contention(Site) ->
    Parent = self(),
    Workers = [spawn_link(fun() -> contend(Site, Parent, 0) end) || _ <- lists:seq(1, 8)],
    [receive {running, P} -> ok after 2000 -> error(not_running) end || P <- Workers],
    lists:foreach(fun(_) ->
        {ok, Ref} = z_maintenance:temporary_read_only(<<"test">>, Site),
        ok = z_maintenance:await_ready(2000, Site),
        ?assertEqual(read_only, z_maintenance:state(Site)),
        ok = z_maintenance:release_temporary(Site),
        demonitor(Ref, [flush]),
        timer:sleep(2)
    end, lists:seq(1, 12)),
    [P ! stop || P <- Workers],
    [receive {stopped, P} -> ok after 2000 -> error(not_stopped) end || P <- Workers],
    ok.

contend(Site, Parent, N) ->
    receive
        stop -> Parent ! {stopped, self()}
    after 0 ->
        case z_maintenance:run(task, fun() ->
            case N of 0 -> Parent ! {running, self()}; _ -> ok end,
            erlang:yield(),
            ?assertNotEqual(read_only, z_maintenance:state(Site))
        end, Site) of
            ok -> contend(Site, Parent, N+1);
            {error, maintenance} -> timer:sleep(1), contend(Site, Parent, N)
        end
    end.

check_restart(Server, Site) ->
    Worker = hold_worker(Site),
    ok = gen_server:stop(Server),
    ?assertEqual({error, maintenance}, z_maintenance:run(task, fun() -> error(started) end, Site)),
    {ok, Next} = z_maintenance:start_link(Site),
    ok = z_maintenance:enter(#{mode => read_only}, Site),
    ?assertEqual(draining, z_maintenance:state(Site)),
    ok = gen_server:stop(Next),
    {ok, _} = z_maintenance:start_link(Site),
    ?assertMatch(#{state := draining, active_operations := #{task := 1}}, z_maintenance:status(Site)),
    finish_worker(Worker),
    ok = z_maintenance:await_ready(2000, Site),
    Worker ! stop,
    ok = z_maintenance:leave(manual, Site).

delegated_restart_test_() ->
    z_test_support:isolated(fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = z_config:set(data_dir, Dir),
        Site = maintenance_delegated,
        Parent = self(),
        try
            {ok, Server} = z_maintenance:start_link(Site),
            Worker = spawn_link(fun() ->
                receive {start, Ticket} ->
                    ok = z_maintenance:callback(Ticket, true, fun() ->
                        Parent ! running,
                        receive finish -> ok end
                    end, Site),
                    Parent ! finished
                end
            end),
            Other = spawn(fun() -> receive stop -> ok end end),
            {Email, Download} = z_maintenance:run(task, fun() ->
                {z_maintenance:delegate(email, Worker, Site),
                 z_maintenance:delegate(download, Other, Site)}
            end, Site),
            Worker ! {start, Email},
            receive running -> ok after 1000 -> error(timeout) end,
            ok = z_maintenance:enter(#{mode => read_only}, Site),
            ok = gen_server:stop(Server),
            {ok, _} = z_maintenance:start_link(Site),
            ?assertMatch(#{state := draining, active_operations := #{email := 1, download := 1}},
                z_maintenance:status(Site)),
            ?assertEqual({error, timeout}, z_maintenance:await_ready(0, Site)),
            Worker ! finish,
            receive finished -> ok after 1000 -> error(timeout) end,
            ?assertEqual(draining, z_maintenance:state(Site)),
            exit(Other, kill),
            ok = z_maintenance:await_ready(2000, Site),
            ?assertEqual({error, stale_operation},
                z_maintenance:callback(Download, true, fun() -> error(stale) end, Site))
        after
            file:del_dir_r(Dir)
        end
    end).
