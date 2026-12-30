-module(filestore_queue_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

queue_test_() ->
    z_test_support:isolated(fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        ok = z_config:set(data_dir, Dir),
        Site = queue_test,
        Context = #context{site = Site},
        {ok, _} = z_maintenance:start_link(Site),
        {ok, _} = z_maintenance:start_link(queue_other),
        Worker = spawn(fun() -> receive stop -> ok end end),
        try
            Queue = fun(Submit, SiteContext) ->
                z_maintenance:run(filestore, fun() ->
                    filestore_request:queue(filestore_download, 42, Submit, SiteContext)
                end, SiteContext)
            end,
            ?assertError(submission_failed, Queue(fun(_, _) -> error(submission_failed) end, Context)),
            ?assertEqual({error, busy}, Queue(fun(_, _) -> {error, busy} end, Context)),
            ok = Queue(fun(Job, Async) ->
                Ticket = z_context:get(maintenance_ticket, Async),
                ok = z_maintenance:callback(Ticket, true, fun() -> ok end, Context),
                {ok, Job, Worker}
            end, Context),
            ?assertEqual(#{}, maps:get(active_operations, z_maintenance:status(Site))),
            %% Filez may return an existing PID without a subsequent callback.
            Submit = fun(Job, _) -> self() ! {job, Job}, {ok, Job, Worker} end,
            ok = Queue(Submit, Context),
            ok = Queue(Submit, Context#context{site = queue_other}),
            receive {job, First} ->
                receive {job, Second} -> ?assertNotEqual(First, Second) end
            end,
            ok = z_maintenance:enter(#{mode => read_only}, Site),
            ?assertEqual(draining, z_maintenance:state(Site)),
            exit(Worker, kill),
            ok = z_maintenance:await_ready(2000, Site)
        after
            exit(Worker, kill),
            file:del_dir_r(Dir)
        end
    end).
