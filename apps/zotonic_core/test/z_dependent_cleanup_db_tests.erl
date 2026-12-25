%% @doc Dependent cleanup must share the resource transaction, even when
%% the pivot server is unavailable.
-module(z_dependent_cleanup_db_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

dependent_rollback_test() ->
    C = context(),
    {rollback, {created, Id}} = z_db:transaction(fun(Ctx) ->
        ResourceId = insert_dependent(Ctx),
        ?assertMatch({ok, #{<<"props">> := #{<<"args">> := [ResourceId]}}}, cleanup_task(ResourceId, Ctx)),
        {rollback, {created, ResourceId}}
    end, C),
    ?assertEqual({error, enoent}, cleanup_task(Id, C)),
    ?assertEqual(undefined, z_db:q1("select id from rsc where id=$1", [Id], C)).

dependent_commit_test() ->
    C = context(),
    {ok, Id} = z_db:transaction(fun(Ctx) -> {ok, insert_dependent(Ctx)} end, C),
    try
        ?assertMatch({ok, #{<<"props">> := #{<<"args">> := [Id]}}}, cleanup_task(Id, C))
    after
        z_pivot_rsc:delete_task(z_edge_log_server, delete_if_unconnected, integer_to_binary(Id), C),
        m_rsc:delete(Id, C)
    end.

context() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    %% Fail immediately if scheduling uses gen_server:call/2.
    C#context{pivot_server = undefined}.

insert_dependent(Context) ->
    {ok, Id} = m_rsc:insert(#{category => text, is_dependent => true}, Context),
    Id.

cleanup_task(Id, Context) ->
    z_pivot_rsc:get_task(z_edge_log_server, delete_if_unconnected, integer_to_binary(Id), Context).
