-module(predicate_usage_db_tests).
-moduledoc("Database regression tests for predicate usage indicators.").

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

usage_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    PredId = m_rsc:rid(author, C),
    Result = z_db:transaction(fun(Ctx) ->
        z_db:q("delete from edge where predicate_id = $1", [PredId], Ctx),
        ?assertEqual(false, maps:get(PredId, m_predicate:usage(Ctx))),
        {ok, EdgeId} = z_db:insert(edge, #{subject_id => 1, predicate_id => PredId, object_id => 1}, Ctx),
        ?assertEqual(true, maps:get(PredId, m_predicate:usage(Ctx))),
        {ok, _} = z_db:delete(edge, EdgeId, Ctx),
        ?assertEqual(false, maps:get(PredId, m_predicate:usage(Ctx))),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

predicate_template_compile_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    File = filename:join([code:priv_dir(zotonic_mod_admin_predicate), "templates", "admin_predicate.tpl"]),
    ?assertMatch({ok, _}, template_compiler:compile_file(
        File, [{runtime, z_template_compiler_runtime}], C)).
