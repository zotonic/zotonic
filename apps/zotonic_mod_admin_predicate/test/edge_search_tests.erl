-module(edge_search_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

search_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    {rollback, test_done} = z_db:transaction(fun(Ctx) ->
        {ok, S} = m_rsc:insert(#{category_id => text, title => <<"Edge subject">>}, Ctx),
        {ok, O} = m_rsc:insert(#{category_id => text, title => <<"Edge object">>}, Ctx),
        {ok, Edge} = m_edge:insert(S, relation, O, Ctx),
        z_db:q("update rsc set pivot_tsv = to_tsvector('simple', 'zebrasubject') where id = $1", [S], Ctx),
        z_db:q("update rsc set pivot_tsv = to_tsvector('simple', 'zebraobject') where id = $1", [O], Ctx),
        Args = [{hassubject, S}, {hasobject, O}],
        ?assertEqual([Edge], ids(Args, Ctx)),
        ?assertEqual([Edge], ids([{text, <<"zebrasubject">>}, {search_in, <<"subject">>} | Args], Ctx)),
        ?assertEqual([], ids([{text, <<"zebrasubject">>}, {search_in, <<"object">>} | Args], Ctx)),
        ?assertEqual([Edge], ids([{text, <<"zebraobject">>}, {search_in, <<"either">>} | Args], Ctx)),
        ?assertEqual([], ids([{text, <<"nonexistentword">>} | Args], Ctx)),
        throw({rollback, test_done})
    end, C).

ids(Args, C) ->
    Sql = mod_admin_predicate:observe_search_query(#search_query{search={edges, Args}, offsetlimit={1, 100}}, C),
    [Id || {Id} <- z_db:q(["select e.id from ", Sql#search_sql.from,
        " where ", Sql#search_sql.where], Sql#search_sql.args, C)].
