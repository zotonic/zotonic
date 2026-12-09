-module(search_membership_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

creator_or_author_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Ctx) ->
        {ok, Person} = m_rsc:insert(#{category_id => person}, Ctx),
        {ok, A} = m_rsc:insert(#{category_id => image, creator_id => Person}, Ctx),
        {ok, B} = m_rsc:insert(#{category_id => image}, Ctx),
        {ok, _} = m_edge:insert(A, author, Person, Ctx),
        {ok, _} = m_edge:insert(B, author, Person, Ctx),
        ?assertEqual(lists:sort([A, B]), lists:sort(query([{creator_or_author_id, Person}], Ctx))),
        ?assertEqual([], query([{creator_or_author_id, <<"missing-author-4071">>}], Ctx)),
        ?assertEqual([], query([{creator_or_author_id, Person}], z_acl:anondo(Ctx))),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

content_group_category_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Ctx) ->
        {ok, Group} = m_rsc:insert(#{category_id => acl_collaboration_group}, Ctx),
        {ok, A} = m_rsc:insert(#{category_id => article, content_group_id => Group}, Ctx),
        {ok, B} = m_rsc:insert(#{category_id => article}, Ctx),
        R = query([{content_group_category, acl_collaboration_group}], Ctx),
        ?assert(lists:member(A, R)),
        ?assertNot(lists:member(B, R)),
        ?assert(lists:member(A, query([{content_group_category, meta}], Ctx))),
        ?assertNot(lists:member(A, query([{content_group_category, acl_collaboration_group}], z_acl:anondo(Ctx)))),
        ?assertEqual([], query([{content_group_category, <<"missing-category-1428">>}], Ctx)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

query(Args, C) ->
    #search_result{result=Ids} = z_search:search({query, Args}, {1, 1000}, C),
    Ids.
