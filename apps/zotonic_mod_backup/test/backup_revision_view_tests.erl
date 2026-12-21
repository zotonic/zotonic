%% @doc Revision selection, structured comparison and restoration on the test site.
-module(backup_revision_view_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

block_diff_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    A = #{<<"type">> => <<"text">>, <<"name">> => <<"intro">>,
          <<"body">> => #trans{tr = [{en, <<"One">>}, {nl, <<"Een">>}]},
          <<"options">> => #{<<"items">> => [#{<<"value">> => <<"One">>}]}},
    B = #{<<"type">> => <<"text">>, <<"name">> => <<"outro">>},
    A1 = A#{<<"body">> => #trans{tr = [{nl, <<"Een">>}, {en, <<"Two">>}]},
            <<"options">> => #{<<"items">> => [#{<<"value">> => <<"Two">>}]}},
    Diff = fun(X,Y) ->
        backup_revision_diff:groups(#{<<"blocks">> => X}, #{<<"blocks">> => Y}, C)
    end,
    ?assertEqual([], Diff([A,B], [A,B])),
    [#{moved := true}, #{moved := true, old_index := 1, new_index := 2, rows := Rows}] =
        Diff([A,B], [B,A1]),
    ?assertMatch([#{language := en, old := <<"One">>, new := <<"Two">>},
                  #{label := <<"Options › Items › 1 › Value"/utf8>>}], Rows),
    ?assertMatch([#{old_index := undefined, new_index := 1}], Diff([A], [B,A])),
    ?assertMatch([#{old_index := 1, new_index := undefined}], Diff([B,A], [A])),
    Break = #{<<"type">> => <<"survey_page_break">>, <<"name">> => <<"abcdefghijklmnop1234">>},
    ?assertEqual([], Diff([Break], [Break#{<<"name">> => <<"abcdefghijklmnop4321">>}])).

revision_flow_test_() -> {timeout, 60, fun revision_flow/0}.

revision_flow() ->
    Anon = z_context:new(zotonic_site_testsandbox),
    C = z_context:set_csp_nonce(z_acl:logon(1, Anon)),
    ok = z_module_manager:activate_await(mod_backup, C),
    {ok, Id} = m_rsc:insert(#{category => article, title => <<"Original">>}, C),
    {ok, Other} = m_rsc:insert(#{category => article, title => <<"Other">>}, C),
    try
        #{snapshot := true, list := [#{current := true}]} = backup_revision_view:load(Id, C),
        Added = #{
            <<"body">> => <<"<p>Later text</p>">>,
            <<"blocks">> => [#{<<"type">> => <<"text">>, <<"body">> => <<"Later block">>}],
            <<"link_follow_url_list">> => [<<"https://example.org/">>],
            <<"custom_field">> => <<"Later value">>
        },
        {ok, Id} = m_rsc:update(Id, Added#{<<"title">> => <<"Second">>}, C),
        {ok, Id} = m_rsc:update(Id, #{<<"title">> => <<"Third">>}, C),
        #{list := [#{current := true}, #{key := Second}, #{key := First}],
          selected := #{key := Second}, newer := #{current := true}} = backup_revision_view:load(Id, C),
        Compare = z_context:set_q(#{<<"revision">> => Second, <<"compare">> => First}, C),
        #{older := #{key := First}, newer := #{key := Second}, selected := #{key := Second}} =
            backup_revision_view:load(Id, Compare),
        ?assertEqual(#{}, backup_revision_view:load(Id, Anon)),
        ?assertMatch(#{unavailable := true}, backup_revision_view:load(Other, Compare)),
        [ ?assertNotEqual(undefined, m_rsc:p(Id, K, C)) || K <- maps:keys(Added) ],
        check_edges(Id, Other, binary_to_integer(First), C),
        [ ?assertEqual(undefined, m_rsc:p(Id, K, C)) || K <- maps:keys(Added) ],
        ok = m_rsc:delete(Id, C),
        #{snapshot := true, selected := #{id := Deleted}} = backup_revision_view:load(Id, C),
        ok = m_backup_revision:revert_resource(Id, Deleted, [], C),
        ?assert(m_rsc:exists(Id,C))
    after
        [m_rsc:delete(I,C) || I <- [Id,Other], m_rsc:exists(I,C)]
    end.

check_edges(Id, Other, Revision, C) ->
    %% Simulate two historical disconnects without waiting for the edge log worker.
    ok = m_backup_revision:edge_delete(Id, relation, Other, C),
    check_latest(Id, C),
    check_latest(Other, C),
    ok = m_backup_revision:edge_delete(Other, relation, Id, C),
    ok = m_backup_revision:revert_resource(Id, Revision, [outgoing_edges], C),
    ?assert(is_integer(m_edge:get_id(Id, relation, Other, C))),
    ?assertEqual(undefined, m_edge:get_id(Other, relation, Id, C)),
    ok = m_backup_revision:revert_resource(Id, Revision, [incoming_edges], C),
    ?assert(is_integer(m_edge:get_id(Other, relation, Id, C))).

check_latest(Id, C) ->
    #{list := [#{current := true, version := V}, #{id := Rev, version := V} | _],
      selected := #{id := Rev}} = backup_revision_view:load(Id, C).

edge_revert_window_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    ok = z_module_manager:activate_await(mod_backup, C),
    {ok, Id} = m_rsc:insert(#{category => article, title => <<"First">>}, C),
    {ok, Other} = m_rsc:insert(#{category => article, title => <<"Other">>}, C),
    try
        {ok, Id} = m_rsc:update(Id, #{title => <<"Second">>}, C),
        %% Place an insert and a delete exactly on the two replay boundaries.
        2 = z_db:q("update backup_revision set created =
            date_trunc('second', now()) - (3 - version) * interval '10 seconds'
            where rsc_id = $1", [Id], C),
        2 = z_db:q("insert into backup_edge_log
            (subject_id, predicate, object_id, is_insert, timestamp)
            select $1, 'relation', $2, version = 1, created - interval '2 seconds'
            from backup_revision where rsc_id = $1 order by created", [Id, Other], C),
        #{list := [#{current := true}, #{key := Second}, #{key := First}],
          edges := [#{resource := Other, added := false}]} = backup_revision_view:load(Id, C),
        Compare = z_context:set_q(#{<<"revision">> => First, <<"compare">> => Second}, C),
        #{edges := [#{resource := Other, added := true}]} = backup_revision_view:load(Id, Compare)
    after
        m_rsc:delete(Id, C),
        m_rsc:delete(Other, C)
    end.

medium_change_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    ok = z_module_manager:activate_await(mod_backup, C),
    {ok, Id} = m_rsc:insert(#{category => image, title => <<"Image">>}, C),
    try
        Props = #{<<"created">> => z_datetime:prev_second(calendar:universal_time(), 60)},
        ok = m_backup_revision:medium_insert(Id, Props, C),
        #{list := [#{current := true}]} = backup_revision_view:load(Id, C),
        ok = m_backup_revision:medium_delete(Id, Props, C),
        check_latest(Id, C)
    after
        m_rsc:delete(Id, C)
    end.
