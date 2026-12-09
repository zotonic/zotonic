-module(admin_user_search_tests).
-moduledoc("Regression tests for admin user lookup and ordering.").

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

user_search_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Ctx) ->
        {ok, A} = m_rsc:insert(#{category_id => person, title => <<"Alpha">>}, Ctx),
        {ok, B} = m_rsc:insert(#{category_id => person, title => <<"Beta">>}, Ctx),
        {ok, _} = m_identity:insert(A, username_pw, <<"admin-search-needle_%">>, Ctx),
        {ok, _} = m_identity:insert(A, username_pw, <<"admin-search-needle-second">>, Ctx),
        {ok, _} = m_identity:insert(B, username_pw, <<"admin-search-needle-other">>, Ctx),
        % Explicit dates make both directions deterministic without sleeping.
        z_db:q("update rsc set created = '2020-01-01', modified = '2022-01-01', "
               "pivot_title = 'alpha', pivot_tsv = to_tsvector('english', 'quasar') where id = $1", [A], Ctx),
        z_db:q("update rsc set created = '2021-01-01', modified = '2021-01-01', "
               "pivot_title = 'beta', pivot_tsv = to_tsvector('english', '') where id = $1", [B], Ctx),
        Text = <<"ADMIN-SEARCH-NEEDLE">>,
        ?assertEqual([A, B], users(Text, <<"title">>, Ctx)),
        ?assertEqual([B, A], users(Text, <<"-title">>, Ctx)),
        ?assertEqual([A, B], users(Text, <<"created">>, Ctx)),
        ?assertEqual([B, A], users(Text, <<"-created">>, Ctx)),
        ?assertEqual([B, A], users(Text, <<"modified">>, Ctx)),
        ?assertEqual([A, B], users(Text, <<"-modified">>, Ctx)),
        ?assertEqual([A], users(<<"needle_%">>, <<"title">>, Ctx)),
        ?assert(lists:member(A, users(<<"quasar">>, <<"title">>, Ctx))),
        ?assertEqual(users(Text, undefined, Ctx), users(Text, <<"created; select 1">>, Ctx)),
        ?assertEqual([B], users_page(Text, <<"title">>, {2, 1}, Ctx)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

username_permission_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    #search_sql{where=Where} = mod_admin_identity:observe_search_query(
        #search_query{search={users, [{text, <<"someone">>}]}, offsetlimit={1, 1000}}, C),
    ?assertEqual(nomatch, binary:match(iolist_to_binary(Where), <<"username.key">>)).

users(Text, Sort, C) ->
    users_page(Text, Sort, {1, 1000}, C).

users_page(Text, Sort, Page, C) ->
    #search_result{result=Ids} = z_search:search(
        {users, [{text, Text}, {sort, Sort}]}, Page, C),
    Ids.

admin_templates_compile_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    lists:foreach(fun({App, Names}) ->
        lists:foreach(fun(Name) ->
            File = filename:join([code:priv_dir(App), "templates", Name]),
            ?assertMatch({ok, _}, template_compiler:compile_file(
                File, [{runtime, z_template_compiler_runtime}], C))
        end, Names)
    end, [
        {zotonic_mod_admin_identity, ["admin_users.tpl"]},
        {zotonic_mod_admin, ["_admin_menu.tpl", "_admin_edit_content.query.tpl",
                            "_admin_edit_content_query_help.tpl"]},
        {zotonic_mod_acl_user_groups, ["_admin_acl_rule_row.tpl",
                                     "_admin_acl_rules_list_header.tpl"]}
    ]).

user_search_form_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    C1 = z_context:set_q([{<<"qs">>, <<"demo">>}, {<<"qsort">>, <<"-created">>},
                         {<<"persons">>, <<"1">>}], C),
    Content = z_template:render_block(content, "admin_users.tpl", [], C1),
    {Html, _} = z_render:render_to_iolist(Content, C1),
    {match, [Form]} = re:run(iolist_to_binary(Html),
        "<form[^>]*id=\"admin-users-filter\".*?</form>",
        [dotall, {capture, first, binary}]),
    Action = iolist_to_binary(["action=\"", z_dispatcher:url_for(admin_user, C1), "\""]),
    ?assertNotEqual(nomatch, binary:match(Form, Action)),
    ?assertNotEqual(nomatch, binary:match(Form, <<"type=\"search\" name=\"qs\"">>)),
    ?assertNotEqual(nomatch, binary:match(Form, <<"value=\"demo\"">>)),
    ?assertNotEqual(nomatch, binary:match(Form, <<"value=\"-created\" selected">>)),
    ?assertNotEqual(nomatch, binary:match(Form, <<"checked=\"checked\"">>)).

user_group_filter_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Ctx) ->
        {ok, Group} = m_rsc:insert(#{category_id => acl_user_group}, Ctx),
        {ok, A} = m_rsc:insert(#{category_id => person}, Ctx),
        {ok, B} = m_rsc:insert(#{category_id => person}, Ctx),
        {ok, _} = m_identity:insert(A, username_pw, <<"group-filter-1273-a">>, Ctx),
        {ok, _} = m_identity:insert(B, username_pw, <<"group-filter-1273-b">>, Ctx),
        {ok, _} = m_edge:insert(A, hasusergroup, Group, Ctx),
        F = fun(G) ->
            #search_result{result=Ids} = z_search:search(
                {users, [{text, <<"group-filter-1273">>}, {user_group, G}]}, {1,1000}, Ctx),
            Ids
        end,
        ?assertEqual([A], F(Group)),
        ?assertEqual([B], F(acl_user_group_members)),
        ?assertEqual([], F(<<"missing-group-1273">>)),
        ?assertEqual([], F(A)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

user_group_permission_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    #search_sql{where=Where} = mod_admin_identity:observe_search_query(
        #search_query{search={users, [{user_group, acl_user_group_members}]}, offsetlimit={1, 1000}}, C),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Where), <<"false">>)).
