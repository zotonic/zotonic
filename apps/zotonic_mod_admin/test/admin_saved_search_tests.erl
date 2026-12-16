%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test personal saved searches and reusable admin queries.
%% @end

%% Copyright 2026 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(admin_saved_search_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

saved_search_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anonymous = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    Admin = z_acl:logon(1, Anonymous),
    Filters = [{<<"qcat">>, <<"category">>}, {<<"qsort">>, <<"-id">>}],
    Name = <<"Categories & more">>,
    ?assertEqual({error, eacces}, m_admin_saved_search:save(Name, Filters, Anonymous)),
    ?assertEqual({error, eacces}, m_admin_saved_search:save(Name, Filters, Admin#context{acl_is_read_only = true})),
    ?assertEqual({error, eacces}, m_admin_saved_search:save_query(Name, Filters, Anonymous)),
    ?assertEqual({error, eacces}, m_admin_saved_search:save_query(Name, Filters, Admin#context{acl_is_read_only = true})),
    Result = z_db:transaction(fun(C) ->
        ?assertEqual({error, badarg}, m_admin_saved_search:save(Name, [{<<"qargs_raw">>, <<"x">>}], C)),
        ?assertEqual({error, badarg}, m_admin_saved_search:save(<<"  ">>, Filters, C)),
        #context{} = mod_admin:event(#submit{message = {dashboard_search_save, [{filters, Filters}]}},
            z_context:set_q(<<"search_title">>, Name, C)),
        ?assertEqual({error, duplicate}, m_admin_saved_search:save(Name, Filters, C)),
        [#{search_id := Id, id := Key}] = m_admin_saved_search:panels(C),
        Path = [<<"preview">>, Id],
        {ok, {#{items := Items, url := Url}, []}} = m_admin_saved_search:m_get(Path, undefined, C),
        ?assertNotEqual(nomatch, binary:match(Url, <<"qcat=category">>)),
        ?assertNotEqual(nomatch, binary:match(Url, <<"qsort=-id">>)),
        ?assertEqual(5, length(Items)),
        {ok, {#search_result{result = Expected}, []}} = m_search:m_get([<<"paged">>,
            {query, [{query_id, admin_overview_query}, {is_published, all}, {qargs, true},
                     {zsort, <<"-modified">>}, {pagelen, 5}]}], undefined, z_context:set_q_all(Filters, C)),
        ?assertEqual(Expected, Items),
        ?assertEqual({error, eacces}, m_admin_saved_search:m_get(Path, undefined, Anonymous)),
        Other = C#context{acl = admin, user_id = m_rsc:rid(person, C)},
        ?assertEqual({error, enoent}, m_admin_saved_search:m_get(Path, undefined, Other)),
        ?assertEqual({error, enoent}, m_admin_saved_search:delete(Id, Other)),
        Initial = render("_admin_dashboard.tpl", [], C),
        ?assertEqual(nomatch, binary:match(Initial, <<"qcat=category">>)),
        {ok, {Panels, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
        [Panel] = [P || #{search_id := SearchId, lazy := true} = P <- Panels, SearchId =:= Id],
        Html = render("_admin_dashboard_panel_content.tpl", [{panel, Panel}, {dashboard_user, z_acl:user(C)}], C),
        ?assertNotEqual(nomatch, binary:match(Html, <<"Categories &amp; more">>)),
        ?assertNotEqual(nomatch, binary:match(Html, <<"qcat=category">>)),
        ?assertNotEqual(nomatch, binary:match(render("_dialog_admin_dashboard_search.tpl",
            [{filters, Filters}], C), <<"search_title">>)),
        {Overview, _} = z_template:render_block_to_iolist(content, "admin_overview.tpl", [], z_context:set_q_all(Filters, C)),
        OverviewHtml = iolist_to_binary(Overview),
        {Heading, _} = binary:match(OverviewHtml, <<"Search results">>),
        {Toggle, _} = binary:match(OverviewHtml, <<"Save search">>),
        {Dashboard, _} = binary:match(OverviewHtml, <<"Add to dashboard">>),
        {Save, _} = binary:match(OverviewHtml, <<"Save as admin query">>),
        {Table, _} = binary:match(OverviewHtml, <<"id=\"check-all\"">>),
        ?assert(Heading < Toggle andalso Toggle < Dashboard andalso Dashboard < Save andalso Save < Table),
        {End, _} = binary:match(OverviewHtml, <<"</ul>">>, [{scope, {Toggle, Table - Toggle}}]),
        ?assert(Save < End),
        check_save_query(Filters, Expected, C),
        ok = m_admin_dashboard:save([Key], C),
        ok = m_admin_saved_search:delete(Id, C),
        ?assertEqual([], m_admin_saved_search:panels(C)),
        ?assertEqual({error, enoent}, m_admin_saved_search:m_get(Path, undefined, C)),
        check_query_resource(C),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

render(Template, Vars, Context) ->
    {Html, _} = z_template:render_to_iolist(Template, Vars, Context),
    iolist_to_binary(Html).

check_query_resource(C) ->
    {ok, Query} = m_rsc:insert(#{
        <<"category_id">> => admin_content_query,
        <<"title">> => <<"Category list">>,
        <<"query">> => <<"cat=category">>
    }, C),
    Args = [{<<"qquery_id">>, integer_to_binary(Query)}, {<<"qpage">>, <<"2">>}],
    ok = m_admin_saved_search:save(<<"Site query">>, Args, C),
    [#{search_id := Id}] = m_admin_saved_search:panels(C),
    Path = [<<"preview">>, Id],
    {ok, {#{items := Items, url := Url}, []}} = m_admin_saved_search:m_get(Path, undefined, C),
    ?assertEqual(nomatch, binary:match(Url, <<"qpage">>)),
    ?assertEqual(5, length(Items)),
    ?assert(lists:all(fun(R) -> m_rsc:is_a(R, category, C) end, Items)),
    {ok, Query} = m_rsc:update(Query, #{<<"query">> => <<"[]">>}, C),
    ?assertEqual({ok, {undefined, []}}, m_admin_saved_search:m_get(Path, undefined, C)),
    ?assertEqual({error, badarg}, m_admin_saved_search:save(<<"Empty">>, Args, C)),
    {ok, Query} = m_rsc:update(Query, #{<<"category_id">> => text, <<"query">> => <<"cat=category">>}, C),
    ?assertEqual({ok, {undefined, []}}, m_admin_saved_search:m_get(Path, undefined, C)),
    ok = m_rsc:delete(Query, C),
    ?assertEqual({ok, {undefined, []}}, m_admin_saved_search:m_get(Path, undefined, C)).

check_save_query(Filters, Expected, C) ->
    Dialog = render("_dialog_admin_dashboard_search.tpl", [{filters, Filters}, {as_query, true}], C),
    ?assertNotEqual(nomatch, binary:match(Dialog, <<"Save as admin query">>)),
    {ok, Id} = m_admin_saved_search:save_query(<<"Recent categories">>, Filters, C),
    ?assert(m_rsc:is_a(Id, admin_content_query, C)),
    ?assertEqual(false, m_rsc:p(Id, is_published, C)),
    #search_result{result = Pages} = z_search:search({query, [{query_id, Id}]}, {1, 5}, C),
    ?assertEqual(Expected, Pages),
    Args = [{<<"qs">>, <<"a & b\ncat=person">>}, {<<"qhasobject">>, <<"1">>},
            {<<"qhasobjectpredicate">>, <<"author">>}, {<<"qpage">>, <<"2">>}],
    {ok, Complex} = m_admin_saved_search:save_query(<<"Connections">>, Args, C),
    #{<<"q">> := Terms} = z_search_props:from_text(z_html:unescape(m_rsc:p(Complex, query, C))),
    #{<<"q">> := Original} = z_search_props:from_qargs(Args),
    ?assertEqual([], Original -- Terms),
    ?assertNot(lists:any(fun(#{<<"term">> := K}) -> K =:= <<"cat">> end, Terms)).
