%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test query selection, previews and deferred dashboard rendering.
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

-module(admin_dashboard_query_tests).
-author("Marc Worrell <marc@worrell.nl>").
-export([allowed/2]).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

query_panel_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    Admin = z_acl:logon(1, Anon),
    %% Initialize the sandbox signing key before the rollback-only transaction.
    _ = z_ids:sign_key(Admin),
    Result = z_db:transaction(fun(C) ->
        check(C, Anon),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

check(C, Anon) ->
    {ok, Id} = m_rsc:insert(#{<<"category_id">> => admin_content_query,
        <<"title">> => <<"Test categories & topics">>, <<"is_published">> => false, <<"query">> => <<"cat=category">>}, C),
    {ok, Other} = m_rsc:insert(#{<<"category_id">> => query,
        <<"title">> => <<"Another test">>, <<"query">> => <<"cat=person">>}, C),
    Number = integer_to_binary(Id),
    Key = <<"query:", Number/binary>>,
    ?assertEqual([], m_admin_dashboard_query:find(Number, Anon)),
    ?assertEqual({error, eacces}, m_admin_dashboard_query:m_get([<<"preview">>, Id, 3], undefined, Anon)),
    ?assertEqual({error, badarg}, m_admin_dashboard:save([<<"query:1">>], C)),
    ?assertEqual({error, badarg}, m_admin_dashboard:save([<<"query:0", Number/binary>>], C)),
    ?assertMatch([#{query_id := Id, admin_query := true} | _], m_admin_dashboard_query:find(Number, C)),
    ?assertMatch([#{query_id := Other, admin_query := false} | _],
        m_admin_dashboard_query:find(integer_to_binary(Other), C)),
    ?assertMatch([#{query_id := Id}], m_admin_dashboard_query:find(<<"CATEGOR">>, C)),
    ?assertEqual([], m_admin_dashboard_query:find(<<"no-such-query-string">>, C)),
    #context{} = mod_admin:event(#postback{message = {dashboard_find_query, [{prefix, <<"target">>}]}},
        z_context:set_q_all([{<<"seq">>, <<"1">>}, {<<"text">>, Number}], C)),
    Matches = m_admin_dashboard_query:find(<<>>, C),
    Picker = render("_admin_dashboard_query_matches.tpl", [{matches, Matches}], C),
    ?assertNotEqual(nomatch, binary:match(Picker, <<"data-add-query=\"", Key/binary, "\"">>)),
    ?assertNotEqual(nomatch, binary:match(Picker, <<"data-remove-query">>)),
    ?assertNotEqual(nomatch, binary:match(Picker, <<"Test categories &amp; topics">>)),
    ?assertNotEqual(nomatch, binary:match(Picker, <<"Unpublished">>)),
    Preview = render("_admin_dashboard_query_preview.tpl", [{query_id, Id}], C),
    ?assertNotEqual(nomatch, binary:match(Preview, <<"qquery_id=", Number/binary>>)),
    ?assertMatch({match, _}, re:run(Preview, <<"Show all [(][0-9]+[)]">>)),
    {ok, {#{items := Items}, []}} = m_admin_dashboard_query:m_get([<<"preview">>, Id, 3], undefined, C),
    ?assertEqual(3, length(Items)),
    ?assert(lists:all(fun(I) -> m_rsc:is_a(I, category, C) end, Items)),
    View = <<"view-", Key/binary>>,
    ok = m_admin_dashboard:save(<<"site">>, {[Key, Key], #{View => <<"counter">>}}, C),
    ?assertMatch([#{id := Key, view := counter}], panels(C)),
    ok = z_notifier:observe(acl_is_allowed, {?MODULE, allowed}, -100, C),
    try
        Reader = z_context:set(denied_query, Id, C#context{user_id = Other, acl = undefined}),
        ?assertEqual([], panels(Reader)),
        ?assertEqual([], m_admin_dashboard_query:find(Number, Reader)),
        ?assertEqual({error, eacces}, m_admin_dashboard_query:m_get([<<"preview">>, Id, 3], undefined, Reader)),
        ?assertEqual({error, badarg}, m_admin_dashboard:save([Key], Reader)),
        Hidden = hd(Items),
        Limited = z_context:set(denied_query, Hidden, Reader),
        {ok, {#{items := Visible}, []}} = m_admin_dashboard_query:m_get([<<"preview">>, Id, 3], undefined, Limited),
        ?assertNot(lists:member(Hidden, Visible))
    after
        z_notifier:detach(acl_is_allowed, C)
    end,
    {Initial, Wired} = z_template:render_to_iolist("_admin_dashboard.tpl", [], C),
    ?assertEqual(nomatch, binary:match(iolist_to_binary(Initial), <<"dashboard-counter">>)),
    Script = iolist_to_binary(z_render:get_script(Wired)),
    %% Exercise the actual visibility postback, including the signed options and target.
    {match, [Slot, Signed]} = re:run(Script,
        <<"z_on_visible[(]'#([^']+)'[^;]*?z_queue_postback[(]'[^']+', '([^']+)'">>,
        [{capture, [1, 2], binary}]),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Initial), <<"id=\"", Slot/binary, "\"">>)),
    {_, _, Target, Msg, action_wires_update} = z_crypto:depickle(Signed, C),
    ?assertEqual(Slot, z_convert:to_binary(Target)),
    Load = #postback{message = Msg, target = Target},
    Update = iolist_to_binary(z_render:get_script(action_wires_update:event(Load, C))),
    ?assertNotEqual(nomatch, binary:match(Update, <<"dashboard-counter">>)),
    ?assertEqual(nomatch, binary:match(Update, <<"Delete search">>)),
    Denied = iolist_to_binary(z_render:get_script(action_wires_update:event(Load, Anon))),
    ?assertEqual(nomatch, binary:match(Denied, <<"dashboard-counter">>)),
    Dialog = render("_dialog_admin_dashboard.tpl", [], C),
    ?assertEqual(nomatch, binary:match(Dialog, <<"data-remove-query">>)),
    ok = m_admin_dashboard:save([], C),
    ?assertEqual([], panels(C)),
    ok = m_admin_dashboard:save(reset, C),
    ?assertMatch([#{id := Key}], panels(C)),
    ok = m_admin_dashboard:save(<<"site">>, reset, C),
    Editors = integer_to_binary(m_rsc:rid(acl_user_group_editors, C)),
    Group = <<"acl_user_group:", Editors/binary>>,
    ok = m_admin_dashboard:save(Group, [Key], C),
    ?assertMatch([#{id := Key}], panels(z_context:set_q(<<"dashboard">>, Group, C))),
    ok = m_admin_dashboard:save(Group, reset, C),
    ok = m_admin_dashboard:save({[Key], #{View => <<"compact">>}}, C),
    ?assertMatch([#{id := Key, view := compact}], panels(C)),
    ok = m_admin_dashboard:save({[], #{<<"keep-", Key/binary>> => <<"1">>}}, C),
    ?assertEqual([], panels(C)),
    ?assertNotEqual(nomatch, binary:match(render("_dialog_admin_dashboard.tpl", [], C), <<"data-remove-query">>)),
    ok = m_admin_dashboard:save([], C),
    ?assert(m_rsc:exists(Id, C)),
    ok = m_admin_dashboard:save([Key], C),
    ?assertMatch([#{id := Key, view := standard}], panels(C)),
    {ok, Id} = m_rsc:update(Id, #{<<"title">> => <<"New title">>, <<"query">> => <<"cat=person">>}, C),
    ?assertMatch([#{title := <<"New title">>}], panels(C)),
    {ok, {#{items := Updated}, []}} = m_admin_dashboard_query:m_get([<<"preview">>, Number, 3], undefined, C),
    ?assert(lists:all(fun(I) -> m_rsc:is_a(I, person, C) end, Updated)),
    {ok, Id} = m_rsc:update(Id, #{<<"query">> => <<"[]">>}, C),
    ?assertEqual([], panels(C)),
    ?assertEqual({error, eacces}, m_admin_dashboard_query:m_get([<<"preview">>, Id, 3], undefined, C)),
    ok = m_rsc:delete(Id, C),
    ?assertEqual([], panels(C)),
    ?assertEqual({error, badarg}, m_admin_dashboard:save([Key], C)).

allowed(#acl_is_allowed{action = use, object = mod_admin}, _) -> true;
allowed(#acl_is_allowed{action = view, object = Id}, C) ->
    case z_context:get(denied_query, C) of
        Id -> false;
        _ -> true
    end;
allowed(_, _) -> undefined.

panels(C) ->
    {ok, {Ps, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
    Ps.

render(Template, Vars, C) ->
    {Html, _} = z_template:render_to_iolist(Template, Vars, C),
    iolist_to_binary(Html).
