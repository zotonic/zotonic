%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test dashboard selection, persistence and revoked access.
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

-module(admin_dashboard_selection_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([scopes/2, allowed/2]).

selection_test_() ->
    {timeout, 45, fun selection/0}.

selection() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual({error, eacces}, m_admin_dashboard:select_dashboard(<<"site">>, Anon)),
    Admin = z_acl:logon(1, Anon),
    Active = z_module_manager:active(mod_tkvstore, Admin),
    case Active of
        true -> ok;
        false ->
            ?assertEqual(temporary, m_admin_dashboard:select_dashboard(<<"site">>, Admin)),
            ?assertNotEqual(nomatch, binary:match(footer(Admin), <<"mod_tkvstore">>)),
            ok = z_module_manager:activate_await(mod_tkvstore, Admin)
    end,
    ok = z_notifier:observe(acl_admin_pin_scopes, {?MODULE, scopes}, -100, Admin),
    ok = z_notifier:observe(acl_is_allowed, {?MODULE, allowed}, -100, Admin),
    try
        ?assertEqual(nomatch, binary:match(footer(Admin), <<"mod_tkvstore">>)),
        Result = z_db:transaction(fun(C) ->
            {ok, User} = m_rsc:insert(#{<<"category_id">> => person}, C),
            Reader = C#context{user_id = User, acl = undefined},
            check(C, Reader),
            throw({rollback, checked})
        end, Admin),
        ?assertEqual({rollback, checked}, Result)
    after
        z_notifier:detach(acl_admin_pin_scopes, Admin),
        z_notifier:detach(acl_is_allowed, Admin),
        case Active of
            true -> ok;
            false -> z_module_manager:deactivate(mod_tkvstore, Admin)
        end
    end.

footer(Context) ->
    {Html, _} = z_template:render_block_to_iolist(footer, "admin.tpl", [], Context),
    iolist_to_binary(Html).

scopes(#acl_admin_pin_scopes{site = Site, purpose = dashboard}, C) ->
    [#{key => <<"team:desk">>, title => <<"News & features">>, editable => z_acl:user(C) =:= 1,
       dashboard_editable => z_acl:user(C) =:= 1 orelse z_context:get(manager, C) =:= true,
       applies => z_acl:user(C) =/= 1 andalso z_context:get(revoked, C) =/= true},
     #{key => <<"team:disabled">>, title => <<"Disabled">>, editable => true, dashboard_eligible => false},
     Site#{editable => z_acl:user(C) =:= 1}];
scopes(#acl_admin_pin_scopes{purpose = pins}, _) -> [].

allowed(#acl_is_allowed{action = use, object = mod_admin}, _) -> true;
allowed(#acl_is_allowed{action = use, object = mod_admin_config}, _) -> false;
allowed(_, _) -> undefined.

check(Admin, Reader) ->
    Mine = <<"user:me">>,
    Team = <<"team:desk">>,
    Site = <<"site">>,
    ?assertEqual({error, eacces}, m_admin_dashboard:save(<<"team:disabled">>, [], Admin)),
    ?assertEqual({error, eacces}, m_admin_dashboard:select_dashboard(Team, Admin)),
    ok = m_admin_dashboard:save(Site, [<<"texts">>], Admin),
    submit_dashboard(Team, <<"media">>, Admin),
    ?assertEqual(Team, maps:get(scope, current(Admin))),
    submit_dashboard(Site, <<"unknown-panel">>, Admin),
    ?assertEqual(Team, maps:get(scope, current(Admin))),
    submit_dashboard(Site, <<"texts">>, Admin),
    ?assertEqual(Site, maps:get(scope, current(Admin))),
    ok = m_admin_dashboard:select_dashboard(Mine, Admin),
    ok = m_admin_dashboard:save([<<"pins">>], Reader),
    ?assertEqual([Mine, Site, Team], [K || #{key := K} <- maps:get(choices, current(Admin))]),
    ?assertEqual([<<"texts">>], ids(Admin)),
    ?assertMatch(#{scope := Mine, edit_scope := Mine}, current(Admin)),
    ?assertMatch(#{scope := Site, edit_scope := Site}, current(z_context:set_q(<<"dashboard">>, Site, Admin))),
    ?assertEqual([<<"pins">>], ids(Reader)),
    ?assertEqual(temporary, m_admin_dashboard:select_dashboard(Team, Reader#context{acl_is_read_only = true})),
    ?assertEqual([<<"media">>], ids(z_context:set_q(<<"dashboard">>, Team, Reader))),
    #context{} = mod_admin:event(#postback{message = {dashboard_select, []}},
        z_context:set_q(<<"triggervalue">>, Team, Admin)),
    ?assertEqual([<<"media">>], ids(Admin)),
    ?assertEqual(Mine, maps:get(scope, current(Reader))),
    ok = m_admin_dashboard:select_dashboard(Site, Reader),
    ?assertEqual([<<"texts">>], ids(Reader)),
    ?assertMatch(#{scope := Site, edit_scope := Mine}, current(Reader)),
    ?assertMatch(#{scope := Team, edit_scope := Team}, current(Admin)),
    ?assertMatch({ok, {[#{edit_scope := Team}], []}}, m_admin_dashboard:m_get([<<"panels">>], undefined, Admin)),
    {Page, _} = z_template:render_block_to_iolist(content, "admin.tpl", [], Admin),
    Html = iolist_to_binary(Page),
    ?assertNotEqual(nomatch, binary:match(Html, <<"value=\"team:desk\" selected">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"News &amp; features">>)),
    ?assertEqual(nomatch, binary:match(Html, <<"team:disabled">>)),
    ok = m_admin_dashboard:select_dashboard(Team, Reader),
    ?assertEqual([<<"media">>], ids(Reader)),
    ?assertMatch(#{scope := Team, edit_scope := Mine}, current(Reader)),
    Revoked = z_context:set(revoked, true, Reader),
    ?assertEqual({error, eacces}, m_admin_dashboard:select_dashboard(Team, Revoked)),
    ?assertEqual(Mine, maps:get(scope, current(Revoked))),
    ?assertEqual(Mine, maps:get(scope, current(z_context:set_q(<<"dashboard">>, Team, Revoked)))),
    %% Managing a group permits explicit selection without inheriting its layout.
    Manager = z_context:set(manager, true, Revoked),
    ok = m_admin_dashboard:select_dashboard(Mine, Manager),
    submit_dashboard(Team, <<"media">>, Manager),
    ?assertMatch(#{scope := Team, edit_scope := Team}, current(Manager)),
    ?assertEqual([<<"texts">>, <<"pins">>], ids(z_context:set_q(<<"dashboard">>, Mine, Manager))),
    ?assertEqual(Mine, maps:get(scope, current(Revoked))),
    submit_dashboard(Mine, <<"pins">>, Reader),
    ?assertEqual(Mine, maps:get(scope, current(Reader))),
    ok = m_admin_dashboard:save(Team, reset, Admin),
    ?assertEqual(Mine, maps:get(scope, current(Admin))),
    ok = m_admin_dashboard:select_dashboard(Mine, Admin),
    await_saved(integer_to_binary(z_acl:user(Reader)), Mine, 100).

submit_dashboard(Scope, Panel, C) ->
    #context{} = mod_admin:event(#submit{message = {dashboard_save, [{scope, Scope}]}},
        z_context:set_q_all([{<<"panel_id">>, Panel}], C)).

await_saved(Key, Expected, N) ->
    C = z_context:new(zotonic_site_testsandbox),
    case z_db:q1("select props from tkvstore where type = 'admin_dashboard' and key = $1", [Key], C) of
        Expected -> ok;
        _ when N > 0 ->
            timer:sleep(10),
            await_saved(Key, Expected, N-1)
    end.

current(C) ->
    {ok, {Current, []}} = m_admin_dashboard:m_get([<<"current">>], undefined, C),
    Current.

ids(C) ->
    {ok, {Panels, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
    [Id || #{id := Id} <- Panels].
