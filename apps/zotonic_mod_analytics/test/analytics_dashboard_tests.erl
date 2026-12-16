%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test analytics panels on the admin dashboard.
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

-module(analytics_dashboard_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

dashboard_test_() ->
    {timeout, 45, fun dashboard/0}.

dashboard() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    Admin = z_acl:logon(1, Anon),
    Active = z_module_manager:active(mod_analytics, Admin),
    try
        case Active of
            true -> ok;
            false -> ok = z_module_manager:activate_await(mod_analytics, Admin)
        end,
        z_module_indexer:reindex(Admin),
        await_template(Admin, 100),
        ?assertEqual([], m_analytics:dashboard_collectors(Anon)),
        ?assertEqual({error, eacces}, m_analytics:m_get([<<"panel">>, 1], undefined, Anon)),
        ?assertEqual({error, enoent}, m_analytics:m_get([<<"panel">>, -1], undefined, Admin)),
        Result = z_db:transaction(fun(C) ->
            {ok, {Catalogue, []}} = m_admin_dashboard:m_get([<<"catalogue">>], undefined, C),
            Analytics = [P || #{collector_id := _} = P <- Catalogue],
            [#{id := Key, collector_id := Id, enabled := false} | _] = Analytics,
            ?assertEqual([I || #{id := I} <- m_analytics:dashboard_collectors(C)],
                         [I || #{collector_id := I} <- Analytics]),
            ok = m_admin_dashboard:save([Key], C),
            Initial = render(C),
            ?assertNotEqual(nomatch, binary:match(Initial, <<"dashboard-loading">>)),
            ?assertEqual(nomatch, binary:match(Initial, <<"dashboard-analytics">>)),
            ?assertEqual(nomatch, binary:match(Initial, <<"z-chart-svg">>)),
            Chart = loaded(C),
            ?assertNotEqual(nomatch, binary:match(Chart, <<"dashboard-analytics">>)),
            ?assertNotEqual(nomatch, binary:match(Chart, <<"z-chart-svg">>)),
            ok = m_admin_dashboard:save({[Key], #{<<"view-", Key/binary>> => <<"counter">>}}, C),
            Counter = loaded(C),
            ?assertEqual(nomatch, binary:match(Counter, <<"z-chart-svg">>)),
            ?assertNotEqual(nomatch, binary:match(Counter, <<"events in the last 24 hours">>)),
            1 = z_db:q("update analytics_collector set state='paused' where id=$1", [Id], C),
            ?assertEqual({error, enoent}, m_analytics:m_get([<<"panel">>, Id], undefined, C)),
            ?assertEqual(nomatch, binary:match(render(C), <<"dashboard-loading">>)),
            throw({rollback, checked})
        end, Admin),
        ?assertEqual({rollback, checked}, Result)
    after
        case Active of
            true -> ok;
            false -> z_module_manager:deactivate(mod_analytics, Admin)
        end
    end.

loaded(C) ->
    {ok, {[#{lazy := true} = Panel], []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
    {Html, _} = z_template:render_to_iolist("_admin_dashboard_panel_content.tpl",
        [{panel, Panel}, {dashboard_user, z_acl:user(C)}], C),
    iolist_to_binary(Html).

render(C) ->
    {Html, _} = z_template:render_to_iolist("_admin_dashboard.tpl", [], C),
    iolist_to_binary(Html).

await_template(C, Remaining) ->
    case z_module_indexer:find(template, <<"_admin_dashboard_analytics.tpl">>, C) of
        {ok, _} -> ok;
        {error, enoent} when Remaining > 0 ->
            timer:sleep(50),
            await_template(C, Remaining - 1)
    end.
