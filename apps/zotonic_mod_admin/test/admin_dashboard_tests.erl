%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test dashboard layout, panel options and rendering.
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

-module(admin_dashboard_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

layout_test() ->
    Panels = maps:from_list([{Id, #{id => Id}} || Id <- [<<"a">>, <<"b">>, <<"c">>, <<"d">>]]),
    Prefs = #{hidden => [<<"b">>], added => [<<"c">>], order => [<<"gone">>, <<"c">>, <<"a">>]},
    Layout = m_admin_dashboard:layout(Panels, [<<"a">>, <<"b">>, <<"d">>], Prefs),
    ?assertEqual([<<"c">>, <<"a">>, <<"d">>], [I || #{enabled := true, id := I} <- Layout]),
    ?assertEqual([<<"b">>], [I || #{enabled := false, id := I} <- Layout]).

ratelimit_alert_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anonymous = z_context:set_language(en, z_context:new(zotonic_site_testsandbox)),
    Admin = z_acl:logon(1, Anonymous),
    Templates = z_module_indexer:find_all(template, <<"_admin_status_alert.tpl">>, Admin),
    [Alert] = [T || #module_index{module = mod_admin} = T <- Templates],
    % Simulate both configurations without changing the running site's modules.
    Modules = z_module_manager:get_modules(Admin),
    try
        z_memo:set('m.active', lists:delete(mod_ratelimit, Modules)),
        Html = render(Alert, Admin),
        ?assertNotEqual(nomatch, binary:match(Html, <<"module_search=mod_ratelimit">>)),
        ?assertNotEqual(nomatch, binary:match(Html, <<"fa-exclamation-triangle">>)),
        ?assertEqual(nomatch, binary:match(Html, <<"<strong>Warning!</strong>">>)),
        ?assertEqual(nomatch, binary:match(render(Alert, Anonymous), <<"mod_ratelimit">>)),
        z_memo:set('m.active', [mod_ratelimit | Modules]),
        ?assertEqual(nomatch, binary:match(render(Alert, Admin), <<"mod_ratelimit">>))
    after
        z_memo:delete('m.active')
    end.

dashboard_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anonymous = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual({error, eacces}, m_admin_dashboard:m_get([<<"panels">>], undefined, Anonymous)),
    ?assertEqual({error, eacces}, m_admin_dashboard:save([], Anonymous)),
    Admin = z_acl:logon(1, Anonymous),
    ?assertEqual({error, eacces}, m_admin_dashboard:save(reset, Admin#context{acl_is_read_only = true})),
    Result = z_db:transaction(fun(C) ->
        ok = m_admin_dashboard:save(reset, C),
        Defaults = ids(C),
        ?assert(lists:member(<<"mailinglist_recent">>, Defaults)),
        ?assert(lists:member(<<"recent_work">>, Defaults)),
        Html = render("_admin_dashboard.tpl", C),
        ?assertEqual(1, length(binary:matches(Html, <<"Recent mailings\n">>))),
        ?assertNotEqual(nomatch, binary:match(Html, <<"Customize panel · Recent mailings"/utf8>>)),
        ?assertNotEqual(nomatch, binary:match(Html, <<"Recently edited by me">>)),
        ?assertNotEqual(nomatch, binary:match(render("_dialog_admin_dashboard.tpl", C), <<"panel_id">>)),
        ?assertEqual({error, badarg}, m_admin_dashboard:save([<<"admin.tpl">>], C)),
        Form = [{<<"panel_id">>, Id} || Id <- [<<"texts">>, <<>>, <<"recent_work">>, <<"texts">>]],
        #context{} = mod_admin:event(#submit{message = {dashboard_save, []}}, z_context:set_q_all(Form, C)),
        ?assertEqual([<<"texts">>, <<"recent_work">>], ids(C)),
        Custom = render("_admin_dashboard.tpl", C),
        ?assertEqual(nomatch, binary:match(Custom, <<"Recent mailings">>)),
        {First, _} = binary:match(Custom, <<"Latest modified texts">>),
        {Second, _} = binary:match(Custom, <<"Recently edited by me">>),
        ?assert(First < Second),
        ?assertNotEqual(nomatch, binary:match(Custom, <<"dashboard-loading">>)),
        Texts = loaded(<<"texts">>, C),
        {match, Buttons} = re:run(<<Custom/binary, Texts/binary>>, <<"dashboard-panel-settings\" id=\"([^\"]+)">>,
            [global, {capture, [1], binary}]),
        ?assertEqual(2, length(lists:usort(Buttons))),
        ReadOnly = render("_admin_dashboard.tpl", C#context{acl_is_read_only = true}),
        ?assertEqual(nomatch, binary:match(ReadOnly, <<"dashboard-panel-settings">>)),
        {Focused, _} = z_template:render_to_iolist("_dialog_admin_dashboard.tpl",
            [{focus_panel, <<"recent_work">>}], C),
        FocusedHtml = iolist_to_binary(Focused),
        ?assertEqual(1, length(binary:matches(FocusedHtml, <<"aria-expanded=\"true\"">>))),
        ?assertEqual(1, length(binary:matches(FocusedHtml, <<"class=\"dashboard-options\">">>))),
        ok = m_admin_dashboard:save([], C),
        ?assertEqual([], ids(C)),
        ok = m_admin_dashboard:save(reset, C),
        ?assertEqual(Defaults, ids(C)),
        check_profiles(z_acl:sudo(C)),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

ids(C) ->
    {ok, {Panels, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
    [Id || #{id := Id} <- Panels].

render(Tpl, C) ->
    {Html, _} = z_template:render_to_iolist(Tpl, [], C),
    iolist_to_binary(Html).

loaded(Key, C) ->
    {ok, {Panels, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
    [Panel] = [P || #{id := Id, lazy := true} = P <- Panels, Id =:= Key],
    {Html, _} = z_template:render_to_iolist("_admin_dashboard_panel_content.tpl",
        [{panel, Panel}, {dashboard_user, z_acl:user(C)}], C),
    iolist_to_binary(Html).

check_profiles(C) ->
    Site = z_context:site(C),
    Group = m_rsc:rid(acl_user_group_managers, C),
    try
        ok = application:set_env(Site, admin_dashboard_panels, [texts, media]),
        ?assertEqual([<<"texts">>, <<"media">>], ids(C)),
        ok = m_admin_dashboard:save([<<"media">>], C),
        ok = application:set_env(Site, admin_dashboard_groups, [
            {unknown_group, [media]}, {acl_user_group_members, [pins]},
            {Group, [recent_work]}, {Group, [texts]}
        ]),
        ?assertEqual([<<"recent_work">>], ids(C)),
        ok = m_admin_dashboard:save([<<"texts">>], C),
        ok = application:unset_env(Site, admin_dashboard_groups),
        ?assertEqual([<<"media">>], ids(C))
    after
        application:unset_env(Site, admin_dashboard_groups),
        application:unset_env(Site, admin_dashboard_panels)
    end.

panel_options_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C0 = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    Result = z_db:transaction(fun(C) ->
        Filters = [{<<"qcat">>, <<"category">>}],
        ok = m_admin_saved_search:save(<<"Original">>, Filters, C),
        [#{id := Key}] = m_admin_saved_search:panels(C),
        TitleKey = <<"title-", Key/binary>>,
        Form = [{<<"panel_id">>, Key}, {TitleKey, <<"  Renamed  ">>},
                {<<"limit-", Key/binary>>, <<"3">>}, {<<"empty-", Key/binary>>, <<"1">>},
                {<<"limit-texts">>, <<"20">>}, {<<"empty-texts">>, <<>>}],
        #context{} = mod_admin:event(#submit{message = {dashboard_save, []}}, z_context:set_q_all(Form, C)),
        {ok, {[#{pagelen := 3, hide_empty := true, title := <<"Renamed">>}], []}} =
            m_admin_dashboard:m_get([<<"panels">>], undefined, C),
        ?assertEqual(nomatch, binary:match(render("_admin_dashboard.tpl", C), <<"<tr>">>)),
        Preview = loaded(Key, C),
        ?assertEqual(3, length(binary:matches(Preview, <<"<tr>">>))),
        Dialog = render("_dialog_admin_dashboard.tpl", C),
        ?assertNotEqual(nomatch, binary:match(Dialog, <<"value=\"20\" selected">>)),
        ?assertNotEqual(nomatch, binary:match(Dialog, <<"value=\"Renamed\"">>)),
        ok = m_admin_saved_search:save(<<"Other">>, Filters, C),
        ?assertEqual({error, duplicate}, m_admin_dashboard:save({[], #{TitleKey => <<"Other">>}}, C)),
        ?assertEqual({error, badarg}, m_admin_dashboard:save({[], #{TitleKey => <<" ">>}}, C)),
        ?assert(lists:member(Key, ids(C))),
        ok = m_admin_dashboard:save(reset, C),
        {ok, {Panels, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
        ?assertMatch([#{pagelen := 5, hide_empty := false, title := <<"Renamed">>}],
                     [P || #{id := Id} = P <- Panels, Id =:= Key]),
        {Empty, _} = z_template:render_to_iolist("admin_widget_dashboard_latest.tpl",
            [{panel, #{hide_empty => true}}, {items, []}, {headline, <<"Hidden">>}], C),
        ?assertEqual(<<>>, z_string:trim(iolist_to_binary(Empty))),
        {Latest, _} = z_template:render_to_iolist("admin_widget_dashboard_latest.tpl",
            [{cat, category}, {panel, #{pagelen => 3}}], C),
        ?assertEqual(3, length(binary:matches(iolist_to_binary(Latest), <<"data-href=">>))),
        ok = m_admin_dashboard:save({[<<"mailinglist_recent">>],
            #{<<"empty-mailinglist_recent">> => <<"1">>, <<"limit-mailinglist_recent">> => <<"3">>}}, C),
        ?assertEqual(nomatch, binary:match(render("_admin_dashboard.tpl", C), <<"Recent mailings">>)),
        {ok, Mailing} = m_rsc:insert(#{<<"category_id">> => text}, C),
        {ok, List} = m_rsc:insert(#{<<"category_id">> => mailinglist}, C),
        4 = z_db:q("insert into mailinglist_run (page_id, mailinglist_id, status)
                    select $1, $2, 'completed' from generate_series(1,4)", [Mailing, List], C),
        ?assertEqual(3, length(m_mailinglist_run:list({recent, 3}, C))),
        %% The live scomp clears dbc, so render the inner template on this
        %% transaction's connection to see the uncommitted mailing runs.
        {Runs, _} = z_template:render_to_iolist("_admin_dashboard_mailinglist_runs.tpl",
            [{panel, #{pagelen => 3, hide_empty => true}}], C),
        ?assertEqual(3, length(binary:matches(iolist_to_binary(Runs), <<"Recipient preference">>))),
        throw({rollback, checked})
    end, z_acl:logon(1, C0)),
    ?assertEqual({rollback, checked}, Result).

presentation_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C0 = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    Result = z_db:transaction(fun(C) ->
        ok = m_admin_saved_search:save(<<"All categories">>, [{<<"qcat">>, <<"category">>}], C),
        [#{id := Key}] = m_admin_saved_search:panels(C),
        Layout = [<<"texts">>, Key, <<"recent_work">>],
        Form = #{<<"wide-", Key/binary>> => <<"1">>, <<"view-", Key/binary>> => <<"counter">>,
                 <<"limit-", Key/binary>> => <<"3">>, <<"view-recent_work">> => <<"counter">>,
                 <<"view-texts">> => <<"unknown">>},
        ok = m_admin_dashboard:save({Layout, Form}, C),
        {ok, {[#{columns := [#{view := standard}]}, #{wide := #{id := Key, view := counter}},
               #{columns := [#{view := counter}]}], []}} = m_admin_dashboard:m_get([<<"rows">>], undefined, C),
        Dashboard = render("_admin_dashboard.tpl", C),
        Dialog = render("_dialog_admin_dashboard.tpl", C),
        ?assertNotEqual(nomatch, binary:match(Dialog, <<"value=\"counter\" selected">>)),
        ?assertNotEqual(nomatch, binary:match(Dialog, <<"name=\"wide-", Key/binary, "\" value=\"1\"">>)),
        ?assertEqual(1, length(binary:matches(Dashboard, <<"class=\"dashboard-counter\"">>))),
        {match, Slots} = re:run(Dashboard, <<"id=\"([^\"]+-slot)\"">>, [global, {capture, [1], binary}]),
        ?assertEqual(2, length(lists:usort(Slots))),
        Search = loaded(Key, C),
        ?assertNotEqual(nomatch, binary:match(Search, <<"class=\"dashboard-counter\"">>)),
        {ok, #search_result{result = [N]}} = m_search:search(<<"latest">>,
            #{<<"cat">> => <<"category">>, <<"options">> => #{is_count_rows => true}}, C),
        ?assert(N > 3),
        Count = <<">", (integer_to_binary(N))/binary, "</a>">>,
        ?assertNotEqual(nomatch, binary:match(Search, Count)),
        {Counter, _} = z_template:render_to_iolist("admin_widget_dashboard_latest.tpl",
            [{panel, #{view => counter}}, {cat, <<"category">>}, {headline, <<"Count">>}], C),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Counter), Count)),
        lists:foreach(fun(View) ->
            ok = m_admin_dashboard:save({[Key], #{<<"view-", Key/binary>> => View}}, C),
            Html = loaded(Key, C),
            ?assertNotEqual(nomatch, binary:match(Html, <<"dashboard-", View/binary>>)),
            ?assertEqual(3, length(binary:matches(Html, <<"/admin/edit/">>)))
        end, [<<"compact">>, <<"thumbnails">>]),
        throw({rollback, checked})
    end, z_acl:logon(1, C0)),
    ?assertEqual({rollback, checked}, Result).
