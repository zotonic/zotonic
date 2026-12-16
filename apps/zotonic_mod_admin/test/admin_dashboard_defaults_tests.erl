%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test dashboard inheritance and permissions for shared layouts.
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

-module(admin_dashboard_defaults_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([scopes/2]).

%% Use the published ACL rules and fresh logons, without test observers.
editor_membership_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:new(zotonic_site_testsandbox),
    Result = z_db:transaction(fun(C) ->
        Admin = z_acl:logon(1, C),
        Group = m_rsc:rid(acl_user_group_editors, Admin),
        Key = <<"acl_user_group:", (integer_to_binary(Group))/binary>>,
        {ok, User} = m_rsc:insert(#{<<"category_id">> => person}, Admin),
        {ok, Member} = m_rsc:insert(#{<<"category_id">> => person}, Admin),
        {ok, _} = m_edge:insert(User, hasusergroup, Group, Admin),
        ok = m_admin_dashboard:save(Key, [<<"texts">>], Admin),
        Editor = z_acl:logon(User, C),
        ?assertEqual({error, eacces}, m_admin_dashboard:save(Key, [], Editor)),
        ?assertEqual({error, eacces}, m_admin_dashboard:save(<<"site">>, [], Editor)),
        ?assertMatch({ok, {[#{id := <<"texts">>}], []}},
            m_admin_dashboard:m_get([<<"panels">>], undefined, Editor)),
        ok = m_admin_dashboard:save([<<"pins">>], Editor),
        ?assertMatch({ok, {[#{id := <<"pins">>}], []}},
            m_admin_dashboard:m_get([<<"panels">>], undefined, z_acl:logon(User, C))),
        Restricted = z_acl:logon(Member, C),
        ?assertEqual({error, eacces}, m_admin_dashboard:m_get([<<"current">>], undefined, Restricted)),
        ?assertEqual({error, eacces}, m_admin_dashboard:select_dashboard(Key, Restricted)),
        throw({rollback, checked})
    end, Anon),
    ?assertEqual({rollback, checked}, Result).

defaults_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual({error, eacces}, m_admin_dashboard:save(<<"site">>, [], Anon)),
    Admin = z_acl:logon(1, Anon),
    Result = z_db:transaction(fun(C) ->
        {ok, {#{scopes := Available}, []}} = editor(<<"user:me">>, C),
        Editors = integer_to_binary(m_rsc:rid(acl_user_group_editors, C)),
        Members = integer_to_binary(m_rsc:rid(acl_user_group_members, C)),
        Keys = [K || #{key := K} <- Available],
        ?assert(lists:member(<<"acl_user_group:", Editors/binary>>, Keys)),
        ?assertNot(lists:member(<<"acl_user_group:", Members/binary>>, Keys)),
        ?assertEqual({error, eacces}, m_admin_dashboard:save(<<"acl_user_group:", Members/binary>>, [], C)),
        ok = z_notifier:observe(acl_admin_pin_scopes, {?MODULE, scopes}, -100, C),
        try
            check_defaults(C)
        after
            z_notifier:detach(acl_admin_pin_scopes, C)
        end,
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

scopes(#acl_admin_pin_scopes{site = Site}, C) ->
    Manager = z_acl:user(C) =:= 1,
    [#{key => <<"team:desk">>, title => <<"News & features">>, editable => Manager,
       applies => not Manager},
     #{key => <<"team:other">>, title => <<"Other">>, editable => true,
       dashboard_editable => false, applies => false},
     Site#{editable => Manager}].

check_defaults(C) ->
    Site = <<"site">>,
    Team = <<"team:desk">>,
    Reader = C#context{user_id = m_rsc:rid(person, C)},
    Original = ids(Reader),
    ?assertEqual({error, eacces}, editor(Team, Reader)),
    ?assertEqual({error, eacces}, m_admin_dashboard:save(Team, [], Reader)),
    ?assertEqual({error, eacces}, m_admin_dashboard:save(<<"team:other">>, [], C)),
    ?assertEqual({error, eacces}, m_admin_dashboard:save(Team, reset, C#context{acl_is_read_only = true})),
    ok = m_admin_saved_search:save(<<"Private title">>, [{<<"qcat">>, <<"text">>}], C),
    [#{id := Search}] = m_admin_saved_search:panels(C),
    ?assertEqual({error, badarg}, m_admin_dashboard:save(Site, [Search], C)),
    Html = dialog(Team, C),
    ?assertNotEqual(nomatch, binary:match(Html, <<"Site dashboard">>)),
    ?assertEqual(nomatch, binary:match(Html, <<"Group defaults">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"News &amp; features">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"Save shared defaults">>)),
    ?assertEqual(nomatch, binary:match(Html, <<"Private title">>)),
    ?assertEqual(nomatch, binary:match(dialog(<<"user:me">>, Reader), <<"<select id=\"dashboard-scope\"">>)),
    SiteIds = [<<"texts">>, <<"media">>],
    SiteForm = [{<<"panel_id">>, I} || I <- SiteIds] ++ [{<<"limit-texts">>, <<"10">>}],
    #context{} = mod_admin:event(#submit{message = {dashboard_save, [{scope, Site}]}},
        z_context:set_q_all(SiteForm, C)),
    ?assertEqual(SiteIds, ids(Reader)),
    TeamIds = lists:reverse(SiteIds),
    ok = m_admin_dashboard:save(Team, {TeamIds, #{<<"wide-texts">> => <<"1">>}}, C),
    ?assertEqual(TeamIds, ids(Reader)),
    ?assertMatch({ok, {#{source := <<"News & features">>}, []}}, editor(<<"user:me">>, Reader)),
    ?assertMatch({ok, {#{source := <<"Site dashboard">>}, []}}, editor(<<"user:me">>, C)),
    ?assertEqual([Search | SiteIds], ids(C)),
    ?assertMatch(#{pagelen := 10, full_width := true}, texts(Reader)),
    ok = m_admin_dashboard:save({TeamIds, #{<<"view-texts">> => <<"compact">>,
        <<"limit-texts">> => <<"10">>, <<"wide-texts">> => <<"1">>}}, Reader),
    {ok, {#{catalogue := Catalogue}, []}} = editor(<<"user:me">>, Reader),
    [Text] = [P || #{id := <<"texts">>} = P <- Catalogue],
    ?assertMatch(#{view := compact, inherited := #{enabled := true, position := 2,
                   view := standard, pagelen := 10, full_width := true}}, Text),
    ReaderHtml = dialog(<<"user:me">>, Reader),
    ?assertNotEqual(nomatch, binary:match(ReaderHtml, <<"data-inherited=\"10\"">>)),
    ?assertNotEqual(nomatch, binary:match(ReaderHtml, <<"data-reset-panel">>)),
    %% Restore just the result count. The other changes must survive a parent update.
    ok = m_admin_dashboard:save({TeamIds, #{<<"limit-texts">> => <<"3">>}}, Reader),
    ?assertMatch(#{pagelen := 3, view := compact}, texts(Reader)),
    ok = m_admin_dashboard:save({TeamIds, #{<<"limit-texts">> => <<"10">>}}, Reader),
    ok = m_admin_dashboard:save(Site, {SiteIds, #{<<"limit-texts">> => <<"20">>}}, C),
    ?assertMatch(#{pagelen := 20, full_width := true, view := compact}, texts(Reader)),
    ok = m_admin_dashboard:save(reset, Reader),
    ?assertMatch(#{pagelen := 20, full_width := true, view := standard}, texts(Reader)),
    ?assertEqual({error, eacces}, m_admin_dashboard:save(Team, reset, Reader)),
    #context{} = mod_admin:event(#postback{message = {dashboard_reset, [{scope, Team}]}}, C),
    ?assertEqual(SiteIds, ids(Reader)),
    ?assertMatch(#{pagelen := 20, full_width := false}, texts(Reader)),
    ok = m_admin_dashboard:save(Site, reset, C),
    ?assertEqual(Original, ids(Reader)).

editor(Key, C) ->
    m_admin_dashboard:m_get([<<"editor">>, Key], undefined, C).

dialog(Key, C) ->
    {Html, _} = z_template:render_to_iolist("_dialog_admin_dashboard.tpl", [{dashboard_scope, Key}], C),
    iolist_to_binary(Html).

panels(C) ->
    {ok, {Panels, []}} = m_admin_dashboard:m_get([<<"panels">>], undefined, C),
    Panels.

ids(C) -> [I || #{id := I} <- panels(C)].

texts(C) ->
    [Texts] = [P || #{id := <<"texts">>} = P <- panels(C)],
    Texts.
