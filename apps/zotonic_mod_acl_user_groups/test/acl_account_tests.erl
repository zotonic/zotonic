%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(acl_account_tests).
-include_lib("eunit/include/eunit.hrl").

memberships_test_() ->
    {timeout, 30, fun memberships/0}.

memberships() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:set_csp_nonce(z_context:new(zotonic_site_testsandbox)),
    Admin = z_acl:logon(1, C),
    {ok, U} = m_rsc:insert(#{category_id => person, is_published => true}, Admin),
    {ok, Team} = m_rsc:insert(#{category_id => acl_collaboration_group, is_published => true,
                                title => <<"Account team">>}, Admin),
    {ok, Other} = m_rsc:insert(#{category_id => person, is_published => true}, Admin),
    try
        Editors = m_rsc:rid(acl_user_group_editors, C),
        Members = m_rsc:rid(acl_user_group_members, C),
        ?assertEqual({error,eacces}, m_acl_account:change(U, Editors, none, direct, Admin)),
        {ok, _} = m_identity:insert(U, username_pw, <<"acl-account-test">>, Admin),
        Owner = z_acl:logon(U, C),
        Viewer = z_acl:logon(Other, C),
        ?assertEqual({error,eacces}, m_acl_account:memberships(U, Viewer)),
        ReadOnly = z_acl:set_read_only(true, Admin),
        ?assertEqual({error,eacces}, m_acl_account:memberships(U, C)),
        ?assertEqual({error,eacces}, m_acl_account:memberships(1, Owner)),
        ?assertEqual({error,eacces}, m_acl_account:change(1, Editors, none, direct, Admin)),
        ?assertEqual({error,eacces}, m_acl_account:change(U, Team, none, direct, Admin)),
        ?assertEqual({error,eacces}, m_acl_account:change(U, Editors, none, manager, Admin)),
        ?assertEqual({error,eacces}, m_acl_account:change(U, Editors, none, invalid, Admin)),
        lists:foreach(fun(Ctx) ->
            ?assertEqual({error,eacces}, m_acl_account:change(U, Editors, none, direct, Ctx)),
            ?assertEqual({error,eacces}, m_acl_account:change(U, Team, none, member, Ctx)),
            ?assertEqual({error,eacces}, m_acl_account:set_groups(U, [], [Editors], [Editors], Ctx)),
            ?assertNot(contains(render(U, Ctx), <<"account-add-collab">>)),
            ?assertNot(contains(render(U, Ctx), <<"account-set-groups">>))
        end, [Owner, Viewer, C, ReadOnly]),
        ?assert(contains(render(U, Owner), <<"/my-access">>)),
        ?assertMatch({ok, #{direct := [], automatic := [Members]}}, m_acl_account:memberships(U, Admin)),
        Html = render(U, Admin),
        ?assert(contains(Html, <<"account-set-groups">>)),
        ?assertEqual({error,eacces}, m_acl_account:set_groups(U, [], [Members], [Editors], Admin)),
        ?assertEqual(ok, m_acl_account:set_groups(U, [], [Members,Editors], [Members,Editors], Admin)),
        ?assertEqual(ok, m_acl_account:set_groups(U, [Members], [], [], Admin)),
        ?assertEqual({error,stale}, m_acl_account:set_groups(U, [Editors,Members], [], [], Admin)),
        ?assertEqual([Editors], m_edge:objects(U, hasusergroup, C)),
        ?assertEqual(ok, m_acl_account:set_groups(U, [Editors], [], [], Admin)),
        ?assertNot(contains(Html, <<"data-available">>)),
        ?assert(contains(Html, <<"account-add-collab">>)),
        ?assertNot(contains(Html, <<"group_search">>)),
        ?assertNot(contains(Html, <<"account-join">>)),
        ?assertEqual(ok, m_acl_account:change(U, Editors, none, direct, Admin)),
        ?assertEqual({error,stale}, m_acl_account:change(U, Editors, none, direct, Admin)),
        {ok, #{direct := [#{id := Editors}], inherited := Inherited, automatic := []}} =
            m_acl_account:memberships(U, Admin),
        ?assert(lists:member(Members, Inherited)),
        WithDirect = render(U, Admin),
        ?assert(contains(WithDirect, <<"data-inherited">>)),
        ?assertNot(contains(WithDirect, <<"account-remove">>)),
        ?assertEqual({error,stale}, m_acl_account:change(U, Members, direct, none, Admin)),
        ?assertEqual(ok, m_acl_account:change(U, Editors, direct, none, Admin)),
        ?assertMatch({ok, #{automatic := [Members]}}, m_acl_account:memberships(U, Admin)),
        %% Two operators adding the same user must see one successful change.
        Parent = self(),
        Ref = make_ref(),
        Add = fun() -> Parent ! {Ref, m_acl_account:change(U, Team, none, member, Admin)} end,
        spawn(Add),
        spawn(Add),
        Results = [ receive {Ref, Result} -> Result after 5000 -> timeout end || _ <- [1,2] ],
        ?assertEqual([ok, {error,stale}], lists:sort(Results)),
        ?assertEqual(ok, m_acl_account:change(U, Team, member, manager, Admin)),
        ?assertEqual({error,stale}, m_acl_account:change(U, Team, member, none, Admin)),
        ?assertEqual(undefined, m_edge:get_id(Team, hascollabmember, U, C)),
        ?assertMatch({ok, #{collabs := [#{role := manager}]}}, m_acl_account:memberships(U, Admin)),
        ?assertEqual(ok, m_acl_account:change(U, Team, manager, member, Admin)),
        {ok, _} = m_edge:insert(Team, hascollabmanager, U, Admin),
        ?assertEqual(ok, m_acl_account:change(U, Team, both, none, Admin)),
        ?assertMatch({ok, #{collabs := []}}, m_acl_account:memberships(U, Admin))
    after
        m_rsc:delete(Other, Admin),
        m_rsc:delete(Team, Admin),
        m_rsc:delete(U, Admin)
    end.

render(User, Context) ->
    {Html, _} = z_template:render_to_iolist("_account.tpl",
        [{id, User}, {tab, access}, {access_url, <<"/my-access">>}, {is_site_account, true}], Context),
    iolist_to_binary(Html).

contains(Html, Text) ->
    binary:match(Html, Text) =/= nomatch.
