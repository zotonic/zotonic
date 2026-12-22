%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(admin_account_tests).
-include_lib("eunit/include/eunit.hrl").

account_test_() ->
    {timeout, 30, fun account/0}.

account() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:set_csp_nonce(z_context:new(zotonic_site_testsandbox)),
    Admin = z_acl:logon(1, C),
    {ok, User} = m_rsc:insert(#{category_id => person, is_published => true}, Admin),
    {ok, Other} = m_rsc:insert(#{category_id => person, is_published => true}, Admin),
    try
        Widget = "_admin_edit_sidebar_identity_live.tpl",
        ?assertNot(contains(render(Widget, User, [], Admin), <<"data-account-link">>)),
        {ok, Pw} = m_identity:insert(User, username_pw, <<"account-test-user">>, Admin),
        {ok, Secret} = m_identity:insert(User, test_secret, <<"never-show-this">>, Admin),
        {ok, Provider} = m_identity:insert(User, mod_oauth2, <<"example:456">>, Admin),
        Owner = z_acl:logon(User, C),
        ?assert(contains(render(Widget, User, [], Admin), <<"data-account-link">>)),
        ?assertNot(contains(render(Widget, User, [], C), <<"data-account-link">>)),
        admin_identities(Admin, Owner),
        module_tabs(User, Admin, Owner),
        Tabs = "_account.tpl",
        ?assert(contains(render(Tabs, User, [], Admin), <<"data-account-tab=\"identities\"">>)),
        ?assertNot(contains(render(Tabs, User, [], Owner), <<"data-account-tab=\"identities\"">>)),
        Site = render(Tabs, User, [{is_site_account,true}, {overview_url,<<"/my-account">>},
                                   {security_url,<<"/my-security">>}, {sessions_url,<<"/my-sessions">>}], Owner),
        ?assert(contains(Site, <<"/my-account">>)),
        ?assert(contains(Site, <<"/my-sessions">>)),
        ?assert(contains(Site, <<"/my-security">>)),
        security_tab(User, Other, Admin, Owner, C),
        lists:foreach(fun(Ctx) ->
            ?assertNot(contains(render(Tabs, User, [{tab,identities}], Ctx), <<"account-identities">>)),
            ?assertNot(contains(render("_admin_account_identities.tpl", User, [], Ctx), <<"account-identities">>)),
            ?assertEqual({error,eacces}, m_admin_identity:disconnect(User, Provider, Ctx))
        end, [C, Owner]),
        {ok, _} = m_identity:insert(User, mod_oauth2, <<"example:123">>, Admin),
        Identities = render(Tabs, User, [{tab,identities}], Admin),
        {First, _} = binary:match(Identities, <<"example:123">>),
        {Second, _} = binary:match(Identities, <<"example:456">>),
        {Username, _} = binary:match(Identities, <<"data-identity-type=\"username_pw\"">>),
        ?assert(First < Second andalso Second < Username),
        ?assert(contains(Identities, <<"test_secret">>)),
        ?assertNot(contains(Identities, <<"never-show-this">>)),
        ?assert(contains(Identities, <<"account-delete-identity">>)),
        ReadOnly = z_acl:set_read_only(true, Admin),
        ?assertNot(contains(render(Tabs, User, [{tab,identities}], ReadOnly), <<"account-delete-identity">>)),
        ?assertNot(contains(render(Tabs, User, [{tab,identities}, {is_site_account,true}], Admin),
                            <<"account-identities">>)),
        ?assertNot(contains(render(Tabs, User, [], z_acl:logon(Other, C)), <<"account-overview">>)),
        Sessions = fun(Ctx) -> render(Tabs, User, [{tab,sessions}], Ctx) end,
        ?assert(contains(Sessions(Owner), <<"active_sessions_rows">>)),
        ?assert(contains(Sessions(Admin), <<"known_logons">>)),
        ?assertNot(contains(Sessions(C), <<"known_logons">>)),
        session_privacy(User, Pw, Sessions, Owner, Admin),
        ?assertEqual({error,eacces}, m_admin_identity:disconnect(User, Provider, ReadOnly)),
        ?assertEqual({error,eacces}, m_admin_identity:disconnect(User, Secret, Admin)),
        ?assertEqual({error,eacces}, m_admin_identity:disconnect(User, Pw, Admin)),
        ?assertEqual({error,eacces}, m_admin_identity:disconnect(1, Provider, Admin)),
        ?assertEqual({error,eacces}, m_admin_identity:disconnect(Other, Provider, Admin)),
        ?assert(contains(Identities, <<"text-muted">>)),
        ?assertNot(contains(Identities, <<"never-show-this">>)),
        overview(User, Admin, Owner, ReadOnly, C),
        lists:foreach(fun(Ctx) ->
            ?assertEqual({error,eacces}, m_admin_identity:delete_identity(User, Secret, Ctx))
        end, [C, Owner, ReadOnly]),
        ?assertEqual({error,eacces}, m_admin_identity:delete_identity(Other, Secret, Admin)),
        ?assertEqual({error,eacces}, m_admin_identity:delete_identity(User, Pw, Admin)),
        {ok, Totp} = m_identity:insert(User, auth2fa_totp, <<>>, Admin),
        ?assertEqual({error,eacces}, m_admin_identity:delete_identity(User, Totp, Admin)),
        ?assertEqual(ok, m_admin_identity:delete_identity(User, Secret, Admin)),
        ?assertEqual(undefined, m_identity:get(Secret, Admin)),
        ?assertEqual({error,eacces}, m_admin_identity:delete_identity(User, Secret, Admin)),
        Generation = z_auth_generation:clock(C),
        ?assertEqual(ok, m_admin_identity:disconnect(User, Provider, Admin)),
        ?assertNot(z_auth_generation:valid(User, Generation, C)),
        ?assertEqual(undefined, m_identity:get(Provider, Admin)),
        ?assertEqual({error,eacces}, m_admin_identity:disconnect(User, Provider, Admin))
    after
        m_rsc:delete(Other, Admin),
        m_rsc:delete(User, Admin)
    end.

admin_identities(Admin, Owner) ->
    {ok, Id} = m_identity:insert(1, test_secret, z_ids:id(), Admin),
    try
        List = fun(Ctx) -> render("_admin_account_identity_list.tpl", 1, [], Ctx) end,
        ?assert(contains(List(Admin), <<"account-delete-identity">>)),
        Switched = z_context:set(auth_options, #{sudo_user_id => z_acl:user(Owner)}, Admin),
        lists:foreach(fun(Ctx) ->
            ?assertNot(contains(List(Ctx), <<"account-delete-identity">>)),
            ?assertEqual({error,eacces}, m_admin_identity:delete_identity(1, Id, Ctx))
        end, [z_acl:sudo(Owner), Switched, z_acl:set_read_only(true, Admin)]),
        ?assertEqual(ok, m_admin_identity:delete_identity(1, Id, Admin))
    after
        m_identity:delete(Id, Admin)
    end.

module_tabs(User, Admin, Owner) ->
    Overview = render("_account.tpl", User, [], Admin),
    ?assert(contains(Overview, <<"data-account-tab=\"sandbox\"">>)),
    ?assert(contains(Overview, <<"data-account-tab=\"access\"">>)),
    ?assertNot(contains(Overview, <<"id=\"account-sandbox\"">>)),
    ?assertNot(contains(Overview, <<"id=\"account-access\"">>)),
    Sandbox = fun(Vars, Ctx) ->
        contains(render("_account.tpl", User, [{tab, <<"sandbox">>} | Vars], Ctx),
                 <<"id=\"account-sandbox\"">>)
    end,
    ?assert(Sandbox([], Admin)),
    ?assertNot(Sandbox([], Owner)),
    ?assertNot(Sandbox([{is_site_account, true}], Admin)),
    Load = fun(Tab, Viewer, Ctx) ->
        render("_account_tab_load.tpl", User, [{tab, Tab}, {viewer, Viewer}], Ctx)
    end,
    ?assert(contains(Load(<<"sandbox">>, 1, Admin), <<"account-sandbox">>)),
    ?assertNot(contains(Load(<<"sandbox">>, User, Admin), <<"account-sandbox">>)),
    ?assertNot(contains(Load(<<"sandbox">>, User, Owner), <<"account-sandbox">>)),
    ?assertNot(contains(Load(<<"_account_sandbox.tpl">>, 1, Admin), <<"account-sandbox">>)).

session_privacy(User, Pw, Sessions, Owner, Admin) ->
    Module = mod_authentication,
    Key = hide_session_ip_addresses,
    Previous = m_config:get_value(Module, Key, Admin),
    IP = <<"192.0.2.87">>,
    Sid = z_ids:id(),
    Ctx = z_context:set(peer_ip, {192,0,2,87}, z_context:set_session_id(Sid, Owner)),
    Topic = [<<"user">>, User, <<"sessions">>, Sid],
    1 = z_db:q("insert into identity_log (identity_id, rsc_id, user_agent, ip_address)
                values ($1,$2,'Session test',$3)", [Pw, User, IP], Admin),
    ok = z_mqtt:subscribe(Topic, Admin),
    try
        lists:foreach(fun(Hide) ->
            ok = m_config:set_value(Module, Key, z_convert:to_binary(Hide), Admin),
            lists:foreach(fun(Viewer) ->
                Html = Sessions(Viewer),
                ?assert(contains(Html, <<"Session test">>)),
                ?assertEqual(not Hide, contains(Html, IP)),
                {ok, [{_, Address, _}]} = m_identity:logon_history(User, Viewer),
                ?assertEqual(case Hide of true -> undefined; false -> IP end, Address)
            end, [Owner, Admin]),
            ok = z_auth:publish_user_session(Ctx),
            receive
                {mqtt_msg, #{message := #{payload := #{<<"session_id">> := Sid} = Payload}}} ->
                    ?assertEqual(not Hide, maps:is_key(<<"ip_address">>, Payload))
            after 3000 -> error(missing_session)
            end
        end, [false, true, false])
    after
        z_mqtt:unsubscribe(Topic, Admin),
        z_auth:unpublish_user_session(Ctx),
        case Previous of
            undefined -> m_config:delete(Module, Key, Admin);
            _ -> m_config:set_value(Module, Key, Previous, Admin)
        end
    end.

overview(User, Admin, Owner, ReadOnly, C) ->
    Page = render("_account.tpl", User, [], Admin),
    ?assert(contains(Page, <<"#account-email">>)),
    ?assert(contains(Page, <<"account-email-overview">>)),
    ?assert(contains(Page, <<"/admin/log/email">>)),
    ?assert(contains(Page, <<"to=account-test">>)),
    ?assert(contains(Page, <<"account-preferences">>)),
    ?assertNot(contains(render("_account.tpl", User, [], Owner), <<"/admin/log/email">>)),
    ?assertNot(contains(render("_account.tpl", User, [], ReadOnly), <<"account-preferences">>)),
    Save = fun(Lang, Tz, Ctx) -> m_admin_identity:save_preferences(User, Lang, Tz, Ctx) end,
    ?assertEqual({error,eacces}, Save(<<"en">>, <<"UTC">>, ReadOnly)),
    ?assertEqual({error,eacces}, Save(<<"en">>, <<"UTC">>, C)),
    ?assertEqual({error,invalid_preference}, Save(<<"invalid-language">>, undefined, Admin)),
    ?assertEqual({error,invalid_preference}, Save(undefined, <<"invalid-zone">>, Admin)),
    ?assertEqual(ok, Save(<<"en">>, <<"Europe/Amsterdam">>, Admin)),
    ?assertEqual(en, m_rsc:p(User, pref_language, Admin)),
    ?assertEqual(<<"Europe/Amsterdam">>, m_rsc:p(User, pref_tz, Admin)),
    ?assertEqual(ok, Save(<<>>, undefined, Admin)),
    ?assertEqual(undefined, m_rsc:p(User, pref_language, Admin)),
    ?assertEqual(<<"Europe/Amsterdam">>, m_rsc:p(User, pref_tz, Admin)).

security_tab(User, Other, Admin, Owner, C) ->
    Security = fun(Ctx) -> render("_account.tpl", User, [{tab,security}], Ctx) end,
    ReadOnly = z_acl:set_read_only(true, Admin),
    {ok, Linked} = m_identity:insert(User, microsoft, <<"do-not-display-provider-id">>, Admin),
    Page = Security(Admin),
    ?assert(contains(Page, <<"account-password">>)),
    ?assert(contains(Page, <<"Microsoft">>)),
    ?assert(contains(Page, <<"account-disconnect">>)),
    ?assertNot(contains(Page, <<"do-not-display-provider-id">>)),
    ?assertNot(contains(Page, <<"never-show-this">>)),
    ?assertNot(contains(Security(ReadOnly), <<"account-disconnect">>)),
    ?assertNot(contains(Security(ReadOnly), <<"account-password">>)),
    ?assertNot(contains(Security(C), <<"account-security">>)),
    ?assert(contains(Security(Owner), <<"account-security">>)),
    ?assertNot(contains(Security(Owner), <<"account-identities">>)),
    ?assertEqual({error,eacces}, m_admin_identity:m_get([<<"connections">>, User], undefined, C)),
    ?assertEqual({error,eacces}, m_admin_identity:disconnect(User, Linked, Owner)),
    ?assertEqual(ok, m_admin_identity:disconnect(User, Linked, Admin)),
    Email = <<"account-test@example.org">>,
    {ok, Address} = m_identity:insert(User, email, Email, Admin),
    ?assertEqual({error,eacces}, m_admin_identity:prefer_email(User, Address, Admin)),
    ok = m_identity:set_verified(User, email, Email, Admin),
    ?assertEqual({error,eacces}, m_admin_identity:prefer_email(Other, Address, Admin)),
    ?assertEqual({error,eacces}, m_admin_identity:prefer_email(User, Address, ReadOnly)),
    ?assertEqual({error,eacces}, m_admin_identity:prefer_email(User, Address, C)),
    ?assertEqual(ok, m_admin_identity:prefer_email(User, Address, Admin)),
    ?assertEqual(Email, m_rsc:p(User, email_raw, Admin)).

render(Template, User, Vars, Context) ->
    {Html, _} = z_template:render_to_iolist(Template, [{id, User} | Vars], Context),
    iolist_to_binary(Html).

contains(Html, Text) ->
    binary:match(Html, Text) =/= nomatch.
