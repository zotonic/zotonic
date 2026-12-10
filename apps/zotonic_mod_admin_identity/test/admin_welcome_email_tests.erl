-module(admin_welcome_email_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

send_without_changing_credentials_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    ok = meck:new(z_email, [passthrough, no_link]),
    ok = meck:expect(z_email, send_render, fun(To, Template, Vars, _Ctx) ->
        ?assertEqual(<<"welcome@example.test">>, To),
        ?assertEqual("email_admin_new_user.tpl", Template),
        ?assertEqual(<<"welcome-test-708">>, proplists:get_value(username, Vars)),
        ?assertEqual(undefined, proplists:get_value(password, Vars)),
        {ok, <<"mock-message-id">>}
    end),
    try
        Result = z_db:transaction(fun(Ctx) ->
            {ok, Id} = m_rsc:insert(#{category_id => person, email => <<"welcome@example.test">>}, Ctx),
            {ok, _} = m_identity:insert(Id, username_pw, <<"welcome-test-708">>, Ctx),
            Before = m_identity:get_rsc_by_type(Id, username_pw, Ctx),
            ?assertEqual({ok, <<"mock-message-id">>}, m_admin_identity:send_welcome(Id, Ctx)),
            ?assertEqual(Before, m_identity:get_rsc_by_type(Id, username_pw, Ctx)),
            ?assertEqual({error, eacces}, m_admin_identity:send_welcome(Id, z_acl:anondo(Ctx))),
            ?assertEqual({error, eacces}, m_admin_identity:send_welcome(Id, Ctx#context{acl_is_read_only=true})),
            ?assertEqual({error, eacces}, m_admin_identity:send_welcome(1, Ctx)),
            {ok, NoEmail} = m_rsc:insert(#{category_id => person}, Ctx),
            {ok, _} = m_identity:insert(NoEmail, username_pw, <<"welcome-no-email-708">>, Ctx),
            ?assertEqual({error, no_email}, m_admin_identity:send_welcome(NoEmail, Ctx)),
            {ok, NoUsername} = m_rsc:insert(#{category_id => person, email => <<"welcome@example.test">>}, Ctx),
            ?assertEqual({error, no_username}, m_admin_identity:send_welcome(NoUsername, Ctx)),
            ?assertEqual(1, meck:num_calls(z_email, send_render, '_')),
            {rollback, tested}
        end, C),
        ?assertEqual({rollback, tested}, Result)
    after
        meck:unload(z_email)
    end.
