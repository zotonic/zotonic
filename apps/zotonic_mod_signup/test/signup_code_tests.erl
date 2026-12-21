-module(signup_code_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

code_test_() ->
    {setup,
        fun() ->
            Context = #context{site = signup_code_test},
            {ok, Pid} = mod_signup:start_link([{context, Context}]),
            {Pid, Context}
        end,
        fun({Pid, _}) -> gen_server:stop(Pid) end,
        fun({Pid, Context}) -> [
            ?_test(attempts(Pid, Context)),
            ?_test(concurrent_checks(Context))
        ] end}.

attempts(Pid, Context) ->
    Tag = {signup, <<"test@example.com">>},
    Other = {signup, <<"other@example.com">>},
    {ok, Code} = mod_signup:new_onetime_code(Tag, Context),
    {ok, OtherCode} = mod_signup:new_onetime_code(Other, Context),
    Pid ! cg,
    fail_checks(Tag, 5, Context),
    ?assertNot(mod_signup:check_onetime_code(Tag, Code, Context)),
    ?assert(mod_signup:check_onetime_code(Other, OtherCode, Context)),
    {ok, _} = mod_signup:new_onetime_code(Tag, Context),
    fail_checks(Tag, 4, Context),
    {ok, Fresh} = mod_signup:new_onetime_code(Tag, Context),
    fail_checks(Tag, 4, Context),
    ?assert(mod_signup:check_onetime_code(Tag, Fresh, Context)),
    ?assertNot(mod_signup:check_onetime_code(Tag, Fresh, Context)).

fail_checks(Tag, N, Context) ->
    lists:foreach(fun(_) ->
        ?assertNot(mod_signup:check_onetime_code(Tag, <<"wrong">>, Context))
    end, lists:seq(1, N)).

concurrent_checks(Context) ->
    Tag = {signup, <<"race@example.com">>},
    {ok, Code} = mod_signup:new_onetime_code(Tag, Context),
    Parent = self(),
    Pids = [spawn_link(fun() ->
        Parent ! {self(), mod_signup:check_onetime_code(Tag, Code, Context)}
    end) || _ <- lists:seq(1, 8)],
    Results = [receive {Pid, Result} -> Result end || Pid <- Pids],
    ?assertEqual(1, length([ok || true <- Results])).

send_limit_test_() ->
    z_test_support:isolated(fun send_limit/0).

send_limit() ->
    Context = #context{site = signup_send_test},
    {ok, Pid} = mod_signup:start_link([{context, Context}]),
    Email = <<"Test@example.com">>,
    Tag = {signup, <<"test@example.com">>},
    {ok, Code} = mod_signup:new_onetime_code(Tag, Context),
    Modules = [m_identity, z_notifier, z_render, z_email],
    meck:new(m_identity, [passthrough, no_link]),
    meck:new(tl(Modules), [no_link]),
    try
        meck:expect(m_identity, lookup_by_username, fun(_, _) -> undefined end),
        meck:expect(m_identity, lookup_users_by_verified_type_and_key, fun(_, _, _) -> [] end),
        meck:expect(z_notifier, foldl, fun(#logon_options{}, Options, _) -> Options end),
        meck:expect(z_notifier, first, fun
            (#auth_precheck{username = <<"onetime-code-send <test@example.com>">>}, _) ->
                {error, ratelimit};
            (_, _) -> undefined
        end),
        meck:expect(z_render, wire, fun(_, C) -> C end),
        meck:expect(z_render, update, fun(_, #render{vars = Vars}, C) ->
            ?assertEqual(ratelimit, proplists:get_value(error, Vars)),
            C
        end),
        meck:expect(z_render, growl_error, fun(_, C) -> C end),
        Args = [{props, #{<<"email">> => Email}}],
        controller_signup:event(#submit{message = {signup_email_step1, Args}}, Context),
        controller_signup:event(#postback{message = {signup_resend_code, [{email, Email}]}}, Context),
        ?assertEqual(2, meck:num_calls(z_notifier, first,
            [#auth_precheck{username = <<"onetime-code-send <test@example.com>">>}, '_'])),
        ?assertNot(meck:called(z_email, send, 2)),
        ?assert(mod_signup:check_onetime_code(Tag, Code, Context))
    after
        meck:unload(Modules),
        gen_server:stop(Pid)
    end.
