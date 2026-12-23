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
            ?_test(concurrent_checks(Context)),
            ?_test(grants(Pid, Context))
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

grants(Pid, C) ->
    Email = <<"owner@example.com">>,
    S = z_context:set_session_id(<<"session">>, C#context{client_id = <<"client">>}),
    Ref = mod_signup:new_grant(Email, S),
    ?assert(mod_signup:valid_grant(Ref, <<"Owner@example.com">>, S)),
    ?assertNot(mod_signup:valid_grant(Ref, <<"other@example.com">>, S)),
    ?assertNot(mod_signup:valid_grant(Ref, Email, C)),
    ?assertNot(mod_signup:valid_grant(Ref, Email, S#context{client_id = <<"other">>})),
    ?assertNot(mod_signup:valid_grant(Ref, Email, z_context:set_session_id(<<"other">>, S))),
    ?assertEqual({error, duplicate}, mod_signup:with_grant(Ref, Email, fun() -> {error, duplicate} end, S)),
    ?assert(mod_signup:valid_grant(Ref, Email, S)),
    Parent = self(),
    Workers = [spawn_link(fun() ->
        receive go -> ok end,
        Parent ! {self(), mod_signup:with_grant(Ref, Email, fun() -> ok end, S)}
    end) || _ <- lists:seq(1, 8)],
    [Pid1 ! go || Pid1 <- Workers],
    Results = [receive {W, R} -> R end || W <- Workers],
    ?assertEqual(1, length([ok || ok <- Results])),
    ?assertNot(mod_signup:valid_grant(Ref, Email, S)),
    Expired = mod_signup:new_grant(Email, S),
    Tag = {signup, Email},
    {ok, Code} = mod_signup:new_onetime_code(Tag, S),
    ?assertMatch({match, _}, re:run(Code, <<"^[0-9]{6}$">>)),
    %% Expiry does not depend on the periodic GC timer.
    sys:replace_state(Pid, fun(#{codes := Codes, grants := Grants} = State) ->
        Past = erlang:monotonic_time(millisecond) - 1,
        Expire = fun(_, {A, B, _}) -> {A, B, Past} end,
        State#{codes := [maps:map(Expire, Gen) || Gen <- Codes],
               grants := maps:map(fun(_, {G, _, Status}) -> {G, Past, Status} end, Grants)}
    end),
    ?assertNot(mod_signup:check_onetime_code(Tag, Code, S)),
    ?assertNot(mod_signup:valid_grant(Expired, Email, S)),
    ?assertEqual({error, invalid_grant}, mod_signup:with_grant(Expired, Email, fun() -> ok end, S)).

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
