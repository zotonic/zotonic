%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(auth_passkey_signup_tests).
-include_lib("eunit/include/eunit.hrl").
-export([reject_signup/3]).
-include_lib("zotonic_core/include/zotonic.hrl").

signup_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun({C, _}) ->
        [{"Signup observer feedback survives rollback", fun() -> observer_feedback(C) end},
         {"Password and passkey compete for one email", {timeout, 30, fun() -> competing_forms(C) end}},
         {"Rollback if the first credential cannot be stored", {timeout, 30, fun() -> rollback(C) end}} |
         [{atom_to_list(Engine), {timeout, 95, fun() -> browser(Engine, C) end}}
         || {Engine, Flag} <- [{chrome, "ZOTONIC_PASSKEY_BROWSER"}, {firefox, "ZOTONIC_PASSKEY_FIREFOX"},
                               {mandatory, "ZOTONIC_PASSKEY_BROWSER"},
                               {unsupported, "ZOTONIC_PASSKEY_BROWSER"},
                               {password_fallback, "ZOTONIC_PASSKEY_BROWSER"}],
            os:getenv(Flag) =:= "1"]]
    end}.

setup() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),
    Activate = [M || M <- [mod_signup, mod_auth_passkey], not z_module_manager:active(M, C)],
    [ok = z_module_manager:activate_await(M, C) || M <- Activate],
    ok = z_module_manager:upgrade_await(C),
    ok = await_signup_templates(C, 100),
    {C, Activate}.

%% Module activation can overlap an earlier asynchronous index scan.
%% Wait for the optional credential choice before opening a browser.
await_signup_templates(C, Remaining) ->
    case z_module_indexer:find(template, <<"_signup_credential_choice.tpl">>, C) of
        {ok, _} -> ok;
        {error, enoent} when Remaining > 0 ->
            case Remaining rem 10 of
                0 -> z_module_indexer:reindex(C);
                _ -> ok
            end,
            timer:sleep(100),
            await_signup_templates(C, Remaining - 1);
        {error, enoent} -> error(signup_template_missing)
    end.

cleanup({C, Activate}) ->
    [z_module_manager:deactivate(M, C) || M <- lists:reverse(Activate)],
    ok.

reject_signup(signup_check, {ok, #{<<"email">> := <<"rejected@example.com">>}, _}, Ctx) ->
    case z_context:get(reject_signup, Ctx) of
        feedback -> {error, z_context:set(form_message, <<"Invitation required">>, Ctx)};
        reason -> {error, invitation_required}
    end;
reject_signup(_, Acc, _) -> Acc.

observer_feedback(C) ->
    Email = <<"rejected@example.com">>,
    Submit = fun(Reason, Store) ->
        Credential = case Store of
            undefined -> <<"a-strong-RandomPass123%">>;
            _ -> passkey
        end,
        Identities = [{identity, {username_pw, {Email, Credential}, true, true}},
                      {identity, {email, Email, false, true}}],
        mod_signup:signup_verified(undefined, #{<<"email">> => Email}, Identities, Store,
                                   z_context:set(reject_signup, Reason, C))
    end,
    ok = z_notifier:observe(signup_check, {?MODULE, reject_signup}, 1, C),
    try
        lists:foreach(fun(Store) ->
            ?assertEqual({error, invitation_required}, Submit(reason, Store)),
            {error, #context{dbc = undefined} = Feedback} = Submit(feedback, Store),
            ?assertEqual(<<"Invitation required">>, z_context:get(form_message, Feedback))
        end, [undefined, fun(_, _) -> error(unexpected_insert) end]),
        ?assertEqual([], m_identity:lookup_users_by_verified_type_and_key(email, Email, C))
    after
        z_notifier:detach(signup_check, C)
    end.

competing_forms(C) ->
    Email = <<"signup-race@example.com">>,
    Props = #{<<"email">> => Email, <<"title">> => <<"Signup race">>},
    Parent = self(),
    Submit = fun(Name, Credential, Store) ->
        spawn_link(fun() ->
            S = [{identity, {username_pw, {Name, Credential}, true, true}},
                 {identity, {email, Email, false, true}}],
            receive go -> ok end,
            Parent ! {self(), mod_signup:signup_verified(undefined, Props, S, Store, C)}
        end)
    end,
    Password = Submit(<<"race-password">>, <<"a-strong-RandomPass123%">>, undefined),
    Passkey = Submit(<<"race-passkey">>, passkey, fun(_, _) -> {ok, test} end),
    try
        Password ! go,
        Passkey ! go,
        Results = [receive {Pid, Result} -> Result after 15000 -> error(timeout) end || Pid <- [Password, Passkey]],
        ?assertMatch([{error, duplicate}, {ok, _, _}], lists:sort(Results)),
        ?assertMatch([_], m_identity:lookup_users_by_verified_type_and_key(email, Email, C))
    after
        [m_rsc:delete(proplists:get_value(rsc_id, I), z_acl:logon(1, C))
            || I <- m_identity:lookup_users_by_verified_type_and_key(email, Email, C)]
    end.

rollback(C) ->
    Email = <<"rollback-signup@example.com">>,
    Props = #{<<"email">> => Email, <<"title">> => <<"Test signup">>},
    Identities = [{identity, {username_pw, {Email, passkey}, true, true}},
                  {identity, {email, Email, false, true}}],
    Self = self(),
    Store = fun(Id, _) -> Self ! {attempted, Id}, {error, duplicate_credential} end,
    ?assertEqual({error, invalid_passkey}, mod_signup:signup_with_passkey(Props, Identities, Store, C)),
    receive
        {attempted, Id} ->
            ?assertEqual(false, z_db:q1("select exists(select 1 from rsc where id=$1)", [Id], C))
    after 1000 -> error(no_store_attempt)
    end,
    ?assertEqual(undefined, m_identity:lookup_by_username(Email, C)),
    ?assertEqual([], m_identity:lookup_users_by_verified_type_and_key(email, Email, C)),
    ?assertEqual({error, invalid_passkey}, mod_signup:signup_with_passkey(Props,
        [{user_id, 1} | Identities], Store, C)).

browser(mandatory, C) ->
    Admin = z_acl:logon(1, C),
    Previous = m_config:get_value(mod_auth2fa, mode, C),
    try
        ok = m_config:set_value(mod_auth2fa, mode, <<"3">>, Admin),
        run(mandatory, C)
    after
        case Previous of
            undefined -> m_config:delete(mod_auth2fa, mode, Admin);
            _ -> m_config:set_value(mod_auth2fa, mode, Previous, Admin)
        end
    end;
browser(Engine, C) when Engine =:= password_fallback; Engine =:= unsupported ->
    Admin = z_acl:logon(1, C),
    Previous = m_config:get_value(mod_authentication, password_disable_leak_check, C),
    try
        ok = m_config:set_value(mod_authentication, password_disable_leak_check, <<"1">>, Admin),
        run(Engine, C)
    after
        case Previous of
            undefined -> m_config:delete(mod_authentication, password_disable_leak_check, Admin);
            _ -> m_config:set_value(mod_authentication, password_disable_leak_check, Previous, Admin)
        end
    end;
browser(Engine, C) -> run(Engine, C).

run(Engine, C) ->
    Email = <<"signup-", (binary:encode_hex(crypto:strong_rand_bytes(8), lowercase))/binary, "@example.com">>,
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Parent = self(),
    ok = meck:new(z_email, [passthrough, no_link]),
    try
        ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> {ok, <<"mock">>} end),
        ok = meck:expect(z_email, send, fun
            (#email{to = To, html_tpl = "email_signup_code.tpl", vars = Vars}, _) when To =:= Email ->
                Parent ! {code, proplists:get_value(code, Vars)},
                {ok, <<"mock">>};
            (_, _) -> {ok, <<"mock">>}
        end),
        Script = filename:absname("apps/zotonic_mod_auth_passkey/test/browser/manage.mjs"),
        Port = open_port({spawn_executable, os:find_executable("node")},
                         [binary, exit_status, use_stdio, stderr_to_stdout, {args, [Script]}]),
        Password = <<"Aa9!", (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
        Prefill = case Engine of
            chrome -> prefilled_signup(Email, C);
            password_fallback -> prefilled_signup(Email, C);
            _ -> #{}
        end,
        PasswordSignup = Engine =:= password_fallback orelse Engine =:= unsupported,
        Params = Prefill#{origin => Origin, username => Email, signup => true, firefox => Engine =:= firefox,
                   mandatory => Engine =:= mandatory, fallback => PasswordSignup,
                   unsupported => Engine =:= unsupported, password => Password},
        true = port_command(Port, [json:encode(Params), $\n]),
        wait_browser(Port),
        ?assertEqual(case PasswordSignup of true -> 0; false -> 1 end,
            meck:num_calls(z_email, sendq_render,
                [Email, "email_passkey_changed.tpl", [{passkey_action, signup_passkey}], '_'])),
        [Identity] = m_identity:lookup_users_by_verified_type_and_key(email, Email, C),
        User = proplists:get_value(rsc_id, Identity),
        case Prefill of
            #{signupUrl := _} ->
                ?assertEqual([{Email, true, true}, {<<"other-", Email/binary>>, false, false}],
                    z_db:q("select key, is_unique, is_verified from identity
                            where rsc_id=$1 and type='email' order by is_verified desc", [User], C));
            _ -> ok
        end,
        ?assertEqual(Engine =:= mandatory, m_auth2fa:is_totp_enabled(User, C)),
        case PasswordSignup of
            true ->
                ?assertEqual({ok, User}, m_identity:check_username_pw(Email, Password, C)),
                ?assertEqual(0, z_db:q1("select count(*) from auth_passkey where rsc_id=$1", [User], C));
            false ->
                ?assertEqual(false, m_auth_passkey:password_available(User, C)),
                ?assertEqual(Engine =:= chrome,
                    z_db:q1("select revoked is not null from auth_passkey where rsc_id=$1", [User], C)),
                ?assertMatch({error, _}, m_identity:check_username_pw(Email, Password, C)),
                ?assertEqual(1, z_db:q1("select count(*) from auth_passkey where rsc_id=$1 and last_used is not null",
                                       [User], C))
        end
    after
        meck:unload(z_email),
        [m_rsc:delete(proplists:get_value(rsc_id, I), z_acl:logon(1, C)) || I <- m_identity:lookup_users_by_verified_type_and_key(email, Email, C)]
    end.

%% Exercise the public signup URL with an unrelated address first and
%% a case variant of the mailbox that will receive the verification code.
prefilled_signup(Email, C) ->
    Sid = z_ids:id(),
    Props = [{ready_page, <<"/logon/passkeys">>},
             {identity, {email, <<"other-", Email/binary>>, false, false}},
             {identity, {email, string:uppercase(Email), true, false}}],
    {ok, Url} = z_notifier:first(#signup_url{props = #{<<"email">> => Email}, signup_props = Props},
                                 z_context:set_session_id(Sid, C)),
    #{signupUrl => Url, signupSid => Sid}.

wait_browser(Port) ->
    receive
        {code, Code} ->
            true = port_command(Port, [z_convert:to_binary(Code), $\n]),
            wait_browser(Port);
        {Port, {data, Data}} ->
            io:format("~ts", [Data]),
            wait_browser(Port);
        {Port, {exit_status, 0}} -> ok;
        {Port, {exit_status, N}} -> error({browser_exit, N})
    after 80000 ->
        port_close(Port),
        error(browser_timeout)
    end.
