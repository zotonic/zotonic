%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(auth_passkey_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([suffix/2]).

passkey_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun({C, _}) ->
        [{atom_to_list(Test), {timeout, 60, fun() -> with_users(Fun, C) end}}
         || {Test, Fun} <- [
            {registration, fun registration/3},
            {signup_challenges, fun signup_challenges/3},
            {management, fun management/3},
            {account_security, fun account_security/3},
            {login, fun login/3},
            {login_policy, fun login_policy/3},
            {second_factor, fun second_factor/3},
            {second_factor_policy, fun second_factor_policy/3},
            {parallel_sessions, fun parallel_sessions/3},
            {parallel_factors, fun parallel_factors/3},
            {login_counter, fun login_counter/3},
            {notifications, fun notifications/3},
            {handoff_replay, fun handoff_replay/3},
            {generation_isolation, fun generation_isolation/3},
            {login_recovery_race, fun login_recovery_race/3},
            {password_revocation_race, fun password_revocation_race/3},
            {registration_recovery_race, fun registration_recovery_race/3},
            {factor_invalidation, fun factor_invalidation/3},
            {recovery_sessions, fun recovery_sessions/3},
            {admin_recovery, fun admin_recovery/3},
            {verified_reminders, fun verified_reminders/3},
            {totp_replay, fun totp_replay/3},
            {forced_enrollment, fun forced_enrollment/3},
            {admin_totp, fun admin_totp/3},
            {required_methods, fun required_methods/3},
            {module_lifecycle, fun module_lifecycle/3},
            {account_removal, fun account_removal/3},
            {account_merge, fun account_merge/3},
            {password_recovery, fun password_recovery/3},
            {configuration, fun configuration/3},
            {acl, fun acl/3},
            {disabled, fun disabled/3},
            {storage, fun storage/3},
            {schema_upgrade, fun schema_upgrade/3},
            {password_change_totp, fun password_change_totp/3},
            {concurrent_registration, fun concurrency/3},
            {session_binding, fun session_binding/3},
            {challenge_accounts, fun challenge_accounts/3},
            {concurrent_take, fun concurrent_take/3},
            {challenge_limits, fun challenge_limits/3},
            {peer_limit, fun peer_limit/3},
            {expiry, fun expiry/3},
            {module_restart, fun module_restart/3}
         ]] ++ browser_tests(C)
    end}.

setup() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),
    Active = z_module_manager:active(mod_auth_passkey, C),
    ok = z_module_manager:activate_await(mod_auth_passkey, C),
    ok = z_module_manager:upgrade_await(C),
    {C, Active}.

cleanup({C, false}) -> z_module_manager:deactivate(mod_auth_passkey, C);
cleanup({_, true}) -> ok.

with_users(Fun, C) ->
    % The sandbox starts asynchronous site setup jobs. Avoid starting a
    % fresh pair of database fixtures while the pool is already busy.
    wait_for_pool(C, 100),
    Admin = z_acl:logon(1, C),
    Alice = account(Admin),
    Bob = account(Admin),
    try
        Fun(z_acl:logon(Alice, C), z_acl:logon(Bob, C), C)
    after
        m_rsc:delete(Alice, Admin),
        m_rsc:delete(Bob, Admin)
    end,
    ?assertEqual(0, z_db:q1("select count(*) from auth_passkey_user where rsc_id in ($1,$2)", [Alice,Bob], C)),
    ?assertEqual(0, z_db:q1("select count(*) from auth_passkey where rsc_id in ($1,$2)", [Alice,Bob], C)).

wait_for_pool(_, 0) -> error(database_pool_busy);
wait_for_pool(C, N) ->
    case z_db:is_low_load(C) of
        true -> ok;
        false ->
            timer:sleep(100),
            wait_for_pool(C, N - 1)
    end.

account(Admin) ->
    {ok, User} = m_rsc:insert(#{<<"category_id">> => person, <<"is_published">> => true,
                              <<"seo_noindex">> => true, <<"title">> => <<"Passkey test">>}, Admin),
    Username = <<"passkey-test-", (integer_to_binary(User))/binary>>,
    ok = m_identity:set_username_pw(User, Username, z_ids:password(), Admin),
    User.

suffix({auth_passkey_is_public_suffix, Id}, _C) -> Id =:= <<"co.uk">>.

configuration(A, _B, C) ->
    {ok, #{rp_id := <<"localhost">>, origins := [Origin]}} = z_auth_passkey:rp(C),
    ?assertMatch(<<"https://localhost", _/binary>>, Origin),
    ?assertEqual({ok,10}, z_auth_passkey:max_credentials(C)),
    {ok, H} = m_auth_passkey:user_handle(A),
    Admin = z_acl:logon(1, C),
    Set = fun(K, V) -> ok = m_config:set_value(mod_auth_passkey, K, V, Admin) end,
    try
        Set(rp_id, <<"example.org">>),
        Set(origins, <<"https://badexample.org">>),
        ?assertEqual({error, invalid_origins}, z_auth_passkey:rp(C)),
        Set(origins, <<"https://login.example.org, https://example.org">>),
        ?assertEqual({error, suffix_check_required}, z_auth_passkey:rp(C)),
        z_notifier:observe(auth_passkey_is_public_suffix, {?MODULE, suffix}, C),
        Set(rp_name, <<"Test">>),
        {ok, #{rp_name := <<"Test">>, origins := [_,_]}} = z_auth_passkey:rp(C),
        {ok, H2} = m_auth_passkey:user_handle(A),
        ?assertNotEqual(H, H2),
        Set(rp_id, <<"co.uk">>),
        Set(origins, <<"https://login.co.uk">>),
        ?assertEqual({error, public_suffix}, z_auth_passkey:rp(C)),
        lists:foreach(fun(V) ->
            Set(max_credentials, V),
            ?assertEqual({error,invalid_limit}, z_auth_passkey:max_credentials(C))
        end, [<<"wrong">>, <<"0">>, <<"65">>])
    after
        z_notifier:detach(auth_passkey_is_public_suffix, C),
        %% Restore the valid limit before removing overrides. A concurrent
        %% config cache fill during cleanup must not retain an invalid value.
        Set(max_credentials, <<"10">>),
        [ok = m_config:delete(mod_auth_passkey, K, Admin) || K <- [max_credentials, rp_id, rp_name, origins]],
        z_depcache:flush(config, C)
    end,
    ?assertEqual({ok,10}, z_auth_passkey:max_credentials(C)),
    ?assertEqual({ok,H}, m_auth_passkey:user_handle(A)).

acl(A, B, C) ->
    {ok, H} = m_auth_passkey:user_handle(A),
    Key = credential(H, <<"test">>),
    {ok, Row} = m_auth_passkey:insert(Key, <<"Laptop">>, A),
    Switched = z_context:set(auth_options, #{sudo_user_id => z_acl:user(B)}, A),
    Denied = [C, z_acl:logon(1, C), z_acl:sudo(A), Switched],
    lists:foreach(fun(Ctx) ->
        ?assertEqual({error,eacces}, m_auth_passkey:m_get([<<"list">>], undefined, Ctx)),
        ?assertEqual({error,eacces}, m_auth_passkey:lookup(<<"test">>, Ctx))
    end, Denied),
    Auto = z_context:set(auth_options, #{auth_service => <<"autologon_cookie">>}, A),
    lists:foreach(fun(Ctx) ->
        ?assertEqual({error,eacces}, m_auth_passkey:user_handle(Ctx)),
        ?assertEqual({error,eacces}, m_auth_passkey:insert(Key, <<"Other">>, Ctx)),
        ?assertEqual({error,eacces}, m_auth_passkey:revoke(Row, Ctx))
    end, [Auto, z_acl:set_read_only(true, A) | Denied]),
    ?assertEqual({ok,[]}, m_auth_passkey:list(B)),
    ?assertEqual({error,enoent}, m_auth_passkey:lookup(<<"test">>, B)),
    ?assertEqual({error,enoent}, m_auth_passkey:revoke(Row, B)),
    ?assertEqual({error,wrong_owner}, m_auth_passkey:insert(Key, <<"Other">>, B)),
    ?assertEqual({error,unknown_path}, m_auth_passkey:m_get([<<"lookup">>], undefined, A)),
    ok = m_identity:delete_username(z_acl:user(A), z_acl:logon(1, C)),
    ?assertEqual({error,eacces}, m_auth_passkey:list(A)).

account_security(A, B, C) ->
    ok = auth_passkey_test_support:await_template(<<"_admin_edit_sidebar_identity_actions.tpl">>, C),
    ok = z_dispatcher:update(C),
    User = z_acl:user(A),
    Admin = session(z_acl:logon(1, C)),
    Render = fun(Ctx) ->
        {Html, _} = z_template:render_to_iolist(
            "_account_security.tpl", [{id, User}], z_context:set_csp_nonce(Ctx)),
        iolist_to_binary(Html)
    end,
    Links = fun(Ctx) -> binary:matches(Render(Ctx), <<"/logon/passkeys">>) end,
    ?assertEqual([], Links(Admin)),
    {ok, Handle} = m_auth_passkey:user_handle(A),
    {ok, Row} = m_auth_passkey:insert(credential(Handle, <<"widget">>), <<"Phone">>, A),
    ?assertMatch([_], Links(A)),
    ?assertEqual(nomatch, binary:match(Render(A), <<"/logon/passkeys/revoke/">>)),
    ?assertEqual([], Links(B)),
    ?assertEqual([], Links(z_acl:set_read_only(true, A))),
    ?assertEqual([], Links(z_acl:set_read_only(true, Admin))),
    ?assertMatch([_], Links(Admin)),
    Revoke = <<"/logon/passkeys/revoke/", (integer_to_binary(User))/binary>>,
    ?assertNotEqual(nomatch, binary:match(Render(Admin), Revoke)),
    ok = m_auth_passkey:revoke(Row, A),
    ?assertEqual([], Links(Admin)).

disabled(A, _B, C) ->
    {ok, H} = m_auth_passkey:user_handle(A),
    Key = credential(H, <<"test">>),
    {ok, Row} = m_auth_passkey:insert(Key, <<"Phone">>, A),
    User = z_acl:user(A),
    {ok, User} = m_rsc:update(User, #{<<"is_published">> => false}, z_acl:logon(1, C)),
    ?assertEqual({error,eacces}, m_auth_passkey:lookup(<<"test">>, A)),
    ?assertEqual({error,eacces}, m_auth_passkey:insert(Key, <<"Other">>, A)),
    ?assertEqual({error,eacces}, m_auth_passkey:revoke(Row, A)).

storage(A, B, C) ->
    {ok, H} = m_auth_passkey:user_handle(A),
    {ok, H2} = m_auth_passkey:user_handle(B),
    ?assertNotEqual(H, H2),
    %% Maximum-sized credential and AAGUID starting with the bytea term marker.
    Id = <<16#01326a3a:32, (crypto:strong_rand_bytes(1019))/binary>>,
    Key = (credential(H, Id))#{aaguid => <<16#01326a3a:32, 0:96>>},
    Insert = fun(K) -> m_auth_passkey:insert(K, <<"Laptop">>, A) end,
    [ ?assertEqual({error,invalid_credential}, Insert(Bad)) || Bad <- [
        Key#{credential_id => <<0:8192>>}, Key#{rp_id => <<"elsewhere.org">>},
        Key#{algorithm => -257}, Key#{backup_eligible => false},
        Key#{credential_public_key_cbor => <<>>}, Key#{sign_count => -1}
    ] ],
    {ok, Row} = Insert(Key),
    ok = mod_auth_passkey:manage_schema(install, C),
    {ok, Stored} = m_auth_passkey:lookup(Id, A),
    ?assertEqual(maps:without([user_verified, authenticator_extensions], Key), Stored),
    {ok, {[Info], []}} = m_auth_passkey:m_get([<<"list">>], undefined, A),
    ?assertMatch(#{<<"id">> := Row, <<"name">> := <<"Laptop">>}, Info),
    ?assertEqual(#{}, maps:with([<<"user_handle">>, <<"credential_id">>, <<"public_key">>], Info)),
    ?assertEqual({error,duplicate_credential}, Insert(Key)),
    ?assertEqual({error,duplicate_credential}, m_auth_passkey:insert(Key#{user_handle => H2}, <<"Phone">>, B)),
    ok = m_auth_passkey:revoke(Row, A),
    ?assertEqual({ok,[]}, m_auth_passkey:list(A)),
    ?assertEqual({error,enoent}, m_auth_passkey:lookup(Id, A)),
    ?assertEqual({error,enoent}, m_auth_passkey:revoke(Row, A)),
    ?assertEqual({error,duplicate_credential}, Insert(Key)).

%% Shadow the site tables only on the test connection. Include an old
%% handle whose login was replaced and one whose login was removed.
schema_upgrade(_, _, C) ->
    Result = z_db:transaction(fun(Ctx) ->
        z_db:q("create temporary table identity (
                    id int primary key, rsc_id int, type text, created timestamptz
                ) on commit drop", Ctx),
        z_db:q("create temporary table auth_passkey_user (
                    rsc_id int, rp_id text, user_handle bytea, created timestamptz,
                    primary key (rsc_id, rp_id)
                ) on commit drop", Ctx),
        z_db:q("create temporary table auth_passkey (
                    id int primary key, rsc_id int, rp_id text, credential_id bytea,
                    foreign key (rsc_id, rp_id) references auth_passkey_user on delete cascade
                ) on commit drop", Ctx),
        z_db:q("insert into identity values
                    (10,2,'username_pw',now()), (11,3,'username_pw',now()+interval '1 day'),
                    (12,4,'email',now())", Ctx),
        z_db:q("insert into auth_passkey_user
                select n, 'example.org', decode(repeat('ab',32),'hex'), now()
                from generate_series(2,4) as n", Ctx),
        z_db:q("insert into auth_passkey select rsc_id, rsc_id, rp_id, decode('affe','hex')
                from auth_passkey_user", Ctx),
        ok = mod_auth_passkey:manage_schema({upgrade, 2}, Ctx),
        ?assertEqual([{2,10},{3,undefined},{4,undefined}],
            z_db:q("select rsc_id, identity_id from auth_passkey_user order by rsc_id", Ctx)),
        ok = m_auth_passkey:reconcile(Ctx),
        ?assertEqual([{2, <<"affe">>}],
            z_db:q("select rsc_id, encode(credential_id,'hex') from auth_passkey", Ctx)),
        1 = z_db:q("delete from pg_temp.identity where id=10", Ctx),
        1 = z_db:q("insert into identity values (13,2,'username_pw',now())", Ctx),
        ok = mod_auth_passkey:manage_schema({upgrade, 2}, Ctx),
        ok = m_auth_passkey:reconcile(Ctx),
        ?assertEqual(0, z_db:q1("select count(*) from auth_passkey", Ctx)),
        ok
    end, C),
    ?assertEqual(ok, Result).

%% Only the HTTP body is stubbed. Exercise the real logon observer, TOTP
%% counter, password transaction and session generation for each account.
password_change_totp(A, B, C) ->
    with_config(mod_authentication, password_disable_leak_check, <<"1">>, fun() ->
        ok = meck:new(z_controller_helper, [passthrough, no_link]),
        try
            ok = meck:expect(z_controller_helper, decode_request, fun(_, Ctx) ->
                {z_context:get(test_body, Ctx), Ctx}
            end),
            change_with_totp(A, false, C),
            change_with_totp(B, true, C)
        after
            meck:unload(z_controller_helper)
        end
    end, C).

change_with_totp(A, Expired, C) ->
    User = z_acl:user(A),
    Old = password(A, C),
    New = z_convert:to_binary(z_ids:password()),
    Secret = crypto:strong_rand_bytes(20),
    Admin = z_acl:logon(1, C),
    ok = m_auth2fa:totp_set(User, Secret, Admin),
    ok = m_identity:set_expired(User, Expired, Admin),
    Bound = z_auth_generation:capture(session(A)),
    Before = z_auth_generation:snapshot(Bound),
    Change = fun(Code) ->
        Body = #{<<"cmd">> => <<"change">>, <<"password">> => Old,
                 <<"password_reset">> => New, <<"passcode">> => Code},
        Mime = {<<"application">>, <<"json">>, []},
        {Response, _} = controller_authentication:process(<<"POST">>, Mime, Mime,
            z_context:set(test_body, Body, Bound)),
        json:decode(iolist_to_binary(Response))
    end,
    ?assertMatch(#{<<"error">> := <<"passcode">>}, Change(<<"invalid">>)),
    ?assert(z_auth_generation:valid(User, Before, C)),
    Code = totp(Secret),
    ?assertMatch(#{<<"status">> := <<"ok">>}, Change(Code)),
    ?assertNot(z_auth_generation:valid(User, Before, C)),
    ?assertNot(m_auth2fa:is_valid_totp(User, Code, C)),
    ?assertEqual({error, need_passcode}, m_identity:check_username_pw(m_identity:get_username(User, C), New, C)).

concurrency(A, B, C) ->
    Handle = fun() -> m_auth_passkey:user_handle(A) end,
    [{ok, H}, {ok, H}] = race(Handle, Handle),
    {ok, H2} = m_auth_passkey:user_handle(B),
    Add = fun(Ctx, User, Id) ->
        fun() -> m_auth_passkey:insert(credential(User, Id), <<"Device">>, Ctx) end
    end,
    ?assertMatch([{error,duplicate_credential},{ok,_}],
                 race(Add(A,H,<<"same">>), Add(B,H2,<<"same">>))),
    {Ctx, User} = case m_auth_passkey:list(A) of
        {ok, []} -> {A,H};
        {ok, [_]} -> {B,H2}
    end,
    Admin = z_acl:logon(1,C),
    ok = m_config:set_value(mod_auth_passkey, max_credentials, <<"1">>, Admin),
    try
        ?assertMatch([{error,limit},{ok,_}], race(Add(Ctx,User,<<"one">>), Add(Ctx,User,<<"two">>)))
    after
        m_config:delete(mod_auth_passkey, max_credentials, Admin)
    end.

race(F, G) -> race([F,G]).

race(Calls) ->
    Parent = self(),
    Workers = [spawn_link(fun() -> receive go -> Parent ! {self(), Fun()} end end) || Fun <- Calls],
    [Pid ! go || Pid <- Workers],
    lists:sort([receive {Pid, Result} -> Result after 10000 -> error(timeout) end || Pid <- Workers]).

credential(Handle, Id) ->
    {Public, _} = crypto:generate_key(ecdh, secp256r1),
    credential(Handle, Id, Public).

credential(Handle, Id, <<4, X:32/binary, Y:32/binary>>) ->
    Key = <<16#a5,1,2,3,16#26,16#20,1,16#21,16#58,32,X/binary,16#22,16#58,32,Y/binary>>,
    #{type => <<"public-key">>, rp_id => <<"localhost">>, user_handle => Handle,
      credential_id => Id, credential_public_key_cbor => Key, algorithm => -7,
      sign_count => 16#ffffffff, uv_initialized => true, user_verified => true,
      backup_eligible => true, backup_state => true, aaguid => <<0:128>>,
      transports => [<<"usb">>, <<"internal">>], authenticator_extensions => undefined}.

session(C) ->
    z_context:set(auth_replay_token, z_replay_token:new_token(), z_context:set_session_id(<<"sid">>, C)).

issue(Purpose, C) ->
    mod_auth_passkey:issue_challenge(Purpose, #{}, C).

take(Id, Purpose, C) ->
    mod_auth_passkey:take_challenge(Id, Purpose, C).

session_binding(A, _, C) ->
    S = session(C),
    ?assertEqual({error,no_session}, issue(login, z_context:set_session_id(<<"sid">>, C))),
    ?assertEqual({error,no_session}, issue(login, z_context:set_session_id(undefined, S))),
    {ok, Id, Public} = issue(login, S),
    ?assertEqual(43, byte_size(Id)),
    ?assertNot(maps:is_key(challenge, Public)),
    ?assertEqual({error,invalid_challenge}, take(Id, login, session(C))),
    ?assertEqual({error,invalid_challenge}, take(Id, login, z_context:set_session_id(<<"other">>, S))),
    ?assertEqual({error,invalid_challenge}, take(Id, login, z_acl:logon(z_acl:user(A), S))),
    {ok, #{ceremony := authentication, challenge := Raw}} = take(Id, login, S),
    ?assertEqual(maps:get(<<"challenge">>, Public), base64:encode(Raw, #{mode => urlsafe, padding => false})),
    ?assertEqual({error,invalid_challenge}, take(Id, login, S)),
    {ok, Wrong, _} = issue(login, S),
    ?assertEqual({error,invalid_challenge}, take(Wrong, registration, S)),
    ?assertEqual({error,invalid_challenge}, take(Wrong, login, S)),
    {ok, Spent, _} = issue(login, S),
    ok = z_replay_token:invalidate_token(z_context:get(auth_replay_token, S), 300, S),
    ?assertEqual({error,no_session}, take(Spent, login, S)).

challenge_accounts(A, B, C) ->
    S = session(A),
    Guest = session(C),
    Fields = #{name => <<"alice">>, display_name => <<"Alice">>},
    Register = fun(Ctx) -> mod_auth_passkey:issue_challenge(registration, Fields, Ctx) end,
    ?assertEqual({error,eacces}, Register(Guest)),
    ?assertEqual({error,invalid_options}, mod_auth_passkey:issue_challenge(
        registration, Fields#{user_handle => <<"forged">>}, S)),
    {ok, Reg, _} = Register(S),
    {ok, Handle} = m_auth_passkey:user_handle(S),
    ?assertMatch({ok, #{ceremony := registration, user_handle := Handle}}, take(Reg, registration, S)),
    Step = {second_factor, z_acl:user(A)},
    ?assertEqual({error,no_credentials}, issue(Step, Guest)),
    {ok, Row} = m_auth_passkey:insert(credential(Handle, <<"key">>), <<"Laptop">>, A),
    {ok, Reg2, #{<<"excludeCredentials">> := [#{<<"id">> := <<"a2V5">>}]}} = Register(S),
    {ok, Id, _} = issue(Step, Guest),
    ?assertEqual({error,invalid_challenge}, take(Id, {second_factor,z_acl:user(B)}, Guest)),
    ?assertEqual({error,invalid_challenge}, take(Id, Step, Guest)),
    {ok, Id2, _} = issue(Step, Guest),
    ?assertMatch({ok, #{user_handle := Handle, allow_credentials := [<<"key">>]}}, take(Id2, Step, Guest)),
    {ok, Reauth, _} = issue(reauthentication, S),
    ok = mod_auth_passkey:invalidate_user(z_acl:user(B), C),
    ?assertMatch({ok,_}, take(Reauth, reauthentication, S)),
    {ok, Id3, _} = issue(Step, Guest),
    ok = m_auth_passkey:revoke(Row, A),
    ?assertEqual({error,invalid_challenge}, take(Id3, Step, Guest)),
    ?assertEqual({error,invalid_challenge}, take(Reg2, registration, S)).

%% A zero counter cannot detect replay. Only one caller can obtain the
%% original expectations and successfully verify the same signed assertion.
concurrent_take(A, _, C) ->
    {ok, Handle} = m_auth_passkey:user_handle(A),
    {Public, Private} = crypto:generate_key(ecdh, secp256r1),
    Key = (credential(Handle, <<"key">>, Public))#{sign_count => 0},
    {ok, _} = m_auth_passkey:insert(Key, <<"Phone">>, A),
    {ok, Stored} = m_auth_passkey:lookup(<<"key">>, A),
    Guest = session(C),
    {ok, Id, #{<<"challenge">> := Challenge}} = issue(login, Guest),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Client = iolist_to_binary(json:encode(#{type => <<"webauthn.get">>, challenge => Challenge, origin => Origin})),
    Auth = <<(crypto:hash(sha256, <<"localhost">>))/binary,16#1d,0:32>>,
    Sig = crypto:sign(ecdsa, sha256, <<Auth/binary,(crypto:hash(sha256,Client))/binary>>, [Private,secp256r1]),
    R = #{type => <<"public-key">>, raw_id => <<"key">>, user_handle => Handle,
          authenticator_data => Auth, client_data_json => Client, signature => Sig},
    %% This signature belongs to the first challenge. A failed verification
    %% against a different challenge must leave that second challenge spent.
    {ok, Other, _} = issue(login, Guest),
    {ok, OtherExpected} = take(Other, login, Guest),
    ?assertEqual({error,challenge_mismatch}, webauthn:verify_authentication(R, Stored, OtherExpected)),
    ?assertEqual({error,invalid_challenge}, take(Other, login, Guest)),
    Attempt = fun() ->
        case take(Id, login, Guest) of
            {ok, Expected} ->
                {ok, #{counter_status := zero}} = webauthn:verify_authentication(R, Stored, Expected),
                accepted;
            {error, invalid_challenge} -> rejected
        end
    end,
    ?assertEqual([accepted | lists:duplicate(15, rejected)], race(lists:duplicate(16, Attempt))).

challenge_limits(_, _, C) ->
    S = session(C),
    Results = race(lists:duplicate(8, fun() -> issue(login, S) end)),
    Ids = [Id || {ok,Id,_} <- Results],
    ?assertEqual(4, length(lists:usort(Ids))),
    ?assertEqual(4, length([limited || {error,ratelimit} <- Results])),
    [{ok,_} = take(Id, login, S) || Id <- Ids],
    lists:foreach(fun(_) ->
        {ok, Id, _} = issue(login, S),
        {ok, _} = take(Id, login, S)
    end, lists:seq(1,4)),
    ?assertEqual({error,ratelimit}, issue(login, z_context:set_session_id(<<"new">>, S))),
    ?assertMatch({ok,_,_}, issue(login, session(C))).

%% Rotating both session cookies must not evade the peer budget. Use
%% rejected options to exercise admission without creating pending logins.
peer_limit(_, _, C) ->
    Peer = z_context:set(peer_ip, {192,0,2,1}, C),
    lists:foreach(fun(_) ->
        ?assertEqual({error,invalid_options},
            mod_auth_passkey:issue_challenge(login, #{untrusted => true}, session(Peer)))
    end, lists:seq(1,120)),
    ?assertEqual({error,ratelimit}, issue(login, session(Peer))),
    ?assertMatch({ok,_,_}, issue(login, session(z_context:set(peer_ip, {192,0,2,2}, C)))).

expiry(_, _, C) ->
    Admin = z_acl:logon(1, C),
    S = session(C),
    Set = fun(V) -> m_config:set_value(mod_auth_passkey, challenge_timeout, V, Admin) end,
    try
        ok = Set(<<"301">>),
        ?assertEqual({error,invalid_limit}, issue(login, S)),
        ok = Set(<<"1">>),
        {ok, Id, #{<<"timeout">> := 1000}} = issue(login, S),
        timer:sleep(1050),
        ?assertEqual({error,invalid_challenge}, take(Id, login, S))
    after
        m_config:delete(mod_auth_passkey, challenge_timeout, Admin)
    end.

module_restart(A, _, C) ->
    User = z_acl:user(A),
    Before = z_auth_generation:clock(C),
    ok = z_auth_generation:invalidate(User, C),
    S = session(C),
    {ok, Id, _} = issue(login, S),
    {ok, Old} = z_module_manager:whereis(mod_auth_passkey, C),
    Ref = monitor(process, Old),
    ok = z_module_manager:restart(mod_auth_passkey, C),
    receive {'DOWN', Ref, process, Old, _} -> ok after 10000 -> error(restart_timeout) end,
    ok = z_module_manager:upgrade_await(C),
    {ok, New} = z_module_manager:whereis(mod_auth_passkey, C),
    ?assertNotEqual(Old, New),
    ?assertNot(z_auth_generation:valid(User, Before, C)),
    ?assertEqual({error,invalid_challenge}, take(Id, login, S)),
    {ok, Fresh, _} = issue(login, S),
    ?assertMatch({ok,_}, take(Fresh, login, S)).

browser_tests(C) ->
    case os:getenv("ZOTONIC_PASSKEY_BROWSER") of
        "1" -> [{"Chrome passkey management and login", {timeout, 100, fun() -> browser(manage, C) end}},
                {"Chrome password and passkey", {timeout, 100, fun() -> browser(second, C) end}},
                {"Chrome password recovery", {timeout, 100, fun() -> browser(reset, C) end}},
                {"Chrome administrative recovery", {timeout, 100, fun() -> browser(recovery, C) end}}];
        _ -> []
    end ++ case os:getenv("ZOTONIC_PASSKEY_FIREFOX") of
        "1" -> [{"Firefox passkey management and login", {timeout, 100, fun() -> browser(firefox, C) end}}];
        _ -> []
    end.

browser(firefox, C) ->
    with_config(mod_authentication, hide_session_ip_addresses, <<"1">>, fun() ->
        browser_run(firefox, C)
    end, C);
browser(reset, C) ->
    % Keep the sandbox offline when testing password acceptance.
    with_config(mod_authentication, password_disable_leak_check, <<"1">>, fun() ->
        browser_run(reset, C)
    end, C);
browser(Scenario, C) ->
    browser_run(Scenario, C).

with_config(Module, Key, Value, Fun, C) ->
    Admin = z_acl:logon(1, C),
    Previous = m_config:get_value(Module, Key, C),
    try
        ok = m_config:set_value(Module, Key, Value, Admin),
        Fun()
    after
        case Previous of
            undefined -> m_config:delete(Module, Key, Admin);
            _ -> m_config:set_value(Module, Key, Previous, Admin)
        end
    end.

browser_run(Scenario, C) ->
    %% Initialize the test site's signing secrets before parallel HTTP requests.
    _ = z_authentication_tokens:encode_auth_token(undefined, #{}, z_replay_token:new_token(), C),
    Admin = z_acl:logon(1, C),
    User = account(Admin),
    Team = case Scenario of
        S1 when S1 =:= manage; S1 =:= firefox ->
            {ok, Id} = m_rsc:insert(#{category_id => acl_collaboration_group,
                is_published => true, title => <<"Browser team">>}, Admin),
            Id;
        _ -> undefined
    end,
    try
        ok = await_team_search(Team, Admin, 30),
        Password = z_ids:password(),
        Username = m_identity:get_username(User, C),
        ok = m_identity:set_username_pw(User, Username, Password, Admin),
        {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
        Script = filename:absname("apps/zotonic_mod_auth_passkey/test/browser/manage.mjs"),
        Port = open_port({spawn_executable, os:find_executable("node")},
                         [binary, exit_status, use_stdio, stderr_to_stdout, {args, [Script]}]),
        Input = #{team => Team, editors => m_rsc:rid(acl_user_group_editors, C),
                  members => m_rsc:rid(acl_user_group_members, C), origin => Origin, username => Username, password => z_convert:to_binary(Password)},
        Email = <<Username/binary, "@example.org">>,
        case Scenario of
            S when S =:= manage; S =:= firefox ->
                {ok, _} = m_identity:insert(User, test_secret, <<"private-test-value">>, Admin),
                {ok, _} = m_identity:insert(User, email, Email, [{is_verified, true}], Admin);
            _ -> ok
        end,
        Params = case Scenario of
            second ->
                Secret = crypto:strong_rand_bytes(20),
                ok = m_auth2fa:totp_set(User, Secret, Admin),
                Input#{totpKey => base64:encode(Secret)};
            reset -> Input#{reset => mailed_link(User, Admin),
                             replacement => z_convert:to_binary(z_ids:password())};
            recovery -> Input#{recover => User};
            firefox -> Input#{firefox => true};
            manage ->
                {ok, _} = m_identity:insert(User, mod_oauth2, <<"example:account">>, Admin),
                Input
        end,
        Run = fun() ->
            true = port_command(Port, [json:encode(Params), $\n]),
            wait_browser(Port)
        end,
        case Scenario of
            B when B =:= manage; B =:= firefox ->
                {ok, AdminIdentity} = m_identity:insert(1, test_secret, z_ids:id(), Admin),
                try Run() after m_identity:delete(AdminIdentity, Admin) end;
            _ -> Run()
        end,
        case Scenario of
            T when T =:= manage; T =:= firefox ->
                ?assertEqual([], m_identity:get_rsc_by_type(User, test_secret, Admin)),
                ?assertEqual(en, m_rsc:p(User, pref_language, Admin)),
                ?assertEqual(<<"Europe/Amsterdam">>, m_rsc:p(User, pref_tz, Admin)),
                ?assertEqual(undefined, m_edge:get_id(Team, hascollabmanager, User, C)),
                ?assertEqual(undefined, m_edge:get_id(Team, hascollabmember, User, C)),
                ?assertEqual([], m_edge:objects(User, hasusergroup, C)),
                ?assertEqual(Email, m_rsc:p(User, email_raw, Admin)),
                ?assertEqual(<<Username/binary, "-edited">>, m_identity:get_username(User, C));
            _ -> ok
        end,
        ?assertEqual([], m_identity:get_rsc_by_type(User, mod_oauth2, Admin)),
        ?assertNot(m_auth2fa:is_totp_enabled(User, C)),
        ?assertEqual([{<<"Key <test> & laptop">>, lists:member(Scenario, [manage, firefox, recovery]), true, true}],
            z_db:q("select name, revoked is not null, uv_initialized, last_used is not null from auth_passkey where rsc_id=$1", [User], C))
    after
        case Team of
            undefined -> ok;
            _ -> m_rsc:delete(Team, Admin)
        end,
        m_rsc:delete(User, Admin)
    end.

%% The pivot server can defer immediate requests while the test site starts.
await_team_search(undefined, _, _) -> ok;
await_team_search(Team, _, 0) -> error({team_not_indexed, Team});
await_team_search(Team, Context, Attempts) ->
    #search_result{result=Ids} = z_search:search(
        {query, [{cat, acl_collaboration_group}, {text, <<"Browser">>}]}, {1,20}, Context),
    case lists:member(Team, Ids) of
        true -> ok;
        false ->
            ok = z_pivot_rsc:pivot(Team, Context),
            timer:sleep(1000),
            await_team_search(Team, Context, Attempts - 1)
    end.

wait_browser(Port) ->
    receive
        {Port, {data, Data}} ->
            io:format("~ts", [Data]),
            wait_browser(Port);
        {Port, {exit_status, 0}} -> ok;
        {Port, {exit_status, N}} -> error({browser_exit, N})
    after 80000 ->
        port_close(Port),
        error(browser_timeout)
    end.

json_test() ->
    Invalid = {error, invalid_request},
    [ ?assertEqual(Invalid, z_auth_passkey_json:decode(Bad)) || Bad <- [
        <<"[1]">>, <<"{}{}">>, <<"{\"x\":{\"id\":1,\"id\":2}}">>,
        iolist_to_binary(json:encode(#{rows => lists:seq(1,65)})),
        iolist_to_binary(json:encode(#{x => lists:foldl(fun(_, X) -> [X] end, [], lists:seq(1,13))})),
        binary:copy(<<" ">>, 196609)
    ] ],
    Request = #{<<"type">> => <<"public-key">>, <<"id">> => <<"AA">>, <<"rawId">> => <<"AA">>,
                <<"response">> => #{<<"clientDataJSON">> => <<"AA">>, <<"attestationObject">> => <<"AQ">>}},
    ?assertMatch({ok, #{raw_id := <<0>>}}, z_auth_passkey_json:registration(Request)),
    [ ?assertEqual({error, invalid_credential}, z_auth_passkey_json:registration(Bad)) || Bad <- [
        Request#{<<"id">> => <<"AQ">>},
        Request#{<<"id">> => <<"AB">>, <<"rawId">> => <<"AB">>},
        Request#{<<"id">> => <<"AA==">>, <<"rawId">> => <<"AA==">>}
    ] ].

password(A, C) ->
    User = z_acl:user(A),
    Password = z_convert:to_binary(z_ids:password()),
    ok = m_identity:set_username_pw(User, m_identity:get_username(User, C), Password, z_acl:logon(1, C)),
    Password.

signup_challenges(A, _, C) ->
    Email = <<"passkey@example.com">>,
    S = z_context:set_session_id(<<"signup">>, C#context{client_id = <<"first">>}),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Begin = {signup_passkey, begin_registration, Email},
    ?assertEqual({error, no_session}, z_notifier:first(Begin, A)),
    ?assertEqual({error, no_session}, z_notifier:first(Begin, C)),
    {ok, Ref, Options} = z_notifier:first(Begin, S),
    Json = iolist_to_binary(json:encode(registration_response(Options, Origin))),
    Finish = {signup_passkey, finish, Email, Ref, Json},
    Bad = {error, invalid_passkey},
    ?assertEqual(Bad, z_notifier:first(Finish, S#context{client_id = <<"other">>})),
    ?assertEqual(Bad, z_notifier:first(Finish, z_context:set_session_id(<<"other">>, S))),
    ?assertMatch({ok, Store} when is_function(Store, 2), z_notifier:first(Finish, S)),
    ?assertEqual(Bad, z_notifier:first(Finish, S)),
    {ok, Id, Public} = z_notifier:first(Begin, S),
    Body = iolist_to_binary(json:encode(registration_response(Public, Origin))),
    ?assertEqual(Bad, z_notifier:first({signup_passkey, finish, <<"other@example.com">>, Id, Body}, S)),
    ?assertEqual(Bad, z_notifier:first({signup_passkey, finish, Email, Id, Body}, S)),
    {ok, Id2, _} = z_notifier:first(Begin, S),
    ?assertEqual(Bad, z_notifier:first({signup_passkey, finish, Email, Id2, Body}, S)).

registration(A, B, C) ->
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    S = session(A),
    Send = fun(R) -> z_auth_passkey_manage:handle(R, Origin, S) end,
    Begin = #{<<"cmd">> => <<"begin">>, <<"password">> => password(A, C),
              <<"username">> => m_identity:get_username(z_acl:user(B), C)},
    ?assertEqual({error, reauthenticate}, Send(Begin#{<<"password">> => <<"wrong">>})),
    {ok, #{challenge_id := First}} = Send(Begin),
    Bad = #{<<"cmd">> => <<"finish">>, <<"challenge_id">> => First},
    ?assertEqual({error, invalid_credential}, Send(Bad)),
    ?assertEqual({error, invalid_challenge}, Send(Bad)),
    {ok, #{challenge_id := Second}} = Send(Begin),
    Foreign = Bad#{<<"challenge_id">> => Second},
    ?assertEqual({error, invalid_origin},
                 z_auth_passkey_manage:handle(Foreign, <<"https://other.example">>, S)),
    ?assertEqual({error, invalid_challenge}, Send(Foreign)),
    {ok, #{challenge_id := Id, publicKey := Public}} = Send(Begin),
    Response = registration_response(Public, Origin),
    Finish = Bad#{<<"challenge_id">> => Id, <<"name">> => <<"Phone">>, <<"credential">> => Response},
    ?assertMatch({ok, #{id := _}}, Send(Finish)),
    ?assertEqual({error, invalid_challenge}, Send(Finish)),
    ?assertMatch({ok, [#{<<"name">> := <<"Phone">>}]}, m_auth_passkey:list(A)),
    ?assertEqual({ok, []}, m_auth_passkey:list(B)).

%% Build a none attestation with UP, UV and attested credential data.
registration_response(#{<<"challenge">> := Challenge}, Origin) ->
    Id = crypto:strong_rand_bytes(32),
    #{credential_public_key_cbor := Key} = credential(<<>>, Id),
    Hash = crypto:hash(sha256, <<"localhost">>),
    Auth = <<Hash/binary,16#45,0:32,0:128,32:16,Id/binary,Key/binary>>,
    Object = <<16#a3,16#63,"fmt",16#64,"none",16#67,"attStmt",16#a0,
               16#68,"authData",16#58,(byte_size(Auth)),Auth/binary>>,
    Client = json:encode(#{type => <<"webauthn.create">>, challenge => Challenge, origin => Origin}),
    Enc = fun(V) -> base64:encode(iolist_to_binary(V), #{mode => urlsafe, padding => false}) end,
    #{<<"type">> => <<"public-key">>, <<"id">> => Enc(Id), <<"rawId">> => Enc(Id),
      <<"response">> => #{<<"clientDataJSON">> => Enc(Client), <<"attestationObject">> => Enc(Object)}}.

management(A, B, C) ->
    S = session(A),
    {ok, H} = m_auth_passkey:user_handle(S),
    {ok, Row} = m_auth_passkey:insert(credential(H, <<"manage">>), <<"Phone">>, S),
    ?assertEqual({error, enoent}, m_auth_passkey:rename(Row, <<"Other">>, B)),
    [ ?assertEqual({error, invalid_name}, m_auth_passkey:rename(Row, Name, S))
      || Name <- [<<"  ">>, <<0>>, <<255>>, binary:copy(<<"x">>,129)] ],
    Remove = #{<<"cmd">> => <<"remove">>, <<"id">> => Row, <<"password">> => password(A, C)},
    Send = fun(R) -> z_auth_passkey_manage:handle(R, <<"https://localhost">>, S) end,
    ?assertEqual({error, eacces}, z_auth_passkey_manage:handle(Remove, <<>>, C)),
    ?assertEqual({error, reauthenticate}, Send(maps:remove(<<"password">>, Remove))),
    ?assertEqual({ok, #{id => Row}}, Send(Remove#{<<"cmd">> => <<"rename">>, <<"name">> => <<"New">>})),
    ?assertMatch({ok, [#{<<"name">> := <<"New">>}]}, m_auth_passkey:list(S)),
    Secret = crypto:strong_rand_bytes(20),
    ok = m_auth2fa:totp_set(z_acl:user(A), Secret, z_acl:logon(1, C)),
    ?assertEqual({error, reauthenticate}, Send(Remove)),
    ?assertMatch({ok, [_]}, m_auth_passkey:list(S)),
    ?assertEqual({error, eacces}, z_auth_passkey_manage:handle(Remove, <<>>, A)),
    ?assertEqual({ok, #{id => Row}}, Send(Remove#{<<"passcode">> => totp(Secret)})),
    ?assertEqual({ok, []}, m_auth_passkey:list(S)),
    ?assertEqual({error, enoent}, m_auth_passkey:rename(Row, <<"Gone">>, S)).

totp(Secret) ->
    Counter = erlang:system_time(second) div 30,
    Hash = crypto:mac(hmac, sha, Secret, <<Counter:64>>),
    Offset = binary:last(Hash) band 15,
    <<_:Offset/binary, _:1, Code:31, _/binary>> = Hash,
    iolist_to_binary(io_lib:format("~6..0B", [Code rem 1000000])).

notifications(A, _, C) ->
    User = z_acl:user(A),
    Admin = z_acl:logon(1, C),
    Email = <<"passkey-owner@example.test">>,
    {ok, User} = m_rsc:update(User, #{email => Email}, Admin),
    ok = m_identity:set_verified(User, email, Email, Admin),
    ?assert(m_identity:is_email_verified(User, A)),
    S = session(A),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Send = fun(R) -> z_auth_passkey_manage:handle(R, Origin, S) end,
    Proof = #{<<"password">> => password(A, C)},
    ok = meck:new(z_email, [passthrough, no_link]),
    try
        ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> {ok, <<"mock">>} end),
        {ok, #{challenge_id := Id, publicKey := Public}} = Send(Proof#{<<"cmd">> => <<"begin">>}),
        {ok, #{id := Row}} = Send(#{<<"cmd">> => <<"finish">>, <<"challenge_id">> => Id,
                                   <<"name">> => <<"Phone">>,
                                   <<"credential">> => registration_response(Public, Origin)}),
        {ok, _} = Send(Proof#{<<"cmd">> => <<"remove">>, <<"id">> => Row}),
        [ ?assert(meck:called(z_email, sendq_render,
                              [Email, "email_passkey_changed.tpl", [{passkey_action, Action}], '_']))
          || Action <- [added, removed] ],
        ?assertEqual(2, meck:num_calls(z_email, sendq_render, '_')),
        ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> {error, queue_down} end),
        {_, _} = assertion_key(A, C),
        ?assertEqual({ok, #{revoked => 1}}, z_auth_passkey_recovery:admin_revoke(User, Admin)),
        ?assertEqual({ok, []}, m_auth_passkey:list(A)),
        ?assert(meck:called(z_email, sendq_render,
                            [Email, "email_passkey_changed.tpl", [{passkey_action, admin_revoked}], '_'])),
        assert_redacted_mail_failure(User, C),
        1 = z_db:q("update identity set is_verified=false where type='email' and rsc_id=$1 and key=$2",
                   [User, Email], C),
        ok = z_auth_passkey_manage:notify_owner(recovered, User, C),
        ?assertEqual(4, meck:num_calls(z_email, sendq_render, '_'))
    after
        meck:unload(z_email)
    end.

%% A provider exception may include the whole message. Only a fixed reason
%% and account metadata should survive in the authentication audit report.
assert_redacted_mail_failure(User, Context) ->
    Filter = fun
        (#{msg := {report, #{in := zotonic_mod_auth_passkey, reason := exception} = Report}}, Parent) ->
            Parent ! {mail_audit, Report},
            ignore;
        (_, _) -> ignore
    end,
    ok = logger:add_primary_filter(passkey_notification_test, {Filter, self()}),
    try
        ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> error({mail_down, <<"private">>}) end),
        ok = z_auth_passkey_manage:notify_owner(recovered, User, Context),
        receive
            {mail_audit, Report} ->
                ?assertEqual(#{text => <<"Could not queue passkey notification">>, audit => auth,
                               in => zotonic_mod_auth_passkey, result => error, reason => exception,
                               action => recovered, user_id => User}, Report)
        after 1000 -> error(missing_mail_audit)
        end
    after
        logger:remove_primary_filter(passkey_notification_test)
    end.

%% Generate a real ES256 assertion over the server's public challenge.
login_key(A, C) ->
    {Row, SignChallenge} = assertion_key(A, C),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    S = session(C),
    Sign = fun(Count, Flags) ->
        {ok, #{challenge_id := Ref, publicKey := #{<<"challenge">> := Challenge,
            <<"userVerification">> := <<"required">>, <<"allowCredentials">> := []}}} =
            z_auth_passkey_login:start(S),
        SignChallenge(Ref, Challenge, Count, Flags)
    end,
    {Row, Sign, fun(Request) -> z_auth_passkey_login:verify(Request, Origin, S) end}.

assertion_key(A, C) ->
    {ok, H} = m_auth_passkey:user_handle(A),
    {Public, Private} = crypto:generate_key(ecdh, secp256r1),
    Id = crypto:strong_rand_bytes(32),
    Key = (credential(H, Id, Public))#{sign_count := 0},
    {ok, Row} = m_auth_passkey:insert(Key, <<"Login key">>, A),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Sign = fun(Ref, Challenge, Count, Flags) ->
        Client = iolist_to_binary(json:encode(#{type => <<"webauthn.get">>,
                                                 challenge => Challenge, origin => Origin})),
        Auth = <<(crypto:hash(sha256, <<"localhost">>))/binary, Flags, Count:32>>,
        Signed = <<Auth/binary, (crypto:hash(sha256, Client))/binary>>,
        Signature = crypto:sign(ecdsa, sha256, Signed, [Private, secp256r1]),
        Enc = fun(V) -> base64:encode(V, #{mode => urlsafe, padding => false}) end,
        Response = #{<<"clientDataJSON">> => Enc(Client), <<"authenticatorData">> => Enc(Auth),
                     <<"signature">> => Enc(Signature), <<"userHandle">> => Enc(H)},
        #{<<"challenge_id">> => Ref, <<"credential">> => #{
            <<"type">> => <<"public-key">>, <<"id">> => Enc(Id), <<"rawId">> => Enc(Id),
            <<"response">> => Response}}
    end,
    {Row, Sign}.

login(A, B, C) ->
    {Row, Sign, Verify} = login_key(A, C),
    User = z_acl:user(A),
    {ok, Other} = m_auth_passkey:user_handle(B),
    Change = fun(Field, Value) ->
        #{<<"credential">> := #{<<"response">> := Response} = Key} = Request = Sign(1, 13),
        Request#{<<"credential">> := Key#{<<"response">> := Response#{Field => Value}}}
    end,
    ?assertMatch({error, _}, Verify(Change(<<"userHandle">>, null))),
    ?assertMatch({error, _}, Verify(Change(<<"userHandle">>,
        base64:encode(Other, #{mode => urlsafe, padding => false})))),
    Bad = Change(<<"signature">>, <<"AA">>),
    ?assertMatch({error, _}, Verify(Bad)),
    ?assertEqual({error, invalid_challenge}, Verify(Bad)),
    ?assertMatch({error, _}, Verify(Sign(1, 9))), % No UV
    ?assertEqual([{0, true}], z_db:q("select sign_count,last_used is null from auth_passkey where id=$1", [Row], C)),
    Request = (Sign(1, 13))#{<<"user_id">> => z_acl:user(B)},
    ?assertMatch({ok, User, _}, Verify(Request)),
    ?assertEqual({error, invalid_challenge}, Verify(Request)),
    Last = Sign(2, 13),
    ok = m_auth_passkey:revoke(Row, A),
    ?assertMatch({error, _}, Verify(Last)).

login_policy(A, _, C) ->
    {_, Sign, Verify} = login_key(A, C),
    Admin = z_acl:logon(1, C),
    User = z_acl:user(A),
    OldMode = m_config:get_value(mod_auth2fa, mode, C),
    try
        ok = m_config:set_value(mod_auth2fa, mode, <<"3">>, Admin),
        ?assertMatch({error, {set_passcode, #{}}}, Verify(Sign(1, 13))),
        ok = m_config:set_value(mod_auth2fa, mode, <<"2">>, Admin),
        [ ?assertEqual(2, m_auth2fa:session_mode(z_context:set(auth_options, #{auth_service => Service}, A)))
          || Service <- [<<"signup_passkey">>, <<"passkey">>, <<"username_pw_passkey">>] ],
        ?assertEqual(0, m_auth2fa:session_mode(z_context:set(auth_options, #{auth_service => <<"external">>}, A)))
    after
        case OldMode of
            undefined -> m_config:delete(mod_auth2fa, mode, Admin);
            _ -> m_config:set_value(mod_auth2fa, mode, OldMode, Admin)
        end
    end,
    Secret = crypto:strong_rand_bytes(20),
    ok = m_auth2fa:totp_set(User, Secret, Admin),
    ?assertEqual({error, need_passcode}, Verify(Sign(1, 13))),
    ?assertEqual({error, passcode}, Verify((Sign(2, 13))#{<<"passcode">> => <<"bad">>})),
    ?assertMatch({ok, User, _}, Verify((Sign(3, 13))#{<<"passcode">> => totp(Secret)})),
    Last = Sign(4, 13),
    {ok, User} = m_rsc:update(User, #{is_published => false}, Admin),
    ?assertMatch({error, _}, Verify(Last#{<<"passcode">> => totp(Secret)})).

%% Exercise the verifier and the database, not just gen_server:take.
parallel_sessions(A, B, C) ->
    {_, SignA} = assertion_key(A, C),
    {_, SignB} = assertion_key(B, C),
    UserA = z_acl:user(A),
    UserB = z_acl:user(B),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    S1 = session(C),
    S2 = z_context:set_session_id(<<"second">>, session(C)),
    Start = fun(S, Sign, N) ->
        {ok, #{challenge_id := Ref, publicKey := #{<<"challenge">> := Challenge}}} =
            z_auth_passkey_login:start(S),
        Sign(Ref, Challenge, N, 13)
    end,
    Verify = fun(S, R) -> fun() -> z_auth_passkey_login:verify(R, Origin, S) end end,
    First = Start(S1, SignA, 0),
    Second = Start(S2, SignB, 0),
    Invalid = {error, invalid_challenge},
    ?assertEqual([Invalid, Invalid], race(Verify(S2, First), Verify(S1, Second))),
    ?assertMatch([{ok, UserA, _}, {ok, UserB, _}], race(Verify(S1, First), Verify(S2, Second))),
    ?assertEqual([Invalid, Invalid], race(Verify(S1, First), Verify(S2, Second))),
    % Counterless synced keys can authenticate in two independent sessions.
    ?assertMatch([{ok, UserA, _}, {ok, UserA, _}],
                 race(Verify(S1, Start(S1, SignA, 0)), Verify(S2, Start(S2, SignA, 0)))),
    % Two signatures with the same positive counter may commit only once.
    ?assertMatch([{error, _}, {ok, UserA, _}],
                 race(Verify(S1, Start(S1, SignA, 1)), Verify(S2, Start(S2, SignA, 1)))).

parallel_factors(A, B, C) ->
    Admin = z_acl:logon(1, C),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Start = fun(Account) ->
        User = z_acl:user(Account),
        {_, Sign} = assertion_key(Account, C),
        ok = m_auth2fa:totp_set(User, crypto:strong_rand_bytes(20), Admin),
        S = session(C),
        {ok, Ref} = z_notifier:first({auth_second_factor, User}, S),
        {ok, #{publicKey := #{<<"challenge">> := Challenge}}} =
            mod_auth_passkey:second_factor_options(Ref, S),
        {S, User, Sign(Ref, Challenge, 1, 13)}
    end,
    {SA, UA, RA} = Start(A),
    {SB, UB, RB} = Start(B),
    Verify = fun(S, R) -> fun() -> z_auth_passkey_login:verify_second_factor(R, Origin, S) end end,
    Invalid = {error, invalid_challenge},
    ?assertEqual([Invalid, Invalid], race(Verify(SA, RB), Verify(SB, RA))),
    ok = mod_auth_passkey:invalidate_user(UA, C),
    ?assertMatch([Invalid, {ok, UB, _}], race(Verify(SA, RA), Verify(SB, RB))),
    ?assertEqual(Invalid, (Verify(SB, RB))()).

login_counter(A, _, C) ->
    {Row, Sign, Verify} = login_key(A, C),
    User = z_acl:user(A),
    ?assertMatch({ok, User, _}, Verify(Sign(0, 13))),
    ?assertMatch({ok, User, _}, Verify(Sign(0, 13))),
    First = Sign(5, 29),
    Second = Sign(5, 29),
    ?assertMatch([{error, _}, {ok, User, _}], race(fun() -> Verify(First) end, fun() -> Verify(Second) end)),
    ?assertEqual({error, counter_anomaly}, Verify(Sign(4, 13))),
    ?assertEqual([{5, true, true}], z_db:q(
        "select sign_count,backup_state,last_used is not null from auth_passkey where id=$1", [Row], C)).

second_factor(A, B, C) ->
    User = z_acl:user(A),
    {Row, Sign} = assertion_key(A, C),
    {_, OtherSign} = assertion_key(B, C),
    ok = m_auth2fa:totp_set(User, crypto:strong_rand_bytes(20), z_acl:logon(1, C)),
    S = session(C),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    Begin = fun() ->
        {ok, Ref} = z_notifier:first({auth_second_factor, User}, S),
        ?assertEqual({error, invalid_challenge}, mod_auth_passkey:second_factor_options(Ref, session(C))),
        {ok, #{publicKey := #{<<"challenge">> := Challenge, <<"allowCredentials">> := [_],
                             <<"userVerification">> := <<"required">>}}} =
            mod_auth_passkey:second_factor_options(Ref, S),
        {Ref, Challenge}
    end,
    Verify = fun(R) -> z_auth_passkey_login:verify_second_factor(R, Origin, S) end,
    {Ref1, Challenge1} = Begin(),
    ?assertMatch({error, _}, Verify(OtherSign(Ref1, Challenge1, 1, 13))),
    ?assertEqual({error, invalid_challenge}, Verify(Sign(Ref1, Challenge1, 1, 13))),
    {Ref2, Challenge2} = Begin(),
    ?assertMatch({error, _}, Verify(Sign(Ref2, Challenge2, 1, 9))),
    {Ref3, Challenge3} = Begin(),
    WrongFlow = Sign(Ref3, Challenge3, 1, 13),
    ?assertEqual({error, invalid_challenge}, z_auth_passkey_login:verify(WrongFlow, Origin, S)),
    ?assertEqual({error, invalid_challenge}, Verify(WrongFlow)),
    {Ref4, Challenge4} = Begin(),
    #{<<"credential">> := #{<<"response">> := Response} = Key} = Request = Sign(Ref4, Challenge4, 1, 13),
    NoHandle = Request#{<<"credential">> := Key#{<<"response">> := maps:remove(<<"userHandle">>, Response)}},
    ?assertEqual({error, invalid_challenge}, z_auth_passkey_login:verify_second_factor(NoHandle, Origin, session(C))),
    ?assertMatch([{error, invalid_challenge}, {ok, User, _}],
                 race(fun() -> Verify(NoHandle) end, fun() -> Verify(NoHandle) end)),
    ?assertEqual({error, invalid_challenge}, mod_auth_passkey:second_factor_options(Ref4, S)),
    {Ref5, Challenge5} = Begin(),
    ok = m_auth_passkey:revoke(Row, A),
    ?assertMatch({error, _}, Verify(Sign(Ref5, Challenge5, 2, 13))).

second_factor_policy(A, _, C) ->
    User = z_acl:user(A),
    Username = m_identity:get_username(User, C),
    Password = password(A, C),
    S = session(C),
    Check = fun(Pw, Extra) ->
        Payload = Extra#{<<"username">> => Username, <<"password">> => Pw},
        z_notifier:first(#logon_submit{payload = Payload}, z_context:set(auth_password_login, true, S))
    end,
    {_, Sign} = assertion_key(A, C),
    ?assertEqual({ok, User}, Check(Password, #{})),
    ?assertEqual(undefined, z_notifier:first({auth_second_factor, User}, S)),
    Secret = crypto:strong_rand_bytes(20),
    ok = m_auth2fa:totp_set(User, Secret, z_acl:logon(1, C)),
    ?assertEqual({error, password}, Check(<<"incorrect">>, #{})),
    ?assertEqual({error, need_passcode}, m_identity:check_username_pw(Username, Password, S)),
    ?assertEqual({error, {need_passcode, User}}, Check(Password, #{
        <<"second_factor">> => <<"passkey">>, <<"service_props">> => #{<<"second_factor">> => <<"passkey">>}})),
    {ok, Ref} = z_notifier:first({auth_second_factor, User}, S),
    {ok, #{publicKey := #{<<"challenge">> := Challenge}}} = mod_auth_passkey:second_factor_options(Ref, S),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    ?assertMatch({ok, User, _}, z_auth_passkey_login:verify_second_factor(Sign(Ref, Challenge, 1, 13), Origin, S)),
    ?assertEqual({ok, User}, Check(Password, #{<<"passcode">> => totp(Secret)})),
    ?assertEqual({error, {passcode, User}}, Check(Password, #{<<"passcode">> => <<"invalid">>})),
    {ok, Pending} = z_notifier:first({auth_second_factor, User}, S),
    ok = m_identity:set_expired(User, true, z_acl:logon(1, C)),
    ?assertEqual({error, invalid_challenge}, mod_auth_passkey:take_second_factor(Pending, S)).

session_tokens(A) ->
    User = z_acl:user(A),
    Cookie = z_authentication_tokens:encode_auth_token(User, #{}, z_replay_token:new_token(), A),
    Auto = z_authentication_tokens:encode_autologon_token(User, A),
    {ok, Once} = z_authentication_tokens:encode_onetime_token(User, A),
    {Cookie, Auto, Once}.

assert_signed_out({Cookie, Auto, Once}, S) ->
    ?assertMatch({error, _}, z_authentication_tokens:decode_auth_token(Cookie, S)),
    ?assertMatch({error, _}, z_authentication_tokens:decode_autologon_token(Auto, S)),
    ?assertMatch({error, _}, z_authentication_tokens:decode_onetime_token(Once, S)).

recovery_sessions(A, B, C) ->
    User = z_acl:user(A),
    Admin = session(z_acl:logon(1, C)),
    Options = fun(Opts) -> z_context:set(auth_options, Opts, Admin) end,
    Allowed = [Options(#{auth_service => Service}) ||
               Service <- [<<"username_pw">>, <<"passkey">>, <<"autologon_cookie">>]]
        ++ [Options(#{auth_service => <<"sudo">>, sudo_user_id => 1})],
    Denied = [B, C, z_acl:sudo(Admin), z_acl:set_read_only(true, Admin),
              Options(#{auth_service => <<"sudo">>}),
              Options(#{auth_service => <<"sudo">>, sudo_user_id => z_acl:user(B)}),
              Options(#{auth_service => <<"passkey">>, sudo_user_id => z_acl:user(B)})],
    Check = fun(Actor, Expected) ->
        ?assertEqual(Expected, m_auth_passkey:can_revoke(User, Actor)),
        ?assertEqual(Expected, m_auth2fa:is_allowed_reset(User, Actor))
    end,
    [Check(Actor, true) || Actor <- Allowed],
    [Check(Actor, false) || Actor <- Denied],
    ?assertNot(m_authentication:can_admin_recover(User, A)),
    ?assertNot(m_authentication:can_admin_recover(1, Admin)).

admin_recovery(A, B, C) ->
    User = z_acl:user(A),
    Admin = session(z_acl:logon(1, C)),
    S = session(A),
    {ok, Handle} = m_auth_passkey:user_handle(S),
    {ok, _} = m_auth_passkey:insert(credential(Handle, <<"one">>), <<"First">>, S),
    {ok, _} = m_auth_passkey:insert(credential(Handle, <<"two">>), <<"Second">>, S),
    {ok, Pending, _} = issue(reauthentication, S),
    Tokens = session_tokens(S),
    Link = m_authentication:set_reminder_secret(User, Admin),
    Request = #{<<"cmd">> => <<"admin_revoke">>, <<"user_id">> => User, <<"confirm">> => true},
    Send = fun(R, Ctx) -> z_auth_passkey_manage:handle(R, <<"https://localhost">>, Ctx) end,
    ?assertEqual({ok, {true, []}}, m_auth_passkey:m_get([<<"can_revoke">>, User], undefined, Admin)),
    [ ?assertEqual({error, eacces}, Send(Request, Denied)) || Denied <- [
        session(C), session(B), S, z_acl:sudo(B), z_acl:logon(1, C), z_acl:set_read_only(true, Admin),
        z_context:set(auth_options, #{sudo_user_id => User}, Admin),
        z_context:set(auth_options, #{auth_service => <<"sudo">>}, Admin)
    ] ],
    Remembered = z_context:set(peer_ip, {127,0,0,1},
        z_context:set(auth_options, #{auth_service => <<"autologon_cookie">>}, Admin)),
    ?assertEqual({error, reauthenticate}, Send(Request, Admin)),
    ?assertEqual({error, reauthenticate}, Send(Request, Remembered)),
    ?assertMatch({error, _}, Send(Request#{<<"password">> => <<"admin">>, <<"confirm">> => false}, Remembered)),
    ?assertEqual({error, reauthenticate}, Send(Request#{<<"password">> => <<"incorrect">>}, Remembered)),
    ?assertEqual({error, eacces}, Send(Request#{<<"user_id">> => 1}, Admin)),
    ?assertMatch({ok, [_, _]}, m_auth_passkey:list(S)),
    Email = <<"passkey-recovery@example.test">>,
    {ok, User} = m_rsc:update(User, #{email => Email}, Admin),
    ok = m_identity:set_verified(User, email, Email, Admin),
    ok = meck:new(z_email, [passthrough, no_link]),
    try
        ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> {ok, <<"mock">>} end),
        ?assertEqual({ok, #{revoked => 2}}, Send(Request#{<<"password">> => <<"admin">>}, Remembered)),
        ?assertEqual({error, reauthenticate}, Send(Request, Remembered)),
        ?assertEqual({error, enoent}, z_auth_passkey_recovery:admin_revoke(User, Admin)),
        ?assert(meck:called(z_email, sendq_render,
             [Email, "email_passkey_changed.tpl", [{passkey_action, admin_revoked}], '_'])),
        ?assertEqual(1, meck:num_calls(z_email, sendq_render, '_'))
    after
        meck:unload(z_email)
    end,
    ?assertEqual({ok, []}, m_auth_passkey:list(S)),
    ?assertEqual({error, invalid_challenge}, take(Pending, reauthentication, S)),
    ?assertEqual(undefined, m_identity:lookup_by_type_and_key(logon_reminder_secret, Link, C)),
    ?assertEqual({error, wrong_owner}, m_auth_passkey:insert(credential(Handle, <<"late">>), <<"Late">>, S)),
    assert_signed_out(Tokens, S).

required_methods(A, _, C) ->
    Admin = z_acl:logon(1, C),
    User = z_acl:user(A),
    {First, _} = assertion_key(A, C),
    {Second, _} = assertion_key(A, C),
    ok = m_identity:set_expired(User, true, Admin),
    ?assertEqual([ok, {error, required_method}], race(
        fun() -> m_auth_passkey:revoke(First, A) end,
        fun() -> m_auth_passkey:revoke(Second, A) end)),
    ?assertMatch({ok, [_]}, m_auth_passkey:list(A)),
    ok = m_auth2fa:totp_set(User, crypto:strong_rand_bytes(20), Admin),
    with_config(mod_auth2fa, mode, <<"3">>, fun() ->
        ?assertNot(m_auth2fa:is_allowed_reset(User, A)),
        ?assert(m_auth2fa:is_allowed_reset(User, Admin))
    end, C),
    S = session(A),
    Tokens = session_tokens(S),
    ok = m_auth2fa:remove_totp(User, Admin),
    assert_signed_out(Tokens, S),
    ?assertMatch({ok, [_]}, m_auth_passkey:list(S)),
    ?assertEqual({ok, #{revoked => 1}}, z_auth_passkey_recovery:admin_revoke(User, Admin)).

module_lifecycle(A, B, C) ->
    Admin = z_acl:logon(1, C),
    User = z_acl:user(A),
    {ok, Handle} = m_auth_passkey:user_handle(A),
    {_, Sign, Verify} = login_key(A, C),
    Pending = Sign(0, 13),
    {_, OtherSign, OtherVerify} = login_key(B, C),
    {ok, Pid} = z_module_manager:whereis(mod_auth_passkey, C),
    Monitor = monitor(process, Pid),
    try
        ok = z_module_manager:deactivate(mod_auth_passkey, C),
        receive {'DOWN', Monitor, process, Pid, _} -> ok after 10000 -> error(deactivate_timeout) end,
        ok = z_module_manager:upgrade_await(C),
        ok = m_identity:delete_username(User, Admin),
        ok = m_identity:set_username_pw(User, <<"replacement-login">>, z_ids:password(), Admin),
        ok = m_identity:reset_password(z_acl:user(B), Admin),
        ?assertEqual(true, z_db:q1("select identity_id is null from auth_passkey_user where rsc_id=$1", [User], C))
    after
        ok = z_module_manager:activate_await(mod_auth_passkey, C),
        ok = z_module_manager:upgrade_await(C)
    end,
    ?assertEqual({error, invalid_challenge}, Verify(Pending)),
    ?assertMatch({error, _}, Verify(Sign(0, 13))),
    ?assertEqual({ok, []}, m_auth_passkey:list(A)),
    ?assertNotEqual({ok, Handle}, m_auth_passkey:user_handle(A)),
    ?assertMatch({ok, _, _}, OtherVerify(OtherSign(0, 13))).

account_removal(A, _, C) ->
    User = z_acl:user(A),
    Admin = z_acl:logon(1, C),
    S = session(A),
    {_, _} = assertion_key(A, C),
    {ok, Pending, _} = issue(reauthentication, S),
    Tokens = session_tokens(S),
    ok = m_identity:delete_username(User, Admin),
    ?assertEqual({error, invalid_challenge}, take(Pending, reauthentication, S)),
    assert_signed_out(Tokens, S),
    ok = m_identity:set_username_pw(User, <<"passkey-recreated">>, z_ids:password(), Admin),
    ?assertEqual({ok, []}, m_auth_passkey:list(A)),
    {_, _} = assertion_key(A, C),
    {ok, New, _} = issue(reauthentication, S),
    ok = m_rsc:delete(User, Admin),
    ?assertEqual({error, invalid_challenge}, take(New, reauthentication, S)),
    ?assertEqual(0, z_db:q1("select count(*) from auth_passkey where rsc_id=$1", [User], C)).

account_merge(A, B, C) ->
    Winner = z_acl:user(A),
    Loser = z_acl:user(B),
    {Row, _} = assertion_key(A, C),
    {_, _} = assertion_key(B, C),
    {ok, Handle} = m_auth_passkey:user_handle(A),
    SA = session(A),
    SB = session(B),
    TokensA = session_tokens(SA),
    TokensB = session_tokens(SB),
    {ok, P1, _} = issue(reauthentication, SA),
    {ok, P2, _} = issue(reauthentication, SB),
    ok = m_rsc:merge_delete(Winner, Loser, z_acl:logon(1, C)),
    ?assertMatch({ok, [#{<<"id">> := Row}]}, m_auth_passkey:list(A)),
    ?assertEqual({ok, Handle}, m_auth_passkey:user_handle(A)),
    ?assertEqual(0, z_db:q1("select count(*) from auth_passkey_user where rsc_id=$1", [Loser], C)),
    ?assertEqual({error, invalid_challenge}, take(P1, reauthentication, SA)),
    ?assertEqual({error, invalid_challenge}, take(P2, reauthentication, SB)),
    assert_signed_out(TokensA, SA),
    assert_signed_out(TokensB, SB).

password_recovery(A, _, C) ->
    User = z_acl:user(A),
    Admin = z_acl:logon(1, C),
    S = session(A),
    {Row, _} = assertion_key(A, C),
    Email = <<"passkey-reset@example.test">>,
    {ok, User} = m_rsc:update(User, #{email => Email}, Admin),
    ok = m_identity:set_verified(User, email, Email, Admin),
    ok = meck:new(z_email, [passthrough, no_link]),
    try
        ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> {ok, <<"mock">>} end),
        _ = password(A, C),
        ?assertEqual(0, meck:num_calls(z_email, sendq_render, '_')),
        Tokens = session_tokens(S),
        {ok, Pending, _} = issue(reauthentication, S),
        ok = m_identity:reset_password(User, Admin),
        ?assertNot(m_auth_passkey:password_available(User, C)),
        ?assertEqual({error, required_method}, m_auth_passkey:revoke(Row, A)),
        assert_signed_out(Tokens, S),
        ?assertEqual({error, invalid_challenge}, take(Pending, reauthentication, S)),
        ?assert(meck:called(z_email, sendq_render,
            [Email, "email_passkey_changed.tpl", [{passkey_action, recovered}], '_']))
    after
        meck:unload(z_email)
    end,
    ?assertMatch({ok, [#{<<"id">> := Row}]}, m_auth_passkey:list(S)).

%% A username or an unverified primary address must never receive a link.
verified_reminders(A, B, C) ->
    User = z_acl:user(A),
    Admin = z_acl:logon(1, C),
    Primary = <<"unverified@example.com">>,
    Secondary = <<"verified@example.com">>,
    {ok, User} = m_rsc:update(User, #{email => Primary}, Admin),
    ok = m_identity:set_username(z_acl:user(B), Primary, Admin),
    ok = m_identity:set_verified(User, email, Secondary, Admin),
    Request = fun(Email) ->
        m_authentication:m_post([<<"request-reminder">>], #{payload => #{<<"email">> => Email}}, C)
    end,
    ok = meck:new(z_email, [passthrough, no_link]),
    try
        ok = meck:expect(z_email, send_render, fun(_, _, _, _) -> {ok, <<"mock">>} end),
        ?assertEqual({error, noemail}, m_authentication:send_reminder(User, Admin)),
        ?assertEqual({ok, #{email => Primary}}, Request(Primary)),
        ?assertEqual(undefined, m_identity:get_rsc(User, logon_reminder_secret, C)),
        ?assertEqual(undefined, m_identity:get_rsc(z_acl:user(B), logon_reminder_secret, C)),
        ?assertEqual({ok, #{email => Secondary}}, Request(Secondary)),
        ?assert(meck:called(z_email, send_render, [Secondary, "email_password_reset.tpl", '_', '_'])),
        ?assertEqual(1, meck:num_calls(z_email, send_render, '_')),
        Link = proplists:get_value(key, m_identity:get_rsc(User, logon_reminder_secret, C)),
        Check = fun() -> m_authentication:get_by_reminder_secret(Link, C) end,
        ?assertEqual({ok, User}, Check()),
        1 = z_db:q("update identity set is_verified=false where type='email' and rsc_id=$1 and key=$2",
                   [User, Secondary], C),
        ?assertEqual(undefined, Check()),
        1 = z_db:q("delete from identity where type='email' and rsc_id=$1 and key=$2", [User, Secondary], C),
        ok = m_identity:set_verified(User, email, Secondary, Admin),
        ?assertEqual(undefined, Check()),
        ok = m_identity:set_by_type(User, logon_reminder_secret, Link, Admin),
        ?assertEqual(undefined, Check()),
        ExpiredLogin = m_authentication:set_reminder_secret(User, Admin),
        ?assertEqual({ok, User}, m_authentication:get_by_reminder_secret(ExpiredLogin, C)),
        1 = z_db:q("update identity set modified=now()-interval '10 days'
                    where type='logon_reminder_secret' and rsc_id=$1", [User], C),
        ?assertEqual(undefined, m_authentication:get_by_reminder_secret(ExpiredLogin, C))
    after
        meck:unload(z_email)
    end.

mailed_link(User, Admin) ->
    Email = <<"browser-reset@example.com">>,
    {ok, User} = m_rsc:update(User, #{email => Email}, Admin),
    ok = m_identity:set_verified(User, email, Email, Admin),
    ok = meck:new(z_email, [passthrough, no_link]),
    try
        ok = meck:expect(z_email, send_render, fun(_, _, Vars, _) ->
            {ok, proplists:get_value(secret, Vars)}
        end),
        {ok, Link} = m_authentication:send_reminder(User, Admin),
        Link
    after
        meck:unload(z_email)
    end.

totp_replay(A, B, C) ->
    User = z_acl:user(A),
    Secret = crypto:strong_rand_bytes(20),
    ok = m_auth2fa:totp_set(User, Secret, C),
    Code = totp(Secret),
    Check = fun() -> m_auth2fa:is_valid_totp(User, Code, C) end,
    ?assertEqual([false, true], race(Check, Check)),
    ?assertNot(Check()),
    %% Two enrollment submissions must never replace each other's secret.
    Other = z_acl:user(B),
    Set = fun() -> m_auth2fa:enroll(Other, Secret, Code, C) end,
    ?assertEqual([ok, {error, already_set}], race(Set, Set)),
    ?assertNot(m_auth2fa:is_valid_totp(Other, Code, C)).

forced_enrollment(A, _, C) ->
    User = z_acl:user(A),
    {_, Sign, Verify} = login_key(A, C),
    with_config(mod_auth2fa, mode, <<"3">>, fun() ->
        {error, {set_passcode, #{enrollment := Token, secret := Encoded}}} = Verify(Sign(1, 13)),
        Code = totp(z_auth2fa_base32:decode(Encoded)),
        Finish = fun(Tok, Value) ->
            Verify((Sign(2, 13))#{<<"enrollment">> => Tok, <<"passcode">> => Value})
        end,
        ?assertEqual({error, set_passcode_error}, Finish(<<"invalid">>, Code)),
        ?assertEqual({error, set_passcode_error}, Finish(Token, <<"bad">>)),
        ?assertNot(m_auth2fa:is_totp_enabled(User, C)),
        ?assertMatch({ok, User, _}, Finish(Token, Code)),
        ?assert(m_auth2fa:is_totp_enabled(User, C)),
        ?assertEqual({error, passcode}, Verify((Sign(3, 13))#{<<"passcode">> => Code}))
    end, C).

admin_totp(A, _, C) ->
    User = z_acl:user(A),
    Admin = z_context:set(peer_ip, {127,0,0,1}, session(z_acl:logon(1, C))),
    Secret = crypto:strong_rand_bytes(20),
    ok = m_auth2fa:totp_set(User, crypto:strong_rand_bytes(20), Admin),
    ok = m_auth2fa:totp_set(1, Secret, Admin),
    try
        Submit = fun(Fields, Actor) ->
            mod_auth2fa:event(#submit{message={auth2fa_remove, [{id, User}]}},
                              z_context:set_q(Fields, Actor)),
            m_auth2fa:is_totp_enabled(User, C)
        end,
        ?assertNot(m_auth2fa:is_allowed_reset(User, z_acl:set_read_only(true, Admin))),
        ?assertNot(m_auth2fa:is_allowed_reset(User, z_context:set(auth_options, #{sudo_user_id => 2}, Admin))),
        Returned = z_context:set(auth_options, #{auth_service => <<"sudo">>, sudo_user_id => 1}, Admin),
        Confirm = #{<<"confirm_removal">> => <<"1">>},
        ?assert(Submit(#{<<"password">> => <<"admin">>, <<"passcode">> => totp(Secret)}, Returned)),
        ?assert(Submit(Confirm, Returned)),
        ?assert(Submit(Confirm#{<<"password">> => <<"admin">>}, Returned)),
        ?assert(Submit(Confirm#{<<"password">> => <<"incorrect">>, <<"passcode">> => totp(Secret)}, Returned)),
        {_, _} = assertion_key(A, C),
        Revoke = fun(Proof) ->
            Request = Proof#{<<"cmd">> => <<"admin_revoke">>, <<"user_id">> => User, <<"confirm">> => true},
            z_auth_passkey_manage:handle(Request, <<"https://localhost">>, Returned)
        end,
        ?assertEqual({error, reauthenticate}, Revoke(#{<<"password">> => <<"admin">>})),
        Email = <<"totp-reset@example.test">>,
        {ok, User} = m_rsc:update(User, #{email => Email}, Admin),
        ok = m_identity:set_verified(User, email, Email, Admin),
        ok = meck:new(z_email, [passthrough, no_link]),
        try
            ok = meck:expect(z_email, sendq_render, fun(_, _, _, _) -> {ok, <<"mock">>} end),
            Proof = #{<<"password">> => <<"admin">>, <<"passcode">> => totp(Secret)},
            ?assertNot(Submit(maps:merge(Confirm, Proof), Returned)),
            %% The same proof cannot authorize revocation after a TOTP reset.
            ?assertEqual({error, reauthenticate}, Revoke(Proof)),
            ?assertMatch({ok, [_]}, m_auth_passkey:list(A)),
            ?assert(meck:called(z_email, sendq_render,
                [Email, "email_passkey_changed.tpl", [{passkey_action, totp_reset}], '_']))
        after
            meck:unload(z_email)
        end
    after
        ok = m_auth2fa:totp_disable(1, Admin)
    end.

%% Pause a real operation after the proof is obtained. Commit recovery
%% in the other process before allowing the pending operation to finish.
interleave(Prepare, Recover, Finish) ->
    Parent = self(),
    Pid = spawn_link(fun() ->
        Proof = Prepare(),
        Parent ! {self(), prepared},
        receive resume -> Parent ! {self(), Finish(Proof)} after 15000 -> error(timeout) end
    end),
    receive {Pid, prepared} -> ok after 15000 -> error(timeout) end,
    try Recover() after Pid ! resume end,
    receive {Pid, Result} -> Result after 15000 -> error(timeout) end.

handoff_replay(A, _, C) ->
    User = z_acl:user(A),
    S = session(C),
    Issue = fun() -> z_authentication_tokens:encode_onetime_token(User, S) end,
    {ok, Token} = Issue(),
    {ok, Other} = Issue(),
    ?assertNotEqual(Token, Other),
    Decode = fun(T, Ctx) -> z_authentication_tokens:decode_onetime_token(T, Ctx) end,
    ?assertEqual({error, no_session}, Decode(Token, z_context:set_session_id(undefined, C))),
    ?assertEqual({error, mismatch}, Decode(Token, z_context:set_session_id(<<"other">>, S))),
    ?assertEqual([{error, replay}, {ok, {User, #{}}}],
                 race(fun() -> Decode(Token, S) end, fun() -> Decode(Token, S) end)),
    ?assertEqual({error, replay}, Decode(Token, S)),
    ?assertEqual({ok, {User, #{}}}, Decode(Other, S)).

generation_isolation(A, B, C) ->
    User = z_acl:user(A),
    Bound = z_auth_generation:capture(session(A)),
    Before = z_auth_generation:snapshot(Bound),
    Tokens = session_tokens(Bound),
    Api = m_authentication:auth_token(User, Bound),
    Exchange = m_authentication:cookie_token(User, Bound),
    ?assertMatch({ok, {auth, User, _}}, m_authentication:decode_token(Api, C)),
    ?assertMatch({ok, {cookie, User, _}}, m_authentication:decode_token(Exchange, C)),
    {Cookie, Auto, Once} = session_tokens(session(B)),
    Switched = z_authentication_tokens:encode_auth_token(z_acl:user(B),
        #{auth_service => <<"sudo">>, sudo_user_id => User}, z_replay_token:new_token(), B),
    ?assertMatch({ok, _}, z_authentication_tokens:decode_auth_token(Switched, B)),
    ?assertEqual({rollback, test}, z_db:transaction(fun(Ctx) ->
        ok = z_auth_generation:invalidate(User, Ctx),
        {rollback, test}
    end, C)),
    ?assert(z_auth_generation:valid(User, Before, C)),
    ok = z_auth_generation:invalidate(User, C),
    ?assertNot(z_auth_generation:valid(User, Before, C)),
    assert_signed_out(Tokens, Bound),
    ?assertMatch({error, _}, z_authentication_tokens:decode_auth_token(Switched, B)),
    ?assertEqual({error, illegal}, m_authentication:decode_token(Api, C)),
    ?assertEqual({error, illegal}, m_authentication:decode_token(Exchange, C)),
    %% Signing with newly generated secrets cannot upgrade an old proof.
    assert_signed_out(session_tokens(Bound), Bound),
    ?assertMatch({ok, _}, z_authentication_tokens:decode_auth_token(Cookie, B)),
    ?assertMatch({ok, _}, z_authentication_tokens:decode_autologon_token(Auto, B)),
    ?assertMatch({ok, _}, z_authentication_tokens:decode_onetime_token(Once, session(B))).

login_recovery_race(A, _, C) ->
    User = z_acl:user(A),
    {_, Sign, Verify} = login_key(A, C),
    Pending = Sign(0, 13),
    Result = interleave(
        fun() -> Verify(Sign(0, 13)) end,
        fun() -> ok = m_identity:reset_password(User, z_acl:logon(1, C)) end,
        fun({ok, Id, Generation}) ->
            controller_authentication:logon_verified(Id, <<"passkey">>, z_auth_generation:bind(Generation, C))
        end),
    ?assertMatch({#{status := error}, _}, Result),
    ?assertEqual({error, invalid_challenge}, Verify(Pending)),
    ?assertMatch({ok, User, _}, Verify(Sign(0, 13))).

password_revocation_race(A, _, C) ->
    User = z_acl:user(A),
    Password = password(A, C),
    {_, _} = assertion_key(A, C),
    Payload = #{<<"username">> => m_identity:get_username(User, C), <<"password">> => Password},
    Result = interleave(
        fun() ->
            Bound = z_auth_generation:capture(C),
            {ok, User} = z_notifier:first(#logon_submit{payload = Payload}, Bound),
            Bound
        end,
        fun() -> {ok, _} = z_auth_passkey_recovery:admin_revoke(User, z_acl:logon(1, C)) end,
        fun(Bound) -> controller_authentication:logon_verified(User, <<"username_pw">>, true, Bound) end),
    ?assertMatch({#{status := error}, _}, Result).

registration_recovery_race(A, _, C) ->
    S = session(A),
    Fields = #{name => <<"owner">>, display_name => <<"Owner">>},
    {ok, Ref, _} = mod_auth_passkey:issue_challenge(registration, Fields, S),
    Result = interleave(
        fun() -> mod_auth_passkey:take_bound(Ref, registration, S) end,
        fun() -> ok = m_identity:reset_password(z_acl:user(A), z_acl:logon(1, C)) end,
        fun({ok, #{user_handle := Handle}, Generation}) ->
            m_auth_passkey:insert(credential(Handle, <<"late">>), <<"Late">>, z_auth_generation:bind(Generation, S))
        end),
    ?assertEqual({error, invalid_challenge}, Result),
    ?assertEqual({ok, []}, m_auth_passkey:list(A)).

factor_invalidation(A, _, C) ->
    User = z_acl:user(A),
    {_, Sign} = assertion_key(A, C),
    ok = m_auth2fa:totp_set(User, crypto:strong_rand_bytes(20), z_acl:logon(1, C)),
    {ok, #{origins := [Origin]}} = z_auth_passkey:rp(C),
    S = z_auth_generation:capture(session(C)),
    {ok, Pending} = z_notifier:first({auth_second_factor, User}, S),
    ok = z_auth_generation:invalidate(User, C),
    ?assertEqual({error, invalid_challenge}, mod_auth_passkey:second_factor_options(Pending, S)),
    %% Simulate issuance after the invalidation message was already delivered.
    {ok, Ref} = z_notifier:first({auth_second_factor, User}, S),
    {ok, #{publicKey := #{<<"challenge">> := Challenge}}} = mod_auth_passkey:second_factor_options(Ref, S),
    ?assertEqual({error, invalid_challenge},
        z_auth_passkey_login:verify_second_factor(Sign(Ref, Challenge, 0, 13), Origin, S)).
