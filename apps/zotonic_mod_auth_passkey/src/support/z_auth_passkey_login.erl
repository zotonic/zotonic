%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(z_auth_passkey_login).
-moduledoc("Verify discoverable login and password-bound second factors in anonymous sessions.").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([start/1, verify/3, verify_second_factor/3, reauthenticate/3]).

-spec start(z:context()) -> {ok, map()} | {error, term()}.
start(Context) ->
    maybe
        {ok, Id, Public} ?= mod_auth_passkey:issue_challenge(login, #{}, Context),
        {ok, #{challenge_id => Id, publicKey => Public}}
    end.

%% Take the challenge before interpreting any assertion fields. Neither
%% account identifiers nor verification policy come from the login form.
-spec verify(map(), binary(), z:context()) -> {ok, pos_integer(), non_neg_integer()} | {error, term()}.
verify(Request, Origin, Context) ->
    verify(login, Request, Origin, Context).

-spec verify_second_factor(map(), binary(), z:context()) -> {ok, pos_integer(), non_neg_integer()} | {error, term()}.
verify_second_factor(Request, Origin, Context) ->
    verify(second_factor, Request, Origin, Context).

%% A fresh owner assertion proves a management action. Never issue a
%% session or consume a discoverable login challenge here.
-spec reauthenticate(map(), binary(), z:context()) -> {ok, pos_integer(), non_neg_integer()} | {error, term()}.
reauthenticate(Request, Origin, Context) ->
    verify(reauthentication, Request, Origin, Context).

take(reauthentication, Id, Context) ->
    maybe
        true ?= m_auth_passkey:can_manage(Context),
        {ok, Expected, Generation} ?= mod_auth_passkey:take_bound(Id, reauthentication, Context),
        {ok, z_acl:user(Context), Expected, Generation}
    end;
take(login, Id, Context) ->
    maybe
        {ok, Expected, Generation} ?= mod_auth_passkey:take_bound(Id, login, Context),
        {ok, undefined, Expected, Generation}
    end;
take(second_factor, Id, Context) ->
    mod_auth_passkey:take_second_factor(Id, Context).

verify(Mode, #{<<"challenge_id">> := Id} = Request, Origin, Context) ->
    maybe
        true ?= Mode =:= reauthentication orelse z_acl:user(Context) =:= undefined,
        {ok, Owner, #{rp_id := RpId, origins := Origins} = Expected, Generation} ?= take(Mode, Id, Context),
        true ?= lists:member(Origin, Origins),
        Credential = maps:get(<<"credential">>, Request, undefined),
        {ok, Assertion} ?= z_auth_passkey_json:assertion(Credential, maps:get(user_handle, Expected, undefined)),
        {ok, #{rsc_id := User} = Stored} ?= m_auth_passkey:login_credential(Assertion, RpId, Context),
        true ?= (Mode =:= login orelse Owner =:= User),
        {ok, #{uv_trusted := true} = Verified} ?=
            verify_signature(Assertion, Stored, Expected#{origins := [Origin]}),
        true ?= m_identity:is_user(User, Context) andalso z_auth:is_enabled(User, Context),
        Username = m_identity:get_username(User, Context),
        true ?= is_binary(Username) andalso Username =/= <<>>,
        Bound = z_auth_generation:bind(Generation, Context),
        Policy = fun(Ctx) -> policy(Mode, User, Username, Request, Ctx) end,
        ok ?= authorize(Mode, Request, Policy, User, Generation, Stored, Verified, Bound),
        z_notifier:notify_sync(#auth_checked{id = User, username = Username, is_accepted = true}, Context),
        {ok, User, Generation}
    else
        {error, _} = Error -> Error;
        _ -> {error, invalid_credential}
    end;
verify(_, _, _, _) -> {error, invalid_challenge}.

%% Enrollment changes the account. Commit it only if the assertion is
%% still current, including its signature counter and live credential.
authorize(login, #{<<"enrollment">> := _}, Policy, User, Generation, Stored, Verified, Context) ->
    record_login(User, Generation, Stored, Verified, Policy, Context);
authorize(Mode, _, Policy, User, Generation, Stored, Verified, Context) ->
    case Policy(Context) of
        ok -> record_login(User, Generation, Stored, Verified, fun(_) -> ok end, Context);
        {error, set_passcode} when Mode =:= login ->
            m_auth2fa:passkey_enrollment(User, Context);
        Error -> Error
    end.

record_login(User, Generation, Stored, Verified, Finish, Context) ->
    case z_db:transaction(fun(Ctx) ->
        maybe
            ok ?= z_auth_generation:guard(User, Generation, Ctx),
            ok ?= m_auth_passkey:record_login(Stored, Verified, Ctx),
            ok ?= Finish(Ctx),
            ok
        else
            {error, Reason} -> {rollback, {rejected, Reason}}
        end
    end, Context) of
        {rollback, {rejected, Reason}} -> {error, Reason};
        {rollback, _} -> {error, database};
        Result -> Result
    end.

policy(Mode, User, Username, Request, Context) when Mode =:= login; Mode =:= reauthentication ->
    Code = maps:get(<<"passcode">>, Request, <<>>),
    case is_binary(Code) andalso byte_size(Code) =< 32 of
        true ->
            maybe
                ok ?= check(#auth_precheck{username = Username}, Context),
                Args = case Mode of
                    login -> maps:with([<<"enrollment">>], Request);
                    reauthentication -> #{}
                end,
                postcheck(User, Username, Args#{<<"passcode">> => Code}, Context)
            end;
        false -> {error, invalid_credential}
    end;
policy(second_factor, User, _, _, Context) ->
    %% The password check already charged the login attempt. Re-run site
    %% postchecks with a server-only marker for the verified second factor.
    case z_module_manager:active(mod_auth2fa, Context) andalso m_auth2fa:is_totp_enabled(User, Context) of
        true ->
            check(#auth_postcheck{id = User, service = username_pw,
                                  service_props = #{second_factor => passkey}}, Context);
        false -> {error, invalid_challenge}
    end.

verify_signature(Assertion, Stored, Expected) ->
    case webauthn:verify_authentication(Assertion, Stored, Expected) of
        {error, counter_anomaly} = Error ->
            ?LOG_WARNING(#{text => <<"Passkey signature counter did not increase">>,
                           in => zotonic_mod_auth_passkey, audit => auth,
                           user_id => maps:get(rsc_id, Stored), passkey_id => maps:get(id, Stored)}),
            Error;
        Result -> Result
    end.

%% Match the normal login notifications. A prompt to supply or enroll a
%% second factor is not a rejected passcode.
postcheck(User, Username, Args, Context) ->
    Event = #auth_postcheck{service = passkey, id = User, query_args = Args},
    case check(Event, Context) of
        ok -> ok;
        {error, need_passcode} = Prompt -> Prompt;
        {error, set_passcode} = Prompt -> Prompt;
        Error ->
            z_notifier:notify_sync(#auth_checked{username = Username, is_accepted = false}, Context),
            Error
    end.

%% Only charge a username's rate budget after verifying the signature.
check(Event, Context) ->
    case z_notifier:first(Event, Context) of
        undefined -> ok;
        ok -> ok;
        {error, _} = Error -> Error;
        _ -> {error, eacces}
    end.
