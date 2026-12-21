%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(z_auth_passkey_manage).
-moduledoc("Authorize registration, verify the browser response and manage the owner's passkeys.").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([handle/3, notify_owner/3]).

-spec handle(map(), binary(), z:context()) -> {ok, map()} | {error, term()}.
handle(#{<<"cmd">> := <<"admin_revoke">>, <<"user_id">> := User,
         <<"confirm">> := true} = Request, _, Context) ->
    case mod_auth_passkey:has_session(Context) andalso m_auth_passkey:can_revoke(User, Context) of
        true ->
            maybe
                {ok, _} ?= m_authentication:reauthenticate(Request, Context),
                z_auth_passkey_recovery:admin_revoke(User, Context)
            end;
        false -> {error, eacces}
    end;
handle(Request, Origin, Context) ->
    case mod_auth_passkey:has_session(Context) andalso m_auth_passkey:can_manage(Context) of
        true -> command(Request, Origin, z_auth_generation:bind(z_auth_generation:snapshot(Context), Context));
        false -> {error, eacces}
    end.

command(#{<<"cmd">> := <<"reauth_begin">>}, _, Context) ->
    case m_auth_passkey:passwordless(Context) of
        true ->
            maybe
                {ok, Id, Public} ?= mod_auth_passkey:issue_challenge(reauthentication, #{}, Context),
                {ok, #{challenge_id => Id, publicKey => Public}}
            end;
        false -> {error, reauthenticate}
    end;
%% Only a successful fresh proof and postcheck can issue a registration.
%% No password, TOTP or verified session grant is stored in the browser.
command(#{<<"cmd">> := <<"begin">>} = Request, Origin, Context) ->
    maybe
        {ok, Username} ?= owner_proof(Request, Origin, Context),
        User = #{name => Username, display_name => Username},
        {ok, Id, Public} ?= mod_auth_passkey:issue_challenge(registration, User, Context),
        {ok, #{challenge_id => Id, publicKey => Public}}
    end;
command(#{<<"cmd">> := <<"finish">>, <<"challenge_id">> := Id} = Request, Origin, Context) ->
    maybe
        {ok, Expected, Generation} ?= mod_auth_passkey:take_bound(Id, registration, Context),
        Bound = z_auth_generation:bind(Generation, Context),
        ok ?= check_origin(Origin, Expected),
        {ok, Response} ?= z_auth_passkey_json:registration(maps:get(<<"credential">>, Request, undefined)),
        {ok, Credential} ?= webauthn:verify_registration(Response, Expected#{origins := [Origin]}),
        {ok, Row} ?= m_auth_passkey:insert(Credential, maps:get(<<"name">>, Request, <<>>), Bound),
        changed(added, Row, Context)
    end;
command(#{<<"cmd">> := <<"rename">>, <<"id">> := Id, <<"name">> := Name} = Request, Origin, Context)
        when is_integer(Id), is_binary(Name) ->
    maybe
        {ok, _} ?= owner_proof(Request, Origin, Context),
        ok ?= m_auth_passkey:rename(Id, Name, Context),
        changed(renamed, Id, Context)
    end;
command(#{<<"cmd">> := <<"remove">>, <<"id">> := Id} = Request, Origin, Context) when is_integer(Id) ->
    maybe
        {ok, _} ?= owner_proof(Request, Origin, Context),
        ok ?= m_auth_passkey:revoke(Id, Context),
        changed(removed, Id, Context)
    end;
command(_, _, _) -> {error, invalid_request}.

check_origin(Origin, #{origins := Origins}) ->
    case lists:member(Origin, Origins) of
        true -> ok;
        false -> {error, invalid_origin}
    end.

owner_proof(#{<<"credential">> := _} = Request, Origin, Context) ->
    case m_auth_passkey:passwordless(Context)
            andalso z_auth_passkey_login:reauthenticate(Request, Origin, Context) of
        {ok, User, _} -> {ok, m_identity:get_username(User, Context)};
        _ -> {error, reauthenticate}
    end;
owner_proof(Request, _, Context) ->
    m_authentication:reauthenticate(Request, Context).

changed(Action, Row, Context) ->
    User = z_acl:user(Context),
    ?LOG_NOTICE(#{text => <<"Passkey changed">>, in => zotonic_mod_auth_passkey,
                  audit => auth, action => Action, user_id => User, passkey_id => Row}),
    case Action of
        renamed -> ok;
        _ -> notify_owner(Action, User, Context)
    end,
    {ok, #{id => Row}}.

%% The credential change has committed. A mail failure must not prompt the
%% browser to retry registration with a consumed challenge.
notify_owner(Action, User, Context) ->
    try
        %% Check this exact address against a live verified identity. Never
        %% send a notification to a new, unverified primary address.
        Email = m_rsc:p_no_acl(User, email_raw, Context),
        Address = m_identity:normalize_key(email, Email),
        case z_db:q1("select key from identity where rsc_id=$1 and type='email'
                      and is_verified and key=$2 collate ucs_basic", [User, Address], Context) of
            Verified when is_binary(Verified), Verified =/= <<>> ->
                case z_email:sendq_render(Verified, "email_passkey_changed.tpl",
                                          [{passkey_action, Action}], Context) of
                    {ok, _} -> ok;
                    _ -> notification_failed(Action, User, enqueue)
                end;
            _ -> notification_failed(Action, User, no_verified_primary)
        end
    catch _:_ ->
        notification_failed(Action, User, exception)
    end.

%% SMTP exceptions may contain addresses and message bodies.
notification_failed(Action, User, Reason) ->
    ?LOG_WARNING(#{text => <<"Could not queue passkey notification">>,
                   in => zotonic_mod_auth_passkey, audit => auth, user_id => User,
                   action => Action, result => error, reason => Reason}),
    ok.
