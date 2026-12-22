%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2026 Marc Worrell
%% @doc Authentication and identification of users.
%% @end

%% Copyright 2010-2026 Marc Worrell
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

-module(mod_authentication).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "module", "authentication", "identity_and_accounts", "security", "authenticate"
    ]
}).
-moduledoc("
This module contains the main Zotonic authentication mechanism. It contains the logon and logoff controllers, and
implements the various hooks as described in the [Access control](/id/doc_developerguide_access_control#guide-auth) manual.

Configuration keys:

| Key | Description |
| --- | --- |
| `mod_authentication.password_min_length` | The minimum length of passwords. Defaults to 8; set this to an integer value. |
| `mod_authentication.is_rememberme` | Set this to `1` to check the *remember me* checkbox per default. |
| `mod_authentication.is_one_step_logon` | Normally a two-step logon is used, first the username is requested, then the password is requested. In between the server checks the username and is able to show alternative authentication methods based on the username. Set this to `1` to show the username and password field at once, and disable the display of alternative authentication methods. |
| `mod_authentication.is_signup_confirm` | Set to `1` to force user confirmation of new accounts. This is useful when using 3rd party authentication services. If a new identity is found then a new account is automatically added. With this option set the user will be asked if they want to make a new account. This prevents duplicate accounts when using multiple authentication methods. |
| `mod_authentication.reset_token_maxage` | The maximum age of the emailed reset token in seconds. Defaults to 48 hours (172800 seconds). This must be an integer value. |
| `mod_authentication.email_reminder_if_nomatch` | On the password reset form, a user can enter their email address for receiving an email to reset their password. If a user enters an email address that is not connected to an active account then we do not send an email. If this option is set to `1` then an email is sent. This prevents the user waiting for an email, but enables sending emails to arbitrary addresses. |
| `mod_authentication.auth_secret` | The secret used to sign authentication cookies. This secret is automatically generated. Changing this secret will invalidate all authentication cookies. |
| `mod_authentication.auth_anon_secret` | The secret to sign authentication cookies for the anonymous user. This secret is automatically generated. Changing this secret will invalidate all authentication cookies for anonymous users. |
| `mod_authentication.auth_user_secret` | The secret to sign authentication cookies for the identified users if there is no database to store individual secrets. |
| `mod_authentication.auth_autologon_secret` | The secret to sign *remember me* cookies. This secret is automatically generated. Changing this secret will invalidate all *remember me* cookies for all users. |

Account recovery and session lifetime
-------------------------------------

The module installs two PostgreSQL tables, `auth_generation_clock` and
`auth_generation`. The first records the latest committed invalidation on
this site. The second records the last invalidation for each affected account.
Sessions created before the upgrade remain valid until expiry or the first
account invalidation. Authenticated requests check the account generation
in PostgreSQL even on a cookie cache hit.

Password changes, recovery, administrative TOTP and passkey resets,
account removal, merging and **Close all sessions** invalidate earlier
proofs, including pending logins. Use `z_auth_generation:invalidate/2`
inside the credential change transaction. A successful password reset
can start a fresh session using its own transaction's generation.

The 30-second authentication handoff is tied to the Cotonic session.
Redemption consumes a pending nonce from the supervised per-site replay
table. Restarting that process discards outstanding handoffs. Retry login
after a restart or an upgrade. Issue and redeem on the same node.

Renewed agreement to terms
--------------------------

Set `mod_authentication.tos_update_agree` to `true` to ask authenticated users
(including remembered logins) to agree to the published `signup_tos` and
`signup_privacy` pages. Make those pages publicly readable. Set a new
`publication_start` date to request renewed agreement; editing text alone does
not invalidate previous acceptance. Missing, unpublished, expired, future or
inaccessible policy pages are excluded.

The prompt appears on pages using the standard `_html_body.tpl` or
`_html_body_admin.tpl` hooks, after authentication and on subsequent auth status
updates. Reload already-open pages after enabling the setting. Policy pages
remain readable in a separate tab. Users can agree or log out; the prompt does
not redirect away from unsaved work. Acceptance in another tab is picked up on
the next authentication check.

The server stores the exact document ids/publication dates and acceptance time
in a `terms_agreement` identity. A signed form token prevents accepting a newer
revision than the one shown or accepting for a different logged-in user. Existing
users without a recorded agreement are prompted once. Standard email signup
records its checked agreement; custom signup forms should include
`m.authentication_terms.signup_token` as `signup_terms_token` and use the
server-side signup helpers if they record acceptance themselves.

This feature is a website prompt, not an API authorization gate. Applications
requiring access restrictions can consult `m_authentication_terms:is_agreed/1`
in their own authorization checks. It does not change login or 2FA policy.

Related configurations:

| Key | Description |
| --- | --- |
| `site.password_force_different` | Set to `1` to force a user picking a different password if they reset their password. |
| `site.ip_allowlist` | If the admin password is set to `admin` then logon is only allowed from local IP addresses. This configuration overrules the `ip_allowlist` global configuration and enables other IP addresses to login as `admin` if the password is set to `admin`. |

Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_admin_menu`: Contribute module entries to the admin menu tree.
- `observe_auth_client_logon_user`: Send a request to the client to login a user using `z_context:client_topic`.
- `observe_auth_client_switch_user`: Send a request to the client to switch users using `z_acl:sudo_user`.
- `observe_auth_options_update`: Merge allowed external-auth options into the logon context for templates and handlers.
- `observe_auth_validated`: Match validated external identities to local users and trigger signup or logon continuation.
- `observe_logon_options`: Normalize and enrich logon options before authentication starts.
- `observe_logon_submit`: Check username/password against the identity tables using `m_identity:check_username_pw`.
- `observe_m_config_update`: Flush the `auth_secret` depcache key when `mod_authentication.auth_secret` changes, and flush the `auth_anon_secret` depcache key when `mod_authentication.auth_anon_secret` changes.
- `observe_request_context`: Check for authentication cookies in the request using `z_context:get`.
- `observe_tick_1h`: Remove stale authentication and logon-history records in hourly maintenance.

Delegate callbacks:

- `event/2` with `postback` messages: `close_all_sessions`.
- `event/2` with `submit` messages: `signup_confirm`.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Authentication").
-mod_description("Handles authentication and identification of users.").
-mod_prio(500).
-mod_schema(1).
-mod_depends([base, acl]).
-mod_provides([authentication]).
-mod_config([
        #{
            key => hide_session_ip_addresses,
            type => boolean,
            default => false,
            description => "Hide IP addresses in active sessions and login history for everyone, including administrators. Login logging is unchanged."
        },
        #{
            key => tos_update_agree,
            type => boolean,
            default => false,
            description => "Ask logged-in users to agree again when the publication date of the terms or privacy policy changes."
        },
        #{
            key => password_min_length,
            type => integer,
            default => 8,
            description => "The minimum length of new passwords."
        },
        #{
            key => is_signup_confirm,
            type => boolean,
            default => true,
            description => "If true, users will have to confirm their signup by clicking on a link in an email."
        },
        #{
            key => reset_token_max_age,
            type => integer,
            default => 172_800,
            description => "The maximum age of a password reset token in seconds. Default is 2 days (172800 seconds)."
        },
        #{
            key => is_one_step_logon,
            type => boolean,
            default => false,
            description => "If true, the user must enter both their username and password at once. Otherwise they are entered one by one, "
                           "which helps checking other (external) login options."
        },
        #{
            key => is_rememberme,
            type => boolean,
            default => false,
            description => "If true, the 'remember me' option on the login form will be pre-checked. This will set a cookie that will "
                           "automatically log them in when they return to the site."
        },
        #{
            key => email_reminder_if_nomatch,
            type => boolean,
            default => false,
            description => "If true, on a password reset with a unregistered email address, an email is sent to that address with "
                           "the message that it is unknown."
        },
        #{
            key => password_disable_leak_check,
            type => boolean,
            default => false,
            description => "If true, the password leak check with haveibeenpwned.com is disabled. This is useful for testing purposes, "
                           "but must not be used in production."
        },
        #{
            key => site_auth_key,
            type => string,
            default => "",
            description => "The site authentication key is used to encrypt the tokens that can be exchanged for a valid authentication cookie or "
                           "MQTT login. It is automatically set, and must be a random string that is kept secret."
        },
        #{
            key => auth_secret,
            type => string,
            default => "",
            description => "The site authentication secret is used to encrypt the authentication cookies. "
                           "This key is used for sites without database connections, if there is a database connection then every user will "
                           "receive their own key. It is automatically set, and must be a random string that is kept secret."
        },
        #{
            key => auth_user_secret,
            type => string,
            default => "",
            description => "The authentication user secret is placed in the encrypted authentication cookies. "
                           "This secret is used for sites without database connections, if there is a database connection then every user will "
                           "receive their own secret. It is automatically set, and must be a random string that is kept secret."
        },
        #{
            key => auth_anon_secret,
            type => string,
            default => "",
            description => "The authentication secret for anonymous users is placed in the encrypted authentication cookies. "
                           "This is used to authenticate anonymous users only, the auth_user_secret is used for authenticated users. "
                           "It is automatically set, and must be a random string that is kept secret."
        },
        #{
            key => auth_autologon_secret,
            type => string,
            default => "",
            description => "The secret used to sign the autologon cookie for automatic authentication of users that checked 'remember me'. "
                           "It is automatically set, and must be a random string that is kept secret."
        }
    ]).

%% gen_server exports
-export([
    init/1,
    manage_schema/2,
    observe_auth_invalidate/2,
    observe_auth_invalidated/2,
    observe_rsc_delete/2,
    event/2,

    observe_request_context/3,
    observe_auth_options_update/3,
    observe_logon_submit/2,
    observe_logon_options/3,
    observe_admin_menu/3,
    observe_auth_validated/2,
    observe_auth_client_logon_user/2,
    observe_auth_client_switch_user/2,
    observe_tick_1h/2,
    observe_m_config_update/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").


manage_schema(install, Context) ->
    z_auth_generation:install(Context).

observe_auth_invalidate({auth_invalidate, User}, Context) ->
    z_auth_generation:invalidate(User, Context).

observe_auth_invalidated({auth_invalidated, User}, Context) ->
    z_auth_generation:close(User, Context).

%% The generation row cascades on deletion. Session verification also
%% requires the account to exist.
observe_rsc_delete(#rsc_delete{id = User}, Context) ->
    case z_db:q1("select true from identity where rsc_id=$1 and type in
                  ('username_pw','auth_secret','auth_autologon_secret') limit 1", [User], Context) of
        true ->
            z_notifier:notify_sync({auth_invalidating, User}, Context),
            z_notifier:notify({auth_invalidated, User}, Context),
            ok;
        _ -> ok
    end.

init(Context) ->
    % Ensure password_min_length config
    case m_config:get(?MODULE, password_min_length, Context) of
        undefined -> m_config:set_value(?MODULE, password_min_length, "8", Context);
        _ -> nop
    end,
    ok.

event(#submit{ message={signup_confirm, Props} }, Context) ->
    {auth, Auth} = proplists:get_value(auth, Props),
    Auth1 = Auth#auth_validated{ is_signup_confirmed = true },
    case z_notifier:first(Auth1, Context) of
        undefined ->
            ?LOG_ERROR(#{
                text => <<"mod_authentication: 'undefined' return for auth">>,
                in => zotonic_mod_authentication,
                result => error,
                reason => no_auth,
                auth => Auth
            }),
            z_render:wire({show, [{target, "signup_error"}]}, Context);
        {error, Reason} ->
            ?LOG_WARNING(#{
                text => <<"mod_authentication: Error return for auth">>,
                in => zotonic_mod_authentication,
                result => error,
                reason => Reason,
                auth => Auth
            }),
            z_render:wire({show, [{target, "signup_error"}]}, Context);
        {ok, Context1} ->
            z_render:wire({script, [{script, "window.close()"}]}, Context1)
    end;
event(#postback{message={close_all_sessions, _Args}}, Context) ->
    case z_acl:user(Context) of
        undefined ->
            Context;
        UserId ->
            % Logoff and remove cookies
            % Force all user-agents connected via MQTT to logoff
            Context1 = z_auth:logoff(Context),
            Context2 = z_authentication_tokens:reset_cookies(Context1),
            ok = z_auth_generation:invalidate(UserId, Context2),
            z_render:wire({reload, []}, Context2)
    end.

%% @doc Check for authentication cookies in the request.
-spec observe_request_context( #request_context{}, z:context(), z:context() ) -> z:context().
observe_request_context(#request_context{ phase = init }, Context, _Context) ->
    case z_context:get(anonymous, Context, false) of
        true ->
            Context;
        false ->
            Context1 = z_authentication_tokens:req_auth_cookie(Context),
            Context2 = case z_auth:is_auth(Context1) of
                false ->
                    z_authentication_tokens:req_autologon_cookie(Context1);
                true ->
                    Context1
            end,
            z_notifier:foldl(#session_context{ request_type = http, payload = undefined }, Context2, Context2)
    end;
observe_request_context(#request_context{}, Context, _Context) ->
    Context.


observe_auth_options_update(#auth_options_update{ request_options = ROpts }, AccOpts, Context) ->
    case ROpts of
        #{ <<"acl_user_groups_state">> := undefined } ->
            maps:remove(acl_user_groups_state, AccOpts);
        #{ <<"acl_user_groups_code">> := SignedCode, <<"acl_user_groups_state">> := State } ->
            case {m_acl_rule:is_valid_code(SignedCode, Context), State} of
                {true, <<"edit">>} -> AccOpts#{ acl_user_groups_state => edit };
                {true, <<"publish">>} -> maps:remove(acl_user_groups_state, AccOpts);
                {false, _} -> AccOpts
            end;
        #{} ->
            AccOpts
    end.

%% @doc Check username/password against the identity tables.
observe_logon_submit(#logon_submit{
            payload = #{
                <<"is_username_check">> := true
            }
        }, _Context) ->
    undefined;
observe_logon_submit(#logon_submit{
            payload = #{
                <<"username">> := Username,
                <<"password">> := Password
            } = Payload
        }, Context) when is_binary(Username), is_binary(Password) ->
    case m_identity:check_username_pw(Username, Password, Payload, Context) of
        {ok, 1} ->
            {ok, 1};
        {ok, UserId} ->
            %% A policy change can make the old password too short. Its
            %% postcheck already ran, so don't ask for another code while
            %% replacing it. An expired identity still returns expired below.
            case z_context:get(auth_password_change, Context, false)
                 orelse m_authentication:is_valid_password(Password, Context) of
                true ->
                    {ok, UserId};
                false ->
                    % If empty or invalid password existed in identity
                    % table then prompt for a new password.
                    {expired, UserId}
            end;
        {error, {expired, UserId}} ->
            {expired, UserId};
        {error, _} = E ->
            E
    end;
observe_logon_submit(#logon_submit{}, _Context) ->
    undefined.

observe_logon_options(#logon_options{
            payload = #{
                <<"username">> := Username,
                <<"is_username_check">> := true
            }
        },
        Acc,
        Context) when is_binary(Username) ->
    check_username(Username, Acc, Context);
observe_logon_options(#logon_options{
            payload = #{
                <<"username">> := Username,
                <<"password">> := undefined
            }
        },
        Acc,
        Context) when is_binary(Username) ->
    check_username(Username, Acc, Context);
observe_logon_options(#logon_options{}, Acc, _Context) ->
    Acc.

check_username(Username, Acc, Context) ->
    case z_string:to_lower( z_string:trim( Username ) ) of
        <<>> ->
            Acc;
        UsernameOrEmail ->
            IsUserLocal = is_user_local(UsernameOrEmail, Context)
                   orelse is_user_local_email(UsernameOrEmail, Context)
                   orelse maps:get(is_user_local, Acc, false),
            Acc#{
                is_username_checked => true,
                is_user_local => IsUserLocal,
                username => UsernameOrEmail
            }
    end.

%% @doc Send a request to the client to login a user. The zotonic.auth.worker.js will
%% send a request to controller_authentication to exchange the one time token with
%% a z,auth cookie for the given user. The client will redirect to the Url.
observe_auth_client_logon_user(#auth_client_logon_user{ user_id = UserId, url = Url, auth_options = AuthOptions }, Context) ->
    case z_context:client_topic(Context) of
        {ok, ClientTopic} ->
            case z_authentication_tokens:encode_onetime_token(UserId, AuthOptions, Context) of
                {ok, Token} ->
                    z_mqtt:publish(
                        ClientTopic ++ [ <<"model">>, <<"auth">>, <<"post">>, <<"onetime-token">> ],
                        #{
                            token => Token,
                            url => Url
                        },
                        Context),
                    ok;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc Send a request to the client to switch users. The zotonic.auth.worker.js will
%% send a request to controller_authentication to perform the switch.
observe_auth_client_switch_user(#auth_client_switch_user{ user_id = UserId }, Context) ->
    CurrentUser = z_acl:sudo_user(Context),
    case UserId of
        1 when CurrentUser =/= 1 ->
            % Only the admin is allowed to switch back to admin
            {error, eacces};
        _ ->
            case z_acl:is_admin(Context)
                orelse z_acl:sudo_user(Context) =:= UserId
                orelse z_acl:is_allowed(sudo_user, UserId, Context)
            of
                true ->
                    case z_context:client_topic(Context) of
                        {ok, ClientTopic} ->
                            z_mqtt:publish(
                                    ClientTopic ++ [ <<"model">>, <<"auth">>, <<"post">>, <<"switch-user">> ],
                                    #{ user_id => UserId },
                                    Context),
                            ok;
                        {error, _} = Error ->
                            Error
                    end;
                false ->
                    {error, eacces}
            end
    end.

is_user_local(<<"admin">>, _Context) ->
    true;
is_user_local(Handle, Context) when is_binary(Handle) ->
    case m_identity:lookup_by_username(Handle, Context) of
        undefined -> false;
        _Row -> true
    end.

is_user_local_email(Handle, Context) ->
    case binary:match(Handle, <<"@">>) of
        nomatch -> false;
        _ -> length(m_identity:lookup_users_by_type_and_key(email, Handle, Context)) > 0
    end.

observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
        #menu_item{
            id = admin_authentication_services,
            parent = admin_integrations_group,
            label = ?__("External Services", Context),
            url = {admin_authentication_services},
            visiblecheck = {acl, use, mod_admin_config}}
        | Acc
    ].

%% @doc Handle a validation against an (external) authentication service.
%%      If identity is known: log on the associated user and set auth cookies.
%%      If unknown, add identity to current user or signup a new user
observe_auth_validated(#auth_validated{ is_connect = IsConnect } = Auth, Context) ->
    Context1 = z_context:set(auth_service, Auth#auth_validated.service, Context),
    case IsConnect of
        true ->
            maybe_add_identity_connect(z_acl:user(Context1), Auth, Context1);
        false ->
            maybe_add_identity_logon(Auth, Context1)
    end.

maybe_add_identity_logon(Auth, Context) ->
    case auth_identity(Auth, Context) of
        undefined ->
            VerifiedUserEmails = auth_match_verified_email(Auth, true, Context),
            UnverifiedUserEmails = auth_match_verified_email(Auth, false, Context),
            {VerifiedUserIds, VerifiedEmails} = lists:unzip(VerifiedUserEmails),
            {UnVerifiedUserIds, UnVerifiedEmails} = lists:unzip(UnverifiedUserEmails),
            case {lists:usort(VerifiedUserIds), lists:usort(UnVerifiedUserIds)} of
                {[], []} ->
                    % The SSO supplied email addresses do not match any locally verified
                    % email address. Check if a verified SSO email matches any local
                    % unverified email addresses.
                    case auth_verified_match_primary_email(Auth, Context) of
                        [] ->
                            maybe_signup(Auth, Context);
                        [{1, _}|_] ->
                            % Never add an external identity to the admin user during log on.
                            {error, duplicate};
                        [{UserId, _}] when Auth#auth_validated.is_signup_confirmed ->
                            {ok, _} = insert_identities(UserId, Auth, Context),
                            {ok, UserId};
                        [{UserId, _}] when not Auth#auth_validated.is_signup_confirmed ->
                            local_matched(UserId, Auth, Context);
                        [{_, Email}|_] ->
                            % Ambiguous - multiple matching accounts
                            {error, {multiple_email, Email}}
                    end;
                {[1|_], _} ->
                    % Never add an external identity to the admin user during log on.
                    {error, duplicate};
                {_, [1|_]} ->
                    {error, duplicate};
                {[UserId], _} when Auth#auth_validated.is_signup_confirmed ->
                    % Local user where the user has confirmed their identity by
                    % logging in into their account.
                    {ok, _} = insert_identities(UserId, Auth, Context),
                    {ok, UserId};
                {[], [UserId]} when Auth#auth_validated.is_signup_confirmed ->
                    {ok, _} = insert_identities(UserId, Auth, Context),
                    {ok, UserId};
                {[UserId], _} when not Auth#auth_validated.is_signup_confirmed ->
                    local_matched(UserId, Auth, Context);
                {[], [UserId]} when not Auth#auth_validated.is_signup_confirmed ->
                    % Local email is verified and external email address is not verified, the user
                    % has to authenticate to continue.
                    {error, {logon_confirm, UserId, hd(UnVerifiedEmails)}};
                {_, []}  ->
                    % Ambiguous - multiple matching accounts
                    {error, {multiple_email, hd(VerifiedEmails)}};
                {[], _}  ->
                    {error, {multiple_email, hd(UnVerifiedEmails)}}
            end;
        Ps when is_list(Ps) ->
            update_auth_identity(Auth, Ps, Context)
    end.

% Local user with matching (externally) verified email identity
local_matched(UserId, Auth, Context) ->
    case z_notifier:first(#auth_postcheck{
            service = Auth#auth_validated.service,
            service_uid = Auth#auth_validated.service_uid,
            service_props = Auth#auth_validated.service_props,
            id = UserId,
            query_args = #{}
        }, Context)
    of
        {error, need_passcode} ->
            % Local 2FA enabled - let the user enter their code
            {error, {need_passcode, UserId}};
        {error, set_passcode} ->
            % Local 2FA enabled - the user needs to set their passcode
            {error, {set_passcode, UserId}};
        {error, Reason} ->
            % An error occurred during the postcheck. Examples are SSO
            % modules that restrict certain (email) domains to log in using
            % their service only.
            % Typical reason: user_external
            ?LOG_WARNING(#{
                text => <<"Error during auth_postcheck for user with verified email identity">>,
                in => zotonic_mod_authentication,
                result => error,
                reason => Reason,
                user_id => UserId,
                service => Auth#auth_validated.service
            }),
            {error, Reason};
        OK when OK =:= ok; OK =:= undefined ->
            % As both SSO and local email addresses are confirmed AND there
            % is no local 2FA enabled, add SSO identities and allow direct logon.
            {ok, _} = insert_identities(UserId, Auth, Context),
            {ok, UserId}
    end.

maybe_add_identity_connect(CurrUserId, Auth, Context) ->
    case auth_identity(Auth, Context) of
        undefined ->
            % Unknown identity, add it to the current user
            {ok, _} = insert_auth_identity(CurrUserId, Auth, Context),
            {ok, CurrUserId};
        Ps ->
            {rsc_id, IdnRscId} = proplists:lookup(rsc_id, Ps),
            if
                IdnRscId =:= CurrUserId ->
                    {ok, CurrUserId};
                true ->
                    {error, duplicate}
            end
    end.

% @doc Update the props of the matched identity record.
update_auth_identity(Auth, IdnPs, Context) ->
    {propb, IdnPropb} = proplists:lookup(propb, IdnPs),
    {rsc_id, UserId} = proplists:lookup(rsc_id, IdnPs),
    maybe_update_identity(
        IdnPropb,
        Auth#auth_validated.service_props,
        IdnPs,
        Context),
    {ok, UserId}.

maybe_update_identity(Props, Props, _IdnPs, _Context) ->
    % props unchanged
    ok;
maybe_update_identity(_OldProps, _NewProps, [], _Context) ->
    % no identity
    ok;
maybe_update_identity(_OldProps, NewProps, IdnPs, Context) ->
    {id, IdnId} = proplists:lookup(id, IdnPs),
    m_identity:set_propb(IdnId, NewProps, Context).

maybe_signup(Auth, Context) ->
    case auth_match_primary_email(Auth, Context) of
        [] ->
            try_signup(Auth, Context);
        [ {_RscId, Email} | _ ] ->
            % External service uses an email address that is connected as
            % a primary email address to an account here.
            % Either the external service is not verified or our local
            % email identity is not verified.
            {error, {duplicate_email, Email}}
    end.

%% @doc Find all users who have a local verified email address that matches either a verified
%% or a non-verified external email address.
-spec auth_match_verified_email(#auth_validated{}, IsVerified, Context) -> list( {UserId, Email} ) when
    IsVerified :: boolean(),
    Context :: z:context(),
    UserId :: m_rsc:resource_id(),
    Email :: binary().
auth_match_verified_email(#auth_validated{ identities = Identities }, IsVerified, Context) ->
    Emails = lists:filtermap(
        fun
            (#{ type := <<"email">>, key := E } = ExtIdn) ->
                ExtIsVerified = maps:get(is_verified, ExtIdn, false),
                if
                    IsVerified =:= ExtIsVerified ->
                        {true, m_identity:normalize_key(email, E)};
                    true ->
                        false
                end;
            (_) ->
                false
        end,
        Identities),
    find_verified_email_idns(Emails, Context).

%% @doc Find all user ids with a verified local email address matching a verified external
%% email address.
find_verified_email_idns(Emails, Context) ->
    lists:usort(lists:flatten(lists:map(
        fun(Email) ->
            Idns = m_identity:lookup_users_by_verified_type_and_key(email, Email, Context),
            lists:map(
                fun(Idn) ->
                    Id = proplists:get_value(rsc_id, Idn),
                    {Id, Email}
                end, Idns)
        end,
        Emails))).

%% @doc For all verified external email addresses, find local users
%% that have the email address as their primary email address. The local user does
%% not need to have verified their email address.
-spec auth_verified_match_primary_email(#auth_validated{}, Context) -> list( {Id, Email} ) when
    Context :: z:context(),
    Email :: binary(),
    Id :: m_rsc:resource_id().
auth_verified_match_primary_email(#auth_validated{ identities = Identities }, Context) ->
    ExtEmails = lists:filtermap(
        fun
            (#{ type := <<"email">>, key := E, is_verified := true }) ->
                {true, m_identity:normalize_key(email, E)};
            (_) ->
                false
        end,
        Identities),
    find_by_primary_email(ExtEmails, Context).

%% @doc For all verified _and_ unverified external email addresses, find local users
%% that have the email address as their primary email address. The local user does
%% not need to have verified their email address.
-spec auth_match_primary_email(#auth_validated{}, Context) -> list( {Id, Email} ) when
    Context :: z:context(),
    Email :: binary(),
    Id :: m_rsc:resource_id().
auth_match_primary_email(#auth_validated{ identities = Identities }, Context) ->
    ExtEmails = lists:filtermap(
        fun
            (#{ type := <<"email">>, key := E }) ->
                {true, m_identity:normalize_key(email, E)};
            (_) ->
                false
        end,
        Identities),
    find_by_primary_email(ExtEmails, Context).

find_by_primary_email(Emails, Context) ->
    lists:usort(lists:flatten(lists:map(
        fun(Email) ->
            Idns = m_identity:lookup_users_by_type_and_key(email, Email, Context),
            lists:filtermap(
                fun(Idn) ->
                    RscId = proplists:get_value(rsc_id, Idn),
                    PrimaryEmail = m_identity:normalize_key(email, m_rsc:p_no_acl(RscId, <<"email_raw">>, Context)),
                    if
                        Email =:= PrimaryEmail -> {true, {RscId, Email}};
                        true -> false
                    end
                end,
                Idns)
        end,
        Emails))).

try_signup(Auth, Context) ->
    case not Auth#auth_validated.is_signup_confirmed
        andalso m_config:get_boolean(mod_authentication, is_signup_confirm, Context)
    of
        true ->
            {error, signup_confirm};
        false ->
            Signup = #signup{
                id = undefined,
                signup_props = email_identities(Auth#auth_validated.identities),
                props = Auth#auth_validated.props,
                request_confirm = false
            },
            case z_notifier:first(Signup, Context) of
                {ok, NewUserId} ->
                    maybe_add_auth_identity(Auth, NewUserId, Context),
                    maybe_ensure_username_pw(Auth, NewUserId, Context),
                    {ok, NewUserId};
                {error, _Reason} = Error ->
                    Error;
                undefined ->
                    % No signup accepted
                    ?LOG_WARNING(#{
                        text => <<"Authentication not accepted because no signup handler defined for Auth">>,
                        in => zotonic_mod_authentication,
                        result => error,
                        reason => no_auth_signup,
                        auth => Auth
                    }),
                    undefined
            end
    end.

%% @doc Add the identity of the authentication provider to the user. Add the identity iff the
%% identity is not already connected to any resource.
maybe_add_auth_identity(Auth, UserId, Context) ->
    case auth_identity(Auth, Context) of
        undefined -> insert_auth_identity(UserId, Auth, z_acl:sudo(Context));
        _ -> ok
    end.

maybe_add_email_identities(Auth, UserId, Context) ->
    lists:foreach(
        fun
            (#{ type := <<"email">>, key := Email } = ExtIdn) ->
                EmailNorm = m_identity:normalize_key(email, Email),
                ExtIsVerified = maps:get(is_verified, ExtIdn, false),
                case m_identity:get_rsc_by_type_key(UserId, email, EmailNorm, Context) of
                    [] ->
                        Props = [
                            {is_unique, false},
                            {is_verified, ExtIsVerified}
                        ],
                        m_identity:insert(UserId, email, Email, Props, z_acl:sudo(Context));
                    Idns when ExtIsVerified ->
                        lists:foreach(
                            fun(Idn) ->
                                case proplists:get_bool(is_verified, Idn) of
                                    true ->
                                        ok;
                                    false ->
                                        IdnId = proplists:get_value(id, Idn),
                                        m_identity:set_verified(IdnId, Context)
                                end
                            end,
                            Idns);
                    _Idn ->
                        ok
                end;
            (_) ->
                ok
        end,
        Auth#auth_validated.identities).

%% @doc Ensure a username/password at signup when requested by the authentication service.
maybe_ensure_username_pw(#auth_validated{ ensure_username_pw = true, is_connect = false }, UserId, Context) ->
    m_identity:ensure_username_pw(UserId, z_acl:sudo(Context));
maybe_ensure_username_pw(#auth_validated{}, _UserId, _Context) ->
    ok.

email_identities(AuthIdentities) ->
    lists:filtermap(
        fun
            (#{ type := <<"email">>, key := Email } = ExtIdn) ->
                IsVerified = maps:get(is_verified, ExtIdn, false),
                IsUnique = false,
                Idn = {identity, {email, Email, IsUnique, IsVerified}},
                {true, Idn};
            (_) ->
                false
        end,
        AuthIdentities).

%% @doc Insert the external authentication identity and the email identities.
insert_identities(UserId, Auth, Context) ->
    case insert_auth_identity(UserId, Auth, Context) of
        {ok, _} = OK ->
            maybe_add_email_identities(Auth, UserId, Context),
            OK;
        {error, _} = Error ->
            Error
    end.

%% @doc Insert the external authentication identity.
insert_auth_identity(UserId, Auth, Context) ->
    Type = Auth#auth_validated.service,
    Key = Auth#auth_validated.service_uid,
    Props = [
        {is_unique, true},
        {is_verified, true},
        {propb, {term, Auth#auth_validated.service_props}}
    ],
    m_identity:insert(UserId, Type, Key, Props, Context).


auth_identity(#auth_validated{service=Service, service_uid=Uid}, Context) ->
    m_identity:lookup_by_type_and_key(Service, Uid, Context).

observe_tick_1h(tick_1h, Context) ->
    m_identity:cleanup_logon_history(Context).

observe_m_config_update(#m_config_update{module=mod_authentication, key=auth_secret}, Context) ->
    z_depcache:flush(auth_secret, Context);
observe_m_config_update(#m_config_update{module=mod_authentication, key=auth_anon_secret}, Context) ->
    z_depcache:flush(auth_anon_secret, Context);
observe_m_config_update(#m_config_update{}, _Context) ->
    ok.
