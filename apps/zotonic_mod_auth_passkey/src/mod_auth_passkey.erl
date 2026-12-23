%% Copyright 2026 Marc Worrell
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

-module(mod_auth_passkey).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "module", "authentication", "security", "two_factor_authentication"
    ]
}).
-moduledoc("
Use WebAuthn credentials for signup and login. Enabling this module
installs the tables and adds a Manage passkeys link to the sessions overview.
At /logon/passkeys, account owners can register, rename and revoke passkeys.
Each change requires the current password or, for accounts created without
one, an assertion from an existing passkey. Normal postchecks still apply,
including TOTP when enabled. Registration and revocation send a notice to
the verified primary email address.

## Setup

Enable `mod_authentication` and **Passkeys** (`mod_auth_passkey`) in the site
module manager. Use a single canonical HTTPS hostname. Behind a reverse proxy,
check the external scheme, hostname, port and client IP seen by Zotonic.
Open **Manage passkeys** from Sessions or your own **Username / password**
widget. The dialog keeps the current page open. Register
a key, sign out and test it in a fresh browser session before wider rollout.
Keep an independent recovery route. The built-in admin account is excluded.

## Site configuration

Set the following keys under `mod_auth_passkey` in the site configuration.
For a site at `https://accounts.example.org:8443`, an explicit `rp_id` is
`accounts.example.org` and `origins` is `https://accounts.example.org:8443`.

| Key | Default | Meaning |
| --- | --- | --- |
| `rp_id` | Configured hostname | Domain without scheme, path or port |
| `rp_name` | Site title or RP ID | Display name shown by the authenticator |
| `origins` | Configured HTTPS origin | Exact origins separated by commas, without trailing slashes |
| `challenge_timeout` | 300 | Lifetime in seconds, 1 through 300 |
| `max_credentials` | 10 | Active credentials per account and RP, 1 through 64 |

Invalid settings can prevent new ceremonies. Changing the limit does not
remove existing keys. Reload the page after correcting configuration.

## Email signup

With `mod_signup` enabled, verify the email code, enter your details and
select **Create passkey**. Accept the terms and finish signup.
Select **Use a password instead** to use the ordinary form. Unsupported
browsers keep the password flow. Use the default final email form or preserve
its credential choice, signed postback arguments and terms validation when
overriding it. Existing-account linking uses the original flow.

Preserve `signup_grant` on both method changes and final submission.
It expires after ten minutes. The initial session uses `signup_passkey`
until a signed login establishes `passkey` authentication.
The new account reserves a username without setting a password hash.
Recovery through the verified email can establish a password. Add another
key on an independent device and keep that mailbox accessible. An abandoned
signup can leave a credential on the device. It cannot authenticate until
the corresponding account and credential have committed on the site.

## Login and second factors

The login screen offers discoverable passkeys without a username. Login
requires authenticator user verification and the site's authentication
checks. If TOTP is enabled, enter the code and use the passkey again with
a fresh challenge. With forced enrollment, signup redirects to login.
Use the passkey, scan the QR code, then enter a code and use the passkey
again within five minutes. Each TOTP step can be used once, including
the step that confirmed enrollment. Wait for a new code before another action.
A successful assertion uses the normal Zotonic session with auth_service
set to passkey. Revocation prevents new logins with that credential.

For password logins that request a TOTP code, the user can instead choose
a registered passkey. This does not enable two-factor authentication for
accounts without TOTP. The password-verified account determines the list of
eligible keys. A successful two-factor session uses username_pw_passkey.
The password, TOTP secret and assertion are never held by the challenge server.

## Recovery and administration

Password recovery keeps the passkeys and closes previous sessions. Identity
administrators with edit access can explicitly revoke another account's keys
across all RP IDs after confirming their own credentials. Revocation cancels
pending registrations and password reset links. Owners need a usable password
before removing their last passkey. An administrator can revoke even a sole
key in an emergency. This can lock the owner out. After containment, request
a new reset link at a verified address to establish a password. Required TOTP
remains a separate policy. Resetting another user's TOTP requires the
administrator's own password and any required second factor.

Only verified email identities receive password reset links. A link is valid
once and is tied to that identity. Request a new link after upgrading from
a version that issued unbound links.

Removing login access revokes the account's keys. Deleting the resource
cascades to its passkey records. A merge retains only the surviving resource's
keys and closes sessions for both accounts. Recovery notices go to verified
primary addresses.

For a lost device, verify the owner through your site's recovery procedure.
If they can still sign in, they can remove a specific key in Manage passkeys.
For suspected compromise, open **Username / password** in the person's edit
sidebar. Choose **Revoke all passkeys**, confirm the account, and enter your
own password and any required TOTP code. Check the authentication audit log
and the verified notification address. Revocation on the site does not delete
copies on a device.
Enrollment, renaming and listing remain owner-only. A remembered session
cannot manage its own passkeys. For administrative recovery, a remembered
administrator or one who has switched back to their own account can confirm
each action with their password and any required TOTP. This leaves their
session unchanged. Impersonated, read-only and elevated contexts cannot
perform administrative recovery.

### Recovery settings and monitoring

Review `mod_authentication.reset_token_maxage` (seconds, default 172800)
against the site's recovery policy. Set a positive lifetime that accommodates
mail delivery. Leave `mod_authentication.email_reminder_if_nomatch` off
unless you intend to send responses to unknown addresses. A successful
reset signs in the recovering browser. Other sessions are invalidated.
A reset alone cannot contain a compromised passkey.

First-passkey signup, owner registration and removal, administrative
revocation, recovery, account removal and merges queue a notice for the
verified primary address. Renames are logged without mail. Check the
authentication audit log for counter anomalies and notification errors.
The reasons `no_verified_primary`, `enqueue` and `exception` distinguish a
missing verified address from queue or provider failures. Check outbound
mail separately for delivery failures after enqueueing. A queue failure
does not undo a credential change.

### Disabling and re-enabling

Before disabling Passkeys, verify a fallback for passwordless users and
confirm access to an administrator account. Disablement stops ceremonies
and discards pending challenges. It does not sign out existing sessions or
revoke saved keys. Use explicit revocation before shutdown if needed.
Passkey mail and audit observers are inactive while disabled.

Schema version 2 binds each handle to its username identity. At upgrade,
only identities already present when the handle was created can be linked.
On startup, the module removes handles and credentials whose identity was
deleted, replaced or moved. Normal password resets preserve this binding.
Check `passkey_detached` events and arrange re-enrollment for affected users.
Back up the database before upgrading and test the fallback after reactivation.

## Deployment and limits

The module is the per-site challenge server. Challenges live on the issuing
node for up to 300 seconds. A restart discards pending ceremonies. A caller
must consume a challenge once, before verification, on the same site, with
the same Cotonic session, validated authentication cookie and account.
Email signup uses signed form postbacks on the anonymous MQTT bridge.
Its challenges are bound to the session, client and verified email.

Discoverable login challenges capture the site's authentication generation
before the account is known. The verifier checks the identified account's
last invalidation under a database lock. Registration and second-factor
completion also retain the generation from the original proof. Recovery
therefore rejects outstanding attempts for that account while other accounts
can finish their own ceremonies.

Each site supports 1024 sessions with four outstanding ceremonies
each. Issuance is limited to 12 requests per authentication cookie and 120
per peer per minute. Email signup uses the session for the cookie budget. This budget is independent of username-based login
limits because discoverable requests have no username.

The relying party defaults to the configured site hostname and HTTPS origin.
Do not share an RP ID across independent sites. Changing it makes existing
credentials unavailable. Configure origins as comma-separated serialized URLs.

For a parent domain or multiple hosts, supply a local Public Suffix List
observer for `{auth_passkey_is_public_suffix, RpId}`. Return true for a public
suffix (including private suffixes), false for a registrable domain. Without
an observer only the exact configured hostname is supported. In that case the
operator must ensure the site hostname is a domain under their control.
").

-behaviour(gen_server).

-include_lib("zotonic_core/include/zotonic.hrl").

-mod_title("Passkeys").
-mod_description("WebAuthn passkey login and management for new and existing accounts").
-mod_depends([authentication]).
-mod_schema(2).
-mod_config([
    #{key => rp_id, type => string, description => "WebAuthn relying party domain"},
    #{key => rp_name, type => string, description => "Display name of the relying party"},
    #{key => origins, type => string, description => "Comma-separated list of exact WebAuthn origins"},
    #{key => challenge_timeout, type => integer, default => 300,
      description => "Lifetime of a WebAuthn challenge in seconds (1-300)"},
    #{key => max_credentials, type => integer, default => 10,
      description => "Maximum number of active passkeys per user and relying party (1-64)"}
]).

-export([manage_schema/2, start_link/1, init/1, handle_call/3, handle_cast/2, handle_info/2, format_status/1]).
-export([issue_challenge/3, take_challenge/3, take_bound/3, has_session/1, invalidate_user/2]).
-export([pid_observe_identity_update_done/3, pid_observe_m_config_update/3]).
-export([observe_signup_passkey/2, observe_signup_done/2]).
-export([observe_auth_second_factor/2, second_factor_options/2, take_second_factor/2]).
-export([observe_auth_invalidating/2, observe_rsc_merge/2, observe_auth_account_removed/2, observe_auth_recovered/2]).
-export_type([purpose/0]).

-type purpose() :: registration | {signup, binary()} | login | reauthentication | {second_factor, pos_integer()}.
-type expected() :: webauthn:expected() | webauthn:authentication_options().

-record(entry, {expires, purpose, user_id, expected, generation, public, factor_version}).
-record(state, {pending = #{}, rates = #{}}).

-define(MAX_SESSIONS, 1024).
-define(MAX_SESSION, 4).
-define(MAX_RATES, 8192).
-define(WINDOW, 60000).
-define(SWEEP, 15000).

-spec manage_schema(z_module_manager:manage_schema(), z:context()) -> ok.
manage_schema(Version, Context) ->
    m_auth_passkey:manage_schema(Version, Context).

%% @doc Only call from trusted server code. A second-factor account must come
%% from the verified first factor. Pass only the returned ID and public options
%% to the browser. The controller must establish z.auth before starting.
-spec issue_challenge(purpose(), map(), z:context()) ->
    {ok, binary(), map()} | {error, term()}.
issue_challenge(Purpose, Options, Context) when is_map(Options) ->
    maybe
        {ok, Session, Device} ?= binding(Purpose, Context),
        {ok, Pid} ?= server(Context),
        ok ?= call(Pid, {admit, Device, m_req:get(peer_ip, Context)}),
        {ok, Timeout} ?= z_auth_passkey:challenge_timeout(Context),
        {ok, RP} ?= z_auth_passkey:rp(Context),
        Generation = z_auth_generation:snapshot(Context),
        {ok, Public, Expected} ?= z_auth_passkey:options(Purpose, Options, RP, Context),
        <<_:256>> = Random ?= webauthn_client_data:challenge(),
        Id = base64:encode(Random, #{mode => urlsafe, padding => false}),
        UserId = case Purpose of
            {second_factor, Account} -> Account;
            _ -> z_acl:user(Context)
        end,
        BrowserTimeout = min(maps:get(<<"timeout">>, Public), Timeout * 1000),
        Options1 = Public#{<<"timeout">> := BrowserTimeout},
        Entry0 = #entry{expires = now_ms() + Timeout * 1000, purpose = Purpose,
                        user_id = UserId, expected = Expected, generation = Generation},
        Entry = case Purpose of
            {second_factor, _} ->
                Entry0#entry{public = Options1, factor_version = factor_version(UserId, Context)};
            _ -> Entry0
        end,
        ok ?= call(Pid, {store, Session, Id, Entry}),
        {ok, Id, Options1}
    end;
issue_challenge(_, _, _) -> {error, invalid_options}.

%% @doc Consume before decoding or verifying the browser response. No failure
%% path restores a challenge. A different session cannot consume this one.
-spec take_challenge(binary(), purpose(), z:context()) -> {ok, expected()} | {error, term()}.
take_challenge(Id, Purpose, Context) ->
    maybe
        {ok, Expected, _} ?= take_bound(Id, Purpose, Context),
        {ok, Expected}
    end.

-spec take_bound(binary(), purpose(), z:context()) ->
    {ok, expected(), non_neg_integer()} | {error, term()}.
take_bound(Id, Purpose, Context) when is_binary(Id), byte_size(Id) =:= 43 ->
    maybe
        {ok, Session, _} ?= binding(Purpose, Context),
        {ok, Pid} ?= server(Context),
        {ok, #entry{user_id = Owner, expected = Expected, generation = Generation}} ?= call(Pid, {take, Session, Id, Purpose}),
        ok ?= z_auth_passkey:check_expected(Purpose, Owner, Expected, Context),
        {ok, Expected, Generation}
    end;
take_bound(_, _, _) -> {error, invalid_challenge}.

%% Only called for an anonymous password login awaiting a TOTP code.
%% Keep allowCredentials out of the MQTT-rendered form.
%% Only the signed final email form requests a credential for a new account.
observe_signup_passkey({signup_passkey, begin_registration, Email}, Context) ->
    issue_challenge({signup, Email}, #{}, Context);
observe_signup_passkey({signup_passkey, finish, Email, Id, Json}, Context) ->
    z_auth_passkey_signup:verify(Email, Id, Json, Context).

%% The signup transaction has committed. Do not copy signup properties
%% into mail or logs, as they can also contain passwords.
observe_signup_done(#signup_done{id = User, is_verified = true, signup_props = Props}, Context) ->
    case lists:keyfind(username_pw, 1, proplists:get_all_values(identity, Props)) of
        {username_pw, {_, passkey}, true, true} ->
            ?LOG_NOTICE(#{text => <<"Account created with a passkey">>,
                          in => ?MODULE, audit => auth, action => signup_passkey, user_id => User}),
            z_auth_passkey_manage:notify_owner(signup_passkey, User, Context);
        _ -> ok
    end;
observe_signup_done(_, _) -> ok.

observe_auth_second_factor({auth_second_factor, User}, Context) ->
    case z_module_manager:active(mod_auth2fa, Context)
        andalso m_auth2fa:is_totp_enabled(User, Context)
        andalso issue_challenge({second_factor, User}, #{}, Context)
    of
        {ok, Ref, _} -> {ok, Ref};
        _ -> undefined
    end.

-spec second_factor_options(binary(), z:context()) -> {ok, map()} | {error, term()}.
second_factor_options(Ref, Context) when is_binary(Ref), byte_size(Ref) =:= 43 ->
    maybe
        {ok, Session, _} ?= binding(Context),
        {ok, Pid} ?= server(Context),
        call(Pid, {second_factor_options, Session, Ref})
    end;
second_factor_options(_, _) -> {error, invalid_challenge}.

%% Recover the password-verified account from the consumed entry, never
%% from the browser, even when the authenticator supplies a user handle.
-spec take_second_factor(binary(), z:context()) -> {ok, pos_integer(), expected(), non_neg_integer()} | {error, term()}.
take_second_factor(Ref, Context) when is_binary(Ref), byte_size(Ref) =:= 43 ->
    maybe
        {ok, Session, _} ?= binding(Context),
        {ok, Pid} ?= server(Context),
        {ok, #entry{purpose = {second_factor, User} = Purpose, expected = Expected,
                    factor_version = Version, generation = Generation}} ?= call(Pid, {take, Session, Ref, second_factor}),
        ok ?= z_auth_passkey:check_expected(Purpose, User, Expected, Context),
        case Version =/= undefined andalso Version =:= factor_version(User, Context) of
            true -> {ok, User, Expected, Generation};
            false -> {error, invalid_challenge}
        end
    end;
take_second_factor(_, _) -> {error, invalid_challenge}.

%% Identity notifications are asynchronous. Recheck password expiry and
%% identity replacement synchronously, without reading either secret.
factor_version(User, Context) ->
    z_db:q_row("select pw.id, pw.modified::text, otp.id, otp.modified::text
                from identity pw join identity otp on otp.rsc_id=pw.rsc_id
                where pw.rsc_id=$1 and pw.type='username_pw' and otp.type='auth2fa_totp'
                  and (pw.expires is null or pw.expires > now())", [User], Context).

-spec has_session(z:context()) -> boolean().
has_session(Context) ->
    case binding(Context) of
        {ok, _, _} -> true;
        {error, _} -> false
    end.

%% Never retain the context, cookies or raw session identifiers in the server.
%% The verified email form uses signed Zotonic postbacks on the anonymous
%% MQTT bridge. The HTTP authentication cookie is not available there.
%% Bind only this purpose to the original browser session and client.
binding({signup, _}, Context) ->
    case {z_acl:user(Context), z_context:session_id(Context), z_context:client_id(Context)} of
        {undefined, {ok, Sid}, {ok, Client}} when byte_size(Client) > 0 ->
            {ok, crypto:hash(sha256, term_to_binary({signup, Sid, Client})),
                 crypto:hash(sha256, term_to_binary({signup, Sid}))};
        _ -> {error, no_session}
    end;
binding(_, Context) -> binding(Context).

binding(Context) ->
    case {z_context:session_id(Context), z_context:get(auth_replay_token, Context)} of
        {{ok, Sid}, Token} when is_binary(Token), Token =/= <<>> ->
            case z_replay_token:is_spent_token(Token, Context) of
                true -> {error, no_session};
                false ->
                    Binding = {Sid, Token, z_acl:user(Context)},
                    {ok, crypto:hash(sha256, term_to_binary(Binding)), crypto:hash(sha256, Token)}
            end;
        _ -> {error, no_session}
    end.

%% For recovery and credential management. No account is known yet for a
%% discoverable login, so its verifier must always load the current credential.
-spec invalidate_user(pos_integer(), z:context()) -> ok | {error, term()}.
invalidate_user(UserId, Context) when is_integer(UserId), UserId > 0 ->
    maybe
        {ok, Pid} ?= server(Context),
        call(Pid, {invalidate, UserId})
    end.

observe_auth_invalidating({auth_invalidating, User}, Context) ->
    _ = invalidate_user(User, Context),
    ok.

observe_rsc_merge(#rsc_merge{winner_id = Winner, loser_id = Loser}, Context) ->
    z_auth_passkey_recovery:merge(Winner, Loser, Context).

observe_auth_account_removed({auth_account_removed, User}, Context) ->
    z_auth_passkey_recovery:account_removed(User, Context).

observe_auth_recovered({auth_recovered, User, Reason}, Context) ->
    z_auth_passkey_recovery:recovered(User, Reason, Context).

pid_observe_identity_update_done(Pid, #identity_update_done{rsc_id = Id, type = Type}, _Context)
        when Type =:= <<"username_pw">>; Type =:= <<"auth2fa_totp">> ->
    gen_server:cast(Pid, {invalidate, Id});
pid_observe_identity_update_done(_, _, _) -> ok.

pid_observe_m_config_update(Pid, #m_config_update{module = ?MODULE}, _) ->
    gen_server:cast(Pid, invalidate_all);
pid_observe_m_config_update(_, _, _) -> ok.

server(Context) ->
    try z_module_manager:whereis(?MODULE, Context) of
        {ok, Pid} -> {ok, Pid};
        {error, _} -> {error, unavailable}
    catch exit:_ -> {error, unavailable}
    end.

call(Pid, Request) ->
    try gen_server:call(Pid, Request)
    catch exit:_ -> {error, unavailable}
    end.

%% The site module supervisor owns this process. On restart pending ceremonies
%% are intentionally lost. No SQL, notifier calls or crypto run in this loop.
start_link(Args) ->
    gen_server:start_link(?MODULE, Args, []).

init(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    logger:set_process_metadata(#{site => z_context:site(Context), module => ?MODULE}),
    ok = m_auth_passkey:reconcile(Context),
    schedule_sweep(),
    {ok, #state{}}.

handle_call({admit, Device, Peer}, _, #state{rates = Rates} = State) ->
    Now = now_ms(),
    %% Charge before generating options. A new SID cannot reset the cookie
    %% budget, and a new cookie cannot reset the originating peer's budget.
    case charge({peer, Peer}, 120, Now, Rates) of
        limited -> {reply, {error, ratelimit}, State};
        {ok, R1} ->
            case charge({device, Device}, 12, Now, R1) of
                limited -> {reply, {error, ratelimit}, State#state{rates = R1}};
                {ok, R2} -> {reply, ok, State#state{rates = R2}}
            end
    end;
handle_call({store, Session, Id, Entry}, _, #state{pending = Pending} = State) ->
    Now = now_ms(),
    Open = maps:filter(fun(_, E) -> E#entry.expires > Now end, maps:get(Session, Pending, #{})),
    case map_size(Open) < ?MAX_SESSION andalso
         (is_map_key(Session, Pending) orelse map_size(Pending) < ?MAX_SESSIONS) of
        true ->
            {reply, ok, State#state{pending = Pending#{Session => Open#{Id => Entry}}}};
        false -> {reply, {error, ratelimit}, State}
    end;
handle_call({second_factor_options, Session, Ref}, _, #state{pending = Pending} = State) ->
    Now = now_ms(),
    Reply = case maps:get(Ref, maps:get(Session, Pending, #{}), undefined) of
        #entry{purpose = {second_factor, _}, expires = Until, public = Options} when Until > Now ->
            Timeout = min(Until - Now, maps:get(<<"timeout">>, Options)),
            {ok, #{challenge_id => Ref, publicKey => Options#{<<"timeout">> := Timeout}}};
        _ -> {error, invalid_challenge}
    end,
    {reply, Reply, State};
handle_call({take, Session, Id, Purpose}, _, #state{pending = Pending} = State) ->
    case maps:take(Id, maps:get(Session, Pending, #{})) of
        error -> {reply, {error, invalid_challenge}, State};
        {Entry, Rest} ->
            Reply = case Entry#entry.expires > now_ms() andalso matches(Purpose, Entry#entry.purpose) of
                true -> {ok, Entry};
                false -> {error, invalid_challenge}
            end,
            {reply, Reply, State#state{pending = put_session(Session, Rest, Pending)}}
    end;
handle_call({invalidate, UserId}, _, State) ->
    {reply, ok, invalidate(UserId, State)};
handle_call(_, _, State) ->
    {reply, {error, unknown_call}, State}.

handle_cast({invalidate, UserId}, State) ->
    {noreply, invalidate(UserId, State)};
handle_cast(invalidate_all, State) ->
    {noreply, State#state{pending = #{}}};
handle_cast(_, State) ->
    {noreply, State}.

handle_info(sweep, #state{pending = Pending, rates = Rates} = State) ->
    Now = now_ms(),
    Live = filter_pending(fun(_, E) -> E#entry.expires > Now end, Pending),
    Current = maps:filter(fun(_, {Until, _}) -> Until > Now end, Rates),
    schedule_sweep(),
    {noreply, State#state{pending = Live, rates = Current}};
handle_info(_, State) ->
    {noreply, State}.

%% Exclude challenge material, credential IDs and peer addresses from reports.
format_status(Status) ->
    maps:without([message, reason, log], Status#{state => redacted}).

matches(second_factor, {second_factor, _}) -> true;
matches(Requested, Stored) -> Requested =:= Stored.

now_ms() -> erlang:monotonic_time(millisecond).
schedule_sweep() -> erlang:send_after(?SWEEP, self(), sweep).

charge(Key, Limit, Now, Rates) ->
    case maps:get(Key, Rates, undefined) of
        {Until, Count} when Until > Now, Count >= Limit -> limited;
        {Until, Count} when Until > Now -> {ok, Rates#{Key := {Until, Count + 1}}};
        undefined when map_size(Rates) >= ?MAX_RATES -> limited;
        _ -> {ok, Rates#{Key => {Now + ?WINDOW, 1}}}
    end.

invalidate(Id, #state{pending = Pending} = State) ->
    State#state{pending = filter_pending(fun(_, E) -> E#entry.user_id =/= Id end, Pending)}.

filter_pending(Keep, Pending) ->
    maps:fold(fun(Session, Open, Acc) ->
        put_session(Session, maps:filter(Keep, Open), Acc)
    end, #{}, Pending).

put_session(Session, Open, Pending) when map_size(Open) =:= 0 -> maps:remove(Session, Pending);
put_session(Session, Open, Pending) -> Pending#{Session => Open}.
