%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2017-2026 Marc Worrell
%% @doc Model for mod_authentication
%% @end

%% Copyright 2017-2026 Marc Worrell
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

-module(m_authentication).
-moduledoc(#{
    zotonic_keywords => ["reference", "backend_developer", "model", "authentication", "authenticate"]
}).
-moduledoc("
Model for authentication state and login support checks, including password authentication flow helpers and reminder/verification actions.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/authenticate/password/...` | Validate username/password and return auth payload with short-lived `auth.token` and `cookie.token` plus cookie exchange URL. |
| `get` | `/password_min_length/...` | Return configured minimum password length (`mod_authentication.password_min_length`, default `8`). |
| `get` | `/hide_session_ip_addresses/...` | Return whether session lists hide IP addresses for all viewers. |
| `get` | `/is_one_step_logon/...` | Return site setting `mod_authentication.is_one_step_logon`. |
| `get` | `/is_supported/rememberme/...` | Return whether remember-me authentication is supported (requires active database connection). |
| `get` | `/status/...` | Return authentication status map with `is_authenticated`, `user_id`, `username`, language/timezone preferences, and auth options. |
| `get` | `/is_rememberme/...` | Return site setting `mod_authentication.is_rememberme`. |
| `post` | `/request-reminder` | Request password-reset reminders for payload `email`; sends reset mail(s) to matching accounts and returns normalized email. |
| `post` | `/service-confirm` | Decode and validate signed auth payload (`auth` + `url`) and complete authentication confirmation flow. |
| `post` | `/service-confirm-passcode` | Decode and validate signed auth-user payload, verify passcode, then complete authentication confirmation flow. |
| `post` | `/send-verification-message` | Validate signed verification token and, if still valid, trigger identity-verification message delivery. |
| `post` | `/acceptable-password` | Validate password against min-length/regex policy and leak-check policy (`ok`, `tooshort`, or `dataleak`). |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").

-behaviour(zotonic_model).

-define(RESET_TOKEN_MAXAGE, 48*3600).

-export([
    m_get/3,
    m_post/3,

    acceptable_password/2,
    is_valid_password/2,
    is_powned/1,

    send_reminder/2,
    set_reminder_secret/2,
    get_by_reminder_secret/2,
    can_admin_recover/2,
    confirm_admin_recovery/3,
    reauthenticate/2,

    auth_token/2,
    cookie_token/2,

    site_auth_key/1,
    user_auth_key/2,

    decode_token/2,

    auth_tokens/2,
    cookie_url/1,

    handle_auth_confirm/3
]).

-include_lib("zotonic_core/include/zotonic.hrl").

-define(DEFAULT_PASSWORD_MIN_LENGTH, 8).

-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([ <<"authenticate">>, <<"password">> | Rest ], #{ payload := Payload }, Context) when is_map(Payload) ->
    case auth_tokens(Payload, Context) of
        {ok, Tk} -> {ok, {Tk, Rest}};
        {error, _} = Error -> Error
    end;
m_get([ <<"password_min_length">> | Rest ], _Msg, Context) ->
    Len = case m_config:get_value(mod_authentication, password_min_length, Context) of
        undefined -> ?DEFAULT_PASSWORD_MIN_LENGTH;
        <<>> -> ?DEFAULT_PASSWORD_MIN_LENGTH;
        N -> z_convert:to_integer(N)
    end,
    {ok, {Len, Rest}};
m_get([ <<"hide_session_ip_addresses">> | Rest ], _Msg, Context) ->
    {ok, {z_auth:hide_session_ip_addresses(Context), Rest}};
m_get([ <<"is_one_step_logon">> | Rest ], _Msg, Context) ->
    IsOneStep = m_config:get_boolean(mod_authentication, is_one_step_logon, Context),
    {ok, {IsOneStep, Rest}};
m_get([ <<"is_supported">>, <<"rememberme">> | Rest ], _Msg, Context) ->
    IsSupported = z_db:has_connection(Context),
    {ok, {IsSupported, Rest}};
m_get([ <<"status">> | Rest ], _Msg, Context) ->
    % Status similar to the one returned by controller_authentication
    Status = #{
        <<"status">> => <<"ok">>,
        <<"is_authenticated">> => z_auth:is_auth(Context),
        <<"user_id">> => z_acl:user(Context),
        <<"username">> => m_identity:get_username(Context),
        <<"preferences">> => #{
            <<"language">> => z_context:language(Context),
            <<"timezone">> => z_context:tz(Context)
        },
        <<"options">> => z_context:get(auth_options, Context, #{})
    },
    {ok, {Status, Rest}};
m_get([ <<"is_rememberme">> | Rest ], _Msg, Context) ->
    RememberMe = m_config:get_boolean(mod_authentication, is_rememberme, Context),
    {ok, {RememberMe, Rest}};
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.

-spec m_post( list( binary() ), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:post_return().
m_post([ <<"request-reminder">> ], #{ payload := Payload }, Context) when is_map(Payload) ->
    request_reminder(Payload, Context);
m_post([ <<"service-confirm">> ], #{ payload := Payload }, Context) when is_map(Payload) ->
    case maps:get(<<"value">>, Payload, undefined) of
        #{ <<"auth">> := AuthEncoded, <<"url">> := Url } ->
            UrlSafe = z_sanitize:uri(Url),
            Secret = z_context:state_cookie_secret(Context),
            case termit:decode_base64(AuthEncoded, Secret) of
                {ok, AuthExp} ->
                    case termit:check_expired(AuthExp) of
                        {ok, Auth} ->
                            handle_auth_confirm(Auth, UrlSafe, Context);
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} ->
                    {error, illegal_auth}
            end;
        _ ->
            {error, missing_auth}
    end;
m_post([ <<"service-confirm-passcode">> ], #{ payload := Payload }, Context) when is_map(Payload) ->
    case maps:get(<<"value">>, Payload, undefined) of
        #{ <<"authuser">> := AuthUserEncoded, <<"url">> := Url, <<"passcode">> := Passcode } ->
            UrlSafe = z_sanitize:uri(Url),
            Secret = z_context:state_cookie_secret(Context),
            case termit:decode_base64(AuthUserEncoded, Secret) of
                {ok, AuthExp} ->
                    case termit:check_expired(AuthExp) of
                        {ok, #{ auth := Auth, user_id := UserId }} ->
                            handle_auth_confirm_passcode(UserId, Passcode, Auth, UrlSafe, Context);
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} ->
                    {error, illegal_auth}
            end;
        _ ->
            {error, missing_auth}
    end;
m_post([ <<"send-verification-message">> ], #{ payload := Payload }, Context) when is_map(Payload) ->
    case Payload of
        #{ <<"token">> := Token } ->
            case try z_crypto:depickle(Token, Context)
            catch
                throw:CatchReason -> CatchReason;
                exit:CatchReason -> {'EXIT', CatchReason};
                error:CatchReason:CatchStack -> {'EXIT', {CatchReason, CatchStack}}
            end of
                #{ timestamp := {{_,_,_}, {_,_,_}}=Ts,
                   user_id := UserId } ->
                    case z_datetime:next_hour(Ts) > calendar:universal_time() of
                        true ->
                            case z_notifier:first(#identity_verification{user_id=UserId}, Context) of
                                ok -> {ok, verification_sent};
                                {error, _} ->
                                    %% Hide the real error
                                    {error, error_sending_verification}
                            end;
                        false -> {error, expired_token}
                    end;
                _ ->
                    {error, invalid_token}
            end;
        _ -> {error, missing_token}
    end;
m_post([ <<"acceptable-password">> ], #{ payload := Payload }, Context) when is_map(Payload) ->
    case Payload of
        #{ <<"password">> := Password } when is_binary(Password) ->
            acceptable_password(Password, Context);
        _ ->
            {error, missing_password}
    end;
m_post(Vs, _Msg, _Context) ->
    ?LOG_INFO("Unknown ~p post: ~p", [?MODULE, Vs]),
    {error, unknown_path}.

%% @doc Check if the password matches the criteria of this site.
-spec acceptable_password(Password, Context) -> ok | {error, Reason} when
    Password :: binary(),
    Context :: z:context(),
    Reason :: tooshort | dataleak.
acceptable_password(Password, Context) ->
    case is_valid_password(Password, Context) of
        true ->
            case not m_config:get_boolean(mod_authentication, password_disable_leak_check, Context)
                andalso is_powned(Password)
            of
                true ->
                    {error, dataleak};
                false ->
                    ok
            end;
        false ->
            {error, tooshort}
    end.


%% @doc Check if the password matches the criteria of the minimum length
%% and the (optional) password regexp.
is_valid_password(Password, Context) ->
    PasswordMinLength = z_convert:to_integer(
        m_config:get_value(mod_authentication, password_min_length, ?DEFAULT_PASSWORD_MIN_LENGTH, Context)),
    if
        size(Password) < PasswordMinLength ->
            false;
        true ->
            case z_convert:to_binary(m_config:get_value(mod_admin_identity, password_regex, Context)) of
                <<>> ->
                    true;
                RegExp ->
                    case re:run(Password, RegExp) of
                        nomatch -> false;
                        {match, _} -> true
                    end
            end
    end.

%% @doc Check is a password has been registerd with the service at https://haveibeenpwned.com
%% They keep a list of passwords, any match is reported.
is_powned(Password) ->
    <<Pre:5/binary, Post/binary>>  = z_string:to_upper(z_crypto:hex_sha(Password)),
    Url = <<"https://api.pwnedpasswords.com/range/", Pre/binary>>,
    case z_url_fetch:fetch(Url, []) of
        {ok, {_Url, _Hs, _Sz, Body}} ->
            case binary:match(Body, <<Post/binary, ":">>) of
                {_, _} -> true;
                nomatch -> false
            end;
        {error, {404, _Url, _Hs, _Sz, _Body}} ->
            false;
        {error, {Code, _Url, _Hs, _Sz, _Body}} ->
            {error, Code};
        {error, _} = Error ->
            Error
    end.

handle_auth_confirm(Auth, Url, Context) ->
    Auth1 = Auth#auth_validated{ is_signup_confirmed = true },
    case z_notifier:first(Auth1, Context) of
        undefined ->
            ?LOG_WARNING(#{
                text => <<"mod_authentication: 'undefined' return for auth">>,
                in => zotonic_mod_authentication,
                result => error,
                reason => no_auth,
                service => Auth#auth_validated.service
            }),
            {error, nohandler};
        {ok, UserId} ->
            AuthOptions = #{
                auth_service => z_convert:to_binary(Auth1#auth_validated.service),
                auth_service_uid => Auth1#auth_validated.service_uid
            },
            case z_authentication_tokens:encode_onetime_token(UserId, AuthOptions, Context) of
                {ok, Token} ->
                    {ok, #{
                        result => token,
                        token => Token,
                        url => Url
                    }};
                {error, Reason} = Err ->
                    ?LOG_WARNING(#{
                        text => <<"mod_authentication: error return for auth">>,
                        in => zotonic_mod_authentication,
                        result => error,
                        reason => Reason,
                        service => Auth#auth_validated.service
                    }),
                    Err
            end;
        {error, Reason} ->
            ?LOG_WARNING(#{
                text => <<"mod_authentication: Error return for auth">>,
                in => zotonic_mod_authentication,
                result => error,
                reason => Reason,
                service => Auth#auth_validated.service
            }),
            {error, signup}
    end.

%% @doc Check if the passcode is correct. Use auth_precheck and auth_checked to
%% handle rate limiting.
handle_auth_confirm_passcode(UserId, Passcode, Auth, Url, Context) ->
    Username = z_convert:to_binary(m_identity:get_username(UserId, Context)),
    case auth_precheck(Username, Context) of
        ok ->
            PostCheck = #auth_postcheck{
                id = UserId,
                query_args = #{ <<"passcode">> => Passcode }
            },
            case z_notifier:first(PostCheck, Context) of
                undefined ->
                    auth_checked(Username, true, Context),
                    handle_auth_confirm(Auth, Url, Context);
                {error, _} = Error ->
                    auth_checked(Username, false, Context),
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

auth_precheck(Username, Context) when is_binary(Username) ->
    case z_notifier:first(#auth_precheck{ username = Username }, Context) of
        undefined -> ok;
        ok -> ok;
        Error -> Error
    end.

auth_checked(Username, IsAccepted, Context) when is_binary(Username) ->
    z_notifier:first(#auth_checked{ username = Username, is_accepted = IsAccepted }, Context).


%% Eligibility to initiate recovery is separate from authentication.
%% A remembered session and an administrator who switched back to their
%% own identity must still supply fresh credentials for each operation.
-spec can_admin_recover(term(), z:context()) -> boolean().
can_admin_recover(User, Context) when is_integer(User), User > 1, User =< 2147483647 ->
    Actor = z_acl:user(Context),
    Options = z_context:get(auth_options, Context, #{}),
    is_integer(Actor) andalso Actor =/= User
        andalso not z_acl:is_sudo(Context)
        andalso not z_acl:is_read_only(Context)
        andalso is_original_actor(Actor, Options)
        andalso z_auth:is_enabled(Actor, Context)
        andalso z_acl:is_allowed(use, mod_admin_identity, Context)
        andalso z_acl:rsc_editable(User, Context);
can_admin_recover(_, _) -> false.

is_original_actor(Actor, #{sudo_user_id := Original}) -> Original =:= Actor;
is_original_actor(_, #{auth_service := <<"sudo">>}) -> false;
is_original_actor(_, _) -> true.

%% Verify the actor in the request that performs the target operation.
%% No new cookie, elevated context or reusable proof is issued.
-spec confirm_admin_recovery(term(), map(), z:context()) -> ok | {error, atom()}.
confirm_admin_recovery(User, Request, Context) ->
    case can_admin_recover(User, Context) of
        true ->
            Generation = z_auth_generation:snapshot(Context),
            maybe
                {ok, _} ?= reauthenticate(Request, Context),
                case z_auth_generation:valid(z_acl:user(Context), Generation, Context) of
                    true -> ok;
                    false -> {error, eacces}
                end
            end;
        false -> {error, eacces}
    end.

%% Reuse the normal password, rate-limit and TOTP checks. Never forward
%% client-supplied usernames, account IDs, or TOTP enrollment parameters.
-spec reauthenticate(map(), z:context()) -> {ok, binary()} | {error, atom()}.
reauthenticate(#{<<"password">> := Password} = Request, Context)
        when is_binary(Password), byte_size(Password) > 0, byte_size(Password) =< 1024 ->
    UserId = z_acl:user(Context),
    Username = case UserId of
        1 -> <<"admin">>;
        _ -> m_identity:get_username(UserId, Context)
    end,
    Code = maps:get(<<"passcode">>, Request, <<>>),
    Payload = #{<<"username">> => Username, <<"password">> => Password, <<"passcode">> => Code},
    case is_binary(Username) andalso is_binary(Code) andalso byte_size(Code) =< 32 andalso
            z_notifier:first(#logon_submit{payload = Payload}, Context) of
        {ok, UserId} -> {ok, Username};
        {error, ratelimit} -> {error, ratelimit};
        _ -> {error, reauthenticate}
    end;
reauthenticate(_, _) -> {error, reauthenticate}.

%% @doc Send reset links only to the requested, verified email identity.
%% Keep the public response independent of account existence.
-spec request_reminder( map(), z:context() ) -> {ok, map()} | {error, email}.
request_reminder(Payload, Context) ->
    case maps:find(<<"email">>, Payload) of
        {ok, Email} when is_binary(Email) ->
            EmailNorm = m_identity:normalize_key(email, Email),
            case z_email_utils:is_email(EmailNorm) of
                true ->
                    case z_notifier:first( #auth_reset{ username = EmailNorm }, Context) of
                        Ok when Ok =:= undefined; Ok =:= ok ->
                            case lookup_email_identities(EmailNorm, Context) of
                                [] ->
                                    case m_config:get_boolean(mod_authentication, email_reminder_if_nomatch, Context) of
                                        true ->
                                            send_reminder(undefined, EmailNorm, Context);
                                        false ->
                                            nop
                                    end;
                                UserIds ->
                                    lists:foreach(
                                        fun(RscId) ->
                                            send_reminder(RscId, EmailNorm, Context)
                                        end,
                                        UserIds)
                            end,
                            {ok, #{ email => EmailNorm }};
                        {error, _Reason} = Error ->
                            Error
                    end;
                false ->
                    {error, email}
            end;
        _Other ->
            {error, email}
    end.

lookup_email_identities(Email, Context) ->
    [ Id || {Id} <- z_db:q(
        "select distinct e.rsc_id from identity e
         join identity u on u.rsc_id=e.rsc_id and u.type='username_pw'
         where e.type='email' and e.key=$1 collate ucs_basic and e.is_verified
           and e.rsc_id <> 1 and u.key <> 'admin'", [Email], Context) ].

%% @doc Explicit reminder requests use the verified primary address.
send_reminder(Id, Context) ->
    Email = m_rsc:p_no_acl(Id, <<"email_raw">>, Context),
    send_reminder(Id, Email, Context).

send_reminder(_Id, undefined, _Context) ->
    {error, noemail};
send_reminder(1, _Email, _Context) ->
    ?LOG_INFO(#{
        text => <<"Ignoring password reminder request for 'admin' (user 1)">>,
        in => zotonic_mod_authentication,
        user_id => 1,
        username => <<"admin">>
    }),
    {error, admin};
send_reminder(undefined, Email, Context) ->
    send_password_reset_email(Email, [], Context);
send_reminder(Id, Email, Context) ->
    Address = m_identity:normalize_key(email, Email),
    case z_db:q_row(
        "select e.id, u.key from identity e
         join identity u on u.rsc_id=e.rsc_id and u.type='username_pw'
         where e.rsc_id=$1 and e.type='email' and e.key=$2 collate ucs_basic
           and e.is_verified and u.key <> 'admin'", [Id, Address], Context)
    of
        undefined -> {error, noemail};
        {Identity, Username} ->
            Code = set_reminder_secret(Id, {email, Identity, Address}, Context),
            Vars = [{recipient_id, Id}, {id, Id}, {secret, Code},
                    {username, Username}, {email, Address}],
            send_password_reset_email(Address, Vars, z_acl:logon(Id, Context))
    end.

send_password_reset_email(Email, Vars, Context) ->
    z_email:send_render(Email, "email_password_reset.tpl", Vars, Context).

%% @doc Only for a successful login with an expired password. Mailed
%% links always carry the identity that authorized delivery.
-spec set_reminder_secret(m_rsc:resource_id(), z:context()) -> binary().
set_reminder_secret(Id, Context) ->
    set_reminder_secret(Id, {expired_password, z_auth_generation:snapshot(Context)}, Context).

set_reminder_secret(Id, Proof, Context) ->
    Code = binary:encode_hex(crypto:strong_rand_bytes(24), lowercase),
    ok = m_identity:set_by_type(Id, <<"logon_reminder_secret">>, Code, Proof, Context),
    Code.


%% @doc Validate the proof and hold the rows until transaction end.
%% A standalone lookup is a preview only. Recheck inside the reset transaction.
-spec get_by_reminder_secret(binary(), z:context()) -> {ok, pos_integer()} | undefined.
get_by_reminder_secret(Code, Context) ->
    MaxAge = case z_convert:to_integer( m_config:get_value(mod_authentication, reset_token_maxage, Context) ) of
        undefined -> ?RESET_TOKEN_MAXAGE;
        MA -> MA
    end,
    case z_db:q_row(
        "select rsc_id, propb from identity
         where type='logon_reminder_secret' and key=$1 collate ucs_basic
           and modified > clock_timestamp() - $2::integer * interval '1 second'
         for update", [Code, MaxAge], Context)
    of
        {UserId, {expired_password, Generation}} ->
            case z_auth_generation:valid(UserId, Generation, Context) of
                true -> {ok, UserId};
                false -> undefined
            end;
        {UserId, {email, Id, Address}} ->
            case z_db:q1(
                "select true from identity where id=$1 and rsc_id=$2 and type='email'
                   and key=$3 collate ucs_basic and is_verified for share",
                [Id, UserId, Address], Context)
            of
                true -> {ok, UserId};
                _ -> undefined
            end;
        _ -> undefined
    end.

%% @doc If authentication was possible, then return auth tokens and cookie url.
-spec auth_tokens( map(), z:context() ) -> {ok, map()} | {error, term()}.
auth_tokens( #{ <<"username">> := Username, <<"password">> := Password } = QArgs, Context0) ->
    Context = z_auth_generation:capture(Context0),
    maybe
        {ok, UserId} ?= m_identity:check_username_pw(Username, Password, QArgs, Context),
        true ?= z_auth_generation:valid(UserId, z_auth_generation:snapshot(Context), Context),
        UserSecret = user_auth_key(UserId, Context),
        {ok, #{
            <<"auth">> => #{
                <<"token">> => auth_token(UserId, UserSecret, Context)
            },
            <<"cookie">> => #{
                <<"token">> => cookie_token(UserId, UserSecret, Context),
                <<"url">> => cookie_url(Context)
            }
        }}
    else
        false -> {error, password};
        {error, _} = Error -> Error
    end.


%% @doc Fetch the secret user key. This key is used to add an extra hash of the tokens.
-spec user_auth_key( m_rsc:resource_id(), z:context() ) -> binary().
user_auth_key(UserId, Context) ->
    case m_identity:get_rsc(UserId, auth_key, Context) of
        undefined ->
            Key = z_ids:id(64),
            Props = [
                {prop1, Key},
                {is_verified, true}
            ],
            {ok, _} = m_identity:insert(UserId, auth_key, <<>>, Props, Context),
            Key;
        Idn when is_list(Idn) ->
            {prop1, Key} = proplists:lookup(prop1, Idn),
            Key
    end.

%% @doc Return the secret site key used for symmetrically encrypting tokens.
-spec site_auth_key( z:context() ) -> binary().
site_auth_key(Context) ->
    case m_config:get_value(mod_authentication, site_auth_key, Context) of
        undefined ->
            Key = z_ids:id(64),
            m_config:set_value(mod_authentication, site_auth_key, Key, Context),
            Key;
        SignKey ->
            SignKey
    end.

%% @doc Decode a token, check the hashes.
-spec decode_token( binary(), z:context() ) -> {ok, {cookie|auth, UserId :: m_rsc:resource_id(), Timestamp::pos_integer()}} | {error, illegal}.
decode_token(Token, Context) ->
    try
        <<1, Hash:32/binary, Payload/binary>> = base64:decode(Token),
        {Type, UserId, Timestamp, Generation} = decode_payload(Payload),
        SiteSecret = site_auth_key(Context),
        UserSecret = user_auth_key(UserId, Context),
        HashCheck = z_crypto:auth_hash(SiteSecret, UserSecret, Payload),
        true = equal(Hash, HashCheck),
        true = z_auth_generation:valid(UserId, Generation, Context),
        {ok, {Type, UserId, Timestamp}}
    catch
        error:_ ->
            {error, illegal}
    end.

decode_payload(<<"cookie", 1, UserId:32, Timestamp:64/big-unsigned-integer, _Nonce1:64>>) ->
    {cookie, UserId, Timestamp, 0};
decode_payload(<<"auth", 1, UserId:32, Timestamp:64/big-unsigned-integer, _Nonce1:64>>) ->
    {auth, UserId, Timestamp, 0};
decode_payload(<<"cookie", 2, UserId:32, Timestamp:64, _Nonce:64, Generation:64>>) ->
    {cookie, UserId, Timestamp, Generation};
decode_payload(<<"auth", 2, UserId:32, Timestamp:64, _Nonce:64, Generation:64>>) ->
    {auth, UserId, Timestamp, Generation}.



%%
%% -----------------------------------------------------------------------------
%% 'Constant' time =:= operator for binaries, to mitigate timing attacks
%% -----------------------------------------------------------------------------
%%

-spec equal( binary(), binary() ) -> boolean().
equal(A, B) ->
  equal(A, B, 0).

equal(<< A, As/binary >>, << B, Bs/binary >>, Acc) ->
  equal(As, Bs, Acc bor (A bxor B));
equal(<<>>, <<>>, 0) ->
  true;
equal(_As, _Bs, _Acc) ->
  false.



%% @doc Url where to exchange the cookie token for a real cookie. Handled by a special controller.
%%      The token must be posted to the url as-is.
cookie_url(Context) ->
    z_context:abs_url(
        z_dispatcher:url_for(authentication_cookie, Context),
        Context).

%% @doc Return a token that can be used to logon a user. The token is only valid
%%      for a short period and can be used for a MQTT authentication.
cookie_token(UserId, Context) when is_integer(UserId) ->
    cookie_token(UserId, user_auth_key(UserId, Context), Context).


%% @doc Return a token that can be used to exchange for an authentication cookie.
%%      The authentication cookie will have a limited lifetime and must be refreshed
%%      periodically.
cookie_token(UserId, UserSecret, Context) when is_integer(UserId) ->
    Timestamp = z_datetime:timestamp(),
    Nonce1 = z_ids:number(),
    Generation = z_auth_generation:snapshot(Context),
    Payload = <<"cookie", 2, UserId:32, Timestamp:64, Nonce1:64, Generation:64>>,
    encode_payload_v1(Payload, UserSecret, Context).

%% @doc Return a token that can be used to logon a user. The token is only valid
%%      for a short period and can be used for a MQTT authentication.
auth_token(UserId, Context) when is_integer(UserId) ->
    auth_token(UserId, user_auth_key(UserId, Context), Context).

%% @doc Return a token that can be used to logon a user. The token is only valid
%%      for a short period and can be used for a MQTT authentication.
auth_token(UserId, UserSecret, Context) when is_integer(UserId) ->
    Timestamp = z_datetime:timestamp(),
    Nonce1 = z_ids:number(),
    Generation = z_auth_generation:snapshot(Context),
    Payload = <<"auth", 2, UserId:32, Timestamp:64, Nonce1:64, Generation:64>>,
    encode_payload_v1(Payload, UserSecret, Context).

%% @doc Encode the payload to base64 string that can be included in the returned value.
%%      This needs to be replaced with some encryption of the payload:
%%      For example: encrypt( [ hash(payload, UserSecret), payload ], server-secret )
encode_payload_v1(Payload, UserSecret, Context) ->
    SiteSecret = site_auth_key(Context),
    Hash = z_crypto:auth_hash(SiteSecret, UserSecret, Payload),
    FinalPayload = <<1, Hash:32/binary, Payload/binary>>,
    base64:encode(FinalPayload).
