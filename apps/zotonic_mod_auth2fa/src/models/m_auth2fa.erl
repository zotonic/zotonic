%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2019-2026 Marc Worrell
%% @doc Generate TOTP image data: urls and manage TOTP user secrets.
%% @end

%% Copyright 2019-2026 Marc Worrell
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

-module(m_auth2fa).
-moduledoc(#{
    zotonic_keywords => ["reference", "site_administrator", "model", "two_factor_authentication", "authenticate"]
}).
-moduledoc("
Model for two-factor authentication state and setup, including TOTP QR/image generation, mode checks, reset checks, and clock skew checks.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/new_totp_image_url` | Return the TOTP provisioning QR/image URL generated for the current authenticated user. No further lookups. |
| `get` | `/new_totp_image_url/+currentcode` | Return the TOTP provisioning QR/image URL while validating against `+currentcode` from the setup flow. No further lookups. |
| `get` | `/+user/is_totp_enabled/...` | Return whether user `+user` has a stored TOTP identity (`totp` identity record exists). |
| `get` | `/is_totp_enabled/...` | Return whether the current authenticated user has TOTP enabled. |
| `get` | `/is_totp_requested/...` | Return whether this session already requested/shown the TOTP challenge dialog. |
| `get` | `/+user/is_allowed_reset/...` | Return whether the current user may reset 2FA for user `+user` (self or admin-identity edit rights). |
| `get` | `/mode/...` | Return site-wide 2FA mode from `mod_auth2fa.mode` (`0=optional`, `1=ask`, `2=required`, `3=forced`). |
| `get` | `/user_mode/...` | Return effective 2FA mode for the current user (site mode combined with ACL user-group `acl_2fa` settings). |
| `get` | `/session_mode/...` | Return effective 2FA mode for the current session; local password, passkey and autologon-cookie sessions enforce user mode. |
| `get` | `/clock_check` | Return clock skew report for payload timestamp (`delta`, `delta_abs`, `delta_acceptable`, `is_ok`). No further lookups. |
| `get` | `/clock_check/+timestamp/...` | Return clock skew report for explicit `+timestamp` (`delta`, `delta_abs`, `delta_acceptable`, `is_ok`). |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").

-behaviour(zotonic_model).

-export([
    m_get/3,

    clock_check/1,

    set_totp_requested/1,
    is_totp_requested/1,

    is_allowed_reset/2,
    is_totp_enabled/2,
    is_valid_totp/3,

    is_valid_totp_test/2,

    mode/1,
    user_mode/1,
    session_mode/1,

    new_totp_image_url/1,
    new_totp_image_url/2,

    totp_disable/2,
    remove_totp/2,
    passkey_enrollment/2,
    enroll/4,
    totp_set/3

]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include("../support/z_auth2fa_qrcode.hrl").

-define(TOTP_PERIOD, 30).
-define(TOTP_IDENTITY_TYPE, auth2fa_totp).

-define(MAX_CLOCK_CHECK_SKEW, 20).


m_get([ <<"new_totp_image_url">> ], _Msg, Context) ->
    {ok, {ImageDataUrl, Secret}} = new_totp_image_url(Context),
    R = #{
        url => ImageDataUrl,
        secret => z_auth2fa_base32:encode(Secret)
    },
    {ok, {R, []}};
m_get([ <<"new_totp_image_url">>, CurrentCode ], _Msg, Context) ->
    CurrentSecret = try_decode(CurrentCode),
    {ok, {ImageDataUrl, NewSecret}} = new_totp_image_url(CurrentSecret, Context),
    R = #{
        url => ImageDataUrl,
        secret => z_auth2fa_base32:encode(NewSecret)
    },
    {ok, {R, []}};
m_get([ User, <<"is_totp_enabled">> | Rest ], _Msg, Context) ->
    UserId = m_rsc:rid(User, Context),
    IsEnabled = case z_acl:is_allowed(use, mod_admin_identity, Context)
        orelse UserId =:= z_acl:user(Context)
    of
        true -> is_totp_enabled(UserId, Context);
        false -> undefined
    end,
    {ok, {IsEnabled, Rest}};
m_get([ <<"is_totp_enabled">> | Rest ], _Msg, Context) ->
    IsEnabled  = case z_acl:user(Context) of
        undefined -> false;
        UserId -> is_totp_enabled(UserId, Context)
    end,
    {ok, {IsEnabled, Rest}};
m_get([ <<"is_totp_requested">> | Rest ], _Msg, Context) ->
    {ok, {is_totp_requested(Context), Rest}};
m_get([ User, <<"is_allowed_reset">> | Rest ], _Msg, Context) ->
    UserId = m_rsc:rid(User, Context),
    {ok, {is_allowed_reset(UserId, Context), Rest}};
m_get([ <<"mode">> | Rest ], _Msg, Context) ->
    {ok, {mode(Context), Rest}};
m_get([ <<"user_mode">> | Rest ], _Msg, Context) ->
    {ok, {user_mode(Context), Rest}};
m_get([ <<"session_mode">> | Rest ], _Msg, Context) ->
    {ok, {session_mode(Context), Rest}};
m_get([ <<"clock_check">> ], #{ payload := #{ <<"timestamp">> := Timestamp } }, _Context) ->
    {ok, {clock_check(z_convert:to_integer(Timestamp)), []}};
m_get([ <<"clock_check">>, Timestamp | Rest ], _Msg, _Context) ->
    {ok, {clock_check(z_convert:to_integer(Timestamp)), Rest}};
m_get(_Path, _Msg, _Context) ->
    {error, unknown_path}.


%% @doc Check if the given clock time is within an acceptable delta with the
%% server clock.
-spec clock_check(Timestamp) -> map() when
    Timestamp :: integer().
clock_check(undefined) ->
    clock_check(0);
clock_check(Timestamp) ->
    Delta = z_datetime:timestamp() - Timestamp,
    #{
        <<"delta">> => Delta,
        <<"delta_abs">> => abs(Delta),
        <<"delta_acceptable">> => ?MAX_CLOCK_CHECK_SKEW,
        <<"is_ok">> => abs(Delta) =< ?MAX_CLOCK_CHECK_SKEW
    }.

%% @doc Remember that for this session the TOTP dialog has been shown.
-spec is_totp_requested(Context) -> boolean() when
    Context :: z:context().
is_totp_requested(Context) ->
    case z_notifier:first({server_storage, lookup, is_totp_requested}, Context) of
        {ok, true} -> true;
        _ -> false
    end.

%% @doc Check if the current user is allowed to reset the 2FA of the given user.
-spec is_allowed_reset(UserId, Context) -> boolean() when
                        UserId :: m_rsc:resource_id(),
                        Context :: z:context();
                      (undefined, Context) -> false when
                        Context :: z:context().
is_allowed_reset(undefined, _Context) ->
    false;
is_allowed_reset(1, Context) ->
    z_acl:user(Context) =:= 1;
is_allowed_reset(UserId, Context) ->
    case z_acl:user(Context) of
        UserId -> user_mode(Context) < 2;
        _ -> m_authentication:can_admin_recover(UserId, Context)
    end.

%% @doc Check if for this session the TOTP dialog has been shown.
-spec set_totp_requested(Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Reason :: server_storage | no_session | not_found | full | term().
set_totp_requested(Context) ->
    case z_notifier:first({server_storage, store, is_totp_requested, true}, Context) of
        undefined -> {error, server_storage};
        ok -> ok;
        {error, _} = Error -> Error
    end.

%% @doc Check if totp is enabled for the given user
-spec is_totp_enabled( m_rsc:resource_id(), z:context() ) -> boolean().
is_totp_enabled(UserId, Context) ->
    case m_identity:get_rsc_by_type(UserId, ?TOTP_IDENTITY_TYPE, Context) of
        [] -> false;
        [_] -> true
    end.

%% @doc Check the totp mode
-spec mode( z:context() ) -> 0 | 1 | 2 | 3.
mode(Context) ->
    case z_convert:to_integer(m_config:get_value(mod_auth2fa, mode, Context)) of
        3 -> 3;
        2 -> 2;
        1 -> 1;
        _ -> 0
    end.

%% @doc Apply the site and group enrollment policy to all local logins.
%% 0 = optional, 1 = ask, 2 = required, 3 = forced
-spec session_mode( z:context() ) -> 0 | 1 | 2 | 3.
session_mode(Context) ->
    case auth_service(Context) of
        <<"username_pw">> -> user_mode(Context);
        <<"signup_passkey">> -> user_mode(Context);
        <<"passkey">> -> user_mode(Context);
        <<"username_pw_passkey">> -> user_mode(Context);
        <<"autologon_cookie">> -> user_mode(Context);
        _ -> 0
    end.

auth_service(Context) ->
    case z_context:get(auth_options, Context) of
        #{ auth_service := Service } -> Service;
        _ -> undefined
    end.

%% @doc Check the totp mode for the current user:
%% 0 = optional, 1 = ask, 2 = required, 3 = forced
-spec user_mode( z:context() ) -> 0 | 1 | 2 | 3.
user_mode(Context) ->
    case z_auth:is_auth(Context) of
        true ->
            case z_convert:to_integer(m_config:get_value(mod_auth2fa, mode, Context)) of
                3 -> 3;
                2 -> erlang:max( user_group_mode(Context), 2 );
                1 -> erlang:max( user_group_mode(Context), 1 );
                _ -> erlang:max( user_group_mode(Context), 0 )
            end;
        false ->
            0
    end.

user_group_mode(Context) ->
    case z_module_manager:active(mod_acl_user_groups, Context) of
        true ->
            case m_acl_user_group:user_groups(Context) of
                [] -> 0;
                UGIds ->
                    Modes = lists:map(
                        fun(Id) ->
                            case z_convert:to_integer(m_rsc:p_no_acl(Id, acl_2fa, Context)) of
                                undefined -> 0;
                                N -> N
                            end
                        end,
                        UGIds),
                    lists:max(Modes)
            end;
        false ->
            0
    end.

%% The event handler checks permission and fresh proof. Administrative
%% recovery must invalidate sessions even without the passkey module.
-spec remove_totp(pos_integer(), z:context()) -> ok.
remove_totp(User, Context) ->
    case z_acl:user(Context) of
        User -> totp_disable(User, Context);
        _ ->
            ok = z_db:transaction(fun(Ctx) ->
                ok = totp_disable(User, Ctx),
                z_auth_generation:invalidate(User, Ctx)
            end, Context),
            z_notifier:notify_sync({auth_recovered, User, totp}, Context)
    end.

%% @doc Remove the totp tokens and disable totp for the user
-spec totp_disable(UserId, Context) -> ok when
    UserId :: m_rsc:resource_id(),
    Context :: z:context().
totp_disable(UserId, Context) ->
    ?LOG_INFO(#{
        in => zotonic_mod_auth2fa,
        text => <<"2FA code removed for user">>,
        for_user_id => UserId,
        by_user_id => z_acl:user(Context)
    }),
    m_identity:delete_by_type(UserId, ?TOTP_IDENTITY_TYPE, Context).

%% @doc Set the totp token for the user
-spec totp_set(pos_integer(), binary(), z:context()) -> ok | {error, already_set}.
totp_set(UserId, Secret, Context) ->
    set_user_secret(UserId, Secret, <<>>, Context).

%% The QR secret is sent only to the browser that proved possession.
%% The second assertion must match the account and browser session.
-spec passkey_enrollment(pos_integer(), z:context()) -> {error, term()}.
passkey_enrollment(User, Context) ->
    {ok, Sid} = z_context:session_id(Context),
    {ok, {Image, Secret}} = new_totp_image_url(z_acl:logon(User, Context)),
    Value = {passkey_totp, User, crypto:hash(sha256, Sid), z_auth_generation:snapshot(Context), Secret},
    Token = z_crypto:encode_value_expire(Value, z_datetime:next_minute(calendar:universal_time(), 5), Context),
    {error, {set_passcode, #{image => Image, enrollment => Token, secret => z_auth2fa_base32:encode(Secret)}}}.

%% Save the test code's step together with the secret. It cannot then
%% authenticate a second request, even immediately after enrollment.
-spec enroll(pos_integer(), binary(), binary(), z:context()) -> ok | {error, term()}.
enroll(User, Secret, Code, Context) when byte_size(Secret) =:= 20, is_binary(Code) ->
    case matching_step(Secret, Code) of
        undefined -> {error, passcode};
        Step -> set_user_secret(User, Secret, integer_to_binary(Step), Context)
    end;
enroll(_, _, _, _) ->
    {error, passcode}.

%% @doc Generate a new totp QR code and secret, do not save it.
-spec new_totp_image_url(Context) -> {ok, {Url, Secret}} when
    Context :: z:context(),
    Url :: binary(),
    Secret :: binary().
new_totp_image_url(Context) ->
    new_totp_image_url(undefined, Context).

%% @doc Generate a new totp secret and return the QR code, do not save it. If
%% the code is not valid then a new code (aka secret) is generated.
-spec new_totp_image_url(Secret, Context) -> {ok, {Url, NewSecret}} when
    Secret :: undefined | binary(),
    Context :: z:context(),
    Url :: binary(),
    NewSecret :: binary().
new_totp_image_url(Secret, Context) ->
    case is_valid_secret(Secret) of
        true ->
            Issuer = issuer(Context),
            ServicePart = service_part(z_acl:user(Context), Issuer, Context),
            {ok, Png} = generate_png(ServicePart, Issuer, Secret, ?TOTP_PERIOD),
            {ok, {encode_data_url(Png, <<"image/png">>), Secret}};
        false ->
            new_totp_image_url(new_secret(), Context)
    end.

issuer(Context) ->
    SiteTitle = m_config:get_value(site, title, Context),
    Issuer = case z_utils:is_empty(SiteTitle) of
        true -> z_context:hostname(Context);
        false -> SiteTitle
    end,
    z_convert:to_binary(Issuer).

service_part(undefined, Issuer, _Context) ->
    url_encode(
        iolist_to_binary([
            Issuer,
            $:,
            Issuer
        ]));
service_part(UserId, Issuer, Context) ->
    Username = z_convert:to_binary( m_identity:get_username(UserId, Context) ),
    url_encode(
        iolist_to_binary([
            Issuer,
            $:,
            Username, " / ", Issuer
        ])).

encode_data_url(Data, Mime) ->
    iolist_to_binary([ <<"data:">>, Mime, <<";base64,">>, base64:encode(Data) ]).

url_encode(S) ->
    binary:replace(z_url:url_encode(S), <<"+">>, <<"%20">>, [ global ]).

%% @doc Check if the given code is a valid TOTP code for the secret stored with
%% the given user.
-spec is_valid_totp(UserId, Code, Context) -> boolean() when
    UserId :: m_rsc:resource_id(),
    Code :: binary() | string() | integer(),
    Context :: z:context().
is_valid_totp(UserId, Code, Context) when is_integer(UserId), is_binary(Code) ->
    case m_identity:get_rsc_by_type(UserId, ?TOTP_IDENTITY_TYPE, Context) of
        [Idn] ->
            %% prop1 stores the highest accepted step on this identity.
            %% A replacement secret has a different row id. Concurrent
            %% submissions for the same step can update only one row once.
            case matching_step(proplists:get_value(propb, Idn), Code) of
                undefined -> false;
                Step ->
                    1 =:= z_db:q("update identity set prop1=($2::bigint)::text
                                  where id=$1 and rsc_id=$3 and type='auth2fa_totp'
                                    and coalesce(nullif(prop1,'')::bigint,-1) < $2::bigint",
                                 [proplists:get_value(id, Idn), Step, UserId], Context)
            end;
        [] ->
            false
    end.

%% @doc Check if the given code is a valid TOTP code for the given secret.
-spec is_valid_totp_test(Secret, Code) -> boolean() when
    Secret :: binary(),
    Code :: string() | binary() | integer().
is_valid_totp_test(Secret, Code) ->
    matching_step(Secret, z_convert:to_binary(Code)) =/= undefined.

matching_step(Secret, Code) ->
    T = z_datetime:timestamp() div ?TOTP_PERIOD,
    Input = z_string:trim(Code),
    case [N || N <- [T + 1, T, T - 1], hotp(Secret, N) =:= Input] of
        [Step | _] -> Step;
        [] -> undefined
    end.

set_user_secret(User, Secret, Step, Context) ->
    Generation = z_auth_generation:snapshot(Context),
    Result = z_db:transaction(fun(Ctx) ->
        maybe
            ok ?= z_auth_generation:guard(User, Generation, Ctx),
            false ?= is_totp_enabled(User, Ctx),
            Props = [{propb, {term, Secret}}, {prop1, Step}],
            {ok, _} ?= m_identity:insert(User, ?TOTP_IDENTITY_TYPE, <<>>, Props, Ctx),
            ok
        else
            _ -> {rollback, already_set}
        end
    end, Context),
    case Result of
        ok ->
            ?LOG_INFO(#{in => zotonic_mod_auth2fa, text => <<"2FA code added for user">>,
                        for_user_id => User, by_user_id => z_acl:user(Context)}),
            ok;
        {rollback, _} -> {error, already_set}
    end.

new_secret() ->
    crypto:strong_rand_bytes(20).

is_valid_secret(undefined) ->
    false;
is_valid_secret(Secret) when is_binary(Secret) ->
    size(Secret) =:= size(crypto:hash(sha, <<>>)).

try_decode(undefined) ->
    undefined;
try_decode(Code) when is_binary(Code) ->
    try
        z_auth2fa_base32:decode(Code)
    catch
        _:_ -> undefined
    end.

% url format: https://github.com/google/google-authenticator/wiki/Key-Uri-Format
generate_png(Domain, Issuer, Passcode, Seconds) ->
    PasscodeBase32 = z_auth2fa_base32:encode(Passcode),
    Period = integer_to_binary(Seconds),
    Token = iolist_to_binary([
        "otpauth://totp/", Domain,
        "?period=", Period,
        "&issuer=", url_encode(Issuer),
        "&secret=", PasscodeBase32
    ]),
    QRCode = z_auth2fa_qrcode:encode(Token),
    Image = simple_png_encode(QRCode),
    {ok, Image}.

%% Very simple PNG encoder
simple_png_encode(#qrcode{ dimension = Dim, data = Data }) ->
    MAGIC = <<137, 80, 78, 71, 13, 10, 26, 10>>,
    Size = Dim * 8,
    IHDR = png_chunk(<<"IHDR">>, <<Size:32, Size:32, 8:8, 2:8, 0:24>>),
    PixelData = get_pixel_data(Dim, Data),
    IDAT = png_chunk(<<"IDAT">>, PixelData),
    IEND = png_chunk(<<"IEND">>, <<>>),
    <<MAGIC/binary, IHDR/binary, IDAT/binary, IEND/binary>>.

png_chunk(Type, Bin) ->
    Length = byte_size(Bin),
    CRC = erlang:crc32(<<Type/binary, Bin/binary>>),
    <<Length:32, Type/binary, Bin/binary, CRC:32>>.

get_pixel_data(Dim, Data) ->
    Pixels = get_pixels(Data, 0, Dim, <<>>),
    zlib:compress(Pixels).

get_pixels(<<>>, Dim, Dim, Acc) ->
    Acc;
get_pixels(Bin, Count, Dim, Acc) ->
    <<RowBits:Dim/bits, Bits/bits>> = Bin,
    Row = get_pixels0(RowBits, <<0>>), % row filter byte
    FullRow = binary:copy(Row, 8),
    get_pixels(Bits, Count + 1, Dim, <<Acc/binary, FullRow/binary>>).

get_pixels0(<<1:1, Bits/bits>>, Acc) ->
    Black = binary:copy(<<0>>, 24),
    get_pixels0(Bits, <<Acc/binary, Black/binary>>);
get_pixels0(<<0:1, Bits/bits>>, Acc) ->
    White = binary:copy(<<255>>, 24),
    get_pixels0(Bits, <<Acc/binary, White/binary>>);
get_pixels0(<<>>, Acc) ->
    Acc.

%% RFC-4226 "HOTP: An HMAC-Based One-Time Password Algorithm"
%% See <http://tools.ietf.org/html/rfc4226>
-spec hotp( binary(), pos_integer() ) -> binary().
hotp(Key, Count) when is_binary(Key), is_integer(Count) ->
    HS = crypto:mac(hmac, sha, Key, <<Count:64>>),
    <<_:19/binary, _:4, Offset:4>> = HS,
    <<_:Offset/binary, _:1, P:31, _/binary>> = HS,
    HOTP = integer_to_list(P rem 1000000),
    Pad = lists:duplicate(6 - length(HOTP), $0),
    list_to_binary([Pad, HOTP]).
