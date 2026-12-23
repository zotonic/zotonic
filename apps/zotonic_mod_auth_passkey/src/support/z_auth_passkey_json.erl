%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(z_auth_passkey_json).
-moduledoc("Bounded decoding of WebAuthn browser JSON and canonical base64url fields.").
-export([decode/1, registration/1, assertion/1, assertion/2]).

-spec decode(binary()) -> {ok, map()} | {error, invalid_request}.
decode(Body) when byte_size(Body) =< 196608 ->
    Options = #{
        object_start => fun({D, _}) when D < 12 -> {D+1, #{}} end,
        object_push => fun(K, V, {D, M}) when not is_map_key(K, M), map_size(M) < 64 ->
            {D, M#{K => V}}
        end,
        object_finish => fun({_, M}, Parent) -> {M, Parent} end,
        array_start => fun({D, _}) when D < 12 -> {D+1, []} end,
        array_push => fun(V, {D, L}) when length(L) < 64 -> {D, [V|L]} end,
        array_finish => fun({_, L}, Parent) -> {lists:reverse(L), Parent} end,
        integer => fun(B) when byte_size(B) =< 12 -> binary_to_integer(B) end
    },
    try json:decode(Body, {0, root}, Options) of
        {Map, _, <<>>} when is_map(Map) -> {ok, Map};
        _ -> {error, invalid_request}
    catch error:_ -> {error, invalid_request}
    end;
decode(_) -> {error, invalid_request}.

-spec registration(term()) -> {ok, webauthn:registration()} | {error, invalid_credential}.
registration(#{<<"type">> := <<"public-key">>, <<"id">> := Id, <<"rawId">> := Id,
               <<"response">> := #{<<"clientDataJSON">> := Client,
                                    <<"attestationObject">> := Object} = Response} = Credential) ->
    try
        {ok, #{type => <<"public-key">>, raw_id => bytes(Id, 1023),
               client_data_json => bytes(Client, 65536), attestation_object => bytes(Object, 65536),
               transports => maps:get(<<"transports">>, Response, []),
               client_extensions => maps:get(<<"clientExtensionResults">>, Credential, #{})}}
    catch error:_ -> {error, invalid_credential}
    end;
registration(_) -> {error, invalid_credential}.

%% Discoverable login always needs a non-empty user handle.
-spec assertion(term()) -> {ok, webauthn:assertion()} | {error, invalid_credential}.
assertion(Credential) ->
    assertion(Credential, undefined).

%% An allow-list assertion may omit the handle. Only substitute the one
%% from the server's password-bound challenge. Verify any supplied value.
-spec assertion(term(), binary() | undefined) -> {ok, webauthn:assertion()} | {error, invalid_credential}.
assertion(#{<<"type">> := <<"public-key">>, <<"id">> := Id, <<"rawId">> := Id,
            <<"response">> := #{<<"clientDataJSON">> := Client,
                                 <<"authenticatorData">> := Auth,
                                 <<"signature">> := Signature} = Response} = Credential, ExpectedHandle) ->
    try
        Handle = case maps:get(<<"userHandle">>, Response, null) of
            null when is_binary(ExpectedHandle) -> ExpectedHandle;
            Text -> bytes(Text, 64)
        end,
        {ok, #{type => <<"public-key">>, raw_id => bytes(Id, 1023),
               client_data_json => bytes(Client, 65536), authenticator_data => bytes(Auth, 65536),
               signature => bytes(Signature, 1024), user_handle => Handle,
               client_extensions => maps:get(<<"clientExtensionResults">>, Credential, #{})}}
    catch error:_ -> {error, invalid_credential}
    end;
assertion(_, _) -> {error, invalid_credential}.

bytes(Text, Max) when is_binary(Text), byte_size(Text) > 0, byte_size(Text) =< (Max*4+2) div 3 ->
    Options = #{mode => urlsafe, padding => false},
    Bin = base64:decode(Text, Options),
    Text = base64:encode(Bin, Options),
    Bin.
