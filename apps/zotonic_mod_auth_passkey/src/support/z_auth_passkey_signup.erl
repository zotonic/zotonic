%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(z_auth_passkey_signup).
-moduledoc("Verify a first passkey before committing a new email signup.").
-export([verify/4]).

%% Keep verified credential material out of form fields and signup notices.
%% Only trusted code receives the function which persists it.
verify(Email, Id, Json, Context) ->
    maybe
        undefined ?= z_acl:user(Context),
        {ok, Expected} ?= mod_auth_passkey:take_challenge(Id, {signup, Email}, Context),
        {ok, Map} ?= z_auth_passkey_json:decode(Json),
        {ok, Response} ?= z_auth_passkey_json:registration(Map),
        {ok, #{user_verified := true} = Key} ?= webauthn:verify_registration(Response, Expected),
        {ok, fun(User, Ctx) -> m_auth_passkey:insert_signup(User, Key, Ctx) end}
    else
        _ -> {error, invalid_passkey}
    end.
