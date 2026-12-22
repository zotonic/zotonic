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

-module(z_auth_passkey).
-moduledoc("Resolve WebAuthn relying party settings from trusted site configuration.").

-export([rp/1, max_credentials/1, challenge_timeout/1, options/4, check_expected/4]).

%% The dispatcher uses the configured canonical host, even on alias requests.
%% z_context:hostname/1 can fall back to the request Host header.
-spec rp(z:context()) -> {ok, webauthn_options:rp()} | {error, atom()}.
rp(Context) ->
    Host = z_dispatcher:hostname(Context),
    Id = m_config:get_value(mod_auth_passkey, rp_id, Host, Context),
    DefaultName = case m_site:title(Context) of
        <<>> -> Id;
        Title -> Title
    end,
    Name = m_config:get_value(mod_auth_passkey, rp_name, DefaultName, Context),
    Origins = origins(Context),
    RP = #{rp_id => Id, rp_name => Name, origins => Origins},
    maybe
        ok ?= webauthn:validate_rp(RP),
        ok ?= check_suffix(Id, Host, Origins, Context),
        {ok, RP}
    end.

origins(Context) ->
    case m_config:get_value(mod_auth_passkey, origins, Context) of
        undefined ->
            case z_dispatcher:hostname_ssl_port(Context) of
                undefined -> [];
                Authority -> [<<"https://", Authority/binary>>]
            end;
        CSV when is_binary(CSV) ->
            [z_string:trim(O) || O <- binary:split(CSV, <<",">>, [global])];
        _ -> []
    end.

%% Only accept a wider scope with an explicit negative suffix check.
check_suffix(Id, Host, Origins, Context) ->
    case z_notifier:first({auth_passkey_is_public_suffix, Id}, Context) of
        true -> {error, public_suffix};
        false -> ok;
        undefined when Id =:= Host ->
            case lists:all(fun(Origin) -> maps:get(host, uri_string:parse(Origin)) =:= Host end, Origins) of
                true -> ok;
                false -> {error, suffix_check_required}
            end;
        undefined -> {error, suffix_check_required};
        _ -> {error, suffix_check_failed}
    end.

-spec max_credentials(z:context()) -> {ok, 1..64} | {error, invalid_limit}.
max_credentials(Context) ->
    limit(m_config:get_value(mod_auth_passkey, max_credentials, 10, Context), 64).

-spec challenge_timeout(z:context()) -> {ok, 1..300} | {error, invalid_limit}.
challenge_timeout(Context) ->
    limit(m_config:get_value(mod_auth_passkey, challenge_timeout, 300, Context), 300).

limit(Value, Max) when is_binary(Value) ->
    try limit(binary_to_integer(Value), Max)
    catch error:badarg -> {error, invalid_limit}
    end;
limit(N, Max) when is_integer(N), N >= 1, N =< Max -> {ok, N};
limit(_, _) -> {error, invalid_limit}.

%% Only accept registration display fields from the caller. The RP, user
%% handle, allow/exclude lists and verification policy are server-owned.
-spec options(mod_auth_passkey:purpose(), map(), webauthn_options:rp(), z:context()) ->
    {ok, map(), webauthn:expected() | webauthn:authentication_options()} | {error, term()}.
options({signup, Email}, Fields, RP, Context)
        when is_binary(Email), byte_size(Email) > 0, byte_size(Email) =< 254, map_size(Fields) =:= 0 ->
    maybe
        undefined ?= z_acl:user(Context),
        {ok, _} ?= max_credentials(Context),
        <<_:256>> = Handle ?= webauthn_client_data:challenge(),
        webauthn:registration_options(RP, #{
            name => Email, display_name => Email, user_handle => Handle,
            algorithms => [-7, -8, -257], exclude_credentials => []
        })
    else
        _ -> {error, eacces}
    end;
options(registration, #{name := Name, display_name := Display} = Fields,
        #{rp_id := RpId} = RP, Context) when map_size(Fields) =:= 2 ->
    maybe
        {ok, Handle} ?= m_auth_passkey:user_handle(Context),
        {ok, Max} ?= max_credentials(Context),
        {ok, Exclude} ?= exclusions(z_acl:user(Context), RpId, Handle, Max, Context),
        webauthn:registration_options(RP, #{
            name => Name, display_name => Display, user_handle => Handle,
            algorithms => [-7, -8, -257], exclude_credentials => Exclude
        })
    end;
options(Purpose, Fields, RP, Context) when map_size(Fields) =:= 0 ->
    case {Purpose, z_acl:user(Context)} of
        {login, undefined} -> webauthn:authentication_options(RP, #{});
        {{second_factor, Id}, undefined} when is_integer(Id), Id > 1 ->
            restricted(Id, RP, Context);
        {reauthentication, Id} when is_integer(Id), Id > 1 ->
            Auth = z_context:get(auth_options, Context, #{}),
            case z_acl:is_sudo(Context) orelse maps:is_key(sudo_user_id, Auth)
                    orelse maps:get(auth_service, Auth, undefined) =:= <<"sudo">> of
                true -> {error, eacces};
                false -> restricted(Id, RP, Context)
            end;
        _ -> {error, eacces}
    end;
options(_, _, _, _) -> {error, invalid_options}.

exclusions(Id, RpId, Handle, Max, Context) ->
    case m_auth_passkey:challenge_credentials(Id, RpId, Context) of
        {error, no_credentials} -> {ok, []};
        {ok, Handle, Ids} when length(Ids) < Max -> {ok, Ids};
        {ok, _, _} -> {error, limit};
        Error -> Error
    end.

restricted(Id, #{rp_id := RpId} = RP, Context) ->
    maybe
        {ok, Handle, Ids} ?= m_auth_passkey:challenge_credentials(Id, RpId, Context),
        webauthn:authentication_options(RP, #{user_handle => Handle, allow_credentials => Ids})
    end.

%% Recheck configuration even if the notification invalidating our state
%% has not arrived yet. Final verification must still load the live key.
-spec check_expected(mod_auth_passkey:purpose(), undefined | pos_integer(), map(), z:context()) ->
    ok | {error, term()}.
check_expected(Purpose, Owner, #{rp_id := Id, origins := Origins} = Expected, Context) ->
    case rp(Context) of
        {ok, #{rp_id := Id, origins := Origins}} ->
            check_account(Purpose, Owner, Expected, Context);
        _ -> {error, invalid_challenge}
    end.

check_account(login, undefined, _, _) -> ok;
check_account({signup, _}, undefined, _, _) -> ok;
check_account(registration, _, #{user_handle := Handle}, Context) ->
    case m_auth_passkey:user_handle(Context) of
        {ok, Handle} -> ok;
        _ -> {error, invalid_challenge}
    end;
check_account(_, Owner, #{rp_id := Id, user_handle := Handle, allow_credentials := Ids}, Context) ->
    case m_auth_passkey:challenge_credentials(Owner, Id, Context) of
        {ok, Handle, Ids} -> ok;
        _ -> {error, invalid_challenge}
    end.
