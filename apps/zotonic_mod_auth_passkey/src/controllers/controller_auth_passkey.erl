%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(controller_auth_passkey).
-moduledoc(#{zotonic_keywords => ["reference", "backend_developer", "controller", "authentication", "security"]}).
-moduledoc("
The `passkey_api` dispatch rule accepts same-origin HTTPS JSON POSTs at
`/zotonic-passkey`. Use the session cookies and `X-Zotonic-Passkey: 1`.
Send `{\"cmd\":\"login_begin\"}` to obtain `challenge_id` and `publicKey`.
Return the ID and the WebAuthn credential JSON in `login_finish` in the
same session. Check `status` for `ok` or `error` even on HTTP 200.
Start over after a failed assertion. The endpoint rejects untrusted origins
with HTTP 403. Management commands require authorization and fresh proof.
").

-export([service_available/1, allowed_methods/1, content_types_accepted/1,
         content_types_provided/1, process/4]).

service_available(Context) ->
    {true, z_context:set_nocache_headers(z_context:set_noindex_header(Context))}.

allowed_methods(Context) -> {[<<"POST">>], Context}.
content_types_accepted(Context) -> {[{<<"application">>, <<"json">>, []}], Context}.
content_types_provided(Context) -> content_types_accepted(Context).

%% A browser must supply the actual configured origin and a custom header.
%% Reject cross-origin requests even between two permitted RP origins.
process(<<"POST">>, _, _, Context) ->
    Origin = z_context:get_req_header(<<"origin">>, Context),
    case allowed(Origin, Context) of
        true ->
            case cowmachine_req:req_body(196608, Context) of
                {Body, Ctx} when is_binary(Body), byte_size(Body) =< 196608 ->
                    case z_auth_passkey_json:decode(Body) of
                        {ok, Request} -> dispatch(Request, Origin, Ctx);
                        {error, _} -> reply({error, invalid_request}, Ctx)
                    end;
                {_, Ctx} -> {{halt, 413}, Ctx}
            end;
        false -> {{halt, 403}, Context}
    end.

dispatch(#{<<"cmd">> := <<"login_begin">>}, _, Context) ->
    case z_acl:user(Context) of
        undefined ->
            Ctx = z_authentication_tokens:ensure_auth_cookie(Context),
            reply(z_auth_passkey_login:start(Ctx), Ctx);
        _ -> {{halt, 403}, Context}
    end;
dispatch(#{<<"cmd">> := <<"login_finish">>} = Request, Origin, Context) ->
    complete(z_auth_passkey_login:verify(Request, Origin, Context), <<"passkey">>, false, Context);
dispatch(#{<<"cmd">> := <<"second_options">>, <<"challenge_id">> := Id}, _, Context) ->
    reply(mod_auth_passkey:second_factor_options(Id, Context), Context);
dispatch(#{<<"cmd">> := <<"second_finish">>} = Request, Origin, Context) ->
    Remember = maps:get(<<"remember">>, Request, false) =:= true,
    complete(z_auth_passkey_login:verify_second_factor(Request, Origin, Context),
             <<"username_pw_passkey">>, Remember, Context);
dispatch(Request, Origin, Context) ->
    case z_auth_passkey_manage:handle(Request, Origin, Context) of
        {error, eacces} -> {{halt, 403}, Context};
        Result -> reply(Result, Context)
    end.

complete({ok, User, Generation}, Service, Remember, Context) ->
    Bound = z_auth_generation:bind(Generation, Context),
    case controller_authentication:logon_verified(User, Service, Remember, Bound) of
        {#{status := ok, is_authenticated := true}, Ctx} -> reply({ok, #{}}, Ctx);
        _ -> reply({error, failed}, Context)
    end;
complete(Error, _, _, Context) -> reply(Error, Context).

reply(Result, Context) ->
    {json:encode(response(Result)), Context}.

allowed(Origin, Context) when is_binary(Origin) ->
    z_context:get_req_header(<<"x-zotonic-passkey">>, Context) =:= <<"1">>
        andalso Origin =:= request_origin(Context)
        andalso case z_auth_passkey:rp(Context) of
            {ok, #{origins := Origins}} -> lists:member(Origin, Origins);
            _ -> false
        end;
allowed(_, _) -> false.

request_origin(Context) ->
    Host = cowmachine_req:host(Context),
    case {cowmachine_req:scheme(Context), cowmachine_req:port(Context)} of
        {https, 443} -> <<"https://", Host/binary>>;
        {https, Port} -> <<"https://", Host/binary, ":", (integer_to_binary(Port))/binary>>;
        _ -> undefined
    end.

response({ok, Result}) -> Result#{status => ok};
response({error, {set_passcode, Setup}}) ->
    Setup#{status => error, error => set_passcode};
response({error, Reason}) ->
    Error = case Reason of
        need_passcode -> need_passcode;
        passcode -> need_passcode;
        set_passcode -> set_passcode;
        set_passcode_error -> set_passcode_error;
        ratelimit -> ratelimit;
        limit -> limit;
        duplicate_credential -> duplicate_credential;
        invalid_challenge -> invalid_challenge;
        invalid_name -> invalid_name;
        required_method -> required_method;
        reauthenticate -> reauthenticate;
        _ -> failed
    end,
    #{status => error, error => Error}.
