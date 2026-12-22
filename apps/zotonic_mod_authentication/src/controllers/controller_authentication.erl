%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2019-2026 Marc Worrell
%% @doc Handle HTTP authentication of users.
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

-module(controller_authentication).
-moduledoc(#{
    zotonic_keywords => ["reference", "backend_developer", "controller", "authentication", "authenticate"]
}).
-moduledoc("
This controller manages all authentication cookies. It is called by the `auth` model in the browser.

It accepts POST requests and dispatches commands including logon, logoff,
session refresh, automatic-logon configuration, password changes and resets,
user switching, one-time tokens, and authentication status. Responses use the
same JSON or UBF representation negotiated by the request.
").

-author("Marc Worrell <marc@worrell.nl>").

-export([
    logon_verified/3, logon_verified/4,
    service_available/1,
    allowed_methods/1,
    content_types_accepted/1,
    content_types_provided/1,
    process/4
]).

-include_lib("zotonic_core/include/zotonic.hrl").

service_available(Context) ->
    Context1 = z_context:set_noindex_header(Context),
    Context2 = z_context:set_nocache_headers(Context1),
    {true, Context2}.

allowed_methods(Context) ->
    {[ <<"POST">> ], Context}.

content_types_accepted(Context) ->
    {[
        {<<"application">>, <<"json">>, []},
        {<<"text">>, <<"x-ubf">>, []},
        {<<"application">>, <<"x-www-form-urlencoded">>, []},
        {<<"multipart">>, <<"form-data">>, []}
    ], Context}.

content_types_provided(Context) ->
    {[
        {<<"application">>, <<"json">>, []},
        {<<"text">>, <<"x-ubf">>, []}
    ], Context}.

process(<<"POST">>, AcceptedCT, ProvidedCT, Context) ->
    case fetch_body(AcceptedCT, Context) of
        {ok, {Payload, Context1}} ->
            {Result, Context2} = handle_cmd( maps:get(<<"cmd">>, Payload, undefined), Payload, Context1 ),
            {z_controller_helper:encode_response(ProvidedCT, Result), Context2};
        {error, timeout} ->
            {{halt, 500}, Context}
    end.

fetch_body(AcceptedCT, Context) ->
    try
        Ret = z_controller_helper:decode_request(AcceptedCT, Context),
        {ok, Ret}
    catch
        exit:timeout ->
            % Timeout reading the request body
            {error, timeout}
    end.

-spec handle_cmd( binary(), map(), z:context() ) -> { map(), z:context() }.
handle_cmd(<<"logon">>, Payload, Context) ->
    logon(Payload, Context);
handle_cmd(<<"switch_user">>, Payload, Context) ->
    switch_user(Payload, Context);
handle_cmd(<<"onetime_token">>, Payload, Context) ->
    onetime_token(Payload, Context);
handle_cmd(<<"logoff">>, Payload, Context) ->
    logoff(Payload, Context);
handle_cmd(<<"refresh">>, Payload, Context) ->
    refresh(Payload, Context);
handle_cmd(<<"setautologon">>, Payload, Context) ->
    setautologon(Payload, Context);
handle_cmd(<<"change">>, Payload, Context) ->
    change(Payload, Context);
handle_cmd(<<"reset_check">>, Payload, Context) ->
    { check_reminder_secret(Payload, Context), Context };
handle_cmd(<<"reset">>, Payload, Context) ->
    reset(Payload, Context);
handle_cmd(<<"status">>, Payload, Context) ->
    status(Payload, Context);
handle_cmd(Cmd, _Payload, Context) ->
    ?LOG_INFO(#{
        text => <<"controller_authentication: unknown cmd">>,
        in => zotonic_mod_authentication,
        audit => auth,
        result => error,
        reason => unknown_cmd,
        cmd => Cmd
    }),
    {
        #{
            status => error,
            error => <<"unknown_cmd">>,
            message => <<"Unknown cmd, use one of 'logon', 'logoff', 'refresh', 'setautologon', "
                         "'reset_check', 'reset', 'change', switch_user' or 'status'">>
        },
        Context
    }.

-spec logon( map(), z:context() ) -> { map(), z:context() }.
logon(Payload, Context0) ->
    Context = z_auth_generation:capture(Context0),
    CheckContext = z_context:set(auth_password_login, true, Context),
    case z_notifier:first(#logon_submit{payload = Payload}, CheckContext) of
        {error, {Reason, UserId}} when Reason =:= need_passcode; Reason =:= passcode ->
            {Prompt, Ctx} = maybe_add_logon_options(#{status => error, error => Reason}, Payload, Context),
            second_factor(UserId, Payload, Prompt, Ctx);
        Checked ->
            {Result, Context1} = logon_1(Checked, Payload, #{}, Context),
            maybe_add_logon_options(Result, Payload, Context1)
    end.

%% Keep the normal passcode prompt if no alternative is available. Only
%% an opaque session-bound reference may reach the rendered login form.
second_factor(UserId, #{<<"password">> := Password} = Payload, #{options := Options} = Prompt, Context)
        when is_binary(Password), is_integer(UserId), UserId > 1 ->
    case z_acl:user(Context) =:= undefined
        andalso z_utils:is_empty(maps:get(<<"authuser">>, Payload, undefined))
        andalso z_auth_generation:valid(UserId, z_auth_generation:snapshot(Context), Context)
        andalso m_authentication:is_valid_password(Password, Context)
        andalso z_notifier:first({auth_second_factor, UserId}, Context)
    of
        {ok, Ref} when is_binary(Ref) ->
            {Prompt#{options := Options#{second_factor => Ref}}, Context};
        _ -> {Prompt, Context}
    end;
second_factor(_, _, Prompt, Context) ->
    {Prompt, Context}.

%% @doc Complete a login after a trusted module has verified the credential
%% and applied the site's authentication checks. No request options are copied.
-spec logon_verified(pos_integer(), binary(), z:context()) -> {map(), z:context()}.
logon_verified(UserId, Service, Context) ->
    logon_verified(UserId, Service, false, Context).

-spec logon_verified(pos_integer(), binary(), boolean(), z:context()) -> {map(), z:context()}.
logon_verified(UserId, Service, Remember, Context) ->
    Ctx = z_context:set(auth_service, Service, Context),
    logon_1({ok, UserId}, #{<<"setautologon">> => Remember}, #{auth_service => Service}, Ctx).

%% The snapshot precedes credential verification. Keep it through signing
%% even if another transaction invalidates the account during logon.
logon_1({Status, UserId} = Checked, Payload, Options, Context)
        when is_integer(UserId), (Status =:= ok orelse Status =:= expired) ->
    case z_context:get(auth_generation, Context) of
        Generation when is_integer(Generation) ->
            case z_auth_generation:valid(UserId, Generation, Context) of
                true -> logon_checked(Checked, Payload, Options, Context);
                false -> {#{status => error, error => pw}, Context}
            end;
        undefined -> {#{status => error, error => pw}, Context}
    end;
logon_1(Checked, Payload, Options, Context) ->
    logon_checked(Checked, Payload, Options, Context).

logon_checked({ok, UserId}, Payload, AuthOptions, Context) when is_integer(UserId) ->
    case z_auth:logon(UserId, Context) of
        {ok, Context1} ->
            log_logon(UserId, Payload, Context),
            % - (set cookie in handlers - like device-id) --> needs notification
            Options = z_context:get(auth_options, Context, #{}),
            Options1 = maps:merge(Options, AuthOptions),
            Options2 = case Options1 of
                #{ auth_service := _ } -> Options1;
                _ -> Options1#{ auth_service => <<"username_pw">> }
            end,
            Context2 = z_authentication_tokens:set_auth_cookie(UserId, Options2, Context1),
            Context3 = maybe_setautologon(Payload, Context2),
            maybe_auth_connect(maps:get(<<"authuser">>, Payload, undefined), Context3),
            return_status(Payload, Context3);
        {error, user_not_enabled} ->
            ?LOG_INFO(#{
                text => <<"Logon attempt of disabled user">>,
                in => zotonic_mod_authentication,
                audit => auth,
                result => error,
                reason => user_not_enabled,
                user_id => UserId
            }),
            Reply = #{ status => error, user_id => UserId },
            case m_rsc:p_no_acl(UserId, is_verified_account, Context) of
                false ->
                    % The account is awaiting verification
                    Token = z_crypto:pickle( #{ user_id => UserId, timestamp => calendar:universal_time() }, Context),
                    { Reply#{ error => verification_pending, token => Token }, Context };
                V when V == true orelse V == undefined ->
                    % The account has been disabled after verification, or
                    % verification flag not set, account didn't need verification
                    { Reply#{ error => disabled }, Context }
            end
        % {error, _Reason} ->
        %     % Hide other error codes, map to generic 'pw' error
        %     { #{ status => error, error => pw }, Context }
    end;
logon_checked({expired, UserId}, _Payload, _AuthOptions, Context) when is_integer(UserId) ->
    % The password is expired and needs a reset - this is similar to password reset
    case m_identity:get_username(UserId, Context) of
        undefined ->
            ?LOG_NOTICE(#{
                text => <<"Logon attempt of user with expired password and no username">>,
                in => zotonic_mod_authentication,
                audit => auth,
                result => error,
                reason => expired,
                user_id => UserId
            }),
            { #{ status => error, error => pw }, Context };
        Username ->
            ?LOG_INFO(#{
                text => <<"Logon attempt of user with expired password">>,
                in => zotonic_mod_authentication,
                audit => auth,
                result => error,
                reason => expired_password,
                user_id => UserId,
                username => Username
            }),
            Code = m_authentication:set_reminder_secret(UserId, Context),
            { #{ status => error, error => password_expired, username => Username, secret => Code }, Context }
    end;
logon_checked({error, ratelimit}, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => ratelimit }, Context };
logon_checked({error, need_passcode}, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => need_passcode }, Context };
logon_checked({error, set_passcode}, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => set_passcode }, Context };
logon_checked({error, set_passcode_error}, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => set_passcode_error }, Context };
logon_checked({error, passcode}, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => passcode }, Context };
logon_checked({error, user_external}, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => user_external }, Context };
logon_checked({error, Reason}, Payload, _AuthOptions, Context) ->
    % Hide other error codes, map to generic 'pw' error
    ?LOG_INFO(#{
        text => <<"Logon attempt of user failed">>,
        in => zotonic_mod_authentication,
        audit => auth,
        result => error,
        reason => Reason,
        username => maps:get(<<"username">>, Payload, undefined)
    }),
    { #{ status => error, error => pw }, Context };
logon_checked(undefined, _Payload, _AuthOptions, Context) ->
    { #{ status => error, error => pw }, Context }.


log_logon(UserId, #{ <<"username">> := Username }, Context) when is_binary(Username) ->
    ?LOG_NOTICE(#{
        text => <<"Logon of user using username">>,
        in => zotonic_mod_authentication,
        audit => auth,
        result => ok,
        user_id => UserId,
        username_used => Username,
        username => username(UserId, Context)
    });
log_logon(UserId, #{ <<"token">> := Token }, Context) when is_binary(Token) ->
    ?LOG_NOTICE(#{
        text => <<"Logon of user using token">>,
        in => zotonic_mod_authentication,
        audit => auth,
        result => ok,
        user_id => UserId,
        username => username(UserId, Context)
    });
log_logon(UserId, #{}, Context) ->
    ?LOG_NOTICE(#{
        text => <<"Logon of user">>,
        auth_service => z_context:get(auth_service, Context),
        in => zotonic_mod_authentication,
        audit => auth,
        result => ok,
        user_id => UserId,
        username => username(UserId, Context)
    }).

username(UserId, Context) ->
    case m_identity:get_username(UserId, Context) of
        Username when is_binary(Username) -> Username;
        undefined -> <<>>
    end.

maybe_auth_connect(AuthUserEncoded, Context) when is_binary(AuthUserEncoded) ->
    Secret = z_context:state_cookie_secret(Context),
    case termit:decode_base64(AuthUserEncoded, Secret) of
        {ok, AuthExp} ->
            UserId = z_acl:user(Context),
            case termit:check_expired(AuthExp) of
                {ok, #{ auth := Auth, user_id := AuthUserId }} when UserId =:= AuthUserId ->
                    m_authentication:handle_auth_confirm(Auth, undefined, Context);
                {ok, _} ->
                    {error, user_id};
                {error, _} = Error ->
                    Error
            end;
        {error, _} ->
            {error, illegal_auth}
    end;
maybe_auth_connect(_Auth, _Context) ->
    ok.


-spec maybe_add_logon_options( map(), map(), z:context() ) -> { map(), z:context() }.
maybe_add_logon_options(#{ error := ratelimit } = Result, _Payload, Context) ->
    {Result, Context};
maybe_add_logon_options(#{ status := error } = Result, Payload, Context) ->
    Options = #{
        is_username_checked => false,
        is_user_local => false,
        is_user_external => false,
        username => maps:get(<<"username">>, Payload, undefined),
        user_external => [],
        page => maps:get(<<"page">>, Payload, undefined),
        is_password_entered => not z_utils:is_empty(maps:get(<<"password">>, Payload, <<>>))
                               andalso not maps:get(<<"is_username_check">>, Payload, false)
    },
    Options1 = case Result of
        #{ token := Token } -> Options#{ token => Token};
        _ -> Options
    end,
    Options2 = z_notifier:foldr(#logon_options{ payload = Payload }, Options1, Context),
    % Hide the fact a user is unknown, this prevents fishing for known usernames.
    Options3 = case Options2 of
        #{ is_user_local := false,
           is_user_external := false,
           username := Username
        } when is_binary(Username), Username =/= <<>> ->
            Options2#{
                is_user_local => true,
                is_username_checked => true
            };
        _ ->
            Options2
    end,
    {Result#{ options => Options3 }, Context};
maybe_add_logon_options(#{ status := ok } = Result, _Payload, Context) ->
    {Result, Context}.


-spec onetime_token( map(), z:context() ) -> { map(), z:context() }.
onetime_token(#{ <<"token">> := Token } = Payload, Context) ->
    Bound = z_auth_generation:capture(Context),
    case z_authentication_tokens:decode_onetime_token(Token, Bound) of
        {ok, {UserId, AuthOptions}} ->
            logon_1({ok, UserId}, Payload, AuthOptions, Bound);
        {error, _} ->
            { #{ status => error, error => token }, Context }
    end;
onetime_token(_Payload, Context) ->
    { #{ status => error, error => missing_token }, Context }.

-spec switch_user( map(), z:context() ) -> { map(), z:context() }.
switch_user(#{ <<"user_id">> := UserId } = Payload, Context) when is_integer(UserId) ->
    AuthOptions = z_context:get(auth_options, Context, #{}),
    SudoUserId = maps:get(sudo_user_id, AuthOptions, z_acl:user(Context)),
    %% A target created after the administrator logged on has a newer
    %% generation. Check the original session before binding the switch.
    Bound = z_auth_generation:capture(Context),
    Actor = z_acl:user(Context),
    case is_integer(Actor) andalso
         z_auth_generation:valid_session(Actor, AuthOptions, z_auth_generation:snapshot(Context), Context)
         andalso z_auth:logon_switch(UserId, SudoUserId, Bound) of
        {ok, Context1} ->
            ?LOG_WARNING(#{
                in => zotonic_mod_authentication,
                text => <<"Switch user (sudo)">>,
                audit => auth,
                result => ok,
                user_id => z_acl:user(Context),
                to_user_id => UserId
            }),
            z:warning(
                "Sudo as user ~p (~s) by user ~p (~s)",
                [
                    UserId, z_convert:to_binary( m_rsc:p_no_acl(UserId, <<"email">>, Context) ),
                    z_acl:user(Context), z_convert:to_binary( m_rsc:p_no_acl(z_acl:user(Context), <<"email">>, Context) )
                ],
                [
                    {module, ?MODULE}, {line, ?LINE}, {auth_user_id, UserId}
                ],
                Context),
            Options2 = AuthOptions#{
                sudo_user_id => SudoUserId,
                sudo_auth_service => maps:get(auth_service, AuthOptions, undefined),
                auth_service => <<"sudo">>
            },
            Context2 = z_authentication_tokens:set_auth_cookie(UserId, Options2, undefined, Context1),
            return_status(Payload, Context2);
        _ ->
            { #{ status => error, error => eacces }, Context }
    end;
switch_user(_Payload, Context) ->
    { #{ status => error, error => missing_user_id }, Context }.


%% @doc Remove authentication cookie(s), signal user logoff
-spec logoff( map(), z:context() ) -> { map(), z:context() }.
logoff(Payload, Context) ->
    Context1 = z_authentication_tokens:reset_cookies(Context),
    Context2 = z_auth:logoff(Context1),
    return_status(Payload, Context2).

%% @doc Refresh the current authentication cookie
-spec refresh( map(), z:context() ) -> { map(), z:context() }.
refresh(Payload, Context) ->
    Options = case maps:get(<<"options">>, Payload, #{}) of
        V when is_map(V) -> V;
        _ -> #{}
    end,
    Context1 = z_authentication_tokens:refresh_auth_cookie(Options, Context),
    z_auth:publish_user_session(Context1),
    return_status(Payload, Context1).

%% @doc Set an autologon cookie for the current user
-spec setautologon( map(), z:context() ) -> { map(), z:context() }.
setautologon(_Payload, Context) ->
    case z_acl:user(Context) of
        undefined ->
            { #{ status => error, error => nouser }, Context };
        UserId ->
            Context1 = z_authentication_tokens:set_autologon_cookie(UserId, Context),
            { #{ status => ok }, Context1 }
    end.

%% @doc Set the autologon cookie for the user if the flag was speficied in the request.
-spec maybe_setautologon( map(), z:context() ) -> z:context().
maybe_setautologon(#{ <<"setautologon">> := SetAutoLogon }, Context) ->
    case z_convert:to_bool(SetAutoLogon) of
        true ->
            z_authentication_tokens:set_autologon_cookie(z_acl:user(Context), Context);
        false ->
            z_authentication_tokens:reset_autologon_cookie(Context)
    end;
maybe_setautologon(_Payload, Context) ->
    z_authentication_tokens:reset_autologon_cookie(Context).


%% @doc Change the password for the current user, use the (optional) 2FA code
-spec change(Payload, Context) -> {Status, Context1} when
    Payload :: map(),
    Context :: z:context(),
    Status :: map(),
    Context1 :: z:context().
change(#{
        <<"password">> := Password,
        <<"password_reset">> := NewPassword,
        <<"passcode">> := Passcode
    }, Context) when is_binary(NewPassword), is_binary(Password), is_binary(Passcode) ->
    case z_acl:user(Context) of
        undefined ->
            { #{ status => error, error => no_user }, Context };
        UserId ->
            case m_identity:get_username(UserId, Context) of
                undefined ->
                    ?LOG_ERROR(#{
                        text => <<"Password change for user without username">>,
                        in => zotonic_mod_authentication,
                        audit => auth,
                        result => error,
                        reason => no_username,
                        user_id => UserId
                    }),
                    { #{ status => error, error => username }, Context };
                Username ->
                    case auth_precheck(Username, Context) of
                        ok ->
                            change_1(UserId, Username, Password, NewPassword, Passcode, Context);
                        {error, ratelimit} ->
                            { #{ status => error, error => ratelimit }, Context };
                        _ ->
                            { #{ status => error, error => error }, Context }
                    end
            end
    end;
change(_Payload, Context) ->
    { #{
        status => error,
        error => args,
        message => <<"Missing one of: password, password_reset, passcode">>
    }, Context }.

change_1(UserId, Username, Password, NewPassword, Passcode, Context) ->
    LogonPayload = #{
        <<"username">> => Username,
        <<"password">> => Password,
        <<"passcode">> => Passcode
    },
    case m_authentication:acceptable_password(NewPassword, Context) of
        ok ->
            Generation0 = z_auth_generation:snapshot(Context),
            CheckContext = z_context:set(auth_password_change, true, Context),
            case z_notifier:first(#logon_submit{ payload = LogonPayload }, CheckContext) of
                {Status, UserId} when Status =:= ok; Status =:= expired ->
                    case change_password(Status, UserId, Username, NewPassword, LogonPayload, Generation0, Context) of
                        {ok, Generation} ->
                            Options = z_context:get(auth_options, Context, #{}),
                            Options1 = Options#{
                                auth_service => <<"username_pw">>
                            },
                            Context1 = z_acl:logon(UserId, z_auth_generation:bind(Generation, Context)),
                            Context2 = z_authentication_tokens:set_auth_cookie(UserId, Options1, Context1),
                            { #{ status => ok }, Context2 };
                        {error, Reason} ->
                            { #{ status => error, error => Reason }, Context }
                    end;
                {error, ratelimit} ->
                    { #{ status => error, error => ratelimit }, Context };
                {error, need_passcode} ->
                    { #{ status => error, error => need_passcode }, Context };
                {error, set_passcode} ->
                    { #{ status => error, error => set_passcode }, Context };
                {error, set_passcode_error} ->
                    { #{ status => error, error => set_passcode_error }, Context };
                {error, passcode} ->
                    { #{ status => error, error => passcode }, Context };
                {error, use_provider} ->
                    { #{ status => error, error => use_provider }, Context };
                {error, Reason} ->
                    ?LOG_WARNING(#{
                        in => zotonic_mod_authentication,
                        text => <<"Password change request with password mismatch">>,
                        audit => auth,
                        result => error,
                        reason => Reason,
                        user_id => UserId,
                        username => Username
                    }),
                    { #{ status => error, error => pw }, Context }
            end;
        {error, Reason} ->
            { #{ status => error, error => Reason }, Context }
    end.

%% @doc Reset the password for a user, using the mailed reset secret and (optional) 2FA code.
-spec reset(Payload, Context) -> {Status, Context1} when
    Payload :: map(),
    Context :: z:context(),
    Status :: map(),
    Context1 :: z:context().
reset(#{
        <<"secret">> := Secret,
        <<"username">> := Username,
        <<"password">> := NewPassword,
        <<"passcode">> := Passcode
    } = Payload, Context) when is_binary(Secret), is_binary(Username), is_binary(NewPassword), is_binary(Passcode) ->
    case m_authentication:acceptable_password(NewPassword, Context) of
        ok ->
            case auth_precheck(Username, Context) of
                ok ->
                    case recover(Secret, Username, NewPassword, Payload, Context) of
                        {ok, UserId, Generation} ->
                            z_notifier:notify_sync({auth_recovered, UserId, password}, Context),
                            logon_1({ok, UserId}, Payload, #{}, z_auth_generation:bind(Generation, Context));
                        {error, Reason} ->
                            { #{ status => error, error => Reason }, Context }
                    end;
                {error, ratelimit} ->
                    { #{ status => error, error => ratelimit }, Context };
                _ ->
                    { #{ status => error, error => error }, Context }
            end;
        {error, Reason} ->
            { #{ status => error, error => Reason }, Context }
    end;
reset(_Payload, Context) ->
    { #{
        status => error,
        error => args,
        message => <<"Missing one of: secret, username, password, passcode">>
    }, Context }.


%% Hold the reminder and its authorizing identity through the password
%% write, cookie rotation and reminder deletion. Failed checks roll back,
%% so a second-factor retry can still use the same link.
recover(Secret, Username, Password, Payload, Context) ->
    Result = z_db:transaction(fun(Ctx) ->
        case m_authentication:get_by_reminder_secret(Secret, Ctx) of
            {ok, UserId} ->
                case z_db:q_row(
                    "select i.key, r.is_published from identity i join rsc r on r.id=i.rsc_id
                     where i.type='username_pw' and i.rsc_id=$1 for update of i", [UserId], Ctx)
                of
                    {Username, true} ->
                        case reset_1(UserId, Username, Password, Payload, Ctx) of
                            ok -> {ok, UserId, z_auth_generation:clock(Ctx)};
                            {error, Reason} -> {rollback, {reset, Reason}}
                        end;
                    {Username, false} -> {error, user_not_enabled};
                    _ -> {error, unknown_code}
                end;
            undefined -> {error, unknown_code}
        end
    end, Context),
    case Result of
        {rollback, {reset, Reason}} -> {error, Reason};
        {rollback, _} -> {error, error};
        Other -> Other
    end.

change_password(Status, UserId, Username, Password, Payload, Generation, Context) ->
    case z_db:transaction(fun(Ctx) ->
        maybe
            ok ?= z_auth_generation:guard(UserId, Generation, Ctx),
            %% The normal password check already consumed the second
            %% factor. An expired identity stops before that postcheck.
            ok ?= case Status of
                ok -> store_password(UserId, Username, Password, Ctx);
                expired -> reset_1(UserId, Username, Password, Payload, Ctx)
            end,
            {ok, z_auth_generation:clock(Ctx)}
        else
            {error, Reason} -> {rollback, {reset, Reason}}
        end
    end, Context) of
        {rollback, {reset, Reason}} -> {error, Reason};
        {rollback, _} -> {error, error};
        Result -> Result
    end.

reset_1(UserId, Username, Password, Payload, Context) ->
    case auth_postcheck(UserId, Payload, Context) of
        ok ->
            store_password(UserId, Username, Password, Context);
        {error, need_passcode} = Error ->
            Error;
        {error, set_passcode} = Error ->
            Error;
        {error, set_passcode_error} = Error ->
            Error;
        {error, passcode} ->
            z_notifier:notify_sync(
                #auth_checked{
                    id = UserId,
                    username = Username,
                    is_accepted = false
                },
                Context),
            {error, passcode};
        {error, user_external} = Error ->
            Error;
        {error, user_not_enabled} = Error ->
            Error;
        _Error ->
            {error, error}
    end.

store_password(UserId, Username, Password, Context) ->
    case m_identity:set_username_pw(UserId, Username, Password, z_acl:sudo(Context)) of
        ok ->
            delete_reminder_secret(UserId, z_acl:logon(UserId, Context)),
            ok;
        {error, password_match} -> {error, password_change_match};
        {error, _} -> {error, error}
    end.

%% @doc Return information about the current user and request language/timezone
-spec status(Payload, Context) -> {Status, Context1} when
    Payload :: map(),
    Context :: z:context(),
    Status :: map(),
    Context1 :: z:context().
status(Payload, Context) ->
    Context1 = z_authentication_tokens:ensure_auth_cookie(Context),
    z_auth:publish_user_session(Context1),
    return_status(Payload, Context1).

return_status(Payload, Context) ->
    Context1 = z_notifier:foldl(
        #request_context{
            phase = auth_status,
            document = maps:get(<<"document">>, Payload, #{})
        },
        Context,
        Context),
    Status = #{
        status => ok,
        is_authenticated => z_auth:is_auth(Context1),
        user_id => z_acl:user(Context1),
        username => m_identity:get_username(Context1),
        preferences => #{
            language => z_context:language(Context1),
            languages => z_context:languages(Context1),
            timezone => z_context:tz(Context1)
        },
        options => z_context:get(auth_options, Context1, #{}),
        url => maps:get(<<"url">>, Payload, undefined)
    },
    Status1 = case z_auth:is_auth(Context1) of
        true ->
            Status#{ expires => z_context:get(auth_expires, Context1) };
        false ->
            Status
    end,
    { Status1, Context1 }.

-spec check_reminder_secret( map(), z:context() ) -> map().
check_reminder_secret(#{ <<"secret">> := Secret, <<"username">> := Username }, Context) when is_binary(Secret), is_binary(Username) ->
    case z_notifier:first( #auth_reset{ username = Username }, Context ) of
        Ok when Ok =:= undefined; Ok =:= ok ->
            case m_authentication:get_by_reminder_secret(Secret, Context) of
                {ok, UserId} ->
                    case m_identity:get_username(UserId, Context) of
                        FoundUsername when FoundUsername =:= Username ->
                            NeedPasscode = case auth_postcheck(UserId, #{}, Context) of
                                {error, need_passcode} -> true;
                                _ -> false
                            end,
                            #{
                                status => ok,
                                user_id => UserId,
                                username => FoundUsername,
                                need_passcode => NeedPasscode
                            };
                        OtherUsername ->
                            ?LOG_ERROR(#{
                                text => <<"Password reset with username mismatch">>,
                                in => zotonic_mod_authentication,
                                audit => auth,
                                result => error,
                                reason => username_mismatch,
                                username_given => Username,
                                username => OtherUsername,
                                user_id => UserId
                            }),
                            #{
                                status => error,
                                error => unknown_code
                            }
                    end;
                undefined ->
                    #{
                        status => error,
                        error => unknown_code
                    }
            end;
        {error, Reason} ->
            #{
                status => error,
                error => Reason
            }
    end;
check_reminder_secret(_Payload, _Context) ->
    #{
        status => error,
        error => args,
        message => <<"Missing username and/or secret">>
    }.
%% @doc Delete the reminder secret of the user
delete_reminder_secret(Id, Context) ->
    m_identity:delete_by_type(Id, logon_reminder_secret, Context).


auth_precheck(Username, Context) when is_binary(Username) ->
    case z_notifier:first(#auth_precheck{ username = Username }, Context) of
        undefined -> ok;
        ok -> ok;
        Error -> Error
    end.

auth_postcheck(UserId, QueryArgs, Context) when is_map(QueryArgs) ->
    case z_notifier:first(#auth_postcheck{ id = UserId, query_args = QueryArgs }, Context) of
        undefined -> ok;
        ok -> ok;
        Error -> Error
    end.
