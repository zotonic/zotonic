%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2019-2026 Marc Worrell
%% @doc Add 2FA TOTP authentication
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

-module(mod_auth2fa).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "site_administrator", "module", "two_factor_authentication", "authentication", "security", "authenticate"
    ]
}).
-moduledoc("
Two-factor authentication module adding TOTP setup, verification flows, and related auth checks.

An identity administrator with edit permission can remove another user's
TOTP after confirming the target and entering their own password and any
required passcode. This closes the target's sessions. Remembered sessions
and administrators who have switched back to their own account can use
this dialog. Each removal requires a new confirmation.


Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_admin_menu`: Add admin menu for external services using `m_auth2fa:is_totp_enabled`.
- `observe_auth_postcheck`: Check the 2FA code, called after password check passed using `m_auth2fa:is_totp_enabled`.

Delegate callbacks:

- `event/2` with `postback` messages: `auth2fa_remove_confirm`, `auth2fa_ug`, `dialog_2fa`, `request_2fa`.
- `event/2` with `submit` messages: `auth2fa_remove`, `auth2fa_set`.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Two-Factor authentication").
-mod_description("Add two-factor authentication using TOTP").
-mod_prio(400).
-mod_depends([authentication, server_storage]).
-mod_config([
        #{
            key => mode,
            type => integer,
            default => 0,
            description => "How often we ask for setting the 2FA code. 0 = never, 1 = once after logon, 2 = every page, 3 = force on logon"
        }
    ]).

-export([
    event/2,
    observe_admin_menu/3,
    observe_auth_postcheck/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").

%% @doc Change the 2FA setting for the user group
event(#postback{ message={auth2fa_ug, Args} }, Context) ->
    {id, Id} = proplists:lookup(id, Args),
    case z_acl:is_allowed(use, mod_admin_config, Context)
        andalso z_acl:rsc_editable(Id, Context)
    of
        true ->
            TV = z_convert:to_binary( z_context:get_q(<<"triggervalue">>, Context) ),
            {ok, _} = m_rsc:update(Id, #{ <<"acl_2fa">> => TV }, Context),
            z_render:growl(?__("Changed the 2FA setting.", Context), Context);
        false ->
            z_render:growl(?__("Sorry, you are not allowed to change the 2FA settings.", Context), Context)
    end;
event(#postback{ message={auth2fa_remove_confirm, Args} }, Context) ->
    {id, Id} = proplists:lookup(id, Args),
    UserId = z_acl:user(Context),
    case m_auth2fa:is_allowed_reset(Id, Context) of
        true when Id =:= 1, UserId =/= 1 ->
            z_render:growl(?__("Only the admin can change the two-factor authentication of the admin.", Context), Context);
        true ->
            z_render:dialog(
                ?__("Remove two-factor authentication", Context),
                "_dialog_auth2fa_remove.tpl",
                [ {id, Id}, {refresh, proplists:get_value(refresh, Args)} ],
                Context);
        false ->
            z_render:growl(?__("Sorry, you are not allowed to remove the 2FA.", Context), Context)
    end;
event(#submit{ message={auth2fa_remove, Args} }, Context) ->
    {id, Id} = proplists:lookup(id, Args),
    UserId = z_acl:user(Context),
    case is_integer(UserId) andalso m_auth2fa:is_allowed_reset(Id, Context) of
        true ->
            case confirm_removal(Id, UserId, Context) of
                true ->
                    ok = m_auth2fa:remove_totp(Id, Context),
                    % Refresh the initiating live control even if the MQTT
                    % notification arrived before the transaction committed.
                    Closed = z_render:dialog_close(Context),
                    case proplists:get_value(refresh, Args) of
                        undefined -> Closed;
                        Target ->
                            z_render:update(Target, #render{
                                template = "_auth2fa_user_actions.tpl",
                                vars = [{id, Id}, {target, Target}]
                            }, Closed)
                    end;
                false ->
                    z_render:wire(proplists:get_all_values(onerror, Args), Context)
            end;
        false ->
            z_render:growl(?__("Sorry, you are not allowed to remove the 2FA.", Context), Context)
    end;
event(#postback{ message={request_2fa, _Args} }, Context) ->
    case z_auth:is_auth(Context) of
        true ->
            UserId = z_acl:user(Context),
            case m_auth2fa:is_totp_enabled(UserId, Context) of
                true ->
                    Context;
                false ->
                    m_auth2fa:set_totp_requested(Context),
                    {ok, {ImageUrl, PassCode}} = m_auth2fa:new_totp_image_url(Context),
                    Vars = [
                        {backdrop, static},
                        {passcode, PassCode},
                        {image_url, ImageUrl}
                    ],
                    z_render:dialog(
                        ?__("Add two-factor authentication", Context),
                        "_dialog_auth2fa_passcode.tpl",
                        Vars,
                        Context)
            end;
        false ->
            Context
    end;
event(#submit{ message={auth2fa_set, Args} }, Context) ->
    {id, Id} = proplists:lookup(id, Args),
    {secret, Secret} = proplists:lookup(secret, Args),
    UserId = z_acl:user(Context),
    if
        Id =:= UserId ->
            Secret1 = z_auth2fa_base32:decode(Secret),
            Code = z_context:get_q(<<"passcode">>, Context),
            case m_auth2fa:enroll(UserId, Secret1, Code, Context) of
                ok ->
                    Context1 = z_render:dialog_close(Context),
                    z_render:wire({alert, [
                        {title, ?__("Success", Context1)},
                        {text, ?__("Two-factor authentication has been enabled for your account.", Context1)}
                    ]}, Context1);
                {error, _} ->
                    z_render:wire(proplists:get_all_values(onerror, Args), Context)
            end;
        true ->
            z_render:growl(?__("Sorry, you are not allowed to set the 2FA.", Context), Context)
    end;
event(#postback{ message={dialog_2fa, _Args} }, Context) ->
    case z_acl:user(Context) of
        undefined ->
            Context;
        _UserId ->
            {ok, {ImageUrl, PassCode}} = m_auth2fa:new_totp_image_url(Context),
            Vars = [
                {backdrop, static},
                {passcode, PassCode},
                {image_url, ImageUrl}
            ],
            z_render:dialog(
                ?__("Add two-factor authentication", Context),
                "_dialog_auth2fa_passcode.tpl",
                Vars,
                Context)
    end.


%% @doc Add admin menu for external services.
observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
     #menu_item{id = admin_auth2fa_config,
                parent = admin_authentication_group,
                label = ?__("Two-factor authentication", Context),
                url = {admin_auth2fa_config},
                visiblecheck = {acl, use, mod_admin_config}}

     | Acc ].

%% Owners prove possession of their own factor. For another account,
%% authenticate the actor using only their own login and second factor.
confirm_removal(Id, Id, Context) ->
    Code = z_convert:to_binary(z_context:get_q(<<"passcode">>, Context)),
    m_auth2fa:is_valid_totp(Id, Code, Context);
confirm_removal(Target, _, Context) ->
    Request = #{<<"password">> => z_context:get_q(<<"password">>, Context),
                <<"passcode">> => z_context:get_q(<<"passcode">>, Context, <<>>)},
    z_context:get_q(<<"confirm_removal">>, Context) =:= <<"1">>
        andalso m_authentication:confirm_admin_recovery(Target, Request, Context) =:= ok.

%% @doc Check the 2FA code, called after password check passed.
observe_auth_postcheck(#auth_postcheck{service = username_pw, service_props = #{second_factor := passkey}}, _) ->
    % Set only by the server after verifying both factors. Never trust query_args.
    undefined;
observe_auth_postcheck(#auth_postcheck{ service = Service, id = UserId, query_args = QueryArgs }, Context) ->
    case m_auth2fa:is_totp_enabled(UserId, Context) of
        true ->
            case z_string:trim( z_convert:to_binary( maps:get(<<"passcode">>, QueryArgs, <<>>) ) ) of
                <<>> ->
                    {error, need_passcode};
                PassCode ->
                    case m_auth2fa:is_valid_totp(UserId, PassCode, Context) of
                        true -> undefined;
                        false -> {error, passcode}
                    end
            end;
        false when Service =:= passkey; Service =:= username_pw ->
            case mode(UserId, Context) of
                3 -> enroll(Service, UserId, QueryArgs, Context);
                _ -> undefined
            end;
        false ->
            undefined
    end.

enroll(passkey, User, #{<<"enrollment">> := Token, <<"passcode">> := Code}, Context)
        when is_binary(Token), byte_size(Token) =< 1024 ->
    try
        {ok, Sid} = z_context:session_id(Context),
        Binding = crypto:hash(sha256, Sid),
        {ok, {passkey_totp, User, Binding, Generation, Secret}} = z_crypto:decode_value_expire(Token, Context),
        {Generation, Secret}
    of
        {Gen, Key} ->
            finish_enrollment(User, Key, Code, z_auth_generation:bind(Gen, Context))
    catch _:_ -> {error, set_passcode_error}
    end;
enroll(username_pw, User, #{<<"code-new">> := Encoded, <<"test_passcode">> := Code}, Context)
        when byte_size(Encoded) =:= 32 ->
    try z_auth2fa_base32:decode(Encoded) of
        Secret -> finish_enrollment(User, Secret, Code, Context)
    catch _:_ -> {error, set_passcode_error}
    end;
enroll(_, _, _, _) ->
    {error, set_passcode}.

finish_enrollment(User, Secret, Code, Context) ->
    case m_auth2fa:enroll(User, Secret, Code, Context) of
        ok -> undefined;
        {error, _} -> {error, set_passcode_error}
    end.

mode(UserId, Context) ->
    case z_convert:to_integer(m_config:get_value(mod_auth2fa, mode, Context)) of
        3 -> 3;
        _ -> m_auth2fa:user_mode(z_acl:logon(UserId, Context))
    end.
