%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2017-2026 Marc Worrell
%% @doc Model for mod_admin_identity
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

-module(m_admin_identity).
-moduledoc(#{
    zotonic_keywords => ["reference", "site_administrator", "model", "identity_and_accounts", "identifier"]
}).
-moduledoc("
Model for admin identity configuration values, including password policy regex and default category/content-group for new users.

The Erlang helper `send_welcome/2` resends account details without modifying
credentials. It requires identity-administration permission and an editable
resource, rejects read-only contexts and the built-in administrator, and requires
a saved username and email address.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/can_view_account/+id` | Account owner, ACL admin or identity manager with edit access. |
| `get` | `/can_manage_identities/+id` | Writable ACL administrator with edit access. Only user 1 can manage their own built-in account. |
| `get` | `/connections/+id` | External service labels for the owner and ACL administrators. |
| `get` | `/service_types` | External identity types supported by the account page. |
| `get` | `/password_regex/...` | Return `mod_admin_identity.password_regex` used to validate admin-set passwords. |
| `get` | `/new_user_category/...` | Return default category for newly created users from `mod_admin_identity.new_user_category` (fallback: `person`). |
| `get` | `/new_user_contentgroup/...` | Return default content group for newly created users from `mod_admin_identity.new_user_contentgroup` (fallback: `default_content_group`). |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").

-behaviour (zotonic_model).

-export([
    m_get/3,
    disconnect/3,
    delete_identity/3,
    save_preferences/4,
    prefer_email/3,
    send_welcome/2
]).

-include_lib("kernel/include/logger.hrl").

-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([ <<"can_view_account">>, Rsc | Rest ], _Msg, Context) ->
    Id = m_rsc:rid(Rsc, Context),
    Allowed = is_integer(Id) andalso (
        Id =:= z_acl:user(Context)
        orelse z_acl:is_admin(Context)
        orelse (z_acl:is_allowed(use, mod_admin_identity, Context) andalso z_acl:rsc_editable(Id, Context))),
    {ok, {Allowed, Rest}};
m_get([ <<"can_manage_identities">>, Rsc | Rest ], _Msg, Context) ->
    {ok, {can_manage_identities(m_rsc:rid(Rsc, Context), Context), Rest}};
m_get([ <<"service_types">> | Rest ], _Msg, _Context) ->
    {ok, {service_types(), Rest}};
m_get([ <<"connections">>, Rsc | Rest ], _Msg, Context) ->
    User = m_rsc:rid(Rsc, Context),
    case is_integer(User) andalso (User =:= z_acl:user(Context) orelse z_acl:is_admin(Context)) of
        true ->
            Rows = z_db:q("select id, type, split_part(key, ':', 1)
                           from identity where rsc_id=$1 and type = any($2) order by type, id",
                          [User, service_types()], Context),
            {ok, {[#{id => Id, name => service_name(Type, Key)} || {Id, Type, Key} <- Rows], Rest}};
        false ->
            {error, eacces}
    end;
m_get([ <<"password_regex">> | Rest ], _Msg, Context) ->
    {ok, {m_config:get_value(mod_admin_identity, password_regex, Context), Rest}};
m_get([ <<"new_user_category">> | Rest ], _Msg, Context) ->
    Cat = case m_config:get_value(mod_admin_identity, new_user_category, Context) of
        undefined -> person;
        <<>> -> person;
        C -> C
    end,
    {ok, {Cat, Rest}};
m_get([ <<"new_user_contentgroup">> | Rest ], _Msg, Context) ->
    CG = case m_config:get_value(mod_admin_identity, new_user_contentgroup, Context) of
        undefined -> default_content_group;
        <<>> -> default_content_group;
        C -> C
    end,
    {ok, {CG, Rest}};
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.


service_types() ->
    [<<"mod_oauth2">>, <<"microsoft">>, <<"facebook">>, <<"linkedin">>].

service_name(<<"mod_oauth2">>, Consumer) -> Consumer;
service_name(<<"microsoft">>, _) -> <<"Microsoft">>;
service_name(<<"facebook">>, _) -> <<"Facebook">>;
service_name(<<"linkedin">>, _) -> <<"LinkedIn">>.

%% @doc Accept only a verified address already attached to this resource.
-spec prefer_email(integer(), integer(), z:context()) -> ok | {error, term()}.
prefer_email(User, Identity, Context) ->
    case not z_acl:is_read_only(Context) andalso z_acl:rsc_editable(User, Context) of
        true ->
            z_db:transaction(fun(Ctx) ->
                z_db:q1("select id from rsc where id=$1 for no key update", [User], Ctx),
                case z_db:q1("select key from identity where id=$1 and rsc_id=$2
                              and type='email' and is_verified for update", [Identity, User], Ctx) of
                    undefined -> {error, eacces};
                    Email ->
                        {ok, User} = m_rsc:update(User, #{email => Email}, Ctx),
                        ok
                end
            end, Context);
        false ->
            {error, eacces}
    end.

%% Missing controls must leave the saved value intact, e.g. when a module is disabled.
-spec save_preferences(integer(), binary() | undefined, binary() | undefined, z:context()) ->
    ok | {error, term()}.
save_preferences(User, Language, Timezone, Context) ->
    case z_auth:is_auth(Context) andalso not z_acl:is_read_only(Context)
            andalso (User =:= z_acl:user(Context) orelse z_acl:is_admin(Context)
                     orelse z_acl:is_allowed(use, mod_admin_identity, Context))
            andalso z_acl:rsc_editable(User, Context) andalso m_identity:is_user(User, Context) of
        false -> {error, eacces};
        true ->
            case valid_language(Language, Context) andalso valid_timezone(Timezone, Context) of
                true ->
                    Props = maps:filter(fun(_, V) -> V =/= undefined end,
                                        #{pref_language => Language, pref_tz => Timezone}),
                    case m_rsc:update(User, Props, Context) of
                        {ok, _} -> ok;
                        {error, _} = Error -> Error
                    end;
                false -> {error, invalid_preference}
            end
    end.

valid_language(undefined, _) -> true;
valid_language(Lang, Context) ->
    is_binary(Lang) andalso z_module_manager:active(mod_translation, Context)
    andalso (Lang =:= <<>> orelse z_language:is_language_enabled(Lang, Context)).

valid_timezone(undefined, _) -> true;
valid_timezone(Tz, Context) ->
    is_binary(Tz) andalso z_module_manager:active(mod_l10n, Context)
    andalso (Tz =:= <<>> orelse m_l10n:is_timezone(Tz)).

%% The sign-in tab only accepts OAuth identities. The admin identities tab
%% can remove individual rows, except credentials with dedicated recovery flows.
-spec disconnect(integer(), integer(), z:context()) -> ok | {error, term()}.
disconnect(User, Identity, Context) ->
    remove_identity(User, Identity, disconnect, Context).

-spec delete_identity(integer(), integer(), z:context()) -> ok | {error, term()}.
delete_identity(User, Identity, Context) ->
    remove_identity(User, Identity, delete, Context).

can_manage_identities(User, Context) ->
    is_integer(User) andalso User > 0
        andalso (User =/= 1 orelse (z_acl:user(Context) =:= 1 andalso z_acl:sudo_user(Context) =:= 1))
        andalso z_acl:is_admin(Context)
        andalso not z_acl:is_read_only(Context)
        andalso z_acl:rsc_editable(User, Context).

remove_identity(User, Identity, Action, Context) when is_integer(Identity) ->
    case can_manage_identities(User, Context) of
        true ->
            z_db:transaction(fun(Ctx) ->
                z_db:q1("select id from rsc where id=$1 for no key update", [User], Ctx),
                Type = z_db:q1("select type from identity where id=$1 and rsc_id=$2 for update",
                               [Identity, User], Ctx),
                case can_remove(Action, Type) andalso m_identity:is_user(User, Ctx) of
                    true ->
                        {ok, 1} = m_identity:delete(Identity, Ctx),
                        ok = z_auth_generation:invalidate(User, Ctx);
                    false ->
                        {error, eacces}
                end
            end, Context);
        false ->
            {error, eacces}
    end;
remove_identity(_, _, _, _) ->
    {error, eacces}.

can_remove(disconnect, Type) -> lists:member(Type, service_types());
can_remove(delete, undefined) -> false;
can_remove(delete, <<"username_pw">>) -> false;
can_remove(delete, <<"auth2fa_totp">>) -> false;
can_remove(delete, _) -> true.


%% @doc Resend account details without changing the saved username or password.
%% Only identity administrators with write access to the resource may send mail.
-spec send_welcome(Id, Context) -> Result when
    Id :: m_rsc:resource(),
    Context :: z:context(),
    Result :: {ok, binary()} | {error, term()}.
send_welcome(Id, Context) ->
    RscId = m_rsc:rid(Id, Context),
    case is_integer(RscId)
        andalso RscId =/= 1
        andalso not z_acl:is_read_only(Context)
        andalso z_acl:is_allowed(use, mod_admin_identity, Context)
        andalso m_rsc:is_editable(RscId, Context)
    of
        false -> {error, eacces};
        true ->
            case {m_identity:get_username(RscId, Context), m_rsc:p(RscId, email_raw, Context)} of
                {undefined, _} -> {error, no_username};
                {<<>>, _} -> {error, no_username};
                {_, undefined} -> {error, no_email};
                {_, <<>>} -> {error, no_email};
                {Username, Email} ->
                    Vars = [{id, RscId}, {username, Username}],
                    z_email:send_render(Email, "email_admin_new_user.tpl", Vars, Context)
            end
    end.
