%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2025 Marc Worrell
%% @doc Identity administration.  Adds overview of users to the admin and enables to add passwords on the edit page.
%% @end

%% Copyright 2009-2025 Marc Worrell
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

-module(mod_admin_identity).
-moduledoc(#{
    zotonic_keywords => ["reference", "site_administrator", "module", "identity_and_accounts", "authentication", "edit"]
}).
-moduledoc("
Provides identity management in the admin - for example the storage of usernames and passwords.

It provides a user interface where you can create new users for the admin system. There is also an option to send these
new users an e-mail with their password.



Create new users
----------------

See the [User management](/id/doc_userguide_user_management#guide-user-management) chapter in the User Guide for more
information about the user management interface.



### Configure new user category

To configure the category that new users will be placed in, set the `mod_admin_identity.new_user_category` configuration
parameter to that category’s unique name.



Password Complexity Rules
-------------------------

By default Zotonic only enforces that your password is not blank. However, if you, your clients or your business require
the enforcement of Password Complexity Rules Zotonic provides it.



### Configuring Password Rules

After logging into the administration interface of your site, go to the Config section and click Make a new config
setting. In the dialog box, enter `mod_admin_identity` for Module, `password_regex` for Key and your password rule
regular expression for Value.

After saving, your password complexity rule will now be enforced on all future password changes.



### Advice on Building a Password Regular Expression

A typical password_regex should start with ^.\\* and end with .\\*$. This allows everything by default and allows you
to assert typical password rules like:

*   must be at least 8 characters long (?=.{8,})
*   must have at least one number (?=.\\*[0-9])
*   must have at least one lower-case letter (?=.\\*[a-z])
*   must have at least one upper-case letter (?=.\\*[A-Z])
*   must have at least one special character (?=.\\*[@#$%^&+=])

Putting those rules all together gives the following password_regex:


```none
^.*(?=.{8,})(?=.*[0-9])(?=.*[a-z])(?=.*[A-Z])(?=.*[@#$%^&+=]).*$
```

To understand the mechanics behind this regular expression see [Password validation with regular expressions](http://www.zorched.net/2009/05/08/password-strength-validation-with-regular-expressions/).



### Migrating from an older password hashing scheme

When you migrate a legacy system to Zotonic, you might not want your users to re-enter their password before they can
log in again.

By implementing the `identity_password_match` notification, you can have your legacy passwords stored in a custom hashed
format, and notify the system that it needs to re-hash the password to the Zotonic-native format. The notification has
the following fields:


```none
-record(identity_password_match, {rsc_id, password, hash}).
```

Your migration script might have set the `username_pw` identity with a marker tuple which contains a password in MD5 format:


```erlang
m_identity:set_by_type(AccountId, username_pw, Email, {hash, md5, MD5Password}, Context),
```

Now, in Zotonic when you want users to log on using this MD5 stored password, you implement `identity_password_match`
and do the md5 check like this:


```erlang
observe_identity_password_match(#identity_password_match{password=Password, hash={hash, md5, Hash}}, _Context) ->
  case binary_to_list(erlang:md5(Password)) =:= z_utils:hex_decode(Hash) of
      true ->
          {ok, rehash};
      false ->
          {error, password}
  end;
observe_identity_password_match(#identity_password_match{}, _Context) ->
  undefined. %% fall through
```

This checks the password against the old MD5 format. The `{ok,
rehash}` return value indicates that the user’s password hash will be updated by Zotonic, and as such, this method is
only called once per user, as the next time the password is stored using Zotonic’s internal hashing scheme.

Account pages
-------------

The `admin_user_account` dispatch rule takes a resource `id`. An optional
`tab` query parameter selects the initial pane. Sessions are visible to the
owner and ACL administrators. Only ACL administrators can inspect all identity
records. The identities tab hides secret identifiers. Deleting an identity
from this tab or disconnecting an OAuth service signs the user out. Username
and authenticator removal use their dedicated confirmation and recovery flows.
Only the built-in administrator signed in directly can manage identities on
account 1. Its configured username cannot be deleted.

The overview uses the enabled site languages and the time zones supplied by
`mod_l10n`. The email table includes delivery health from `mod_email_status`
and a recipient-filtered email log link for users with access to `mod_logging`.

### Site templates

A site can reuse the account body in a template extending its own base. Use
an authenticated, uncached route, pass the current user as the target and
provide links to the same page with the appropriate tab selected.

```django
{% include \"_account.tpl\" id=m.acl.user tab=q.tab is_site_account
    overview_url={my_account}|url security_url={my_account tab=\"security\"}|url
    sessions_url={my_account tab=\"sessions\"}|url %}
```

### Adding an account tab

An active module can add a tab by providing `priv/templates/_account_tab.tpl`.
The following example adds an administrator-only orders tab.

```django
{% if m.acl.is_admin and not is_site_account %}
    {% include \"_account_tab_item.tpl\" name=\"orders\" label=_\"Orders\"
        panel_template=\"_account_orders.tpl\" %}
{% endif %}
```

Put the content in `_account_orders.tpl`. It receives the account resource
`id`. Choose a unique, URL-safe name using lowercase letters, digits and
hyphens. The built-in names are `overview`, `security`, `sessions` and
`identities`. Use a literal template name. The URL selects a declared tab
and never supplies a template path. Link directly with
`{% url admin_user_account id=id tab=\"orders\" %}`.

The admin renders the selected pane on the first request. Other panes load
on first selection and stay mounted until navigation or reload. Switching tabs
leaves the URL and browser history unchanged. The hook runs
for navigation, pane placeholders and lazy requests. Keep it cheap, put data
lookups in the content template, and check authorization in the hook, data
model and action handlers. The lazy request also checks the viewer and account.

Site pages use ordinary links so the site can choose its own JavaScript.
Pass `tab_url` to the helper for a site-specific URL and select the name via
`tab` on that page. For example, the user groups module accepts `access_url`
and uses `tab=\"access\"`.

The site flag omits admin identity management. Override `_account_overview.tpl`
to change the layout. Modules can contribute `_account_summary_extra.tpl`,
`_account_credentials_extra.tpl`, `_account_security_extra.tpl` and `_account_overview_extra.tpl`. Each receives
`id`. Provider-specific admin actions belong in `_admin_account_identity_actions.tpl`
with `id` and the filtered `identity` record. Recheck permissions in each handler.

User search
-----------

The `users` search matches resource text and, for callers with `use mod_admin_identity`
permission, case-insensitive username substrings. Username matching treats `%` and `_`
as literal characters and returns each resource only once.

The optional `sort` argument accepts `title`, `created`, or `modified`, with a leading
`-` for descending order. An omitted or unrecognized sort retains the default order.

The optional `user_group` argument filters assigned groups, including the default
Members membership and the administrator’s Managers membership. It requires
`use mod_admin_identity` permission and a visible user-group resource. Inherited
permissions and dynamic site-specific memberships are not included.

Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_admin_menu`: Add identity and account-management entries to the admin menu.
- `observe_identity_password_match`: Validate legacy admin-password hashes during password checks.
- `observe_identity_verified`: Mark matching identities as verified after successful confirmation flows.
- `observe_rsc_update`: Apply admin identity updates from posted form values to resource-linked identities.
- `observe_search_query`: Add identity-based search query clauses for admin user lookups.

Delegate callbacks:

- `event/2` with the `account_preferences` submit message saves language and timezone.
- `event/2` with `postback` messages: `account_disconnect`, `account_delete_identity`, `identity_add`, `identity_delete`, `identity_delete_confirm`, `identity_verify`, `identity_verify_check`, `identity_verify_confirm`, `identity_verify_preferred`.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Admin identity/user supports").
-mod_description("Adds support for handling and verification of user identities.").
-mod_depends([admin]).
-mod_provides([]).
-mod_config([
        #{
            key => password_regex,
            type => string,
            default => "",
            description => "The regular expression that is used to validate passwords."
        },
        #{
            key => new_user_category,
            type => string,
            default => "person",
            description => "The category that is assigned to new users."
        },
        #{
            key => new_user_contentgroup,
            type => string,
            default => "default_content_group",
            description => "The content group that is assigned to new users."
        }
    ]).


%% interface functions
-export([
    observe_identity_verified/2,
    observe_identity_password_match/2,
    observe_rsc_update/3,
    observe_search_query/2,
    observe_admin_menu/3,
    event/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").


observe_identity_verified(#identity_verified{user_id=RscId, type=Type, key=Key}, Context) ->
    m_identity:set_verified(RscId, Type, Key, Context).


observe_identity_password_match(#identity_password_match{password=Password, hash=Hash}, _Context) ->
    case m_identity:hash_is_equal(Password, Hash) of
        true ->
            case m_identity:needs_rehash(Hash) of
                true ->
                    {ok, rehash};
                false ->
                    ok
            end;
        false ->
            {error, password}
    end.


observe_rsc_update(#rsc_update{action=Action, id=RscId, props=Pre}, {ok, Post}, Context)
    when Action =:= insert; Action =:= update ->
    case z_context:get(is_m_identity_update, Context) of
        true ->
            {ok, Post};
        _false ->
            case {maps:get(<<"email">>, Pre, undefined), maps:get(<<"email">>, Post, undefined)} of
                {A, A} -> {ok, Post};
                {_Old, undefined} -> {ok, Post};
                {_Old, <<>>} -> {ok, Post};
                {_Old, New} ->
                    case is_email_identity_category(Pre, Post, Context) of
                        true ->
                            NewRaw = z_html:unescape(New),
                            ensure(RscId, email, NewRaw, Context);
                        false ->
                            ok
                    end,
                    {ok, Post}
            end
    end;
observe_rsc_update(#rsc_update{}, Acc, _Context) ->
    Acc.


observe_search_query(#search_query{ search = Req, offsetlimit = OffsetLimit }, Context) ->
    search(Req, OffsetLimit, Context).

observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
     #menu_item{id=admin_user,
                parent=admin_authentication_group,
                label=?__("Users", Context),
                url={admin_user},
                visiblecheck={acl, use, mod_admin_identity}}

     |Acc].


event(#submit{message={account_preferences, Args}}, Context) ->
    User = proplists:get_value(id, Args),
    Lang = z_context:get_q(<<"pref_language">>, Context),
    Tz = z_context:get_q(<<"pref_tz">>, Context),
    case m_admin_identity:save_preferences(User, Lang, Tz, Context) of
        ok -> z_render:growl(?__("Preferences saved.", Context), Context);
        _ -> z_render:growl_error(?__("Could not save preferences.", Context), Context)
    end;
event(#postback{message={account_delete_identity, Args}}, Context) ->
    User = proplists:get_value(id, Args),
    Identity = proplists:get_value(idn_id, Args),
    case m_admin_identity:delete_identity(User, Identity, Context) of
        ok -> z_render:wire({reload, [{tab, <<"identities">>}]}, Context);
        _ -> z_render:growl_error(?__("Could not delete this identity.", Context), Context)
    end;
event(#postback{message={account_disconnect, Args}}, Context) ->
    User = proplists:get_value(id, Args),
    Identity = proplists:get_value(idn_id, Args),
    case m_admin_identity:disconnect(User, Identity, Context) of
        ok -> z_render:wire({reload, [{tab, <<"security">>}]}, Context);
        _ -> z_render:growl_error(?__("Could not disconnect this identity.", Context), Context)
    end;
event(#postback{message={identity_verify_confirm, Args}}, Context) ->
    {idn_id, IdnId} = proplists:lookup(idn_id, Args),
    case editable_email(proplists:get_value(id, Args), IdnId, Context) of
        undefined ->
            z_render:growl_error(?__("Could not find this email address.", Context), Context);
        Idn ->
            z_render:wire({confirm, [
                            {text, [
                                    ?__("This will send a verification e-mail to ", Context),
                                    z_html:escape(proplists:get_value(key, Idn)), $.
                                ]},
                            {ok, ?__("Send", Context)},
                            {action, {postback, [
                                        {postback, {identity_verify, Args}},
                                        {delegate, ?MODULE}
                                    ]}}
                        ]},
                        Context)
    end;
event(#postback{message={identity_verify, Args}}, Context) ->
    {id, RscId} = proplists:lookup(id, Args),
    case proplists:lookup(idn_id, Args) of
        {idn_id, IdnId} ->
            case send_verification(RscId, IdnId, Context) of
                ok ->
                    z_render:growl(?__("Sent verification e-mail.", Context), Context);
                {error, enoent} ->
                    z_render:growl_error("Sorry, can not find this identity.", Context);
                {error, unsupported} ->
                    z_render:growl_error("Sorry, can not verify this identity.", Context)
            end;
        none ->
            case z_acl:user(Context) =:= RscId orelse z_acl:rsc_editable(RscId, Context) of
                true ->
                    case m_identity:verify_primary_email(RscId, Context) of
                        {ok, sent} ->
                            z_render:growl(?__("Sent verification e-mail.", Context), Context);
                        {ok, verified} ->
                            z_render:growl(?__("The e-mail address has been verified.", Context), Context);
                        {error, enoent} ->
                            z_render:growl_error("Sorry, can not find this identity.", Context);
                        {error, _} ->
                            z_render:growl_error("Sorry, can not verify this identity.", Context)
                    end;
                false ->
                    z_render:growl_error(?__("Sorry, you are not allowed to verify this email address.", Context), Context)
            end
    end;
event(#postback{message={identity_verify_check, Args}}, Context) ->
    {idn_id, IdnId} = proplists:lookup(idn_id, Args),
    {verify_key, VerifyKey} = proplists:lookup(verify_key, Args),
    Context1 = z_render:wire({hide, [{target, "verify-checking"}]}, Context),
    case verify(IdnId, VerifyKey, Context1) of
        {error, _} ->
            z_render:wire({fade_in, [{target, "verify-error"}]}, Context1);
        ok ->
            z_render:wire({fade_in, [{target, "verify-ok"}]}, Context1)
    end;
event(#postback{message={identity_verify_preferred, Args}}, Context) ->
    User = proplists:get_value(id, Args),
    Identity = proplists:get_value(idn_id, Args),
    case m_admin_identity:prefer_email(User, Identity, Context) of
        ok ->
            z_mqtt:publish([<<"model">>, <<"identity">>, <<"event">>, User, <<"email">>],
                           #{id => User, type => email}, z_acl:sudo(Context)),
            z_render:growl(?__("Primary email address changed.", Context), Context);
        _ -> z_render:growl_error(?__("Please select a verified email address.", Context), Context)
    end;

% Delete an identity
event(#postback{message={identity_delete_confirm, Args}}, Context) ->
    z_render:wire({confirm, [
                    {text, ?__("Are you sure you want to delete this entry?", Context)},
                    {ok, ?__("Delete", Context)},
                    {action, {postback, [
                                {postback, {identity_delete, Args}},
                                {delegate, ?MODULE}
                            ]}}
                ]},
                Context);
event(#postback{message={identity_delete, Args}}, Context) ->
    {id, RscId} = proplists:lookup(id, Args),
    {idn_id, IdnId} = proplists:lookup(idn_id, Args),
    {list_element, ListId} = proplists:lookup(list_element, Args),
    case editable_email(RscId, IdnId, Context) of
        undefined ->
            z_render:growl_error(?__("You are not allowed to edit identities.", Context), Context);
        _ ->
            {ok, _} = m_identity:delete(IdnId, Context),
            z_render:wire({mask, [{target, ListId}]}, Context)
    end;

% Add an identity
event(#postback{message={identity_add, Args}}, Context0) ->
    {id, RscId} = proplists:lookup(id, Args),
    Context = z_render:wire(proplists:get_all_values(on_submit, Args), Context0),
    case not z_acl:is_read_only(Context) andalso m_rsc:is_editable(RscId, Context) of
        true ->
            Type = z_convert:to_atom(proplists:get_value(type, Args, email)),
            case z_string:trim(z_context:get_q(<<"idn-key">>, Context, <<>>)) of
                <<>> ->
                    Context;
                Key ->
                    KeyNorm = m_identity:normalize_key(Type, Key),
                    case m_identity:is_valid_key(Type, KeyNorm, Context) of
                        true ->
                            case is_existing_key(RscId, Type, KeyNorm, Context) of
                                true ->
                                    ignore;
                                false ->
                                    {ok, _IdnId} = m_identity:insert(RscId, Type, KeyNorm, Context)
                            end,
                            Context;
                        false ->
                            case proplists:get_value(error_target, Args) of
                                undefined ->
                                    z_render:growl(?__("The address is invalid.", Context), Context);
                                ErrorTarget ->
                                    z_render:wire({add_class, [{target, ErrorTarget}, {class, "has-error"}]}, Context)
                            end
                    end
            end;
        false ->
            z_render:growl_error(?__("You are not allowed to edit identities.", Context), Context)
    end;

%% Log on as this user
event(#postback{message={switch_user, [{id, Id}]}}, Context) ->
    ContextSwitch = case z_context:get(auth_options, Context) of
        #{ sudo_user_id := SUid } when is_integer(SUid) ->
            z_acl:logon(SUid, Context);
        _ ->
            Context
    end,
    case z_auth:switch_user(Id, ContextSwitch) of
        ok ->
            % Changing the authenticated will force all connected pages to reload or change.
            % After this we can't send any replies any more, as the pages are disconnecting.
            Context;
        {error, eacces} ->
            z_render:growl_error(?__("You are not allowed to switch users.", Context), Context)
    end.




is_existing_key(RscId, Type, Key, Context) ->
    Existing = m_identity:get_rsc_by_type(RscId, Type, Context),
    case lists:filter(fun(Idn) -> proplists:get_value(key, Idn) == Key end, Existing) of
        [] -> false;
        _ -> true
    end.

-spec ensure( m_rsc:resource_id(), atom(), atom()|binary(), z:context() ) -> ok | {ok, integer()} | {error, term()}.
ensure(_RscId, _Type, undefined, _Context) -> ok;
ensure(_RscId, _Type, <<>>, _Context) -> ok;
ensure(RscId, Type, Key, Context) when is_binary(Key) ->
    case m_identity:get_rsc_by_type_key(RscId, Type, Key, Context) of
        [] ->
            m_identity:insert(RscId, Type, Key, Context);
        _ ->
            ok
    end.


%%====================================================================
%% support functions
%%====================================================================

% Restrict which category resources have email identity records.
% This should overlap with the categories that could authenticate.
is_email_identity_category(_Pre, #{ <<"category_id">> := CatId }, Context) when is_integer(CatId) ->
    is_email_identity_category(m_category:is_a(CatId, Context));
is_email_identity_category(#{ <<"category_id">> := CatId }, _Post, Context) when is_integer(CatId) ->
    is_email_identity_category(m_category:is_a(CatId, Context));
is_email_identity_category(_Pre, _Post, _Context) ->
    false.

is_email_identity_category(IsA) when is_list(IsA) ->
    lists:member(person, IsA)
    orelse lists:member(institution, IsA).


editable_email(User, Id, Context) ->
    case not z_acl:is_read_only(Context) andalso m_rsc:is_editable(User, Context) of
        true ->
            case m_identity:get(Id, Context) of
                undefined -> undefined;
                Row ->
                    case {proplists:get_value(rsc_id, Row), proplists:get_value(type, Row)} of
                        {User, <<"email">>} -> Row;
                        _ -> undefined
                    end
            end;
        false -> undefined
    end.

send_verification(RscId, IdnId, Context) ->
    case editable_email(RscId, IdnId, Context) of
        undefined ->
            {error, enoent};
        Idn ->
            Email = proplists:get_value(key, Idn),
            {ok, VerifyKey} = m_identity:set_verify_key(IdnId, Context),
            Vars = [{idn, Idn}, {id, RscId}, {verify_key, VerifyKey}],
            case z_email:send_render(Email, "email_identity_verify.tpl", Vars, Context) of
                {ok, _} -> ok;
                {error, _} -> {error, unsupported}
            end
    end.


verify(IdnId, VerifyKey, Context) ->
    case m_identity:lookup_by_verify_key(VerifyKey, Context) of
        undefined ->
            % Return ok when the identity was already verified
            case try z_convert:to_integer(IdnId)
            catch
                throw:CatchReason -> CatchReason;
                exit:CatchReason -> {'EXIT', CatchReason};
                error:CatchReason:CatchStack -> {'EXIT', {CatchReason, CatchStack}}
            end of
                N when is_integer(N) ->
                    case m_identity:get(N, Context) of
                        undefined ->
                            {error, enoent};
                        Idn ->
                            case z_convert:to_bool(proplists:get_value(is_verified, Idn)) of
                                true -> ok;
                                false -> {error, wrongkey}
                            end
                    end;
                _ ->
                    {error, enoent}
            end;
        Idn ->
            % Set the identity to verified
            IdnIdBin = z_convert:to_binary(IdnId),
            case z_convert:to_binary(proplists:get_value(id, Idn)) of
                IdnIdBin ->
                    m_identity:set_verified(proplists:get_value(id, Idn), Context),
                    ok;
                _ ->
                    {error, wrongkey}
            end
    end.

search({users, QArgs}, _OffsetLimit, Context) ->
    QueryText = proplists:get_value(text, QArgs, undefined),
    UsersOnly = z_convert:to_bool(proplists:get_value(users_only, QArgs, true)),
    {TSJoin, Where, Args, Order} = case z_utils:is_empty(QueryText) of
                        true ->
                            {"", "", [], "r.pivot_title"};
                        false ->
                            {", plainto_tsquery($2, $1) query",
                             user_search_where(Context),
                             [QueryText, z_pivot_rsc:stemmer_language(Context)],
                             "ts_rank_cd(pivot_tsv, query, 32)"}
                     end,
    {Where1, Args1} = case UsersOnly of
                true ->
                    Idns = m_identity:user_types(Context),
                    {[
                        case Where of
                            "" -> "";
                            _ -> [ Where, " and " ]
                        end,
                        " r.id in (select i.rsc_id from identity i where i.type = any($",
                        integer_to_list(length(Args)+1),
                        ")) "
                    ], Args ++ [ Idns ]};
                false ->
                    {Where, Args}
              end,
    {Where2, Args2} = user_group_filter(proplists:get_value(user_group, QArgs), Where1, Args1, Context),
    Cats = case UsersOnly of
                true -> [];
                false -> [{"r", [person, institution]}]
           end,
    #search_sql{
       select="r.id",
       from="rsc r " ++ TSJoin,
       where=Where2,
       order=user_search_order(proplists:get_value(sort, QArgs), Order),
       args=Args2,
       cats=Cats,
       tables=[{rsc,"r"}]
      };
search(_, _, _) ->
    undefined.


%% Keep identity matching behind the same permission as the admin user controls.
%% EXISTS avoids duplicates; strpos treats SQL wildcard characters literally.
-spec user_search_where(Context) -> Where when
    Context :: z:context(),
    Where :: string().
user_search_where(Context) ->
    case z_acl:is_allowed(use, mod_admin_identity, Context) of
        true ->
            "(query @@ r.pivot_tsv or exists (select 1 from identity username "
            "where username.rsc_id = r.id and username.type = 'username_pw' "
            "and strpos(lower(username.key), lower($1)) > 0))";
        false ->
            "query @@ r.pivot_tsv"
    end.

%% Only allow known columns and directions; never interpolate request values.
-spec user_search_order(Sort, Default) -> Order when
    Sort :: term(),
    Default :: string(),
    Order :: string().
user_search_order(Sort, Default) when is_list(Sort) ->
    user_search_order(z_convert:to_binary(Sort), Default);
user_search_order(<<"title">>, _) -> "r.pivot_title, r.id";
user_search_order(<<"-title">>, _) -> "r.pivot_title desc, r.id";
user_search_order(<<"created">>, _) -> "r.created, r.id";
user_search_order(<<"-created">>, _) -> "r.created desc, r.id";
user_search_order(<<"modified">>, _) -> "r.modified, r.id";
user_search_order(<<"-modified">>, _) -> "r.modified desc, r.id";
user_search_order(_, Default) -> Default ++ ", r.id".

%% Filter direct assignments, including the built-in fallback memberships.
%% Dynamic memberships from site observers and inherited permissions are not assignments.
-spec user_group_filter(term(), iodata(), list(), z:context()) -> {iodata(), list()}.
user_group_filter(Group, Where, Args, _Context) when Group =:= undefined; Group =:= <<>> ->
    {Where, Args};
user_group_filter(Group, Where, Args, Context) ->
    Id = m_rsc:rid(Group, Context),
    Allowed = is_integer(Id)
        andalso z_acl:is_allowed(use, mod_admin_identity, Context)
        andalso m_rsc:is_visible(Id, Context)
        andalso m_rsc:is_a(Id, acl_user_group, Context),
    Clause = case Allowed of
        false -> "false";
        true ->
            N = length(Args),
            G = ["$", integer_to_list(N + 1)],
            P = ["$", integer_to_list(N + 2)],
            Explicit = ["exists (select 1 from edge ug where ug.subject_id = r.id "
                        "and ug.predicate_id = ", P, " and ug.object_id = ", G, ")"],
            case m_rsc:p(Id, name, Context) of
                <<"acl_user_group_members">> ->
                    ["(", Explicit, " or (r.id <> 1 and not exists (select 1 from edge ug "
                     "where ug.subject_id = r.id and ug.predicate_id = ", P,
                     ") and exists (select 1 from identity ui where ui.rsc_id = r.id "
                     "and ui.type = any($", integer_to_list(N + 3), "))))"];
                <<"acl_user_group_managers">> -> ["(", Explicit, " or r.id = 1)"];
                _ -> Explicit
            end
    end,
    ExtraArgs = case Allowed of
        false -> [];
        true ->
            Base = [Id, m_rsc:rid(hasusergroup, Context)],
            case m_rsc:p(Id, name, Context) of
                <<"acl_user_group_members">> -> Base ++ [m_identity:user_types(Context)];
                _ -> Base
            end
    end,
    Prefix = case iolist_size(Where) of 0 -> []; _ -> [Where, " and "] end,
    {[Prefix, Clause], Args ++ ExtraArgs}.
