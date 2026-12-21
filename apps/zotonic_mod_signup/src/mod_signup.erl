%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2026 Marc Worrell
%% @doc Let new members register themselves.
%% @end

%% Copyright 2010-2026 Marc Worrell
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

-module(mod_signup).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "module", "identity_and_accounts", "authentication", "forms", "create"
    ]
}).
-moduledoc("
This module presents an interface for letting users register themselves.

Signup flow
-----------

There are three ways to start a signup:

* Visit the public `signup` dispatch rule directly.
* Ask the notification system for a `#signup_url{}`. This is used by modules
  that already know some user properties or identities and want to continue on
  the normal signup page.
* Notify `#signup{}` directly. This is typically used after an external
  authentication service has identified a visitor and the site wants to create a
  Zotonic user without rendering the email signup form.

The `#signup_url{}` flow stores the caller supplied `props` and `signup_props`
in `mod_server_storage`. The key is a generated check id and the generated URL
contains that id as the `xs` query argument. The stored value is
`{CheckId, Timestamp, Props, SignupProps}` so the signup controller can verify
that the looked-up value belongs to the supplied `xs` and reject expired
payloads. The stored payload is accepted for one hour after it was generated;
after that the signup page falls back to a normal empty signup and deletes the
expired server-storage entry.

`props` are resource properties for the person resource that will become the
user, for example `email`, `name_first`, `name_surname`, or `depiction_url`.
`signup_props` are signup control values and identities, for example
`{user_id, Id}` to update an existing person, `{ready_page, Url}` for the
post-signup redirect, or `{identity, {Type, Key, IsUnique, IsVerified}}`.

When `controller_signup` renders the page it consumes `xs`, fetches the stored
payload, checks the stored timestamp, and passes the accepted values to the
templates as `props`, `signup_props`, and optionally `email`. The templates
include these values in the wired postbacks so the staged email signup can
continue with the same prefilled data. If `xs` is missing, empty, unknown,
expired, or points to a different check id, the signup page falls back to a
normal empty signup.

The public email signup is staged:

1. The visitor enters or confirms an email address. The controller checks for
   existing accounts, blocked addresses, rate limits, and external providers.
2. For a new local account, a short one-time code is stored in the
   `mod_signup` gen_server under `{signup, EmailNorm}` and mailed with
   `email_signup_code.tpl`.
3. The visitor enters the code. A valid code is deleted and the final account
   details form is rendered.
4. The final form posts resource fields and signup identities. The controller
   rechecks username and email uniqueness and validates the displayed terms.
   A ten-minute grant binds the final form to the email, session and client.
   Switching between password and passkey keeps the same grant. Both use
   `signup_verified/5` to commit the account and credentials under a mailbox
   lock. A successful signup consumes the grant. Forced TOTP redirects to
   login for enrollment before issuing a session.

For passkey signup, the identity in the signup notifications is
`{username_pw, {Username, passkey}, true, true}`. The atom identifies the
method to observers. The database reserves the username with no password
hash. Site-specific signup checks should account for this case.

The lower level `#signup{}` notification and `signup/4` API skip the staged
email-code controller flow. They still run the signup preflight checks, insert
or update the user resource, add identities, emit `#signup_done{}`, and either
confirm the signup immediately or leave the account unpublished and unverified
so identity verification can be requested through `#identity_verification{}`.

Controllers
-----------

`controller_signup` renders `signup.tpl` and handles the browser postbacks for
the email signup flow. It owns the short email-code confirmation, prefilled
`xs` payload handling, final form validation, signup execution, logon, and
client-side redirect token. The page itself includes `_signup_box.tpl`; other
pages can include `_signup_box.tpl` directly to show the same signup UI without
using the public signup page template.

`controller_signup_confirm` renders `signup_confirm.tpl` and handles account
identity confirmation links. The confirmation email contains a `signup_confirm`
URL with an identity verification key. The controller looks up that key,
publishes the user resource, marks the account and identity as verified, emits
`#signup_confirm{id=UserId}`, logs the user on, and redirects to
`#signup_confirm_redirect{}` or the user's page.

Configuring name fields
-----------------------

The `mod_signup` settings `show_signup_name_first`, `show_signup_name_prefix`,
and `show_signup_name_last` default to `true`. Set any to `false` to omit that
field from the standard signup form and its server-side field collection.
Set all three to `false` for signup without a name. The resource title defaults
to `Nomen Nescio` when no name or explicit title is supplied, keeping the email
address out of the display title.

The step-3 template also accepts variables with these names. Their resolved
values travel in the signed postback, so rendering and validation agree.
Ordinary submitted query parameters cannot override these settings. Sites can
still customize the field list with `signup_form_fields` as described below.

Adding fields to the signup form
--------------------------------

Extra person-resource fields can be added by combining template customization
with the `signup_form_fields` fold notification.

The final email-signup form is rendered by `_signup_with_email_step3.tpl`. A
site can override that template or one of its blocks to add inputs. For every
input that should become a user resource property, add `{Field, Validate}` to
the `signup_form_fields` fold result. `Field` can be an atom or binary.
`Validate` decides whether the controller reads the field with
`z_context:get_q_validated/2` or with `z_context:get_q/2`. Values are trimmed,
uploaded files are ignored, and values from the stored `props` payload take
precedence over posted form values.

An observer can add fields like this:

```erlang
observe_signup_form_fields(Fields, _Context) ->
    [
        {phone, false},
        {address_street_1, true}
        | Fields
    ].
```

For fields that are not plain user resource properties, observe
`#signup_check{}` to inspect or rewrite `Props` and `SignupProps` before the
user is created, or observe `#signup_done{}` to perform follow-up work after a
successful signup.

Standard pages
--------------

On installation, `mod_signup` creates two published text resources used by the
signup and logon templates:

| Resource name | Default page path | Purpose |
| --- | --- | --- |
| `signup_tos` | `/terms` | Terms of Service |
| `signup_privacy` | `/privacy` | Privacy Policy |

The templates resolve the links by resource name using
`m.rsc.signup_tos.page_url` and `m.rsc.signup_privacy.page_url`. The page paths
and contents can be changed, but the resource names must remain available for
the links to be shown. The installed pages contain placeholder text that should
be replaced with the site's own terms and privacy policy.

Configuration
-------------

You can adjust this module’s behaviour with the following [Module configuration](/id/doc_developerguide_modules#dev-configuration-parameters):

| Key | Default | Description |
| --- | --- | --- |
| `mod_signup.request_confirm` | `true` | Send a signup confirmation e-mail to new users. If set to `false`, users are verified immediately. |
| `mod_signup.username_equals_email` | `true` | If `true`, the user’s e-mail address is also the username (users can log in with their e-mail). If `false`, users can choose a separate username. |
| `mod_signup.email_unique` | `false` | If `true`, a signup e-mail address may not already belong to another user account. It also may not match an e-mail identity on another resource where that identity has `is_unique` set. E-mail identities on non-account resources do not block signup when they are not marked unique. If `false`, multiple users can have the same verified e-mail address. |
| `mod_signup.member_category` | `person` | Name of the category that users created through sign up will be placed in. |
| `mod_signup.content_group` | empty string | Name of the content group that users created through sign up will be placed in. The empty string means the default content group for the current ACL module. |
| `mod_signup.depiction_as_medium` | `false` | If set then any depiction URL is added as a medium record to the person who signed up. Normally the depiction is added as a separate *depending* image resource and connected from the person using a `depiction` predicate. |


Config: Using the user’s e-mail address as username
---------------------------------------------------

By setting a configuration value, it is possible to use the entered email address as the username.

Set the configuration value `mod_signup.username_equals_email` to `true`.

This makes the username equal to the email address, so that the user can log in using his email address instead of a
separate user name. Note that when you allow a user to change his email, take care to update the `{username_pw,
{Username, Password}}` identity as well, otherwise the username remains equal to the old email address.


Notifications
-------------

### `signup_form_fields`

Fold for determining which signup fields to validate. This is a list of `{Fieldname, Validate}` tuples, defaulting to the enabled name fields (all enabled by default):


```erlang
[
    {name_first, true},
    {name_surname_prefix, false},
    {name_surname, true}
]
```

The email address is handled separately in the first signup step and is not part
of the final form field fold.

Observers can add / remove fields using the accumulator value that is passed into the notification.


### `#identity_verification{ user_id = UserId, identity = Ident }`

Send verification requests to unverified identities.


### `#signup_check{ props = UserProps, signup_props = SignupProps }`

Fold for the signup preflight check. Allows to add extra user properties or abort the signup.

If no `{ok, _Props1, SignupProps}` is returned, but `{error, Reason}`, the signup is aborted.


### `#signup_done{ id = Id, is_verified = IsVerified, props = Props, signup_props = SignupProps }`

Fired when a signup procedure is done and a user has been created.


### `#signup_confirm{ id = UserId }`

Fired when a users have signed up and confirmed their identity (e.g. via e-mail).


### `#signup_confirm_redirect{ id = UserId, request_page = RequestPage }`

Decide to which page a user gets redirected to after signup. The first observer
result overrides `request_page`. Without an override, signup uses the requested
page, the user's page, or the home page. All destinations are same-site URLs.

For signup requiring confirmation, `ready_page` is stored in the unverified
email identities' `propb` under `signup_ready_page` before `#signup_done{}` is
emitted. This survives resending verification mail and opening its link in
another browser, without requiring `mod_tkvstore`. Successful confirmation
consumes the destination together with the verification key.
User signup module handling registration, activation, and signup-related policies.


Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_identity_verification`: Complete signup identity verification and continue the signup/logon flow when allowed.
- `observe_logon_ready_page`: Return the url to redirect to when the user logged on, defaults to the user's personal page using `z_auth:is_auth`.
- `observe_signup`: Add a new user or an existing person as user using `z_ids:id`.
- `observe_signup_url`: Generate a link to the signup page, with additional signup properties stored as xs_props.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Sign up users").
-mod_description("Implements public sign up to register as member of this site.").
-mod_prio(500).
-mod_schema(1).
-mod_depends([ base, mod_authentication, mod_server_storage ]).
-mod_provides([signup]).
-mod_config([
        #{
            key => member_category,
            type => string,
            default => "person",
            description => "The category to assign to new members. Defaults to 'person'."
        },
        #{
            key => content_group,
            type => string,
            default => "",
            description => "The content group to assign to new members. Defaults to the empty string, "
                           "which means the default content group for the current ACL module."
        },
        #{
            key => depiction_as_medium,
            type => boolean,
            default => false,
            description => "If true, the depiction of the user will be the medium belonging to the user's resource, "
                           "otherwise it will be uploaded as a separate image resource and connected to the user using "
                           "a depiction connection."
        },
        #{
            key => request_confirm,
            type => boolean,
            default => true,
            description => "If true, the user will not be verified immediately, but will receive a verification email to confirm their identity. "
                           "If false, the user is verified immediately."
        },
        #{
            key => username_equals_email,
            type => boolean,
            default => true,
            description => "If true, the username will be set to the email address of the user. "
                           "If false, the user can choose a different username."
        },
        #{
            key => email_unique,
            type => boolean,
            default => false,
            description => "If true, the email address may not be associated with any other user, "
                           "or with another resource that has a unique email identity. "
                           "Non-account resources with non-unique email identities are ignored. "
                           "If false, multiple users can have the same verified email address."
        }
    ]).

-behaviour(gen_server).

-export([
    manage_schema/2,

    observe_signup/2,
    observe_signup_url/2,
    observe_identity_verification/2,
    observe_logon_ready_page/2,

    new_grant/2,
    valid_grant/3,
    with_grant/4,
    new_onetime_code/2,
    delete_onetime_code/2,
    check_onetime_code/3,

    signup/4,
    signup_existing/5,
    signup_with_passkey/4,
    signup_verified/5,
    request_verification/2
]).

-export([
    start_link/1,
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    format_status/1,
    code_change/3
]).

-define(GRANT_TIMEOUT, 600_000). % 10 minutes
-define(CODE_ATTEMPTS, 5).
-define(CODE_TIMEOUT, 900_000). % 15 minutes
-define(CODE_CG, 10).           % 10 generations for CG

-include_lib("zotonic_core/include/zotonic.hrl").


%% @doc Add a new user or connect an existing person as a user. Typically called when a user
%% authenticated using an external source. The UserId is optional; it might refer
%% to an existing Person resource that does not have authentication identities attached.
observe_signup(#signup{id=UserId, props=Props, signup_props=SignupProps, request_confirm=RequestConfirm}, Context) ->
    signup_existing(UserId, Props, SignupProps, RequestConfirm, Context).


%% @doc Check if a module wants to redirect to the signup form. Returns either {ok, Location} or undefined.
%% This generates a URL referring to stored arguments; the arguments are later retrieved when the page
%% is visited. The arguments consist of resource properties and signup properties (typically identities)
%% that are predefined by the caller. Some parts of the signup form might be skipped or prefilled, based
%% on the passed properties.
observe_signup_url(#signup_url{props=Props, signup_props=SignupProps}, Context) ->
    CheckId = z_ids:id(),
    Timestamp = z_datetime:timestamp(),
    ok = m_server_storage:secure_store(CheckId, {CheckId, Timestamp, Props, SignupProps}, Context),
    UrlArgs = [
        {xs, CheckId},
        {p, proplists:get_value(ready_page, SignupProps)}
    ],
    {ok, z_dispatcher:url_for(signup, UrlArgs, none, Context)}.


%% @doc A request to perform a verification of an identity. The signup module can send an email with a
%% verification link to verify the email address. No other identities can be verified (yet) by the signup
%% module.
observe_identity_verification(#identity_verification{user_id=UserId, identity=undefined}, Context) ->
    request_verification(UserId, Context);
observe_identity_verification(#identity_verification{user_id=UserId, identity=Ident}, Context) ->
    case proplists:get_value(type, Ident) of
        <<"email">> -> send_verify_email(UserId, Ident, Context);
        _ -> false
    end.


%% @doc Return the url to redirect to when the user logged on, defaults to the user's personal page.
observe_logon_ready_page(#logon_ready_page{ request_page = None }, Context) when None =:= undefined; None =:= <<>> ->
    case z_auth:is_auth(Context) of
        true -> m_rsc:p(z_acl:user(Context), <<"page_url">>, Context);
        false -> undefined
    end;
observe_logon_ready_page(#logon_ready_page{ request_page = _ }, _Context) ->
    undefined.


%% @doc Sign up a new user.
-spec signup(Props, SignupProps, RequestConfirm, Context) -> {ok, UserId} | {error, Reason} when
    Props :: proplists:proplist() | map(),
    SignupProps :: list(),
    RequestConfirm :: boolean(),
    Context :: z:context(),
    UserId :: m_rsc:resource_id(),
    Reason :: term().
signup(Props, SignupProps, RequestConfirm, Context) ->
    signup_existing(undefined, Props, SignupProps, RequestConfirm, Context).

%% @doc Sign up user, connected to a new or existing Person resource.
-spec signup_existing(OptUserId, Props, SignupProps, RequestConfirm, Context) -> {ok, UserId} | {error, Reason} when
    OptUserId :: m_rsc:resource_id() | undefined,
    Props :: proplists:proplist() | map(),
    SignupProps :: list() | map(),
    RequestConfirm :: boolean(),
    Context :: z:context(),
    UserId :: m_rsc:resource_id(),
    Reason :: term().
signup_existing(UserId, Props, SignupProps, RequestConfirm, Context) when is_list(Props) ->
    {ok, PropsMap} = z_props:from_list(Props),
    signup_existing(UserId, PropsMap, SignupProps, RequestConfirm, Context);
signup_existing(UserId, Props, SignupProps, RequestConfirm, Context) when is_map(Props) ->
    case check_signup(Props, SignupProps, Context) of
        {ok, Props1, SignupProps1} ->
            do_signup(UserId, Props1, SignupProps1, RequestConfirm, Context);
        {error, _} = Error ->
            Error
    end.

%% @doc Sent verification requests to non verified identities
request_verification(UserId, Context) ->
    Unverified = [ R || R <- m_identity:get_rsc(UserId, Context), proplists:get_value(is_verified, R) == false ],
    request_verification(UserId, Unverified, false, Context).

request_verification(_, [], false, _Context) ->
    {error, no_verifiable_identities};
request_verification(_, [], true, _Context) ->
    ok;
request_verification(UserId, [Ident|Rest], Requested, Context) ->
    case z_notifier:first(#identity_verification{user_id=UserId, identity=Ident}, Context) of
        ok -> request_verification(UserId, Rest, true, Context);
        _ -> request_verification(UserId, Rest, Requested, Context)
    end.

%%====================================================================
%% gen_server functions
%%====================================================================


-spec new_onetime_code(Tag, Context) -> {ok, Code} when
    Tag :: term(),
    Context :: z:context(),
    Code :: binary().
new_onetime_code(Tag, Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, z_context:site(Context)), {new_code, Tag}).

%% @doc Consume a matching code or spend one of its five attempts.
-spec check_onetime_code(Tag, Code, Context) -> boolean() when
    Tag :: term(),
    Context :: z:context(),
    Code :: binary().
check_onetime_code(Tag, Code, Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, z_context:site(Context)), {check, Tag, Code}).

-spec delete_onetime_code(Tag, Context) -> ok when
    Tag :: term(),
    Context :: z:context().
delete_onetime_code(Tag, Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, z_context:site(Context)), {delete, Tag}).


-spec start_link(list()) -> {ok, pid()} | ignore | {error, term()}.
%% @doc Starts the server
start_link(Args) when is_list(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    gen_server:start_link({local, z_utils:name_for_site(?MODULE, Context)}, ?MODULE, Args, []).

%%====================================================================
%% gen_server callbacks
%%====================================================================

%% @doc Initiates the server.
init(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    Site = z_context:site(Context),
    logger:set_process_metadata(#{
        site => Site,
        module => ?MODULE
    }),
    % Simple generational garbage collection.
    timer:send_interval(?CODE_TIMEOUT div ?CODE_CG, self(), cg),
    {ok, #{ codes => [], grants => #{} }}.

%% A signed form carries only an opaque reference. Keep one current grant
%% per verified address and client. Never log the binding or the code.
format_status(Status) ->
    maps:without([state, message, log, reason], Status).

-spec new_grant(binary(), z:context()) -> binary() | undefined.
new_grant(Email, Context) ->
    grant(new, Email, Context).

-spec valid_grant(term(), binary(), z:context()) -> boolean().
valid_grant(Ref, Email, Context) ->
    grant({check, Ref}, Email, Context) =:= true.

%% Reserve before running the transaction outside the server. Release only
%% on a known failure. A crashed caller cannot reopen a committed grant.
-spec with_grant(term(), binary(), fun(() -> term()), z:context()) -> term().
with_grant(Ref, Email, Fun, Context) ->
    case grant({reserve, Ref}, Email, Context) of
        true ->
            Result = Fun(),
            case Result of
                {error, _} -> grant({release, Ref}, Email, Context);
                _ -> grant({consume, Ref}, Email, Context)
            end,
            Result;
        _ -> {error, invalid_grant}
    end.

grant(Action, Email, Context) ->
    case {z_context:session_id(Context), z_context:client_id(Context)} of
        {{ok, Sid}, {ok, Client}} when byte_size(Sid) > 0, byte_size(Client) > 0 ->
            Binding = {signup, m_identity:normalize_key(email, Email), z_acl:user(Context), Sid, Client},
            Key = crypto:hash(sha256, term_to_binary(Binding)),
            gen_server:call(z_utils:name_for_site(?MODULE, z_context:site(Context)), {grant, Key, Action});
        _ -> undefined
    end.

handle_call({grant, Key, Action}, _From, State) ->
    Grants = maps:get(grants, State, #{}),
    Now = erlang:monotonic_time(millisecond),
    {Reply, Next} = case {Action, maps:get(Key, Grants, undefined)} of
        {new, _} ->
            Ref = base64:encode(crypto:strong_rand_bytes(32), #{mode => urlsafe, padding => false}),
            {Ref, Grants#{Key => {Ref, Now + ?GRANT_TIMEOUT, available}}};
        {{check, Ref}, {Ref, Until, available}} when Now < Until ->
            {true, Grants};
        {{reserve, Ref}, {Ref, Until, available}} when Now < Until ->
            {true, Grants#{Key := {Ref, Until, reserved}}};
        {{release, Ref}, {Ref, Until, reserved}} ->
            {ok, Grants#{Key := {Ref, Until, available}}};
        {{consume, Ref}, {Ref, _, reserved}} ->
            {ok, maps:remove(Key, Grants)};
        _ -> {false, Grants}
    end,
    {reply, Reply, State#{grants => Next}};

handle_call({new_code, Tag}, _From, #{ codes := Codes } = State) ->
    Code = new_code(),
    Entry = {Code, ?CODE_ATTEMPTS, erlang:monotonic_time(millisecond) + ?CODE_TIMEOUT},
    Codes1 = tag_delete(Tag, Codes),
    Codes2 = case Codes1 of
        [] -> [ #{ Tag => Entry } ];
        [H|Ts] -> [ H#{ Tag => Entry } | Ts ]
    end,
    State1 = State#{
        codes => Codes2
    },
    {reply, {ok, Code}, State1};
handle_call({check, Tag, Code}, _From, #{ codes := Codes } = State) ->
    {Match, Codes1} = tag_check(Tag, Code, Codes),
    {reply, Match, State#{ codes => Codes1 }};
handle_call({delete, Tag}, _From, #{ codes := Codes } = State) ->
    Codes1 = tag_delete(Tag, Codes),
    {reply, ok, State#{ codes => Codes1 }};
handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(cg, #{ codes := Codes } = State) ->
    Codes1 = lists:sublist(Codes, ?CODE_CG),
    State1 = State#{
        codes => [ #{} | Codes1 ],
        grants => maps:filter(fun(_, {_, Until, _}) ->
            Until > erlang:monotonic_time(millisecond)
        end, maps:get(grants, State, #{}))
    },
    {noreply, State1};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.


%%====================================================================
%% support functions
%%====================================================================

tag_delete(Tag, Codes) ->
    lists:map(fun(C) -> maps:remove(Tag, C) end, Codes).

%% Keep retries in the original generation so they do not extend the expiry.
tag_check(Tag, Code, [Generation | Rest]) ->
    Now = erlang:monotonic_time(millisecond),
    case Generation of
        #{ Tag := {Code, _, Until} } when Now < Until ->
            {true, [maps:remove(Tag, Generation) | Rest]};
        #{ Tag := {Expected, N, Until} } when N > 1, Now < Until ->
            {false, [Generation#{ Tag := {Expected, N - 1, Until} } | Rest]};
        #{ Tag := _ } ->
            % Last attempt or an old entry without an attempt count.
            {false, [maps:remove(Tag, Generation) | Rest]};
        #{} ->
            {Match, Rest1} = tag_check(Tag, Code, Rest),
            {Match, [Generation | Rest1]}
    end;
tag_check(_, _, []) ->
    {false, []}.

new_code() ->
    %% Reject the unused part of the 20-bit range to avoid modulo bias.
    case crypto:strong_rand_bytes(3) of
        <<_:4, N:20>> when N < 1000000 -> prepend(integer_to_binary(N));
        _ -> new_code()
    end.

prepend(Code) when size(Code) < 6 ->
    prepend(<<"0", Code/binary>>);
prepend(Code) ->
    Code.

%% @doc Preflight checks on a signup
%% This function is called with a 'sudo' context.
check_signup(Props, SignupProps, Context) ->
    case z_notifier:foldl(signup_check, {ok, Props, SignupProps}, Context) of
        {ok, Props1, SignupProps1} ->
            UserId = proplists:get_value(user_id, SignupProps),
            case check_identity(UserId, SignupProps1, Context) of
                ok ->
                    {ok, Props1, SignupProps1};
                {error, _} = Error ->
                    Error
            end;
        {error, _ContextOrReason} = Error ->
            Error
    end.

%% @doc Preflight check on identities, prevent double identity keys.
check_identity(_UserId, [], _Context) ->
    ok;
check_identity(UserId, [{identity, {username_pw, {Username, _Password}, true, _Verified}}|Idents], Context) ->
    case username_exists(UserId, Username, Context) of
        false -> check_identity(UserId, Idents, Context);
        true -> {error, {identity_in_use, username_pw}}
    end;
check_identity(UserId, [{identity, {email, Email, true, _Verified}}|Idents], Context) ->
    case email_identity_exists(UserId, email, Email, Context) of
        false -> check_identity(UserId, Idents, Context);
        true -> {error, {identity_in_use, email}}
    end;
check_identity(UserId, [{identity, {<<"email">>, Email, true, _Verified}}|Idents], Context) ->
    case email_identity_exists(UserId, <<"email">>, Email, Context) of
        false -> check_identity(UserId, Idents, Context);
        true -> {error, {identity_in_use, <<"email">>}}
    end;
check_identity(UserId, [{identity, {Type, Key, true, _Verified}}|Idents], Context) ->
    case identity_exists(UserId, Type, Key, Context) of
        false -> check_identity(UserId, Idents, Context);
        true -> {error, {identity_in_use, Type}}
    end;
check_identity(UserId, [_|Idents], Context) ->
    check_identity(UserId, Idents, Context).


%% The browser never supplies Store. Only a verified registration can
%% select the passwordless branch, and only for a new account.
signup_with_passkey(Props, SignupProps, Store, Context) when is_function(Store, 2) ->
    case signup_verified(undefined, Props, SignupProps, Store, Context) of
        {ok, Id, _} -> {ok, Id};
        Error -> Error
    end.

%% Serialize both final forms on the same normalized mailbox. Recheck
%% identities after acquiring the lock and notify only after commit.
-spec signup_verified(integer() | undefined, map(), list(), undefined | function(), z:context()) ->
    {ok, integer(), non_neg_integer()} | {error, term()}.
signup_verified(User, #{<<"email">> := Email} = Props, SignupProps, Store, Context) ->
    Result = z_db:transaction(fun(Ctx) ->
        _ = z_db:q1("select pg_advisory_xact_lock(hashtext($1))",
                    [m_identity:normalize_key(email, Email)], Ctx),
        maybe
            [] ?= m_identity:lookup_users_by_verified_type_and_key(email, Email, Ctx),
            {ok, #{<<"email">> := Email} = P, S} ?= case check_signup(Props, SignupProps, Ctx) of
                {error, Reason} -> {preflight, Reason};
                Checked -> Checked
            end,
            undefined ?= proplists:get_value(user_id, S),
            [{username_pw, {Username, Credential}, true, true}] ?=
                [I || {identity, {username_pw, _, _, _} = I} <- S],
            true ?= lists:any(fun
                ({identity, {email, Address, _, true}}) ->
                    m_identity:normalize_key(email, Address) =:= m_identity:normalize_key(email, Email);
                (_) -> false
            end, S),
            true ?= case Store of
                undefined -> is_binary(Credential) andalso Credential =/= <<>>;
                _ -> Credential =:= passkey andalso User =:= undefined andalso z_acl:user(Ctx) =:= undefined
            end,
            {ok, Id} ?= insert_or_update(User, props_to_rsc(P, true, Ctx), Ctx),
            Owner = signup_context(Id, Ctx),
            ok ?= store_login(Id, Username, Credential, Owner),
            ok ?= store_identities(Id, S, Owner),
            true ?= m_identity:is_email_verified(Id, Owner),
            {ok, _} ?= case Store of
                undefined -> {ok, password};
                _ -> Store(Id, Owner)
            end,
            {ok, Id, P, S, z_auth_generation:clock(Ctx)}
        else
            [_|_] -> {rollback, duplicate};
            {preflight, Rejection} -> {rollback, {preflight, Rejection}};
            _ -> {rollback, invalid_signup}
        end
    end, Context),
    case Result of
        {ok, NewId, VerifiedProps, Identities, Generation} ->
            {ok, NewId} = signup_complete(NewId, true, VerifiedProps, Identities, signup_context(NewId, Context)),
            {ok, NewId, Generation};
        {rollback, duplicate} -> {error, duplicate};
        %% Preserve observer feedback without returning the transaction's
        %% database connection to a controller after rollback.
        {rollback, {preflight, #context{} = Feedback}} ->
            {error, z_db:transaction_clear(Feedback)};
        {rollback, {preflight, Reason}} -> {error, Reason};
        {rollback, _} when is_function(Store) -> {error, invalid_passkey};
        {rollback, _} -> {error, invalid_signup}
    end.

store_login(Id, Username, passkey, Context) ->
    maybe
        {ok, _} ?= m_identity:insert_unique(Id, username_pw, Username, [{is_verified, true}], Context),
        ok
    end;
store_login(Id, Username, Password, Context) ->
    m_identity:set_username_pw(Id, Username, Password, Context).

store_identities(Id, [{identity, {Type, _, _, _} = I} | Rest], Context) when Type =/= username_pw ->
    maybe
        {ok, _} ?= ensure_identity(Id, I, Context),
        store_identities(Id, Rest, Context)
    end;
store_identities(Id, [_ | Rest], Context) -> store_identities(Id, Rest, Context);
store_identities(_, [], _) -> ok.

signup_context(Id, Context) ->
    LoggedIn = z_acl:logon(Id, Context),
    case m_rsc:p_no_acl(Id, <<"creator_id">>, Context) of
        Id -> z_acl:sudo(LoggedIn);
        _ -> LoggedIn
    end.

%% @doc Insert or update a new user, return the user id on success. Assume all args are ok as we did
%% a preflight check and users sign up slowly (ie. no race condition)
do_signup(UserId, Props, SignupProps, RequestConfirm, Context) ->
    IsVerified = not RequestConfirm orelse has_verified_identity(SignupProps),
    case insert_or_update(UserId, props_to_rsc(Props, IsVerified, Context), Context) of
        {ok, NewUserId} ->
            ContextUser = signup_context(NewUserId, Context),
            ensure_identities(NewUserId, SignupProps, ContextUser),
            case IsVerified of
                false ->
                    ok = m_signup:store_confirm_redirect(NewUserId,
                        proplists:get_value(ready_page, SignupProps), ContextUser);
                true -> ok
            end,
            signup_complete(NewUserId, IsVerified, Props, SignupProps, ContextUser);
        {error, Reason} ->
            {error, Reason}
    end.

signup_complete(NewUserId, IsVerified, Props, SignupProps, ContextUser) ->
    z_notifier:notify_sync(#signup_done{id=NewUserId, is_verified=IsVerified, props=Props, signup_props=SignupProps}, ContextUser),
    case IsVerified of
        true -> z_notifier:map(#signup_confirm{id=NewUserId}, ContextUser);
        false -> nop
    end,
    maybe_add_depiction(NewUserId, Props, ContextUser),
    {ok, NewUserId}.

%% @doc Optionally add a depiction using the 'depiction_url' in the user's props
-spec maybe_add_depiction( UserId :: m_rsc:resource_id(), map(), z:context() ) -> ok | {error, term()}.
maybe_add_depiction(Id, #{ <<"depiction_url">> := Url }, ContextUser)
    when Url =/= <<>>, Url =/= "", Url =/= undefined ->
    case m_config:get_boolean(mod_signup, depiction_as_medium, ContextUser) of
        false ->
            case m_edge:objects(Id, depiction, ContextUser) of
                [] ->
                    MediaProps = #{
                        <<"is_dependent">> => true,
                        <<"is_published">> => true,
                        <<"content_group_id">> => m_rsc:p_no_acl(Id, <<"content_group_id">>, ContextUser)
                    },
                    case m_media:insert_url(Url, MediaProps, ContextUser) of
                        {ok, MediaId} ->
                            ?LOG_INFO(#{
                                text => <<"Added user depiction from depiction_url">>,
                                in => zotonic_mod_signup,
                                result => ok,
                                user_id => Id,
                                rsc_id => MediaId,
                                url => Url
                            }),
                            {ok, _} = m_edge:insert(Id, depiction, MediaId, ContextUser),
                            ok;
                        {error, Reason} = Error ->
                            ?LOG_WARNING(#{
                                text => <<"Could not insert user depiction_url">>,
                                in => zotonic_mod_signup,
                                user_id => Id,
                                result => error,
                                reason => Reason,
                                url => Url
                            }),
                            Error
                    end;
                _ ->
                    ok
            end;
        true ->
            case m_media:get(Id, ContextUser) of
                undefined ->
                    case m_media:replace_url(Url, Id, #{}, ContextUser) of
                        {ok, _Id} ->
                            ?LOG_INFO(#{
                                text => <<"Added medium from depiction_url for user">>,
                                in => zotonic_mod_signup,
                                result => ok,
                                user_id => Id,
                                rsc_id => Id,
                                url => Url
                            }),
                            ok;
                        {error, Reason} = Error ->
                            ?LOG_WARNING(#{
                                text => <<"Could not set user medium from depiction_url">>,
                                in => zotonic_mod_signup,
                                user_id => Id,
                                result => error,
                                reason => Reason,
                                url => Url
                            }),
                            Error
                    end;
                _Medium ->
                    ok
            end
    end;
maybe_add_depiction(_Id, _Props, _ContextUser) ->
    ok.

% First insert a minimal user, before performing the complete insert
% using the rights of the user.
insert_or_update(undefined, Props, Context) ->
    Ks = [
        <<"is_published">>,
        <<"is_verified_account">>,
        <<"creator_id">>,
        <<"category_id">>,
        <<"content_group_id">>,
        <<"visible_for">>,
        <<"pref_language">>,
        <<"pref_tz">>,
        <<"title">>,
        <<"name_first">>,
        <<"name_surname_prefix">>,
        <<"name_surname">>,
        <<"email">>
    ],
    InsertProps = maps:with(Ks, Props),
    SudoContext = z_acl:sudo(Context),
    case m_rsc:insert(InsertProps, SudoContext) of
        {ok, UserId} ->
            UpdateProps = maps:without(Ks, Props),
            case maps:size(UpdateProps) of
                0 ->
                    {ok, UserId};
                _ ->
                    case m_rsc:update(UserId, UpdateProps, z_acl:logon(UserId, Context)) of
                        {ok, _UserId} ->
                            {ok, UserId};
                        {error, Reason} = Error ->
                            ?LOG_ERROR(#{
                                text => <<"Signup: failed to update user after insert - deleting user again">>,
                                in => zotonic_mod_signup,
                                user_id => UserId,
                                result => error,
                                reason => Reason
                            }),
                            _ = m_rsc:delete(UserId, SudoContext),
                            Error
                    end
            end;
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                text => <<"Signup: failed to insert">>,
                in => zotonic_mod_signup,
                result => error,
                reason => Reason
            }),
            Error
    end;
insert_or_update(UserId, Props, Context) when is_integer(UserId) ->
    case m_rsc:update(UserId, Props, z_acl:logon(UserId, Context)) of
        {ok, _UserId} ->
            {ok, UserId};
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                text => <<"Signup: failed to update existing user">>,
                in => zotonic_mod_signup,
                user_id => UserId,
                result => error,
                reason => Reason
            }),
            Error
    end.


has_verified_identity([]) -> false;
has_verified_identity([{identity, {Type, _, _, true}}|_Is]) when Type /= username_pw -> true;
has_verified_identity([_|Is]) -> has_verified_identity(Is).


ensure_identities(Id, SignupProps, Context) ->
    [ ensure_identity(Id, Ident, Context) || {K,Ident} <- SignupProps, K == identity ].

ensure_identity(Id, {username_pw, {Username, Password}, true, true}, Context) ->
    case m_identity:set_username_pw(Id, Username, Password, Context) of
        ok -> ok;
        Error -> throw(Error)
    end;
ensure_identity(Id, {Type, Key, IsUnique, IsVerified}, Context) when is_binary(Key); is_list(Key) ->
    m_identity:insert(Id, Type, Key, [{is_verified, IsVerified}, {is_unique, IsUnique}], Context).


props_to_rsc(Props, IsVerified, Context) when is_list(Props) ->
    {ok, PropsMap} = z_props:from_list(Props),
    props_to_rsc(PropsMap, IsVerified, Context);
props_to_rsc(Props, IsVerified, Context) when is_map(Props) ->
    Category = z_convert:to_atom(m_config:get_value(mod_signup, member_category, person, Context)),
    ContentGroup = z_convert:to_atom(m_config:get_value(mod_signup, content_group, undefined, Context)),
    Props1 = maps:without([
            <<"category">>,
            <<"content_group">>
        ], Props),
    Props2 = Props1#{
        <<"is_published">> => IsVerified,
        <<"content_group_id">> => ContentGroup,
        <<"category_id">> => Category,
        <<"is_verified_account">> => IsVerified,
        <<"creator_id">> => self,
        <<"pref_language">> => z_context:language(Context)
    },
    case maps:is_key(<<"title">>, Props2) of
        true ->
            Props2;
        false ->
            Vs = [
                {id, Props2}
            ],
            {Title, _} = z_template:render_to_iolist("_name.tpl", Vs, Context),
            Props2#{
                <<"title">> => case z_string:trim(iolist_to_binary(Title)) of
                    <<>> -> <<"Nomen Nescio">>;
                    Name -> Name
                end
            }
    end.


%% @doc Check if a username exists
username_exists(UserId, Username, Context) ->
    case m_identity:is_reserved_name(Username) of
        true ->
            true;
        false ->
            case m_identity:lookup_by_username(Username, Context) of
                undefined -> false;
                Props -> UserId =/= proplists:get_value(rsc_id, Props)
            end
    end.


%% @doc Check if the identity exists
identity_exists(UserId, Type, Key, Context) ->
    case m_identity:lookup_by_type_and_key(Type, Key, Context) of
        undefined -> false;
        Props -> UserId =/= proplists:get_value(rsc_id, Props)
    end.

%% @doc Check if the email identity conflicts with an existing user account,
%% or with another resource that already claimed the email as unique.
email_identity_exists(UserId, Type, Key, Context) ->
    has_other_user_identity(UserId, Type, Key, Context)
    orelse has_other_unique_identity(UserId, Type, Key, Context).

has_other_user_identity(UserId, Type, Key, Context) ->
    Idns = m_identity:lookup_users_by_type_and_key(Type, Key, Context),
    lists:any(
        fun(Idn) ->
            UserId =/= proplists:get_value(rsc_id, Idn)
        end,
        Idns).

has_other_unique_identity(UserId, Type, Key, Context) ->
    Idns = m_identity:lookup_by_type_and_key_multi(Type, Key, Context),
    lists:any(
        fun(Idn) ->
            proplists:get_bool(is_unique, Idn)
            andalso UserId =/= proplists:get_value(rsc_id, Idn)
        end,
        Idns).


send_verify_email(UserId, Ident, Context) ->
    Email = proplists:get_value(key, Ident),
    {ok, Key} = m_identity:set_verify_key(proplists:get_value(id, Ident), Context),
    Vars = [
        {recipient_id, UserId},
        {user_id, UserId},
        {email, Email},
        {verify_key, Key}
    ],
    z_email:send_render(UserId, "email_verify.tpl", Vars, z_acl:sudo(Context)),
    ok.


manage_schema(install, _Context) ->
    #datamodel{
        resources=[
            {signup_tos, text, #{
                <<"is_published">> => true,
                <<"page_path">> => <<"/terms">>,
                <<"title">> => <<"Terms of Service">>,
                <<"summary">> => <<"These Terms of Service (\"Terms\") govern your access to and use of the services and COMPANY’s web sites (the \"Services\"), and any information, text, graphics, or other materials uploaded, downloaded or appearing on the Services (collectively referred to as \"Content\"). Your access to and use of the Services is conditioned on your acceptance of and compliance with these Terms. By accessing or using the Services you agree to be bound by these Terms."/utf8>>,
                <<"body">> => <<"<h2>INSERT YOUR TERMS OF SERVICE HERE</h2>">>
            }},
            {signup_privacy, text, #{
                <<"is_published">> => true,
                <<"page_path">> => <<"/privacy">>,
                <<"title">> => <<"Privacy Policy">>,
                <<"summary">> => <<"This Privacy Policy describes COMPANY’s policies and procedures on the collection, use and disclosure of your information. COMPANY receives your information through our various web sites, SMS, APIs, services and third-parties (\"Services\"). When using any of our Services you consent to the collection, transfer, manipulation, storage, disclosure and other uses of your information as described in this Privacy Policy. Irrespective of which country that you reside in or create information from, your information may be used by COMPANY in any country where COMPANY operates."/utf8>>,
                <<"body">> => <<"<h2>INSERT YOUR PRIVACY POLICY HERE</h2>">>
            }}
        ]
    }.
