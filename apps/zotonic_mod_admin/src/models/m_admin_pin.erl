%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Personal and shared dashboard bookmarks.
%% @end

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

-module(m_admin_pin).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model",
        "content_authoring", "metadata", "authorization_and_access_control"
    ]
}).
-moduledoc("""
Pins are admin metadata, stored independently of page edits and connections.

| GET path | Template example | Result |
| --- | --- | --- |
| `/lists` | `m.admin_pin.lists` | Nonempty scopes with visible page IDs in `pages`, in pin order. |
| `/menu/+id` | `m.admin_pin.menu[id]` | A map with editable `lists` and a `pinned` flag indicating membership in any of them. |

Each menu entry also has its own `pinned` flag. An invisible or unknown page
returns `{error, eacces}`. Without admin access the list of scopes is empty.
Read-only sessions can see pins but have no editable lists.

In Erlang, `m_admin_pin:change(Key, Id, Action, Context)` accepts `pin`,
`unpin`, `up` and `down`. It rechecks scope permissions and page visibility
on each change. Moving a pin swaps it with the next visible neighbour in
the requested direction.

## Defining shared scopes

The first observer of `#acl_admin_pin_scopes{}` returning a list defines
the shared scopes for this request. Return [] to disable sharing. With
no observer the site list is readable by admin users and managed by
site administrators. Personal lists are always scoped to the current user.

Each scope needs a stable, provider-prefixed binary key unique within
the site, a plain text title and an editable flag. An optional owner_id
links the lifetime of the list to a resource. For example, an ACL with
non-resource teams could return the following for an authorized member:

    [#{key => <<"team:news">>, title => <<"News">>, editable => IsManager}, Site]

These scopes also supply shared dashboard defaults. Set dashboard_eligible to
false for scopes without admin access, including pin-only groups. Set applies to false for
groups the current user can manage but does not belong to. dashboard_editable
can override editable for dashboard management. The user: prefix is reserved. A scope key alone never grants access.
""").
-author("Marc Worrell <marc@worrell.nl>").
-behaviour(zotonic_model).

-include_lib("zotonic_core/include/zotonic.hrl").

-export([m_get/3, change/4, shared_scopes/2, install/1]).
-export_type([scope/0]).

-type scope() :: #{
    key := binary(),
    title := binary() | #trans{},
    editable := boolean(),
    applies => boolean(),
    dashboard_eligible => boolean(),
    dashboard_editable => boolean(),
    dashboard_priority => integer(),
    owner_id => m_rsc:resource_id()
}.

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"lists">> | Rest], _Msg, Context) ->
    {ok, {lists_with_pages(scopes(Context), Context), Rest}};
m_get([<<"menu">>, Rsc | Rest], _Msg, Context) when is_integer(Rsc); is_binary(Rsc) ->
    Id = m_rsc:rid(Rsc, Context),
    case is_integer(Id) andalso z_acl:rsc_visible(Id, Context) of
        true -> {ok, {menu(Id, editable_scopes(Context), Context), Rest}};
        false -> {error, eacces}
    end;
m_get(_, _, _) ->
    {error, unknown_path}.

scopes(Context) ->
    User = z_acl:user(Context),
    case m_admin:can_use_admin(Context) of
        false -> [];
        true ->
            Personal = #{
                key => <<"user:", (integer_to_binary(User))/binary>>,
                owner_id => User, title => ?__("My pins", Context), editable => true
            },
            [Personal | shared_scopes(pins, Context)]
    end.

%% The ACL determines scope identity, membership and management permissions.
-spec shared_scopes(pins | dashboard, z:context()) -> [scope()].
shared_scopes(Purpose, Context) ->
    Site = #{key => <<"site">>, title => ?__("Site", Context), editable => z_acl:is_admin(Context)},
    Shared = case z_notifier:first(#acl_admin_pin_scopes{site = Site, purpose = Purpose}, Context) of
        undefined -> [Site];
        Lists -> Lists
    end,
    [S || #{key := Key} = S <- Shared, shared_key(Key)].

shared_key(<<"user:", _/binary>>) -> false;
shared_key(Key) -> is_binary(Key) andalso Key =/= <<>>.

editable_scopes(Context) ->
    case z_acl:is_read_only(Context) of
        true -> [];
        false -> [S || #{editable := true} = S <- scopes(Context)]
    end.

menu(_Id, [], _Context) -> #{lists => [], pinned => false};
menu(Id, Scopes, Context) ->
    Keys = [K || #{key := K} <- Scopes],
    Pinned = z_db:q("select scope from admin_pin where rsc_id = $1 and scope = any($2::text[])",
        [Id, Keys], Context),
    #{
        lists => [S#{pinned => lists:member({K}, Pinned)} || #{key := K} = S <- Scopes],
        pinned => Pinned =/= []
    }.

lists_with_pages([], _Context) -> [];
lists_with_pages(Scopes, Context) ->
    Keys = [K || #{key := K} <- Scopes],
    Rows = z_db:q("select scope, rsc_id from admin_pin where scope = any($1::text[]) order by seq",
        [Keys], Context),
    Visible = [{K, Id} || {K, Id} <- Rows, z_acl:rsc_visible(Id, Context)],
    Pages = maps:groups_from_list(fun({K, _}) -> K end, fun({_, Id}) -> Id end, Visible),
    [
        S#{pages => Ids, editable => Editable andalso not z_acl:is_read_only(Context)}
        || #{key := K, editable := Editable} = S <- Scopes,
           {ok, Ids} <- [maps:find(K, Pages)]
    ].

%% Re-evaluate the current ACL even for signed postbacks from a stale menu.
-spec change(Key, Id, Action, Context) -> Result when
    Key :: binary(), Id :: m_rsc:resource_id(), Action :: pin | unpin | up | down,
    Context :: z:context(), Result :: ok | {error, term()}.
change(Key, Id, Action, Context) when is_integer(Id) ->
    case [S || #{key := K} = S <- editable_scopes(Context), K =:= Key] of
        [Scope] ->
            case z_acl:rsc_visible(Id, Context) andalso m_rsc:exists(Id, Context) of
                true -> update(Action, Scope, Id, Context);
                false -> {error, eacces}
            end;
        _ -> {error, eacces}
    end;
change(_, _, _, _) ->
    {error, badarg}.

update(pin, #{key := Key} = Scope, Id, Context) ->
    z_db:q("insert into admin_pin (scope, owner_id, rsc_id, creator_id)
            values ($1, $2, $3, $4) on conflict (scope, rsc_id) do nothing",
        [Key, maps:get(owner_id, Scope, undefined), Id, z_acl:user(Context)], Context),
    ok;
update(unpin, #{key := Key}, Id, Context) ->
    z_db:q("delete from admin_pin where scope = $1 and rsc_id = $2", [Key, Id], Context),
    ok;
update(Direction, #{key := Key}, Id, Context) when Direction =:= up; Direction =:= down ->
    case z_db:transaction(fun(Ctx) ->
        Rows = z_db:q("select rsc_id, seq from admin_pin where scope = $1 order by seq for update",
            [Key], Ctx),
        Visible = [R || {Page, _} = R <- Rows, z_acl:rsc_visible(Page, Ctx)],
        Ordered = case Direction of up -> lists:reverse(Visible); down -> Visible end,
        case lists:dropwhile(fun({Page, _}) -> Page =/= Id end, Ordered) of
            [{Id, A}, {Other, B} | _] ->
                2 = z_db:q("update admin_pin set seq = case when rsc_id = $2 then $4::bigint else $5::bigint end
                            where scope = $1 and rsc_id in ($2, $3)", [Key, Id, Other, B, A], Ctx),
                ok;
            _ -> ok
        end
    end, Context) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

install(Context) ->
    [] = z_db:q("create table if not exists admin_pin (
        scope text not null,
        owner_id int references rsc(id) on delete cascade,
        rsc_id int not null references rsc(id) on delete cascade,
        seq bigserial not null,
        created timestamptz not null default now(),
        creator_id int references rsc(id) on delete set null,
        primary key (scope, rsc_id)
    )", Context),
    [] = z_db:q("create index if not exists admin_pin_rsc_id on admin_pin (rsc_id)", Context),
    [] = z_db:q("create index if not exists admin_pin_owner_id on admin_pin (owner_id)", Context),
    [] = z_db:q("create index if not exists admin_pin_creator_id on admin_pin (creator_id)", Context),
    ok.
