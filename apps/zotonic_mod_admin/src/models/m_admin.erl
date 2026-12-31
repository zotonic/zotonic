%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2017-2026 Marc Worrell
%% @doc Model for mod_admin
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

-module(m_admin).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model", "content_authoring", "user_interface_and_interaction",
        "operator", "monitor"
    ]
}).
-moduledoc("
Use `m.admin` in templates to inspect maintenance, indexing progress and editor
defaults. For example, `{{ m.admin.maintenance.state }}` returns `normal`,
`draining`, `read_only` or `offline`. During a site transfer, inspect
`m.admin.maintenance.holds.transfer.phase` to see which action is pending.
The model omits private session data. The maintenance path returns
`{error, eacces}` without permission to use `mod_admin_config`.

```django
{% print m.admin.pivot_queue_count %}
{% if m.admin.rsc_dialog_is_published %} ... {% endif %}
```

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/maintenance` | Map with `state`, active `holds` and counts by task in `active_operations`. Requires permission to use `mod_admin_config`. |
| `get` | `/pivot_queue_count/...` | Return pivot queue counts as a map with `backlog` and `total` (requires `use` permission on `mod_admin`). |
| `get` | `/rsc_dialog_is_published/...` | Return whether the admin new-resource dialog defaults `is_published` to true. |
| `get` | `/rsc_dialog_is_dependent/...` | Return whether the admin new-resource dialog defaults `is_dependent` to true. |
| `get` | `/rsc_dialog_hide_dependent/...` | Return whether the `is_dependent` option is hidden in the admin new-resource dialog. |
| `get` | `/connect_predicates/+direction/+id` | Visible predicate ids allowed for new outgoing or incoming connections from the editor. |
| `get` | `/can_connect/+subject/+predicate` | Check edge insert rights for a displayed predicate independently of category restrictions. |
| `get` | `/can_disconnect/+subject/+predicate/+object` | Check delete permission for a specific edge. |
| `get` | `/edge_list_max_length/...` | Return the configured maximum number of edges shown in admin edge lists (`undefined` when unset). |
| `get` | `/connect_created_me/...` | Return whether newly created resources are auto-connected to the current user in admin flows. |
| `get` | `/is_notrack_refers/...` | Return whether admin “refers” views should avoid tracking referer updates (`mod_admin.is_notrack_refers`). |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").

-include_lib("zotonic_core/include/zotonic.hrl").

-export([m_get/3, can_use_admin/1]).

%% Dashboard preferences, pins and searches require an authenticated admin user.
-spec can_use_admin(z:context()) -> boolean().
can_use_admin(Context) ->
    is_integer(z_acl:user(Context)) andalso z_acl:is_allowed(use, mod_admin, Context).

-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([<<"maintenance">> | Rest], _Msg, Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context) of
        true -> {ok, {z_maintenance:status(Context), Rest}};
        false -> {error, eacces}
    end;
m_get([<<"connect_predicates">>, Direction, Rsc | Rest], _Msg, Context)
        when Direction =:= <<"outgoing">>; Direction =:= <<"incoming">> ->
    Id = m_rsc:rid(Rsc, Context),
    case is_integer(Id) andalso z_acl:rsc_visible(Id, Context) of
        true -> {ok, {connect_predicates(Direction, Id, Context), Rest}};
        false -> {error, eacces}
    end;
m_get([<<"can_connect">>, Subject, Predicate | Rest], _Msg, Context) ->
    S = m_rsc:rid(Subject, Context),
    P = m_rsc:rid(Predicate, Context),
    Allowed = is_integer(S) andalso z_acl:rsc_visible(S, Context)
        andalso can_connect(<<"outgoing">>, S, P, Context),
    {ok, {Allowed, Rest}};
m_get([<<"can_disconnect">>, Subject, Predicate, Object | Rest], _Msg, Context) ->
    S = m_rsc:rid(Subject, Context),
    P = m_rsc:rid(Predicate, Context),
    O = m_rsc:rid(Object, Context),
    Allowed = is_integer(S) andalso is_integer(P) andalso is_integer(O)
        andalso z_acl:rsc_visible(P, Context)
        andalso z_acl:rsc_visible(S, Context) andalso z_acl:rsc_visible(O, Context)
        andalso case m_predicate:id_to_name(P, Context) of
            {ok, Name} ->
                z_acl:is_allowed(delete, #acl_edge{subject_id = S, predicate = Name, object_id = O}, Context);
            _ -> false
        end,
    {ok, {Allowed, Rest}};
m_get([ <<"pivot_queue_count">> | Rest ], _Msg, Context) ->
    case z_acl:is_allowed(use, mod_admin, Context) of
        true ->
            Res = #{
                <<"backlog">> => z_pivot_rsc:queue_count_backlog(Context),
                <<"total">> => z_pivot_rsc:queue_count(Context)
            },
            {ok, {Res, Rest}};
        false ->
            {error, eacces}
    end;
m_get([ <<"rsc_dialog_is_published">> | Rest ], _Msg, Context) ->
    {ok, {m_config:get_boolean(mod_admin, rsc_dialog_is_published, Context), Rest}};
m_get([ <<"rsc_dialog_is_dependent">> | Rest ], _Msg, Context) ->
    {ok, {m_config:get_boolean(mod_admin, rsc_dialog_is_dependent, Context), Rest}};
m_get([ <<"rsc_dialog_hide_dependent">> | Rest ], _Msg, Context) ->
    {ok, {m_config:get_boolean(mod_admin, rsc_dialog_hide_dependent, Context), Rest}};
m_get([ <<"edge_list_max_length">> | Rest ], _Msg, Context) ->
    Len = case m_config:get_value(mod_admin, edge_list_max_length, Context) of
        <<>> -> undefined;
        LenS -> z_convert:to_integer(LenS)
    end,
    {ok, {Len, Rest}};
m_get([ <<"connect_created_me">> | Rest ], _Msg, Context) ->
    {ok, {m_config:get_boolean(mod_admin, connect_created_me, Context), Rest}};
m_get([ <<"is_notrack_refers">> | Rest ], _Msg, Context) ->
    {ok, {m_config:get_boolean(mod_admin, is_notrack_refers, Context), Rest}};
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.

%% Only the fixed endpoint is known here. Search results and edge writes
%% check both endpoints. Never cache this selection across editors.
connect_predicates(Direction, Id, Context) ->
    Candidates = case Direction of
        <<"outgoing">> ->
            lists:usort(m_predicate:for_subject(Id, Context));
        <<"incoming">> ->
            [ P || #{<<"id">> := P} <- maps:values(m_predicate:all(Context)),
                   valid_object(Id, P, Context) ]
    end,
    [ P || P <- Candidates, can_connect(Direction, Id, P, Context) ].

can_connect(Direction, Id, P, Context) ->
    is_integer(P) andalso z_acl:rsc_visible(P, Context)
        andalso not z_convert:to_bool(m_rsc:p(P, is_connections_hide, Context))
        andalso case m_predicate:id_to_name(P, Context) of
            {ok, Name} -> z_acl:is_allowed(insert, partial_edge(Direction, Id, Name), Context);
            _ -> false
        end.

valid_object(Id, P, Context) ->
    case m_predicate:object_category(P, Context) of
        [] -> true;
        Cats -> lists:any(fun(Cat) -> m_rsc:is_a(Id, Cat, Context) end, Cats)
    end.

partial_edge(<<"outgoing">>, Id, Name) -> #acl_edge{subject_id = Id, predicate = Name};
partial_edge(<<"incoming">>, Id, Name) -> #acl_edge{object_id = Id, predicate = Name}.
