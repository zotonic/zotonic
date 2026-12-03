%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Link policy for editors and site configuration.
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

-module(m_link_policy).
-behaviour(zotonic_model).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "frontend_developer", "backend_developer", "model",
        "html", "security", "configuration"
    ]
}).
-moduledoc("Link policy for editors and site configuration.

`m.link_policy.editor[id]` returns policy for a visible resource; approval controls
also require resource edit and property update permission. `editor` without an id
returns policy for a new resource (normal insert ACLs still apply on save).
`nofollow` and `noreferrer` expose the public site defaults, both true when unset.

For example, retrieve approval controls for the resource being edited:

```django
{% with m.link_policy.editor[id] as policy %}
    {% if policy.can_approve %}
        <p>{_ You can approve external URLs for this page. _}</p>
    {% endif %}
{% endwith %}
```

The editor policy is a map with these fields:

| Field | Value |
| --- | --- |
| `id` | Resource id, or `undefined` for a new resource. |
| `can_approve` | Whether the current user may change URL approvals. New resources still require insert permission when saved. |
| `urls` | List of approved, unescaped URL binaries; empty for a new resource. |
| `hosts` | Site hostname and host aliases for editor URL classification. |
| `nofollow` | Boolean default for new external links inserted by eligible editors. |
| `noreferrer` | Boolean indicating whether external links suppress referrer information. |

The model returns `enoent` for an unknown resource, `eacces` for an invisible
resource, and `unknown_path` for an unsupported model path. The default-setting
paths `m.link_policy.nofollow` and `m.link_policy.noreferrer` are public.

`site.link_nofollow` is a new-link default only for users with approval rights
(normally `use.mod_admin`, plus permission to edit the resource). For these
editors, true means the follow checkbox is unchecked after entering a new
external URL; false means checked. They can override this choice per URL.
An empty-URL dialog initially shows the checkbox checked; entering a URL
recalculates it. Existing external links reflect their stored URL approval.

Users without approval rights see status but no checkbox. Their unapproved
external URLs always receive nofollow, regardless of the configured default;
existing resource approvals remain effective. `site.link_noreferrer` applies to
all users independently of approval and defaults to true.

There are no model write routes: approvals are saved with normal resource updates.

`resanitize/2` re-applies current settings to an editable resource's stored HTML.
Configuration changes do not rewrite historical content automatically. To migrate
existing resources, call this function for the desired ids with an authorized
context. It preserves the resource allow-list and checks ordinary update ACLs.
This is a direct Erlang API, not a model write path:

```erlang
m_link_policy:resanitize(Id, Context).
```

It returns `{ok, Id}` or an error from the resource update, such as
`{error, eacces}` when the context lacks the required permissions.").

-include_lib("zotonic.hrl").
-export([m_get/3, resanitize/2]).

%% @doc Read the public nofollow/noreferrer defaults or an editor policy.
%% The editor path with a resource reference requires visibility and returns
%% enoent or eacces on failure. Without a reference it describes a new resource.
%% Successful reads return the value and unconsumed path; unsupported paths
%% return unknown_path. The message payload is unused.
-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"nofollow">> | Rest], _Msg, Context) ->
    {ok, {z_link_policy:setting(link_nofollow, Context), Rest}};
m_get([<<"noreferrer">> | Rest], _Msg, Context) ->
    {ok, {z_link_policy:setting(link_noreferrer, Context), Rest}};
m_get([<<"editor">>, Ref | Rest], _Msg, Context) ->
    case m_rsc:rid(Ref, Context) of
        undefined -> {error, enoent};
        Id ->
            case z_acl:rsc_visible(Id, Context) of
                true -> {ok, {editor(Id, Context), Rest}};
                false -> {error, eacces}
            end
    end;
m_get([<<"editor">>], _Msg, Context) ->
    {ok, {editor(undefined, Context), []}};
m_get(_, _, _) ->
    {error, unknown_path}.

%% @doc Build editor settings with unescaped approved URLs and local host names.
%% Existing resources require edit and property-update permission to approve
%% URLs; the caller checks visibility. For new resources, only property-insert
%% permission is checked here. Resource insert permission is checked on save.
editor(Id, Context) ->
    {CanApprove, Urls} = case Id of
        undefined ->
            {z_acl:is_allowed_prop(insert, undefined, <<"link_follow_url_list">>, Context), []};
        _ ->
            {z_acl:rsc_editable(Id, Context)
                andalso z_acl:is_allowed_prop(update, Id, <<"link_follow_url_list">>, Context),
             z_link_policy:stored_urls(m_rsc:p(Id, link_follow_url_list, Context))}
    end,
    Aliases = case m_site:get(hostalias, Context) of L when is_list(L) -> L; _ -> [] end,
    Hosts = [z_convert:to_binary(H) || H <- [z_context:hostname(Context) | Aliases]],
    #{
        id => Id,
        can_approve => CanApprove,
        urls => Urls,
        hosts => Hosts,
        nofollow => z_link_policy:setting(link_nofollow, Context),
        noreferrer => z_link_policy:setting(link_noreferrer, Context)
    }.

%% @doc Re-sanitize a resource's stored HTML using the current site link settings
%% and its existing URL approvals. Includes HTML in translations and nested
%% properties without escaping stored text again. Uses the ordinary resource
%% update path, including resource and changed-property ACL checks, and returns
%% its result. The URL approval list itself is preserved.
-spec resanitize(m_rsc:resource(), z:context()) -> {ok, integer()} | {error, term()}.
resanitize(Id, Context) ->
    m_rsc:update(Id,
        fun(_, Raw, _) -> {ok, z_link_policy:html_props(Raw)} end,
        [{is_escape_texts, false}], Context).
