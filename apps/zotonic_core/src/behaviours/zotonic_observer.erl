%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2025-2026 Marc Worrell
%% @doc Observer behaviour for all notifications. Use this behaviour
%% in your module file to allow type checking of your observers.
%% @end

%% Copyright 2025-2026 Marc Worrell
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

-module(zotonic_observer).
-author("Marc Worrell <marc@worrell.nl").

-include_lib("zotonic.hrl").
-include_lib("zotonic_file.hrl").


%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_storage", "media_management"]
}).
-doc("""
Resolve managed file storage operations. Records are defined in `zotonic_file.hrl`.

Type: [first](/id/doc_developerguide_notifications#notification-first).

`#filestore{}` properties:

* `action`: `lookup`, `exists`, `upload`, `delete`, `delete_status`, `cancel_delete`, `purge_previews`, `cafs_invalidate`, `cafs_adopt`, or `cafs_retire`.
* `path`: path relative to the site's files directory, such as `archive/example.jpg`.
  Deletion and deletion-status requests also accept `{prefix, Prefix}`.
* `local_path`: optional local filename used by `lookup` to prefer a retained local copy.
* `mime`: optional MIME type for upload queue metadata.
* `target_path`: canonical CAFS path for `cafs_adopt` and `cafs_retire`.
* `older_than`: timestamp text used by `purge_previews` as a fixed cutoff.
* `filename`: optional filename; the standard filestore handler does not use this field.

Return values depend on the action:

* `lookup`: `{ok, {filename, Filename, StoreEntry}}` or
  `{ok, {filezcache, Pid, StoreEntry}}`. `StoreEntry` is a map of backend metadata.
  A cache miss may start a download. Return `undefined` to fall back to local storage
  or another observer; it does not establish that the remote file is absent.
* `exists`: read-only registry check, without network I/O or cache writes. Return
  `true` for a non-deleted entry without a recorded read error, `false` if absent,
  or `{error, Reason}` if availability is uncertain. This is not a remote probe.
* `upload`: `ok` after queueing the upload, or `{error, Reason}`. This does not
  transfer file bytes. Queue insertion must participate in the caller's transaction.
* `delete`: `ok` after marking matching entries for delayed deletion, or an error.
  This does not confirm remote absence. Repeated requests must preserve retention.
* `cafs_invalidate`: evict a damaged cached copy for a fresh read. Return `ok`
  or `{error, Reason}`. Leave the registry and remote object intact.
* `cafs_adopt`: register an existing remote original at `target_path` without
  downloading it. Return `ok` or `{error, Reason}`. The caller holds the CAFS
  object lock and the handler must use the caller's transaction. The standard
  backend retargets the registry entry, retaining its remote URL; the caller must
  attach the logical filename in that same transaction.
* `cafs_retire`: retire the redundant legacy `path` only once `target_path` is
  healthy. Schedule normal retained deletion for redundant remote objects.
  Return `ok` or `{error, Reason}`;
  queued legacy uploads must finish first. Use the caller's transaction.
* `delete_status`: request delayed deletion and return `absent` only when neither
  remote entries nor queued uploads remain. Return `pending` while work remains,
  or `{error, Reason}` when unavailable or read-only. Exact paths and prefixes are
  supported. Repeated requests must preserve retention deadlines.
* `purge_previews`: delete a bounded batch of queued resizer uploads and mark remote
  generated previews for deletion, restricted to `preview/` and the `older_than`
  cutoff. Never delete `archive/preview/` images or medium originals. Return
  `pending` while more batches may remain, `ok` once remote deletion is queued,
  or `{error, Reason}`. Physical deletion follows backend retention. CAFS derivatives
  are handled separately by their reference-aware collector.
* `cancel_delete`: `true` when an undispatched deletion is cancelled or the path
  is absent; `false` once deletion may be in flight. Locking and cancellation must
  participate in the caller's transaction. An error is not confirmation of cancellation.

Return `undefined` for unhandled requests. A missing handler does not confirm
cancellation or remote absence. Backends persist the internal `site.filestore_used`
marker before accepting files. Core cleanup uses `z_file_request:delete_remote/2`
to distinguish local-only sites from an unavailable previously used backend.

Use a direct module observer for transaction-sensitive operations; passing work
to a separate process must not lose the caller's transaction or its locks.
See `module#mod_filestore` and `model#cafs` for storage and retention behavior.
""").
-callback observe_filestore(#filestore{}, z:context()) ->
    undefined | ok | boolean() | absent | pending | {error, term()} | {rollback, term()}
    | {ok, {filename, file:filename_all(), map()}} | {ok, {filezcache, pid(), map()}}.
-callback pid_observe_filestore(pid(), #filestore{}, z:context()) ->
    undefined | ok | boolean() | absent | pending | {error, term()} | {rollback, term()}
    | {ok, {filename, file:filename_all(), map()}} | {ok, {filezcache, pid(), map()}}.
-optional_callbacks([observe_filestore/2, pid_observe_filestore/3]).

%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_storage"]
}).
-doc("""
Perform a direct, synchronous filestore upload, download or deletion.

Type: [first](/id/doc_developerguide_notifications#notification-first).

Unlike `#filestore{action=upload}`, this request performs network I/O and does not
use the managed upload queue. Avoid sending it while holding database locks.
Return `ok` or `{error, Reason}`; `undefined` means no observer handled the request.

`#filestore_request{}` properties (defined in `zotonic_file.hrl`):

* `action`: `upload`, `download`, or `delete`.
* `remote`: backend-relative path, resolved through `#filestore_credentials_lookup{}`.
* `local`: local source for upload or destination for download; unused for deletion.
* `mime`: optional upload MIME type, guessed from the local file when omitted.
* `handler_pid`: reserved field; the standard handler ignores it and returns the
  result synchronously. It does not send a completion message to this PID.

The standard handler rejects uploads and deletions in read-only mode. Direct
requests do not establish managed media references or apply managed GC retention.
See `module#mod_filestore` for backend configuration.
""").
-callback observe_filestore_request(#filestore_request{}, z:context()) ->
    ok | {error, term()} | undefined.
-callback pid_observe_filestore_request(pid(), #filestore_request{}, z:context()) ->
    ok | {error, term()} | undefined.
-optional_callbacks([observe_filestore_request/2, pid_observe_filestore_request/3]).

%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_storage"]
}).
-doc("""
Resolve a local storage path to a remote service, destination and credentials.

Type: [first](/id/doc_developerguide_notifications#notification-first).

`#filestore_credentials_lookup{}` properties:

* `id`: optional resource id, available for resource-specific backend selection.
* `path`: backend-relative file path to store, read or delete.

Return `{ok, #filestore_credentials{}}` or `undefined` when not handled or no
credentials are configured. The standard handler selects the site's configured
service using the path; custom observers can also use the resource id.

The returned record contains `service` (backend identifier), `service_url` (base
URL), `location` (full destination URL), and `credentials` (backend-specific secret
configuration). These records are defined in `zotonic_file.hrl`. Do not expose
credentials in templates, logs or public API responses. `#filestore_credentials{}`
is a result record, not a separate notification.

See `module#mod_filestore` for supported services and configuration.
""").
-callback observe_filestore_credentials_lookup(#filestore_credentials_lookup{}, z:context()) ->
    {ok, #filestore_credentials{}} | undefined.
-callback pid_observe_filestore_credentials_lookup(pid(), #filestore_credentials_lookup{}, z:context()) ->
    {ok, #filestore_credentials{}} | undefined.
-optional_callbacks([observe_filestore_credentials_lookup/2, pid_observe_filestore_credentials_lookup/3]).

%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_storage"]
}).
-doc("""
Resolve credentials for a file already registered at a remote service and location.

Type: [first](/id/doc_developerguide_notifications#notification-first).

`#filestore_credentials_revlookup{}` properties:

* `service`: stored backend identifier, such as `<<"s3">>`.
* `location`: stored full remote URL.

Return `{ok, #filestore_credentials{}}` with `service`, `service_url`, `location`
and backend-specific `credentials`, or `undefined` when the request cannot be
handled. Records are defined in `zotonic_file.hrl`.

This reverse lookup preserves the stored location instead of deriving a new URL
from current upload settings. The standard handler only supplies credentials for
its configured service. Deletion separately checks that the stored URL matches
the configured service URL, protecting files after a database is copied to a
site with different storage settings. Never log or publish returned credentials.

See `module#mod_filestore` for service configuration and migration behavior.
""").
-callback observe_filestore_credentials_revlookup(#filestore_credentials_revlookup{}, z:context()) ->
    {ok, #filestore_credentials{}} | undefined.
-callback pid_observe_filestore_credentials_revlookup(pid(), #filestore_credentials_revlookup{}, z:context()) ->
    {ok, #filestore_credentials{}} | undefined.
-optional_callbacks([observe_filestore_credentials_revlookup/2, pid_observe_filestore_credentials_revlookup/3]).

%% Try to find the site for the request
%% Called when the request Host doesn't match any active site.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "routing_and_redirects", "http"]
}).
-doc("
Try to find the site for the request Called when the request Host doesn’t match any active site.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, #dispatch_redirect{}}` or `undefined`

`#dispatch_host{}` properties:

*   host: `binary`
*   path: `binary`
*   method: `binary`
*   protocol: `union`
").
-callback observe_dispatch_host(#dispatch_host{}, z:context()) -> {ok, #dispatch_redirect{}} | undefined.
-callback pid_observe_dispatch_host(pid(), #dispatch_host{}, z:context()) -> {ok, #dispatch_redirect{}} | undefined.

-optional_callbacks([ observe_dispatch_host/2, pid_observe_dispatch_host/3 ]).

%% Final try for dispatch, try to match the request.
%% Called when the site is known, but no match is found for the path
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "routing_and_redirects", "dispatch_rule"]
}).
-doc("
Final try for dispatch, try to match the request. Called when the site is known, but no match is found for the path

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, RscId::integer()}`, `{ok, #dispatch_match{}}`, `{ok, #dispatch_redirect{}}` or `undefined`

`#dispatch{}` properties:

*   host: `binary`
*   path: `binary`
*   method: `binary`
*   protocol: `union`
*   tracer_pid: `union`
").
-callback observe_dispatch(#dispatch{}, z:context()) -> {ok, Result} | undefined when
    Result :: m_rsc:resource_id()
            | #dispatch_match{}
            | #dispatch_redirect{}.
-callback pid_observe_dispatch(pid(), #dispatch{}, z:context()) -> {ok, Result} | undefined when
    Result :: m_rsc:resource_id()
            | #dispatch_match{}
            | #dispatch_redirect{}.

-optional_callbacks([ observe_dispatch/2, pid_observe_dispatch/3 ]).

%% Check and possibly modify the CSP response security headers
%% Accumulator is the modified CSP headers, notification is the default
%% set of CSP headers as provided by the Zotonic core routines.
%% Type: foldr
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "security", "http"]
}).
-doc("
Check and possibly modify the http response security headers All headers are in lowercase.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

`#content_security_header{}` properties:

*   child_src: `list`
*   connect_src: `list`
*   default_src: `list`
*   font_src: `list`
*   frame_src: `list`
*   img_src: `list`
*   manifest_src: `list`
*   media_src: `list`
*   object_src: `list`
*   script_src: `list`
*   script_src_elem: `list`
*   script_src_attr: `list`
*   style_src: `list`
*   style_src_elem: `list`
*   style_src_attr: `list`
*   worker_src: `list`
*   base_uri: `list`
*   sandbox: `list`
*   frame_ancestors: `list`
*   form_action: `list`
*   report_to: `list`
*   report_sample: `boolean`
").
-callback observe_content_security_header(Default, Acc, Context) -> Result when
    Default :: #content_security_header{},
    Acc :: #content_security_header{},
    Context :: z:context(),
    Result :: #content_security_header{}.
-callback pid_observe_content_security_header(pid(), Default, Acc, Context) -> Result when
    Default :: #content_security_header{},
    Acc :: #content_security_header{},
    Context :: z:context(),
    Result :: #content_security_header{}.

-optional_callbacks([ observe_content_security_header/3, pid_observe_content_security_header/4 ]).

%% Handle a content security report.
%% Type: notify_sync
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "security", "http"]
}).
-doc("
Handle a content security report

Type:

[notify_sync](/id/doc_developerguide_notifications#notification-notify-sync)

`controller_csp_report` forwards each accepted Reporting API CSP violation using
`z_notifier:notify_sync/2`. It checks that the request origin (or the Referer when
the origin is `null`) and the report URL are HTTPS URLs belonging to the site.
The report must have type `csp-violation` and a map as its body.

Reports with a `blockedURL` or `sourceFile` using `safari-extension:`,
`safari-web-extension:`, `chrome-extension:`, `moz-extension:` or
`ms-browser-extension:` are ignored before notification delivery. Inline and eval
violations without an identifiable extension URL are still forwarded.

Export `observe_content_security_report/2` in an active module to receive reports,
or `pid_observe_content_security_report/3` for an observer that also receives the
module process PID. Observer functions run synchronously in the request process;
their return values are ignored. Keep handling brief or delegate expensive work
to a worker. `mod_logging` uses the PID observer to store reports for the admin log.

All report data is browser-supplied and untrusted. The `url` is checked for site
membership, but is not escaped for output. The body is passed through unchanged:
validate field types and sanitize or escape data before storing or displaying it.
The origin and URL checks do not authenticate the sender.

`#content_security_report{}` properties:

*   `type`: `binary`, currently `<<\"csp-violation\">>`.
*   `url`: `binary`, the top-level report URL, checked to belong to the site.
*   `body`: `map`, the original report body with binary JSON keys, such as
    `<<\"blockedURL\">>`, `<<\"sourceFile\">>`, `<<\"documentURL\">>`,
    `<<\"effectiveDirective\">>`, `<<\"originalPolicy\">>`, `<<\"sample\">>`,
    `<<\"lineNumber\">>` and `<<\"columnNumber\">>`. Fields may be absent.
*   `user_agent`: `binary`, taken from `body.user_agent` when present, otherwise
    from the request's `User-Agent` header, and converted to a binary.

See also: https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Content-Security-Policy/report-to
").
-callback observe_content_security_report(#content_security_report{}, z:context()) -> any().
-callback pid_observe_content_security_report(pid(), #content_security_report{}, z:context()) -> any().

-optional_callbacks([ observe_content_security_report/2, pid_observe_content_security_report/3 ]).

%% Check and possibly modify the http response security headers
%% All headers are in lowercase.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "security", "http"]
}).
-doc("
Check and possibly modify the http response security headers All headers are in lowercase.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#security_headers{}` properties:

*   headers: `list`

This is called when the *security headers* are set for the request, which is done at the start of the request handling,
before any controller callback is called.

That is done so early to ensure that any returned payload has all required security headers.

The default security header list is:


```erlang
[
    % Content-Security-Policy is not added by default
    % {<<\"content-security-policy\">>, <<\"script-src 'self' 'nonce-'\">>}
    {<<\"x-xss-protection\">>, <<\"1\">>},
    {<<\"x-content-type-options\">>, <<\"nosniff\">>},
    {<<\"x-permitted-cross-domain-policies\">>, <<\"none\">>},
    {<<\"referrer-policy\">>, <<\"same-origin\">>},
    {<<\"x-frame-options\">>, <<\"SAMEORIGIN\">>}
]
```

If the controller option `allow_frame` is set to true then the `x-frame-options` header is not added.

The `security_headers` notification does a *first* to fetch the security headers. The default headers are passed in the
`headers` field of the notification.

If the notification returns a list with `<<\"content-security-policy\">>` then in the value of the
Content-Security-Policy header the string `'nonce-'` is replaced with the unique nonce for the request.

The nonce can de added to script tags:


```django
<script type=\"text/javascript\" nonce=\"{{ m.req.csp_nonce }}\">
    // Inline javascript here
</script>
```

It can be requested in Erlang code using:


```erlang
CSPNonce = z_context:csp_nonce(Context).
```

Or via the `m_req` model:


```erlang
CSPNonce = m_req:get(csp_nonce, Context).
```

Note that the nonce is only set iff the Context is a HTTP request context. It is *not* set for MQTT contexts.
").
-callback observe_security_headers(#security_headers{}, z:context()) -> Result when
    Result :: #security_headers{} | undefined.
-callback pid_observe_security_headers(pid(), #security_headers{}, z:context()) -> Result when
    Result :: #security_headers{} | undefined.

-optional_callbacks([ observe_security_headers/2, pid_observe_security_headers/3 ]).

%% Set CORS headers on the HTTP response.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "security", "http"]
}).
-doc("
Set CORS headers on the HTTP response.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#cors_headers{}` properties:

*   headers: `list`
").
-callback observe_cors_headers(#cors_headers{}, z:context()) -> Result when
    Result :: #cors_headers{} | undefined.
-callback pid_observe_cors_headers(pid(), #cors_headers{}, z:context()) -> Result when
    Result :: #cors_headers{} | undefined.

-optional_callbacks([ observe_cors_headers/2, pid_observe_cors_headers/3 ]).

%% Let all modules add resource specific response headers to the request.
%% The accumulator is the list of headers to be set.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "resource", "metadata", "http"]
}).
-doc("
Let all modules add resource specific response headers to the request. The accumulator is the list of headers to be set.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`list( {binary(), binary()} )`

`#resource_headers{}` properties:

*   id: `m_rsc:resource_id()|undefined`
").
-callback observe_resource_headers(#resource_headers{}, Acc, Context) -> Result when
    Acc :: [ {binary(), binary()} ],
    Context :: z:context(),
    Result :: [ {binary(), binary()} ].

-optional_callbacks([ observe_resource_headers/3 ]).

%% 'module_ready' - Sent when modules have changed, z_module_indexer reindexes all modules' templates, actions etc.
%% Type: notify_sync
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "module_management", "module", "monitor"]
}).
-doc("
Signals that the active modules or their indexed templates, actions, models, and other components have changed.

Type:

[notify_sync](/id/doc_developerguide_notifications#notification-notify-sync)
").
-callback observe_module_ready(module_ready, z:context()) -> any().
-callback pid_observe_module_ready(pid(), module_ready, z:context()) -> any().

-optional_callbacks([ observe_module_ready/2, pid_observe_module_ready/3 ]).

%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "backup_and_restore"]
}).
-doc("""
Sanitize data copied by a transfer link. The destination calls its observers
synchronously after restoring local configuration, module activation and scheduled
tasks, before installing local media, committing the database and restarting the site.
Only Copy emits this notification. Move and ordinary restores skip it.
Compare the two environment fields if the safeguard should apply only when
copying between different environments.

Use the supplied transaction context for database work. Read the imported rows
with `z_db` because caches may still contain the previous site's data. Return
`ok` or `undefined` on success. An error or exception aborts the copy.
Avoid irreversible side effects, as the transaction can still roll back.
`z_context:get(backup_source_filestore_locations, Context)` lists service and URL pairs without
credentials. Older senders and legacy storage can omit this information.

```erlang
observe_backup_post_restore(#backup_post_restore{
        source_environment = production,
        destination_environment = acceptance
    }, Context) ->
    _ = z_db:q("delete from my_outgoing_webhooks", Context),
    ok;
observe_backup_post_restore(_, _) ->
    ok.
```
""").
-callback observe_backup_post_restore(#backup_post_restore{}, z:context()) -> ok | undefined | {error, term()}.
-callback pid_observe_backup_post_restore(pid(), #backup_post_restore{}, z:context()) -> ok | undefined | {error, term()}.

-optional_callbacks([observe_backup_post_restore/2, pid_observe_backup_post_restore/3]).


%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "scheduled_and_background_work", "reliability"]
}).
-doc("""
Pause autonomous work when the first maintenance hold is applied to a site.
The site calls all observers before polling `maintenance_status`. Stop accepting
new work and return `ok` or `undefined` promptly. Report unfinished work through
`observe_maintenance_status/2` so the site can finish draining.

```erlang
observe_maintenance_prepare(#maintenance_prepare{}, Context) ->
    my_worker:pause(z_context:site(Context)),
    ok.
```
""").
-callback observe_maintenance_prepare(#maintenance_prepare{}, z:context()) -> ok | undefined.

%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "scheduled_and_background_work", "monitor"]
}).
-doc("""
Report whether a site's background work has drained. Return `busy` while a
worker is finishing an operation and `ok` or `undefined` when it is safe to
proceed. Zotonic polls all observers again after 500 ms while any remain busy.
Keep the check short and safe to repeat.

```erlang
observe_maintenance_status(#maintenance_status{}, Context) ->
    case my_worker:is_busy(z_context:site(Context)) of
        true -> busy;
        false -> ok
    end.
```
""").
-callback observe_maintenance_status(#maintenance_status{}, z:context()) -> ok | undefined | busy.

%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "scheduled_and_background_work", "monitor"]
}).
-doc("""
Observe changes to a site's effective maintenance state. The `previous` and
`state` fields use `normal`, `draining`, `read_only` or `offline`. Several holds
can overlap. Resume paused work only when the site is back to `normal`.
Use `z_maintenance:run/3` to admit work that must finish before maintenance.

```erlang
observe_maintenance_changed(#maintenance_changed{state = normal}, Context) ->
    my_worker:resume(z_context:site(Context));
observe_maintenance_changed(_, _) ->
    ok.
```
""").
-callback observe_maintenance_changed(#maintenance_changed{}, z:context()) -> term().
-optional_callbacks([observe_maintenance_prepare/2, observe_maintenance_status/2, observe_maintenance_changed/2]).

%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "backup_and_restore", "file_storage"]
}).
-doc("""
Describe source storage locations for a site transfer. Return a complete list
of maps with binary `service` and `url` keys, or `undefined` if the inventory is
unavailable. Include only public base URLs. Omit credentials, query strings
and fragments. The destination uses these roots to identify shared storage
when copying from production into another environment.

```erlang
observe_backup_filestore_locations(backup_filestore_locations, _Context) ->
    [#{<<"service">> => <<"s3">>, <<"url">> => <<"https://media.example.org/site">>}].
```
""").
-callback observe_backup_filestore_locations(backup_filestore_locations, z:context()) ->
    [map()] | undefined.
-optional_callbacks([observe_backup_filestore_locations/2]).

%% A module has been activated and started.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "module_management", "configure"]
}).
-doc("
A module has been activated and started.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#module_activate{}` properties:

*   module: `atom`
*   pid: `pid`
").
-callback observe_module_activate(#module_activate{}, z:context()) -> any().
-callback pid_observe_module_activate(pid(), #module_activate{}, z:context()) -> any().

-optional_callbacks([ observe_module_activate/2, pid_observe_module_activate/3 ]).

%% A module has been stopped and deactivated.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "module_management", "configure"]
}).
-doc("
A module has been stopped and deactivated.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#module_deactivate{}` properties:

*   module: `atom`
").
-callback observe_module_deactivate(#module_deactivate{}, z:context()) -> any().
-callback pid_observe_module_deactivate(pid(), #module_deactivate{}, z:context()) -> any().

-optional_callbacks([ observe_module_deactivate/2, pid_observe_module_deactivate/3 ]).

%% Get available content types and their dispatch rules
%% Example: {{<<"text">>, <<"html">>, []}, page}
%% A special dispatch rule is 'page_url', which refers to the page_url property of the resource.
%% Type: foldr
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "routing_and_redirects", "metadata"]
}).
-doc("
Get available content types and their dispatch rules Example: {{<<”text”>>, <<”html”>>, []}, page} A
special dispatch rule is ‘page_url’, which refers to the page_url property of the resource.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

`[{ContentType, DispatchRule}]`

`#content_types_dispatch{}` properties:

*   id: `m_rsc:resource()`
").
-callback observe_content_types_dispatch(#content_types_dispatch{}, Acc, Context) -> Result when
    Acc :: [ {ContentType, atom()} ],
    Context :: z:context(),
    Result :: [ {ContentType, atom()} ],
    ContentType :: {binary(), binary(), list()}.
-callback pid_observe_content_types_dispatch(pid(), #content_types_dispatch{}, Acc, Context) -> Result when
    Acc :: [ {ContentType, atom()} ],
    Context :: z:context(),
    Result :: [ {ContentType, atom()} ],
    ContentType :: {binary(), binary(), list()}.

-optional_callbacks([ observe_content_types_dispatch/3, pid_observe_content_types_dispatch/4 ]).


%% Check where to go after a user logs on.
%% Type: first
%% Return: a URL or ``undefined``
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
Check where to go after a user logs on.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

a URL or `undefined`

`#logon_ready_page{}` properties:

*   request_page: `union`
").
-callback observe_logon_ready_page(#logon_ready_page{}, z:context()) -> Result when
    Result :: binary() | undefined.
-callback pid_observe_logon_ready_page(pid(), #logon_ready_page{}, z:context()) -> Result when
    Result :: binary() | undefined.

-optional_callbacks([ observe_logon_ready_page/2, pid_observe_logon_ready_page/3 ]).

%% Handle a user logon. The posted query args are included.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
Handle a user logon. The posted query args are included. Return:: `{ok, UserId}` or `{error, Reason}`

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#logon_submit{}` properties:

*   payload: `map`
").
-callback observe_logon_submit(#logon_submit{}, z:context()) -> Result when
    Result :: {ok, UserId :: m_rsc:resource_id()}
            | {error, term()}
            | undefined.
-callback pid_observe_logon_submit(pid(), #logon_submit{}, z:context()) -> Result when
    Result :: {ok, UserId :: m_rsc:resource_id()}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_logon_submit/2, pid_observe_logon_submit/3 ]).

%% Check for logon options, called if logon_submit returns `undefined`.
%% This is used to fetch external (or local) authentication links for an
%% username.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
Check for logon options, called if logon_submit returns undefined. This is used to fetch external (or local)
authentication links for a username. Return:: `map()`

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#logon_options{}` properties:

*   payload: `map`
").
-callback observe_logon_options(#logon_options{}, Acc, Context) -> Result when
    Acc :: map(),
    Context :: z:context(),
    Result :: map().
-callback pid_observe_logon_options(pid(), #logon_options{}, Acc, Context) -> Result when
    Acc :: map(),
    Context :: z:context(),
    Result :: map().

-optional_callbacks([ observe_logon_options/3, pid_observe_logon_options/4 ]).

%% Request to send a verification to the user. Return ok or an error.
%% Handled by mod_signup to send out verification emails.
%% Type: first
%% Identity may be undefined, or is an identity used for the verification.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "send_and_receive"]
}).
-doc("
Request to send a verification to the user. Return ok or an error. Handled by mod_signup to send out verification
emails. Identity may be undefined, or is an identity used for the verification.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#identity_verification{}` properties:

*   user_id: `m_rsc:resource_id()`
*   identity: `undefined|m_identity:identity()`
").
-callback observe_identity_verification(#identity_verification{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_identity_verification(pid(), #identity_verification{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_identity_verification/2, pid_observe_identity_verification/3 ]).

%% Notify that a user's identity has been verified. Signals to modules
%% handling identities to mark this identity as verified. Handled by mod_admin_identity
%% to call the m_identity model for this type/key.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "edit"]
}).
-doc("
Notify that a user’s identity has been verified. Signals to modules handling identities to mark this identity as
verified. Handled by mod_admin_identity to call the m_identity model for this type/key.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#identity_verified{}` properties:

*   user_id: `m_rsc:resource_id()`
*   type: `m_identity:type()`
*   key: `m_identity:key()`
").
-callback observe_identity_verified(#identity_verified{}, z:context()) -> any().
-callback pid_observe_identity_verified(pid(), #identity_verified{}, z:context()) -> any().

-optional_callbacks([ observe_identity_verified/2, pid_observe_identity_verified/3 ]).

%% Check if passwords are matching. Uses the password hashing algorithms.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "security", "compare"]
}).
-doc("
Check if passwords are matching. Uses the password hashing algorithms.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#identity_password_match{}` properties:

*   rsc_id: `m_rsc:resource_id()|undefined`
*   password: `binary`
*   hash: `m_identity:hash()|tuple`
").
-callback observe_identity_password_match(#identity_password_match{}, z:context()) -> undefined | boolean().
-callback pid_observe_identity_password_match(pid(), #identity_password_match{}, z:context()) -> undefined | boolean().

-optional_callbacks([ observe_identity_password_match/2, pid_observe_identity_password_match/3 ]).

%% Notify that a user's identity has been updated by the identity model.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "edit"]
}).
-doc("
Notify that a user’s identity has been updated by the identity model.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#identity_update_done{}` properties:

*   action: `insert|update|delete|verify`
*   rsc_id: `m_rsc:resource_id()`
*   type: `binary`
*   key: `m_identity:key()|undefined`
*   is_verified: `boolean|undefined`
").
-callback observe_identity_update_done(#identity_update_done{}, z:context()) -> any().
-callback pid_observe_identity_update_done(pid(), #identity_update_done{}, z:context()) -> any().

-optional_callbacks([ observe_identity_update_done/2, pid_observe_identity_update_done/3 ]).

%% Handle a signup of a user, return the follow on page for after the signup.
%% Type: first
%% 'props' is a map with properties for the person resource (email, name, etc)
%% 'signup_props' is a proplist with 'identity' definitions and optional follow on url 'ready_page'
%% An identity definition is {Kind, Identifier, IsUnique, IsVerified}
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
Handle a signup of a user, return the follow on page for after the signup. Return `{ok, Url}` ‘props’ is a map with
properties for the person resource (email, name, etc) ‘signup_props’ is a proplist with ‘identity’ definitions
and optional follow on url ‘ready_page’ An identity definition is {Kind, Identifier, IsUnique, IsVerified}

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#signup_url{}` properties:

*   props: `map`
*   signup_props: `list`
").
-callback observe_signup_url(#signup_url{}, z:context()) -> Result when
    Result :: {ok, Url :: binary()}
            | undefined.
-callback pid_observe_signup_url(pid(), #signup_url{}, z:context()) -> Result when
    Result :: {ok, Url :: binary()}
            | undefined.

-optional_callbacks([ observe_signup_url/2, pid_observe_signup_url/3 ]).

%% Request a signup of a new or existing user. Arguments are similar to #signup_url{}
%% Type: first
%% Returns {ok, UserId} or {error, Reason}
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
Request a signup of a new or existing user. Arguments are similar to #signup_url{} Returns {ok, UserId} or
{error, Reason}

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#signup{}` properties:

*   id: `m_rsc:resource_id()|undefined`
*   props: `map`
*   signup_props: `list`
*   request_confirm: `boolean`
").
-callback observe_signup(#signup{}, z:context()) -> Result when
    Result :: {ok, UserId :: m_rsc:resource_id()}
            | {error, term()}
            | undefined.
-callback pid_observe_signup(pid(), #signup{}, z:context()) -> Result when
    Result :: {ok, UserId :: m_rsc:resource_id()}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_signup/2, pid_observe_signup/3 ]).

%% Signup failed, give the error page URL. Return {ok, Url} or undefined.
%% Reason is returned by the signup handler for the particular signup method (username, facebook etc)
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
Signup failed, give the error page URL. Return {ok, Url} or undefined. Reason is returned by the signup handler for
the particular signup method (username, facebook etc)

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#signup_failed_url{}` properties:

*   reason: `unknown`
").
-callback observe_signup_failed_url(#signup_failed_url{}, z:context()) -> Result when
    Result :: {ok, Url :: binary()}
            | undefined.
-callback pid_observe_signup_failed_url(pid(), #signup_failed_url{}, z:context()) -> Result when
    Result :: {ok, Url :: binary()}
            | undefined.

-optional_callbacks([ observe_signup_failed_url/2, pid_observe_signup_failed_url/3 ]).

%% signup_check
%% Check if the signup can be handled, a fold over all modules.
%% Fold argument/result is {ok, Props, SignupProps} or {error, Reason}
%% Type: foldl
%% Return: ``{ok, Props, SignupProps}`` or ``{error, Reason}``
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
signup_check Check if the signup can be handled, a fold over all modules. Fold argument/result is {ok, Props,
SignupProps} or {error, Reason}

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`{ok, Props, SignupProps}` or `{error, Reason}`

`#signup_check{}` properties:

*   props: `map`
*   signup_props: `list`
").
-callback observe_signup_check(signup_check, Acc, Context) -> Result when
    Acc :: {ok, Props, SignupProps} | {error, term()},
    Context :: z:context(),
    Result :: {ok, Props, SignupProps} | {error, term()},
    Props :: map(),
    SignupProps :: list().
-callback pid_observe_signup_check(pid(), signup_check, Acc, Context) -> Result when
    Acc :: {ok, Props, SignupProps} | {error, term()},
    Context :: z:context(),
    Result :: {ok, Props, SignupProps} | {error, term()},
    Props :: map(),
    SignupProps :: list().

-optional_callbacks([ observe_signup_check/3, pid_observe_signup_check/4 ]).


%% Signal that a user has been signed up (map, result is ignored)
%% Type: notify_sync
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
Signal that a user has been signed up (map, result is ignored)

Type:

[map](/id/doc_developerguide_notifications#notification-map)

Return:

`#signup_done{}` properties:

*   id: `m_rsc:resource()`
*   is_verified: `boolean`
*   props: `map`
*   signup_props: `list`
").
-callback observe_signup_done(#signup_done{}, z:context()) -> any().
-callback pid_observe_signup_done(pid(), #signup_done{}, z:context()) -> any().

-optional_callbacks([ observe_signup_done/2, pid_observe_signup_done/3 ]).


%% Signal that a user has been confirmed. (map, result is ignored)
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
Signal that a user has been confirmed. (map, result is ignored)

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#signup_confirm{}` properties:

*   id: `m_rsc:resource()`
").
-callback observe_signup_confirm(#signup_confirm{}, z:context()) -> any().
-callback pid_observe_signup_confirm(pid(), #signup_confirm{}, z:context()) -> any().

-optional_callbacks([ observe_signup_confirm/2, pid_observe_signup_confirm/3 ]).

%% Fetch the page a user is redirected to after signing up with a confirmed identity
%% Type: first
%% Return: a URL or ``undefined``
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "identity_and_accounts", "create"]
}).
-doc("
Fetch the page a user is redirected to after signing up with a confirmed identity

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

a URL or `undefined`

`#signup_confirm_redirect{}` properties:

*   id: `m_rsc:resource()`
*   request_page: `undefined | binary()`, the requested same-site destination.

The observer can override the requested destination. With no observer result,
signup uses the requested destination, the user's page, or the home page.
").
-callback observe_signup_confirm_redirect(#signup_confirm_redirect{}, z:context()) -> Result when
    Result :: URL
            | undefined,
    URL :: binary().
-callback pid_observe_signup_confirm_redirect(pid(), #signup_confirm_redirect{}, z:context()) -> Result when
    Result :: URL
            | undefined,
    URL :: binary().

-optional_callbacks([ observe_signup_confirm_redirect/2, pid_observe_signup_confirm_redirect/3 ]).

%% Notification to signal an inserted comment.
%% 'comment_id' is the id of the inserted comment, 'id' is the id of the resource commented on.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "comments_and_community", "create"]
}).
-doc("
Notification to signal an inserted comment. ‘comment_id’ is the id of the inserted comment, ‘id’ is the id of
the resource commented on.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#comment_insert{}` properties:

*   comment_id: `integer`
*   id: `m_rsc:resource_id()`
").
-callback observe_comment_insert(#comment_insert{}, z:context()) -> any().
-callback pid_observe_comment_insert(pid(), #comment_insert{}, z:context()) -> any().

-optional_callbacks([ observe_comment_insert/2, pid_observe_comment_insert/3 ]).

%% Notify that the session's language has been changed
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "localization_and_translation", "language_code", "edit"]
}).
-doc("
Notify that the session’s language has been changed

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#language{}` properties:

*   language: `atom`
").
-callback observe_language(#language{}, z:context()) -> any().
-callback pid_observe_language(pid(), #language{}, z:context()) -> any().

-optional_callbacks([ observe_language/2, pid_observe_language/3 ]).

%% Set the language of the context to a user's prefered language
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "localization_and_translation", "language_code", "edit"]
}).
-doc("
Set the language of the context to a user’s prefered language

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#set_user_language{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_set_user_language(#set_user_language{}, z:context()) -> z:context() | undefined.
-callback pid_observe_set_user_language(pid(), #set_user_language{}, z:context()) -> z:context() | undefined.

-optional_callbacks([ observe_set_user_language/2, pid_observe_set_user_language/3 ]).

%% Make a generated URL absolute, optionally called after url_rewrite by z_dispatcher
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "routing_and_redirects", "dispatch_rule", "url"
    ]
}).
-doc("
Make a generated URL absolute, optionally called after url_rewrite by z_dispatcher

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#url_abs{}` properties:

*   url: `unknown`
*   dispatch: `unknown`
*   dispatch_options: `unknown`
").
-callback observe_url_abs(#url_abs{}, z:context()) -> URL | undefined when
    URL :: binary().
-callback pid_observe_url_abs(pid(), #url_abs{}, z:context()) -> URL | undefined when
    URL :: binary().

-optional_callbacks([ observe_url_abs/2, pid_observe_url_abs/3 ]).

%% Rewrite a URL after it has been generated using the z_dispatcher
%% Type: foldl
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "routing_and_redirects", "dispatch_rule", "url"
    ]
}).
-doc("
Rewrite a URL after it has been generated using the z_dispatcher

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#url_rewrite{}` properties:

*   dispatch: `atom`
*   args: `list`
").
-callback observe_url_rewrite(#url_rewrite{}, Acc, z:context()) -> Result when
    Acc :: binary(),
    Result :: binary().
-callback pid_observe_url_rewrite(pid(), #url_rewrite{}, Acc, z:context()) -> Result when
    Acc :: binary(),
    Result :: binary().

-optional_callbacks([ observe_url_rewrite/3, pid_observe_url_rewrite/4 ]).

%% Rewrite a URL before it will be dispatched using the z_sites_dispatcher
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "routing_and_redirects", "dispatch_rule"]
}).
-doc("
Rewrite a URL before it will be dispatched using the z_sites_dispatcher

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#dispatch_rewrite{}` properties:

*   is_dir: `boolean`
*   path: `binary`
*   host: `unknown`
").
-callback observe_dispatch_rewrite(#dispatch_rewrite{}, Acc, z:context()) -> Acc1 when
    Acc :: {Tokens, Bindings},
    Tokens :: [ binary() ],
    Bindings :: list(),
    Acc1 :: {Tokens1, Bindings1},
    Tokens1 :: [ binary() ],
    Bindings1 :: list().
-callback pid_observe_dispatch_rewrite(pid(), #dispatch_rewrite{}, Acc, z:context()) -> Acc1 when
    Acc :: {Tokens, Bindings},
    Tokens :: [ binary() ],
    Bindings :: list(),
    Acc1 :: {Tokens1, Bindings1},
    Tokens1 :: [ binary() ],
    Bindings1 :: list().

-optional_callbacks([ observe_dispatch_rewrite/3, pid_observe_dispatch_rewrite/4 ]).

%% Request the SSL certificates for this site. The server_name property contains the hostname used by the client.
%% Type: first
%% Returns either 'undefined' or a list of ssl options (type ssl:ssl_option())
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "tls_and_certificates", "configure"]
}).
-doc("
Request the SSL certificates for this site. The server_name property contains the hostname used by the client. (first)
Returns either ‘undefined’ or a list of ssl options (type ssl:ssl_option())

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#ssl_options{}` properties:

*   server_name: `binary`
").
-callback observe_ssl_options(#ssl_options{}, z:context()) -> SSLOptions | undefined when
    SSLOptions :: {ok, list( ssl:tls_option() )}.
-callback pid_observe_ssl_options(pid(), #ssl_options{}, z:context()) -> SSLOptions | undefined when
    SSLOptions :: {ok, list( ssl:tls_option() )}.

-optional_callbacks([ observe_ssl_options/2, pid_observe_ssl_options/3 ]).

%% Used in the admin to fetch the possible blocks for display
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_authoring", "structured_data", "query"]
}).
-doc("
Used in the admin to fetch the possible blocks for display

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#admin_edit_blocks{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_admin_edit_blocks(#admin_edit_blocks{}, Acc, z:context()) -> Result when
    Acc :: BlockGroups,
    Result :: BlockGroups,
    BlockGroups :: [ {Prio, SectionTitle, BlockTypes} ],
    Prio :: integer(),
    SectionTitle :: binary() | string() | z:trans(),
    BlockTypes :: [ {atom(), binary() | string() | z:trans()}].
-callback pid_observe_admin_edit_blocks(pid(), #admin_edit_blocks{}, Acc, z:context()) -> Result when
    Acc :: BlockGroups,
    Result :: BlockGroups,
    BlockGroups :: [ {Prio, SectionTitle, BlockTypes} ],
    Prio :: integer(),
    SectionTitle :: binary() | string() | z:trans(),
    BlockTypes :: [ {atom(), binary() | string() | z:trans()}].

-optional_callbacks([ observe_admin_edit_blocks/3, pid_observe_admin_edit_blocks/4 ]).

%% Used in the admin to process a submitted resource form's query args.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_authoring", "forms", "edit"]
}).
-doc("
Used in the admin to process a submitted resource form

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#admin_rscform{}` properties:

*   id: `m_rsc:resource_id()`
*   is_a: `list`
").
-callback observe_admin_rscform(#admin_rscform{}, Acc, z:context()) -> Result when
    Acc :: Props,
    Result :: Props,
    Props :: [ {binary(), z:qvalue()} ].
-callback pid_observe_admin_rscform(pid(), #admin_rscform{}, Acc, z:context()) -> Result when
    Acc :: Props,
    Result :: Props,
    Props :: [ {binary(), z:qvalue()} ].

-optional_callbacks([ observe_admin_rscform/3, pid_observe_admin_rscform/4 ]).

%% Used for fetching the menu in the admin. The menu items are expected to be of the
%% type #menu_item{}, as defined in mod_menu.hrl
%% Type: foldl
%% Return: list of admin menu items
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "navigation", "module", "query"]
}).
-doc("
Used for fetching the menu in the admin.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

list of admin menu items

`#admin_menu{}` properties: none



Example
-------

By observing this notification, you can add your own menu items to the admin menu. The `admin_menu` notification is a
fold which build up the menu, allowing each callback to add and remove menu items as they wish.

For example, this add a menu separator and an “edit homepage” button to the “content” submenu:


```erlang
-include_lib(\"zotonic_core/include/zotonic.hrl\").
-include_lib(\"zotonic_mod_admin/include/admin_menu.hrl\").

observe_admin_menu(#admin_menu{}, Acc, _Context) ->
[
    #menu_separator{parent=admin_content},
    #menu_item{
        id=admin_edit_homepage,
        parent=admin_content,
        label=\"Edit homepage\",
        url={admin_edit_rsc, [{id, page_home}]}
    } |Acc
].
```

The default submenu names are admin_content, admin_structure, admin_modules, admin_auth and admin_system, but
you are free to add your own submenus.
").
-callback observe_admin_menu(#admin_menu{}, Acc, z:context()) -> Result when
    Acc :: MenuItems,
    Result :: MenuItems,
    MenuItems :: [ term() ].
-callback pid_observe_admin_menu(pid(), #admin_menu{}, Acc, z:context()) -> Result when
    Acc :: MenuItems,
    Result :: MenuItems,
    MenuItems :: [ term() ].

-optional_callbacks([ observe_admin_menu/3, pid_observe_admin_menu/4 ]).

%% Type: foldl
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "user_interface_and_interaction", "module", "configuration"
    ]
}).
-doc("""
Register panels that the current user can add to the admin dashboard.

Type: [foldl](/id/doc_developerguide_notifications#notification-foldl)

`#admin_dashboard_panels{}` has no fields. The accumulator starts as
`[]`. Prepend your `m_admin_dashboard:panel()` maps and return the list.
Return the accumulator unchanged if the user lacks access.

Each panel needs a stable, unique `id` (atom or binary), a `title` and a
trusted template filename as a binary. The initial order uses ascending
`sort` (default 1000), then the panel ID. Set `is_default => false` to
offer the panel in Customize without enabling it by default.

```erlang
observe_admin_dashboard_panels(#admin_dashboard_panels{}, Acc, Context) ->
    case z_acl:is_allowed(use, mod_news, Context) of
        true ->
            [#{id => mod_news_latest, title => ?__("Latest news", Context),
               template => <<"_dashboard_news.tpl">>, sort => 250, lazy => true} | Acc];
        false ->
            Acc
    end.
```

Keep registration cheap. With `lazy => true` the template renders when the
panel comes into view. Fetch data and recheck permissions at render time.
See [Dashboard panels and layout](model#admin_dashboard) for display options.
""").
-callback observe_admin_dashboard_panels(#admin_dashboard_panels{}, [map()], z:context()) -> [map()].
-doc("Process observer for `admin_dashboard_panels`. The first argument is the module PID.").
-callback pid_observe_admin_dashboard_panels(pid(), #admin_dashboard_panels{}, [map()], z:context()) -> [map()].
-optional_callbacks([observe_admin_dashboard_panels/3, pid_observe_admin_dashboard_panels/4]).

%% Type: foldl
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "content_authoring", "logging_and_monitoring", "query"
    ]
}).
-doc("""
Add links to the **Needs attention** panel on the admin dashboard.

Type: [foldl](/id/doc_developerguide_notifications#notification-foldl)

`#admin_dashboard_attention{}` has no fields. The accumulator starts as
`[]`. Prepend `m_admin_attention:item()` maps for work the current user
can access. Return the accumulator unchanged if there is nothing to add.

Supply a `title` and integer `sort` for each item. The panel groups items
under `failed`, `review` (default) or `schedule` and sorts each group by
ascending `sort`. For a pages overview, supply `filters` as query arguments.
The model uses the same filters to count matches and build the link.

```erlang
observe_admin_dashboard_attention(#admin_dashboard_attention{}, Acc, Context) ->
    [#{title => ?__("Unpublished pages I created", Context), sort => 100,
       filters => [{<<"qattention">>, <<"drafts">>}]} | Acc].
```

For another destination, supply `count`, `dispatch` and `args` instead of
`filters`. Check access to the destination and count only entries visible
to the user. The [attention model](model#admin_attention) omits zero counts
and items whose destination cannot be resolved.
""").
-callback observe_admin_dashboard_attention(#admin_dashboard_attention{}, [map()], z:context()) -> [map()].
-doc("Process observer for `admin_dashboard_attention`. The first argument is the module PID.").
-callback pid_observe_admin_dashboard_attention(pid(), #admin_dashboard_attention{}, [map()], z:context()) -> [map()].
-optional_callbacks([observe_admin_dashboard_attention/3, pid_observe_admin_dashboard_attention/4]).

%% Fetch the menu id belonging to a certain resource.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "navigation", "resource", "query"]
}).
-doc("
Fetch the menu id belonging to a certain resource

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#menu_rsc{}` properties:

*   id: `m_rsc:resource()`
").
-callback observe_menu_rsc(#menu_rsc{}, z:context()) -> m_rsc:resource() | undefined.
-callback pid_observe_menu_rsc(pid(), #menu_rsc{}, z:context()) -> m_rsc:resource() | undefined.

-optional_callbacks([ observe_menu_rsc/2, pid_observe_menu_rsc/3 ]).

%% Fold for mapping non-iolist output to iolist values.
%% Used when outputting a rendered HTML tree.
%% Folded accumulator is: { MixedHtml, Context }
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "html", "render"]
}).
-doc("
Fold for mapping non-iolist output to iolist values.

Used when outputting a rendered HTML tree. Folded accumulator is: { MixedHtml, Context }

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#output_html{}` properties:

*   html: `term`
").
-callback observe_output_html(#output_html{}, Acc, z:context()) -> Result when
    Acc :: {MixedHtml, Context},
    Result :: {MixedHtml, Context},
    Context :: z:context(),
    MixedHtml :: binary() | list().
-callback pid_observe_output_html(pid(), #output_html{}, Acc, z:context()) -> Result when
    Acc :: {MixedHtml, Context},
    Result :: {MixedHtml, Context},
    Context :: z:context(),
    MixedHtml :: binary() | list().

-optional_callbacks([ observe_output_html/3, pid_observe_output_html/4 ]).

%% An activity in Zotonic. When this is handled as a notification then return a list
%% of patterns matching this activity.  These patterns are then used to find interested
%% subscribers.
%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "messaging_and_pubsub", "send_and_receive"]
}).
-doc("
An activity in Zotonic. When this is handled as a notification then return a list of patterns matching this activity.
These patterns are then used to find interested subscribers.

Type:

[map](/id/doc_developerguide_notifications#notification-map)

Return:

`#activity{}` properties:

*   version: `pos_integer`
*   posted_time: `unknown`
*   actor: `unknown`
*   verb: `atom`
*   object: `unknown`
*   target: `unknown`
").
-callback observe_activity(#activity{}, z:context()) -> Patterns when
    Patterns :: [ term() ].
-callback pid_observe_activity(pid(), #activity{}, z:context()) -> Patterns when
    Patterns :: [ term() ].

-optional_callbacks([ observe_activity/2, pid_observe_activity/3 ]).

%% Push a list of activities via a 'channel' (eg 'email') to a recipient.
%% The activities are a list of #activity{} records.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "messaging_and_pubsub", "send_and_receive"]
}).
-doc("
Push a list of activities via a ‘channel’ (eg ‘email’) to a recipient. The activities are a list of
#activity{} records.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#activity_send{}` properties:

*   recipient_id: `unknown`
*   channel: `unknown`
*   queue: `unknown`
*   activities: `list`
").
-callback observe_activity_send(#activity_send{}, z:context()) -> undefined | ok.
-callback pid_observe_activity_send(pid(), #activity_send{}, z:context()) -> undefined | ok.

-optional_callbacks([ observe_activity_send/2, pid_observe_activity_send/3 ]).

%% Notification sent to a site when e-mail for that site is received
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_receiving", "send_and_receive"]
}).
-doc("
Notification sent to a site when e-mail for that site is received

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#email_received{}` properties:

*   to: `binary`
*   from: `undefined|binary`
*   localpart: `binary`
*   localtags: `list`
*   domain: `binary`
*   reference: `binary`
*   email: `record`
*   headers: `list`
*   is_bulk: `boolean`
*   is_auto: `boolean`
*   decoded: `unknown`
*   raw: `unknown`
").
-callback observe_email_received(#email_received{}, z:context()) -> Result when
    Result :: undefined
            | {ok, MsgId :: binary()}
            | {ok, term()}
            | ok
            | {error, term()}
            | undefined.
-callback pid_observe_email_received(pid(), #email_received{}, z:context()) -> Result when
    Result :: undefined
            | {ok, MsgId :: binary()}
            | {ok, term()}
            | ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_email_received/2, pid_observe_email_received/3 ]).

% % E-mail received notification:
% % {z_convert:to_atom(Notification), received, UserId, ResourceId, Received}
% % The {Notification, UserId, ResourceId} comes from m_email_receive_recipient:get_by_recipient/2.


%% Check if an email address is blocked
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "boolean", "validate"]
}).
-doc("
Check if an email address is blocked

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#email_is_blocked{}` properties:

*   recipient: `binary`
").
-callback observe_email_is_blocked(#email_is_blocked{}, z:context()) -> boolean() | undefined.
-callback pid_observe_email_is_blocked(pid(), #email_is_blocked{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_email_is_blocked/2, pid_observe_email_is_blocked/3 ]).

%% Check if an email address is safe to send email to. The email address is not blocked
%% and is not marked as bouncing.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "boolean", "validate"]
}).
-doc("
Check if an email address is safe to send email to. The email address is not blocked and is not marked as bouncing.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#email_is_recipient_ok{}` properties:

*   recipient: `binary`
").
-callback observe_email_is_recipient_ok(#email_is_recipient_ok{}, z:context()) -> boolean() | undefined.
-callback pid_observe_email_is_recipient_ok(pid(), #email_is_recipient_ok{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_email_is_recipient_ok/2, pid_observe_email_is_recipient_ok/3 ]).

%% Email status notification, sent when the validity of an email recipient changes
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "monitor"]
}).
-doc("
Email status notification, sent when the validity of an email recipient changes

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#email_status{}` properties:

*   recipient: `binary`
*   is_valid: `boolean`
*   is_final: `boolean`
*   is_manual: `boolean`
").
-callback observe_email_status(#email_status{}, z:context()) -> any().
-callback pid_observe_email_status(pid(), #email_status{}, z:context()) -> any().

-optional_callbacks([ observe_email_status/2, pid_observe_email_status/3 ]).

%% Bounced e-mail notification.  The recipient is the e-mail that is bouncing. When the
%% the message_nr is unknown the it is set to 'undefined'. This can happen if it is a "late bounce".
%% If the recipient is defined then the Context is the depickled z_email:send/2 context.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "monitor"]
}).
-doc("
Bounced e-mail notification. The recipient is the e-mail that is bouncing. When the the message_nr is unknown the it
is set to ‘undefined’. This can happen if it is a “late bounce”. If the recipient is defined then the Context is
the depickled z_email:send/2 context.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#email_bounced{}` properties:

*   message_nr: `binary|undefined`
*   recipient: `binary|undefined`
").
-callback observe_email_bounced(#email_bounced{}, z:context()) -> any().
-callback pid_observe_email_bounced(pid(), #email_bounced{}, z:context()) -> any().

-optional_callbacks([ observe_email_bounced/2, pid_observe_email_bounced/3 ]).

%% Notify that we could send an e-mail (there might be a bounce later...)
%% The Context is the depickled z_email:send/2 context.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "monitor"]
}).
-doc("
Notify that we sent an e-mail (there might be a bounce later...) The Context is the depickled z_email:send/2 context.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#email_sent{}` properties:

*   message_nr: `binary`
*   recipient: `binary`
*   is_final: `boolean`
").
-callback observe_email_sent(#email_sent{}, z:context()) -> any().
-callback pid_observe_email_sent(pid(), #email_sent{}, z:context()) -> any().

-optional_callbacks([ observe_email_sent/2, pid_observe_email_sent/3 ]).

%% Notify that we could NOT send an e-mail (there might be a bounce later...)
%% The Context is the depickled z_email:send/2 context.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "monitor"]
}).
-doc("
Notify that we could NOT send an e-mail (there might be a bounce later...) The Context is the depickled z_email:send/2 context.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#email_failed{}` properties:

*   message_nr: `binary`
*   recipient: `binary`
*   is_final: `boolean`
*   reason: `bounce|retry|illegal_address|smtphost|sender_disabled|error`
*   retry_ct: `non_neg_integer|undefined`
*   status: `binary|tuple|undefined`
").
-callback observe_email_failed(#email_failed{}, z:context()) -> any().
-callback pid_observe_email_failed(pid(), #email_failed{}, z:context()) -> any().

-optional_callbacks([ observe_email_failed/2, pid_observe_email_failed/3 ]).

%% Return the options for the DKIM signature on outgoing emails. Called during
%% email encoding.
%% Type: first
%% Return: ``list()`` options for the DKIM signature
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "email_delivery", "send_and_receive", "dkim"
    ]
}).
-doc("
Return the options for the DKIM signature on outgoing emails. Called during email encoding.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`list()` options for the DKIM signature

`#email_dkim_options{}` properties: none
").
-callback observe_email_dkim_options(#email_dkim_options{}, z:context()) -> Result when
    Result :: DKIMOptions
            | undefined,
    DKIMOptions :: list( {atom(), term()} ).
-callback pid_observe_email_dkim_options(pid(), #email_dkim_options{}, z:context()) -> Result when
    Result :: DKIMOptions
            | undefined,
    DKIMOptions :: list( {atom(), term()} ).

-optional_callbacks([ observe_email_dkim_options/2, pid_observe_email_dkim_options/3 ]).

%% Request to send an email using special email senders, for example using
%% proxy APIs. If no sender is found then the email is sent using the built-in smtp
%% server. The email is completely mime encoded.
%% The Context is the depickled z_email:send/2 context.
%% Type: first
%% Return: ``{ok, Status}`` where status is a binary; or
%%         ``smtp`` use the built-in smtp server; or
%%         ``{error, Reason::atom(), {FailureType, Host, Message}}`` when FailureType
%%         is one of ``permanent_failure`` or ``temporary_failure``.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "send_and_receive"]
}).
-doc("
Add a handler for receiving e-mail notifications

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, LocalFrom}`, the unique localpart of an e-mail address on this server.

`#email_send_encoded{}` properties:

*   message_nr: `binary`
*   from: `binary`
*   to: `binary`
*   encoded: `binary`
*   options: `gen_smtp_client:options()`
").
-callback observe_email_send_encoded(#email_send_encoded{}, z:context()) -> Result when
    Result :: {ok, binary()}
            | {ok, term()}
            | {error, Reason, {FailureType, Host, Message}}
            | {error, term()}
            | smtp
            | undefined,
    Reason :: term(),
    FailureType :: permanent_failure | temporary_failure,
    Host :: string() | binary(),
    Message :: term().
-callback pid_observe_email_send_encoded(pid(), #email_send_encoded{}, z:context()) -> Result when
    Result :: {ok, binary()}
            | {ok, term()}
            | {error, Reason, {FailureType, Host, Message}}
            | {error, term()}
            | smtp
            | undefined,
    Reason :: term(),
    FailureType :: permanent_failure | temporary_failure,
    Host :: string() | binary(),
    Message :: term().

-optional_callbacks([ observe_email_send_encoded/2, pid_observe_email_send_encoded/3 ]).

%% Add a handler for receiving e-mail notifications
%% Type: first
%% Return: ``{ok, LocalFrom}``, the unique localpart of an e-mail address on this server.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "send_and_receive"]
}).
-doc("
Add a handler for receiving e-mail notifications

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, LocalFrom}`, the unique localpart of an e-mail address on this server.

`#email_add_handler{}` properties:

*   notification: `unknown`
*   user_id: `unknown`
*   resource_id: `unknown`
").
-callback observe_email_add_handler(#email_add_handler{}, z:context()) -> Result when
    Result :: {ok, LocalForm :: binary()}
            | undefined.
-callback pid_observe_email_add_handler(pid(), #email_add_handler{}, z:context()) -> Result when
    Result :: {ok, LocalForm :: binary()}
            | undefined.

-optional_callbacks([ observe_email_add_handler/2, pid_observe_email_add_handler/3 ]).

-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "send_and_receive"]
}).
-doc("
Add a handler for receiving e-mail notifications

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, LocalFrom}`, the unique localpart of an e-mail address on this server.

`#email_ensure_handler{}` properties:

*   notification: `unknown`
*   user_id: `unknown`
*   resource_id: `unknown`
").
-callback observe_email_ensure_handler(#email_ensure_handler{}, z:context()) -> Result when
    Result :: {ok, LocalForm :: binary()}
            | undefined.
-callback pid_observe_email_ensure_handler(pid(), #email_ensure_handler{}, z:context()) -> Result when
    Result :: {ok, LocalForm :: binary()}
            | undefined.

-optional_callbacks([ observe_email_ensure_handler/2, pid_observe_email_ensure_handler/3 ]).

%% Drop an e-mail handler for a user/resource id. (notify).
%% The notification, user and resource should be the same as when the handler was registered.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "email_delivery", "send_and_receive"]
}).
-doc("
Drop an e-mail handler for a user/resource id. (notify). The notification, user and resource should be the same as when
the handler was registered.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#email_drop_handler{}` properties:

*   notification: `unknown`
*   user_id: `unknown`
*   resource_id: `unknown`
").
-callback observe_email_drop_handler(#email_drop_handler{}, z:context()) -> any().
-callback pid_observe_email_drop_handler(pid(), #email_drop_handler{}, z:context()) -> any().

-optional_callbacks([ observe_email_drop_handler/2, pid_observe_email_drop_handler/3 ]).

%% Send a page to a mailinglist (notify)
%% Use {single_test_address, Email} when sending to a specific e-mail address.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "mailing_lists", "send_and_receive"]
}).
-doc("
Send a page to a mailinglist (notify) Use {single_test_address, Email} when sending to a specific e-mail address.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#mailinglist_mailing{}` properties:

*   list_id: `union`
*   email: `union`
*   page_id: `m_rsc:resource()`
*   options: `list`
").
-callback observe_mailinglist_mailing(#mailinglist_mailing{}, z:context()) -> any().
-callback pid_observe_mailinglist_mailing(pid(), #mailinglist_mailing{}, z:context()) -> any().

-optional_callbacks([ observe_mailinglist_mailing/2, pid_observe_mailinglist_mailing/3 ]).


%% Send a welcome or goodbye message to the given recipient.
%% The recipient is either a recipient-id or a recipient props.
%% 'what' is send_welcome, send_confirm, send_goobye or silent.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "mailing_lists", "send_and_receive"]
}).
-doc("
Send a welcome or goodbye message to the given recipient. The recipient is either a recipient-id or a recipient props.
‘what’ is send_welcome, send_confirm, send_goobye or silent.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#mailinglist_message{}` properties:

*   what: `send_welcome|send_confirm|send_goodbye|silent`
*   list_id: `m_rsc:resource()`
*   recipient: `proplists:proplist()|integer`
").
-callback observe_mailinglist_message(#mailinglist_message{}, z:context()) -> any().
-callback pid_observe_mailinglist_message(pid(), #mailinglist_message{}, z:context()) -> any().

-optional_callbacks([ observe_mailinglist_message/2, pid_observe_mailinglist_message/3 ]).

%% Save (and update) the complete category hierarchy
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "categorization", "category", "edit"]
}).
-doc("
Save (and update) the complete category hierarchy

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#category_hierarchy_save{}` properties:

*   tree: `unknown`
").
-callback observe_category_hierarchy_save(#category_hierarchy_save{}, z:context()) -> any().
-callback pid_observe_category_hierarchy_save(pid(), #category_hierarchy_save{}, z:context()) -> any().

-optional_callbacks([ observe_category_hierarchy_save/2, pid_observe_category_hierarchy_save/3 ]).

%% Save the menu tree of a menu resource
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "navigation", "collection", "edit"]
}).
-doc("
Save the menu tree of a menu resource

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#menu_save{}` properties:

*   id: `unknown`
*   tree: `unknown`
").
-callback observe_menu_save(#menu_save{}, z:context()) -> any().
-callback pid_observe_menu_save(pid(), #menu_save{}, z:context()) -> any().

-optional_callbacks([ observe_menu_save/2, pid_observe_menu_save/3 ]).

%% Signal that the hierarchy underneath a resource has been changed by mod_menu
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "navigation", "resource", "edit"]
}).
-doc("
Signal that the hierarchy underneath a resource has been changed by mod_menu

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#hierarchy_updated{}` properties:

*   root_id: `binary|integer`
*   predicate: `atom`
*   inserted_ids: `list`
*   deleted_ids: `list`
").
-callback observe_hierarchy_updated(#hierarchy_updated{}, z:context()) -> any().
-callback pid_observe_hierarchy_updated(pid(), #hierarchy_updated{}, z:context()) -> any().

-optional_callbacks([ observe_hierarchy_updated/2, pid_observe_hierarchy_updated/3 ]).

-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "query"]
}).
-doc("""
Convert raw stored resource data to its current representation.

Use this notification for resource migrations, including changes to property
structures and serialization formats, such as converting legacy `props` values
to JSON-friendly structures for `props_json`.

Type: [foldr](/id/doc_developerguide_notifications#notification-foldr)

Runs after decoding stored properties, before caching and `rsc_get`. It also
runs when the database layer reads existing `rsc` properties to merge an update;
that accumulator contains only custom properties, without database columns
(`is_props_only = true`). Full raw resource reads set `is_props_only = false`.

Observers must be idempotent and only convert stored data. Every returned value
must be suitable for saving in the `rsc` record. Do not add computed fields,
request-specific values, or perform database writes. Use `rsc_get` for computed
fields. Reads themselves do not persist the conversion.

`#rsc_get_raw{}` properties:

* id: `m_rsc:resource_id()`
* is_props_only: `boolean()`, defaults to `false`. `true` means only the merged
  `props`/`props_json` properties; `false` means the full raw resource record.
""").
-callback observe_rsc_get_raw(#rsc_get_raw{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().
-callback pid_observe_rsc_get_raw(pid(), #rsc_get_raw{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().

-optional_callbacks([ observe_rsc_get_raw/3, pid_observe_rsc_get_raw/4 ]).

%% Resource is read, opportunity to add computed fields
%% Used in a foldr with the read properties as accumulator.
%% Type: foldr
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "query"]
}).
-doc("
Resource is read, opportunity to add computed fields Used in a foldr with the read properties as accumulator.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

`#rsc_get{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_rsc_get(#rsc_get{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: map().
-callback pid_observe_rsc_get(pid(), #rsc_delete{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().

-optional_callbacks([ observe_rsc_get/3, pid_observe_rsc_get/4 ]).

%% Resource will be deleted.
%% This notification is part of the delete transaction, it's purpose is to clean up
%% associated data.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "edit"]
}).
-doc("
Resource will be deleted. This notification is part of the delete transaction, it’s purpose is to clean up associated data.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#rsc_delete{}` properties:

*   id: `m_rsc:resource_id()`
*   is_a: `list`
").
-callback observe_rsc_delete(#rsc_delete{}, z:context()) -> any().
-callback pid_observe_rsc_delete(pid(), #rsc_delete{}, z:context()) -> any().

-optional_callbacks([ observe_rsc_delete/2, pid_observe_rsc_delete/3 ]).

%% Foldr for a resource insert, these are the initial properties and will overrule
%% the properties in the insert request. Use with care.  The props are the properties of
%% the later insert, after escaping/filtering but before the #rsc_update{} notification below.
%% Type: foldr
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "create"]
}).
-doc("
Foldr for a resource insert, these are the initial properties and will overrule the properties in the insert request.
Use with care. The props are the properties of the later insert, after escaping/filtering but before the
#rsc_update{} notification below.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

proplist accumulator

`#rsc_insert{}` properties:

*   props: `m_rsc:props()`
").
-callback observe_rsc_insert(#rsc_insert{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().
-callback pid_observe_rsc_insert(pid(), #rsc_insert{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().

-optional_callbacks([ observe_rsc_insert/3, pid_observe_rsc_insert/4 ]).

%% Map to signal merging two resources. Move any information from the loser to the
%% winner. The loser will be deleted.
%% Type: notify_sync
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "edit"]
}).
-doc("
Map to signal merging two resources. Move any information from the loser to the winner. The loser will be deleted.

Type:

[notify_sync](/id/doc_developerguide_notifications#notification-notify-sync)

Return:

`#rsc_merge{}` properties:

*   winner_id: `m_rsc:resource_id()`
*   loser_id: `m_rsc:resource_id()`
*   is_merge_trans: `boolean`
").
-callback observe_rsc_merge(#rsc_merge{}, z:context()) -> any().
-callback pid_observe_rsc_merge(pid(), #rsc_merge{}, z:context()) -> any().

-optional_callbacks([ observe_rsc_merge/2, pid_observe_rsc_merge/3 ]).

%% An updated resource is about to be persisted.
%% Observe this notification to change the resource properties before they are
%% persisted.
%% The props are the resource's props _before_ the update, but _after_ filtering
%% and sanitization. The folded value is ``{ok, UpdateProps}`` for the update itself.
%% Type: foldr
%% Return: ``{ok, UpdateProps}`` or ``{error, term()}``
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "edit"]
}).
-doc("
An updated resource is about to be persisted. Observe this notification to change the resource properties before they
are persisted.

The props are the resource’s props _before_ the update, but _after_ filtering and sanitization. The folded
value is `{ok, UpdateProps}` for the update itself.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

`{ok, UpdateProps}` or `{error, term()}`

`#rsc_update{}` properties:

*   action: `insert|update`
*   id: `m_rsc:resource_id()`
*   props: `m_rsc:props()`

An updated resource is about to be persisted. Observe this notification to change the resource properties before they
are persisted.



Arguments
---------

`#rsc_update`

`action`

Either `insert` or `update`.

`id`

Id of the resource.

`props`

Map with resource properties.

`{ok, UpdateProps} | {error, Reason}`

And/remove resource properties before the update is persisted.

`Context`

Site context



Example
-------

Add a property before the resource is persisted:


```erlang
observe_rsc_update(#rsc_update{action = insert, id = Id}, {ok, Props}, Context) ->
    %% Set an extra property
    {ok, Props#{ <<\"extra_property\">> => <<\"special value!\">> }}.
observe_rsc_update(#rsc_update{action = insert, id = Id}, {error, _} = Error, Context) ->
    Error.
```
").
-callback observe_rsc_update(#rsc_update{}, Acc, z:context()) -> Result when
    Acc :: {ok, map()} | {error, term()},
    Result :: {ok, map()} | {error, term()}.
-callback pid_observe_rsc_update(pid(), #rsc_update{}, Acc, z:context()) -> Result when
    Acc :: {ok, map()} | {error, term()},
    Result :: {ok, map()} | {error, term()}.

-optional_callbacks([ observe_rsc_update/3, pid_observe_rsc_update/4 ]).

%% An updated resource has just been persisted. Observe this notification to
%% execute follow-up actions for a resource update.
%% Type: notify
%% Return: return value is ignored
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_management", "resource", "edit"]
}).
-doc("
An updated resource has just been persisted. Observe this notification to execute follow-up actions for a resource update.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#rsc_update_done{}` properties:

*   action: `insert|update|delete`
*   id: `m_rsc:resource_id()`
*   pre_is_a: `list`
*   post_is_a: `list`
*   pre_props: `m_rsc:props()`
*   post_props: `m_rsc:props()`

`pre_is_a`

List of resource categories before the update.

`post_is_a`

List of resource categories after the update.

`pre_props`

Map of properties before the update.

`post_props`

Map of properties after the update.



Example
-------

Add some default edges when a resource is created:


```erlang
observe_rsc_update_done(#rsc_update_done{action = insert, id = Id, post_is_a = PostIsA, post_props = Props}, Context) ->
    case lists:member(activity, PostIsA) of
        false ->
            ok;
        true ->
            m_my_rsc:create_default_edges(Id, Context),
            ok
    end;
observe_rsc_update_done(#rsc_update_done{}, _Context) ->
    %% Fall through
    ok.
```
").
-callback observe_rsc_update_done(#rsc_update_done{}, z:context()) -> any().
-callback pid_observe_rsc_update_done(pid(), #rsc_update_done{}, z:context()) -> any().

-optional_callbacks([ observe_rsc_update_done/2, pid_observe_rsc_update_done/3 ]).

%% Upload and replace the resource with the given data. The data is in the given format.
%% Type: first
%% Return: {ok, Id} or {error, Reason}, return {error, badarg} when the data is corrupt.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "resource", "import"]
}).
-doc("
Upload and replace the resource with the given data. The data is in the given format.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

{ok, Id} or {error, Reason}, return {error, badarg} when the data is corrupt.

`#rsc_upload{}` properties:

*   id: `m_rsc:resource()|undefined`
*   format: `json`
*   data: `binary|map`
").
-callback observe_rsc_upload(#rsc_upload{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | {error, badarg | term()}
            | undefined.
-callback pid_observe_rsc_upload(pid(), #rsc_upload{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | {error, badarg | term()}
            | undefined.

-optional_callbacks([ observe_rsc_upload/2, pid_observe_rsc_upload/3 ]).

%% Add custom pivot fields to a resource's search index (map)
%% Result is a single tuple or list of tuples ``{pivotname, props}``, where "pivotname"
%% is the pivot defined in a call to ``z_pivot_rsc:define_custom_pivot/3`` or a table
%% with created using a SQL command during (eg.) in a module ``manage_schema/2`` call.
%% The name of the table is ``pivot_<pivotname>``.  The ``props`` is either a property
%% list or a map with column/value pairs. Return ``{pivotname, undefined}`` for a
%% sparse pivot when this resource needs no row; any existing row is deleted.
%% Bare ``undefined``, ``none``, and ``ok`` leave existing rows unchanged.
%%
%% The table MUST have an ``id`` column, with a foreign key constraint to the ``rsc``
%% table. If you define the pivot table using ``z_pivot_rsc:define_custom_pivot/3`` then
%% this column and foreign key constraint are automatically added.
%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "index"]
}).
-doc("
Add custom pivot fields to a resource’s search index (map) Result is a single tuple or list of tuples `{pivotname,
props}`, where “pivotname” is the pivot defined in a call to `z_pivot_rsc:define_custom_pivot/3` or a table with
created using a SQL command during (eg.) in a module `manage_schema/2` call. The name of the table is
`pivot_<pivotname>`. The `props` is either a property list or a map with column/value pairs.

For a sparse custom pivot, return `{pivotname, undefined}` when the resource needs no row in that
pivot table. This deletes any existing row for the resource and succeeds if no row exists. A later
`{pivotname, props}` result inserts the row again. Named results can also be returned in a list.
Returning bare `undefined`, `none`, or `ok` leaves existing custom pivot rows unchanged.

For example, an observer can return `{my_pivot, #{value => Value}}` for matching resources and
`{my_pivot, undefined}` for resources that no longer match.

The table MUST have an `id` column, with a foreign key constraint to the `rsc` table. If you define the pivot table
using `z_pivot_rsc:define_custom_pivot/3` then this column and foreign key constraint are automatically added.

Type:

[map](/id/doc_developerguide_notifications#notification-map)

Return:

`#custom_pivot{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_custom_pivot(#custom_pivot{}, z:context()) -> Pivots when
    Pivots :: [ Pivot ]
            | Pivot
            | ok
            | none
            | undefined,
    Pivot :: {atom(), PivotFields},
    PivotFields :: proplists:proplist()
                 | map()
                 | undefined.
-callback pid_observe_custom_pivot(pid(), #custom_pivot{}, z:context()) -> Pivots when
    Pivots :: [ Pivot ]
            | Pivot
            | ok
            | none
            | undefined,
    Pivot :: {atom(), PivotFields},
    PivotFields :: proplists:proplist()
                 | map()
                 | undefined.

-optional_callbacks([ observe_custom_pivot/2, pid_observe_custom_pivot/3 ]).

%% Fold over the resource props map to extend/remove data to be pivoted
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "index"]
}).
-doc("
Fold over the resource props map to extend/remove data to be pivoted

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#pivot_rsc_data{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_pivot_rsc_data(#pivot_rsc_data{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().
-callback pid_observe_pivot_rsc_data(pid(), #pivot_rsc_data{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().

-optional_callbacks([ observe_pivot_rsc_data/3, pid_observe_pivot_rsc_data/4 ]).

%% Pivot just before a m_rsc_update update. Used to pivot fields before the pivot itself.
%% Type: foldr
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "index"]
}).
-doc("
Pivot just before a m_rsc_update update. Used to pivot fields before the pivot itself.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

`#pivot_update{}` properties:

*   id: `m_rsc:resource_id()`
*   raw_props: `m_rsc:props()`
").
-callback observe_pivot_update(#pivot_update{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().
-callback pid_observe_pivot_update(pid(), #pivot_update{}, Acc, z:context()) -> Result when
    Acc :: m_rsc:props(),
    Result :: m_rsc:props().

-optional_callbacks([ observe_pivot_update/3, pid_observe_pivot_update/4 ]).

%% Foldr to change or add pivot fields for the main pivot table.
%% The rsc contains all rsc properties for this resource, including pivot properties.
%% Fold with a map containing the pivot fields.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "index"]
}).
-doc("
Foldr to change or add pivot fields for the main pivot table. The rsc contains all rsc properties for this resource,
including pivot properties. Fold with a map containing the pivot fields.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#pivot_fields{}` properties:

*   id: `m_rsc:resource_id()`
*   raw_props: `m_rsc:props()`
").
-callback observe_pivot_fields(#pivot_fields{}, Acc, z:context()) -> Result when
    Acc :: #{ binary() => term() },
    Result :: #{ binary() => term() }.
-callback pid_observe_pivot_fields(pid(), #pivot_fields{}, Acc, z:context()) -> Result when
    Acc :: #{ binary() => term() },
    Result :: #{ binary() => term() }.

-optional_callbacks([ observe_pivot_fields/3, pid_observe_pivot_fields/4 ]).

%% Signal that a resource pivot has been done.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "index"]
}).
-doc("
Signal that a resource pivot has been done.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#rsc_pivot_done{}` properties:

*   id: `m_rsc:resource_id()`
*   is_a: `list`
").
-callback observe_rsc_pivot_done(#rsc_pivot_done{}, z:context()) -> any().
-callback pid_observe_rsc_pivot_done(pid(), #rsc_pivot_done{}, z:context()) -> any().

-optional_callbacks([ observe_rsc_pivot_done/2, pid_observe_rsc_pivot_done/3 ]).

%% Sanitize an HTML element.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "html", "security"]
}).
-doc("
Sanitize an HTML element.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#sanitize_element{}` properties:

*   element: `tuple`
*   stack: `list`
").
-callback observe_sanitize_element(#sanitize_element{}, Acc, z:context()) -> Result when
    Acc :: Element,
    Result :: Element,
    Element :: {binary(), list( {binary(), binary()} ), list()}.
-callback pid_observe_sanitize_element(pid(), #sanitize_element{}, Acc, z:context()) -> Result when
    Acc :: Element,
    Result :: Element,
    Element :: {binary(), list( {binary(), binary()} ), list()}.

-optional_callbacks([ observe_sanitize_element/3, pid_observe_sanitize_element/4 ]).

%% Sanitize an embed url. The hostpart is of the format: ``<<"youtube.com/v...">>``.
%% Type: first
%% Return: ``undefined``, ``false`` or a binary with a acceptable hostpath
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "html", "url", "security"]
}).
-doc("
Sanitize an embed url. The hostpart is of the format: `<<\"youtube.com/v...\">>`.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`undefined`, `false` or a binary with a acceptable hostpath

`#sanitize_embed_url{}` properties:

*   hostpath: `binary`

This notification is used to sanitize *embed urls* passed with the media import routines.

Example usage in a module, where URLs from some public broadcasters are allowed:


```erlang
-export([
    observe_sanitize_embed_url/2
]).

observe_sanitize_embed_url(#sanitize_embed_url{hostpath= <<\"media.vara.nl/\", _/binary>> = Url}, _Context) ->
    Url;
observe_sanitize_embed_url(#sanitize_embed_url{hostpath= <<\"biografie.vara.nl/\", _/binary>> = Url}, _Context) ->
    Url;
observe_sanitize_embed_url(#sanitize_embed_url{hostpath= <<\"js.vpro.nl/\", _/binary>> = Url}, _Context) ->
    Url;
observe_sanitize_embed_url(#sanitize_embed_url{hostpath= <<\"embed.vpro.nl/\", _/binary>> = Url}, _Context) ->
    Url;
observe_sanitize_embed_url(_, _Context) ->
    undefined.
```

Note the `undefined` returned if no other patterns match. This allows other modules to check for different patterns.
").
-callback observe_sanitize_embed_url(#sanitize_embed_url{}, z:context()) -> URL when
    URL :: undefined
         | binary().
-callback pid_observe_sanitize_embed_url(pid(), #sanitize_embed_url{}, z:context()) -> URL when
    URL :: undefined
         | binary().

-optional_callbacks([ observe_sanitize_embed_url/2, pid_observe_sanitize_embed_url/3 ]).

%% Check if a user is the owner of a resource.
%% ``id`` is the resource id.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Check if a user is the owner of a resource. `id` is the resource id.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`true`, `false` or `undefined` to let the next observer decide

`#acl_is_owner{}` properties:

*   id: `m_rsc:resource_id()`
*   creator_id: `m_rsc:resource_id()`
*   user_id: `m_rsc:resource_id()`
").
-callback observe_acl_is_owner(#acl_is_owner{}, z:context()) -> boolean() | undefined.
-callback pid_observe_acl_is_owner(pid(), #acl_is_owner{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_acl_is_owner/2, pid_observe_acl_is_owner/3 ]).

%% Check if a user is authorized to perform an operation on a an object
%% (some resource or module). Observe this notification to do complex or more
%% fine-grained authorization checks than you can do through the ACL rules admin
%% interface. Defaults to ``false``.
%% Type: first
%% Return: ``true`` to allow the operation, ``false`` to deny it or ``undefined`` to let the next observer decide
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Check if a user is authorized to perform an operation on a an object (some resource or module). Observe this
notification to do complex or more fine-grained authorization checks than you can do through the ACL rules admin
interface. Defaults to `false`.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`true` to allow the operation, `false` to deny it or `undefined` to let the next observer decide

`#acl_is_allowed{}` properties:

*   action: `view|update|delete|insert|use|atom`
*   object: `term`



Example
-------

Deny anyone from viewing unpublished resource except those who have update rights on the resource (usually the creator
and the administrator):


```erlang
observe_acl_is_allowed(#acl_is_allowed{action = view, object = Id}, Context) ->
    case m_rsc:p_no_acl(Id, is_published_date, Context) of
        undefined ->
            %% Let next observer decide
            undefined;
        true ->
            %% Resource is published: let next observer decide
            undefined;
        false ->
            %% Resource is unpublished
            case z_acl:is_allowed(update, Id, Context) of
                true ->
                    %% User has update rights, so let next observer decide
                    undefined;
                false ->
                    %% Deny viewing rights on unpublished resource
                    false
            end
    end;
observe_acl_is_allowed(#acl_is_allowed{}, _Context) ->
    %% Fall through
    undefined.
```

In this observer, we return `undefined` in those cases where we do not want to deny access. We don’t grant the access
right away but give the next observer the change to decide whether viewing is allowed (for instance, based on the
resource’s category and content group and the user’s group).
").
-callback observe_acl_is_allowed(#acl_is_allowed{}, z:context()) -> boolean() | undefined.
-callback pid_observe_acl_is_allowed(pid(), #acl_is_allowed{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_acl_is_allowed/2, pid_observe_acl_is_allowed/3 ]).

%% Check if a user is authorized to perform an action on a property.
%% Defaults to ``true``.
%% Type: first
%% Return: ``true`` to grant access, ``false`` to deny it, ``undefined`` to let the next observer decide
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Check if a user is authorizded to perform an action on a property. Defaults to `true`.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`true` to grant access, `false` to deny it, `undefined` to let the next observer decide

`#acl_is_allowed_prop{}` properties:

*   action: `view|update|delete|insert|atom`
*   object: `term`
*   prop: `binary`
").
-callback observe_acl_is_allowed_prop(#acl_is_allowed_prop{}, z:context()) -> boolean() | undefined.
-callback pid_observe_acl_is_allowed_prop(pid(), #acl_is_allowed_prop{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_acl_is_allowed_prop/2, pid_observe_acl_is_allowed_prop/3 ]).

%% Set the context to a typical authenticated user. Used by m_acl.erl
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Set the context to a typical authenticated user. Used by m_acl.erl

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

authenticated `#context{}` or `undefined`

`#acl_context_authenticated{}` properties: none
").
-callback observe_acl_context_authenticated(#acl_context_authenticated{}, z:context()) -> z:context() | undefined.
-callback pid_observe_acl_context_authenticated(pid(), #acl_context_authenticated{}, z:context()) -> z:context() | undefined.

-optional_callbacks([ observe_acl_context_authenticated/2, pid_observe_acl_context_authenticated/3 ]).

%% Initialize context with the access policy for the user.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authenticate"]
}).
-doc("
Initialize context with the access policy for the user.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

updated `z:context()` or `undefined`

`#acl_logon{}` properties:

*   id: `m_rsc:resource_id()`
*   options: `map`
").
-callback observe_acl_logon(#acl_logon{}, z:context()) -> z:context() | undefined.
-callback pid_observe_acl_logon(pid(), #acl_logon{}, z:context()) -> z:context() | undefined.

-optional_callbacks([ observe_acl_logon/2, pid_observe_acl_logon/3 ]).

%% Clear the associated access policy for the context.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authenticate"]
}).
-doc("
Clear the associated access policy for the context.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

updated `z:context()` or `undefined`

`#acl_logoff{}` properties: none
").
-callback observe_acl_logoff(#acl_logoff{}, z:context()) -> z:context() | undefined.
-callback pid_observe_acl_logoff(pid(), #acl_logoff{}, z:context()) -> z:context() | undefined.

-optional_callbacks([ observe_acl_logoff/2, pid_observe_acl_logoff/3 ]).

%% Return the groups for the current user.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Return the groups for the current user.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`[ m_rsc:resource_id() ]` or `undefined`

`#acl_user_groups{}` properties: none
").
-callback observe_acl_user_groups(#acl_user_groups{}, z:context()) -> Groups | undefined when
    Groups :: [ m_rsc:resource_id() ].
-callback pid_observe_acl_user_groups(pid(), #acl_user_groups{}, z:context()) -> Groups | undefined when
    Groups :: [ m_rsc:resource_id() ].

-optional_callbacks([ observe_acl_user_groups/2, pid_observe_acl_user_groups/3 ]).

%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "authorization_and_access_control", "metadata", "authorize"
    ]
}).
-doc("""
Let the ACL provider define which shared pin lists or dashboard layouts
the current user can access. Personal scopes are added separately.

Type: [first](/id/doc_developerguide_notifications#notification-first)

`#acl_admin_pin_scopes{}` has two fields.

* `site` is the proposed site scope, editable by administrators by default.
* `purpose` is `pins` (default) for shared bookmarks or `dashboard` for
  shared layouts. For layouts, omit pin-only scopes and groups without
  permission to use `mod_admin`.

Return the complete list of `m_admin_pin:scope()` maps, including `site`
if it should remain available. Returning `[]` disables sharing for this
purpose. Returning `undefined` lets the next observer decide. If none
answers, the supplied site scope is used.

Each scope needs a stable, site-unique binary `key`, a plain-text or
translated `title` and an `editable` flag. Prefix keys with the provider
name and reserve `user:` for personal lists. Only return authorized scopes.

For example, an ACL provider can allow shared pins while limiting layouts
to the site and personal dashboards.

```erlang
observe_acl_admin_pin_scopes(#acl_admin_pin_scopes{purpose = pins, site = Site}, Context) ->
    team_pin_scopes(Context) ++ [Site];
observe_acl_admin_pin_scopes(#acl_admin_pin_scopes{purpose = dashboard, site = Site}, _Context) ->
    [Site].
```

Set `dashboard_editable` to override `editable` for layouts. Set `applies`
to `false` for a group the user manages without inheriting its layout.
Lower `dashboard_priority` values take precedence (default 20), with list
order breaking ties. See [Pin scopes](model#admin_pin) and
[Dashboard inheritance](model#admin_dashboard).
""").
-callback observe_acl_admin_pin_scopes(#acl_admin_pin_scopes{}, z:context()) -> [map()] | undefined.
-doc("Process observer for `acl_admin_pin_scopes`. The first argument is the module PID.").
-callback pid_observe_acl_admin_pin_scopes(pid(), #acl_admin_pin_scopes{}, z:context()) -> [map()] | undefined.
-optional_callbacks([observe_acl_admin_pin_scopes/2, pid_observe_acl_admin_pin_scopes/3]).

%% Return the maximum upload size for the current user.
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "authorization_and_access_control", "file_uploads", "authorize"
    ]
}).
-doc("
Return the maximum upload size in bytes for the current user, as defined by the ACL configuration.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

positive integer bytes or `undefined`

`#acl_max_upload_size{}` properties: none
").
-callback observe_acl_max_upload_size(#acl_max_upload_size{}, z:context()) -> pos_integer() | undefined.
-callback pid_observe_acl_max_upload_size(pid(), #acl_max_upload_size{}, z:context()) -> pos_integer() | undefined.

-optional_callbacks([ observe_acl_max_upload_size/2, pid_observe_acl_max_upload_size/3 ]).

%% Modify the list of user groups of a user. Called internally
%% by the ACL modules when fetching the list of user groups a user
%% is member of.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Modify the list of user groups of a user. Called internally by the ACL modules when fetching the list of user groups a
user is member of.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`[ m_rsc:resource_id() ]`

`#acl_user_groups_modify{}` properties:

*   id: `m_rsc:resource_id()|undefined`
*   groups: `list`
").
-callback observe_acl_user_groups_modify(#acl_user_groups_modify{}, Acc, z:context()) -> Groups when
    Acc :: Groups,
    Groups :: [ m_rsc:resource_id() ].
-callback pid_observe_acl_user_groups_modify(pid(), #acl_user_groups_modify{}, Acc, z:context()) -> Groups when
    Acc :: Groups,
    Groups :: [ m_rsc:resource_id() ].

-optional_callbacks([ observe_acl_user_groups_modify/3, pid_observe_acl_user_groups_modify/4 ]).

%% Modify the list of collaboration groups of a user. Called internally
%% by the ACL modules when fetching the list of collaboration groups a user
%% is member of.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "authorize"]
}).
-doc("
Modify the list of collaboration groups of a user. Called internally by the ACL modules when fetching the list of
collaboration groups a user is member of.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`[ m_rsc:resource_id() ]`

`#acl_collab_groups_modify{}` properties:

*   id: `m_rsc:resource_id()|undefined`
*   groups: `list`
").
-callback observe_acl_collab_groups_modify(#acl_collab_groups_modify{}, Acc, z:context()) -> Groups when
    Acc :: Groups,
    Groups :: [ m_rsc:resource_id() ].
-callback pid_observe_acl_collab_groups_modify(pid(), #acl_collab_groups_modify{}, Acc, z:context()) -> Groups when
    Acc :: Groups,
    Groups :: [ m_rsc:resource_id() ].

-optional_callbacks([ observe_acl_collab_groups_modify/3, pid_observe_acl_collab_groups_modify/4 ]).

%% Confirm a user id.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "identity_and_accounts", "authenticate"]
}).
-doc("
Confirm a user id.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`z:context()`

`#auth_confirm{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_auth_confirm(#auth_confirm{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_auth_confirm(pid(), #auth_confirm{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_auth_confirm/3, pid_observe_auth_confirm/4 ]).

% %% A user id has been confirmed.
% %% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "identity_and_accounts", "authenticate"]
}).
-doc("
A user id has been confirmed.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#auth_confirm_done{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_auth_confirm_done(#auth_confirm_done{}, z:context()) -> any().
-callback pid_observe_auth_confirm_done(pid(), #auth_confirm_done{}, z:context()) -> any().

-optional_callbacks([ observe_auth_confirm_done/2, pid_observe_auth_confirm_done/3 ]).

%% First for logon of user with username, check for ratelimit, blocks etc.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
First for logon of user with username, check for ratelimit, blocks etc.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

‘undefined’ | ok | {error, Reason}

`#auth_precheck{}` properties:

*   username: `binary`
").
-callback observe_auth_precheck(#auth_precheck{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_auth_precheck(pid(), #auth_precheck{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_precheck/2, pid_observe_auth_precheck/3 ]).

%% First for logon of user with username, called after successful password check.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
First for logon of user with username, called after successful password check.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

‘undefined’ | ok | {error, Reason}

`#auth_postcheck{}` properties:

*   service: `atom`
*   id: `m_rsc:resource_id()`
*   query_args: `map`
").
-callback observe_auth_postcheck(#auth_postcheck{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_auth_postcheck(pid(), #auth_postcheck{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_postcheck/2, pid_observe_auth_postcheck/3 ]).

%% Notify after logon of user with username, communicates valid or invalid password
%% Type: notify_sync
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
Notify after logon of user with username, communicates valid or invalid password

Type:

[notify_sync](/id/doc_developerguide_notifications#notification-notify-sync)

Return:

`#auth_checked{}` properties:

*   id: `undefined|m_rsc:resource_id()`
*   username: `binary`
*   is_accepted: `boolean`
").
-callback observe_auth_checked(#auth_checked{}, z:context()) -> any().
-callback pid_observe_auth_checked(pid(), #auth_checked{}, z:context()) -> any().

-optional_callbacks([ observe_auth_checked/2, pid_observe_auth_checked/3 ]).

%% First to check for password reset forms, return undefined, ok, or {error, Reason}.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
First to check for password reset forms, return undefined, ok, or {error, Reason}.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#auth_reset{}` properties:

*   username: `undefined|binary`
").
-callback observe_auth_reset(#auth_reset{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_auth_reset(pid(), #auth_reset{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_reset/2, pid_observe_auth_reset/3 ]).

%% First to validate a password. Return {ok, RscId} or {error, Reason}.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
First to validate a password. Return {ok, RscId} or {error, Reason}.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#auth_validate{}` properties:

*   username: `undefined|binary`
*   password: `undefined|binary`
").
-callback observe_auth_validate(#auth_validate{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | {error, term()}
            | undefined.
-callback pid_observe_auth_validate(pid(), #auth_validate{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_validate/2, pid_observe_auth_validate/3 ]).

%% User logs on. Add user-related properties to the logon request context.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
User logs on. Add user-related properties to the logon request context.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`z:context()`

`#auth_logon{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_auth_logon(#auth_logon{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_auth_logon(pid(), #auth_logon{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_auth_logon/3, pid_observe_auth_logon/4 ]).

%% User is about to log off. Modify (if needed) the logoff request context.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
User is about to log off. Modify (if needed) the logoff request context.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`z:context()`

`#auth_logoff{}` properties:

*   id: `m_rsc:resource_id()|undefined`
").
-callback observe_auth_logoff(#auth_logoff{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_auth_logoff(pid(), #auth_logoff{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_auth_logoff/3, pid_observe_auth_logoff/4 ]).

%% Authentication against some (external or internal) service was validated
%% Type: first
%% TODO: check when Context return is expected and when RscId
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "authenticate"]
}).
-doc("
Authentication against some (external or internal) service was validated

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#auth_validated{}` properties:

*   service: `atom`
*   service_uid: `binary`
*   service_props: `map`
*   unknown: `unknown`
*   identities: `list`
*   ensure_username_pw: `boolean`
*   is_connect: `boolean`
*   is_signup_confirmed: `boolean`
").
-callback observe_auth_validated(#auth_validated{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | {ok, z:context()}
            | {error, term()}
            | undefined.
-callback pid_observe_auth_validated(pid(), #auth_validated{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | {ok, z:context()}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_validated/2, pid_observe_auth_validated/3 ]).

%% Update the given (accumulator) authentication options with the request options.
%%      Note that the request options are from the client and are unsafe.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "structured_data", "transform"]
}).
-doc("
Update the given (accumulator) authentication options with the request options.

Note that the request options are from the client and are unsafe.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`map()`

`#auth_options_update{}` properties:

*   request_options: `map`
").
-callback observe_auth_options_update(#auth_options_update{}, Acc, z:context()) -> Result when
    Acc :: map(),
    Result :: map().
-callback pid_observe_auth_options_update(pid(), #auth_options_update{}, Acc, z:context()) -> Result when
    Acc :: map(),
    Result :: map().

-optional_callbacks([ observe_auth_options_update/3, pid_observe_auth_options_update/4 ]).

%% Send a request to the client to login a user. The zotonic.auth.worker.js will
%%      send a request to controller_authentication to exchange the one time token with
%%      a z.auth cookie for the given user. The client will redirect to the Url.
%% Type: first
%% Return: ``ok | {error, term()}``
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "user_interface_and_interaction", "javascript"]
}).
-doc("
Send a request to the client to login a user. The zotonic.auth.worker.js will

send a request to controller_authentication to exchange the one time token with a z.auth cookie for the given user.
The client will redirect to the Url.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`ok | {error, term()}`

`#auth_client_logon_user{}` properties:

*   user_id: `m_rsc:resource_id()`
*   auth_options: `map`
*   url: `binary | undefined`
").
-callback observe_auth_client_logon_user(#auth_client_logon_user{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_auth_client_logon_user(pid(), #auth_client_logon_user{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_client_logon_user/2, pid_observe_auth_client_logon_user/3 ]).

%% Send a request to the client to switch users. The zotonic.auth.worker.js will
%%      send a request to controller_authentication to perform the switch.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "user_interface_and_interaction", "javascript"]
}).
-doc("
Send a request to the client to switch users. The zotonic.auth.worker.js will

send a request to controller_authentication to perform the switch.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`ok | {error, term()}`

`#auth_client_switch_user{}` properties:

*   user_id: `m_rsc:resource_id()`
").
-callback observe_auth_client_switch_user(#auth_client_switch_user{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_auth_client_switch_user(pid(), #auth_client_switch_user{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_auth_client_switch_user/2, pid_observe_auth_client_switch_user/3 ]).


%% Return the list of identity types that allow somebody to logon and become an
%% active user of the system. Defaults to [ username_pw ].  In the future more types
%% can be requested, think of 'contact' - to be able to contact someone.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authentication", "identity_and_accounts", "query"]
}).
-doc("
Return the list of identity types that allow somebody to logon and become an active user of the system. Defaults to [
username_pw ]. In the future more types can be requested, think of ‘contact’ - to be able to contact someone.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`[ atom() ]`

`#auth_identity_types{}` properties:

*   unknown: `unknown`
").
-callback observe_auth_identity_types(#auth_identity_types{}, Acc, z:context()) -> Result when
    Acc :: [ atom() ],
    Result :: [ atom() ].
-callback pid_observe_auth_identity_types(pid(), #auth_identity_types{}, Acc, z:context()) -> Result when
    Acc :: [ atom() ],
    Result :: [ atom() ].

-optional_callbacks([ observe_auth_identity_types/3, pid_observe_auth_identity_types/4 ]).

%% Called during different moments of the request.
%%      * init - called on every http request
%%      * refresh - called after init and on mqtt context updates
%%      * auth_status - called on every authentication status poll
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "http", "structured_data", "transform"]
}).
-doc("
Refresh the context or request process for the given request or action

Called for every request that is not anonymous and before every MQTT relay from the client. Example: mod_development
uses this to set flags in the process dictionary.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#context{}`

`#request_context{}` properties:

*   phase: `union`
*   document: `map`
").
-callback observe_request_context(#request_context{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_request_context(pid(), #request_context{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_request_context/3, pid_observe_request_context/4 ]).

%% Refresh the context or request process for the given request or action
%%      Called for every request that is not anonymous and before every MQTT relay from
%%      the client.  Example: mod_development uses this to set flags in the process
%%      dictionary.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "http", "structured_data", "transform"]
}).
-doc("
Refresh the context or request process for the given request or action

Called for every request that is not anonymous and before every MQTT relay from the client. Example: mod_development
uses this to set flags in the process dictionary.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#context{}`

`#session_context{}` properties:

*   request_type: `http|mqtt`
*   payload: `union`
").
-callback observe_session_context(#session_context{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_session_context(pid(), #session_context{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_session_context/3, pid_observe_session_context/4 ]).


%% Called just before validation of all query arguments by z_validation.
%%      This is the moment to filter any illegal arguments or change query
%%      arguments.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "http", "validate"]
}).
-doc("
Called just before validation of all query arguments by z_validation.

This is the moment to filter any illegal arguments or change query arguments.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`{ok, list( {binary(), z:qvalue()} )} | {error, term()}`

`#validate_query_args{}` properties: none
").
-callback observe_validate_query_args(#validate_query_args{}, Acc, z:context()) -> Result when
    Acc :: {ok, Args} | {error, term()},
    Result :: {ok, Args} | {error, term()},
    Args :: [ {binary(), z:qvalue()} ].
-callback pid_observe_validate_query_args(pid(), #validate_query_args{}, Acc, z:context()) -> Result when
    Acc :: {ok, Args} | {error, term()},
    Result :: {ok, Args} | {error, term()},
    Args :: [ {binary(), z:qvalue()} ].

-optional_callbacks([ observe_validate_query_args/3, pid_observe_validate_query_args/4 ]).

%% Check if a user is enabled. Enabled users are allowed to log in.
%% Type: first
%% Return ``true``, ``false`` or ``undefined``. If ``undefined`` is returned,
%% the user is considered enabled if the user resource is published.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "boolean", "authorize"]
}).
-doc("
Check if a user is enabled. Enabled users are allowed to log in. Return `true`, `false` or `undefined`. If `undefined`
is returned, the user is considered enabled if the user resource is published.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#user_is_enabled{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_user_is_enabled(#user_is_enabled{}, z:context()) -> boolean() | undefined.
-callback pid_observe_user_is_enabled(pid(), #user_is_enabled{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_user_is_enabled/2, pid_observe_user_is_enabled/3 ]).

%% Set #context fields depending on the user and/or the preferences of the user.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "authorization_and_access_control", "structured_data", "transform"]
}).
-doc("
Set #context fields depending on the user and/or the preferences of the user.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#user_context{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_user_context(#user_context{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_user_context(pid(), #user_context{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_user_context/3, pid_observe_user_context/4 ]).

%% Fetch the url of a resource's html representation
%% Type: first
%% Return: ``{ok, Url}`` or ``undefined``
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "routing_and_redirects", "dispatch_rule", "url"
    ]
}).
-doc("
Fetch the url of a resource’s html representation

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, Url}` or `undefined`

`#page_url{}` properties:

*   id: `m_rsc:resource_id()`
*   is_a: `list`
").
-callback observe_page_url(#page_url{}, z:context()) -> {ok, binary()} | undefined.
-callback pid_observe_page_url(pid(), #page_url{}, z:context()) -> {ok, binary()} | undefined.

-optional_callbacks([ observe_page_url/2, pid_observe_page_url/3 ]).

%% Handle custom named search queries in your function.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "query"]
}).
-doc("
Map a custom search term to a `#search_sql_term{}` record.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#search_sql_term{}`, `[]`, or `undefined`

`#search_query{}` properties:

*   name: `union`
*   args: `union`
*   offsetlimit: `tuple`
*   unknown: `unknown`
*   search: `union`

").
-callback observe_search_query(#search_query{}, z:context()) -> Result when
    Result :: #search_sql{}
            | #search_result{}
            | list()
            | undefined.
-callback pid_observe_search_query(pid(), #search_query{}, z:context()) -> Result when
    Result :: #search_sql{}
            | #search_result{}
            | list()
            | undefined.

-optional_callbacks([ observe_search_query/2, pid_observe_search_query/3 ]).

%% Map a custom search term to a ``#search_sql_term{}`` record.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "query"]
}).
-doc("
Map a custom search term to a `#search_sql_term{}` record.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#search_sql_term{}`, `[]`, or `undefined`

`#search_query_term{}` properties:

*   term: `binary`
*   arg: `any`
").
-callback observe_search_query_term(#search_query_term{}, z:context()) -> Result when
    Result :: #search_sql_term{}
            | QueryTerm
            | [ QueryTerm ]
            | undefined,
    QueryTerm :: #{ binary() => term() }.
-callback pid_observe_search_query_term(pid(), #search_query_term{}, z:context()) -> Result when
    Result :: #search_sql_term{}
            | QueryTerm
            | [ QueryTerm ]
            | undefined,
    QueryTerm :: #{ binary() => term() }.

-optional_callbacks([ observe_search_query_term/2, pid_observe_search_query_term/3 ]).


%% Normalize a text value for a search query.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "text", "transform"]
}).
-doc("
Normalize a search value for queries and indexing.
An example is the normalization of texts by transliteration
and removal of accents. Defaults for text values to `z_string:normalize/1`.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`any()` or `undefined`

`#search_query_normalize_value{}` properties:

*   term: `binary` or `undefined`
*   type :: `atom`
*   value: `any`
").
-callback observe_search_query_normalize_value(#search_query_normalize_value{}, z:context()) -> any() | undefined.
-callback pid_observe_search_query_normalize_value(pid(), #search_query_normalize_value{}, z:context()) -> any() | undefined.

-optional_callbacks([ observe_search_query_normalize_value/2, pid_observe_search_query_normalize_value/3 ]).


%% An edge has been inserted.
%% Note that the Context for this notification does not have the user who
%% created the edge.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_relationships", "edge", "edit"]
}).
-doc("
An edge has been inserted. Note that the Context for this notification does not have the user who created the edge.

Only emitted if the edge is still present when the edge log batch is read.
The sequence, creator and creation time reflect the edge at that time.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#edge_insert{}` properties:

*   subject_id: `m_rsc:resource()`
*   predicate: `atom`
*   object_id: `m_rsc:resource()`
*   edge_id: `pos_integer`
*   seq: `integer`
*   creator_id: `m_rsc:resource_id() | undefined`
*   created: `calendar:datetime()`
").
-callback observe_edge_insert(#edge_insert{}, z:context()) -> any().
-callback pid_observe_edge_insert(pid(), #edge_insert{}, z:context()) -> any().

-optional_callbacks([ observe_edge_insert/2, pid_observe_edge_insert/3 ]).

%% An edge has been deleted
%% Note that the Context for this notification does not have the user who
%% deleted the edge.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_relationships", "edge", "edit"]
}).
-doc("
An edge has been deleted Note that the Context for this notification does not have the user who deleted the edge.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#edge_delete{}` properties:

*   subject_id: `m_rsc:resource()`
*   predicate: `atom`
*   object_id: `m_rsc:resource()`
*   edge_id: `pos_integer`



Example
-------

Perform some action when an edge is deleted:


```erlang
-include_lib(\"zotonic_core/include/zotonic.hrl\").
-export([observe_edge_delete/2]).

observe_edge_delete(#edge_delete{edge_id = Id}, Context) ->
    %% Consult the edge_log table to get the late edge's details
    Edge = z_db:assoc_row(\"select * from edge_log where edge_id = $1\", [Id], Context)),

    ?DEBUG(Edge),
    %% logged is when the deletion was logged; created is when the edge was
    %% originally created
    %% [{id,11},{op,<<\"DELETE\">>},{edge_id,25},{subject_id,341},{predicate_id,300},{predicate,<<\"about\">>},{object_id,338},{seq,1000000},{logged,{{2016,10,13},{10,23,21}}},{created,{{2016,10,13},{10,23,13}}}]

    %% Do something...

    ok.
```
").
-callback observe_edge_delete(#edge_delete{}, z:context()) -> any().
-callback pid_observe_edge_delete(pid(), #edge_delete{}, z:context()) -> any().

-optional_callbacks([ observe_edge_delete/2, pid_observe_edge_delete/3 ]).

%% An edge has been updated
%% Note that the Context for this notification does not have the user who
%% updated the edge.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "content_relationships", "edge", "edit"]
}).
-doc("
An edge has been updated. Note that the Context for this notification does not have the user who updated the edge.

Only emitted if the edge is still present when the edge log batch is read.
The sequence, creator and creation time reflect the edge at that time.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#edge_update{}` properties:

*   subject_id: `m_rsc:resource()`
*   predicate: `atom`
*   object_id: `m_rsc:resource()`
*   edge_id: `pos_integer`
*   seq: `integer`
*   creator_id: `m_rsc:resource_id() | undefined`
*   created: `calendar:datetime()`
").
-callback observe_edge_update(#edge_update{}, z:context()) -> any().
-callback pid_observe_edge_update(pid(), #edge_update{}, z:context()) -> any().

-optional_callbacks([ observe_edge_update/2, pid_observe_edge_update/3 ]).

%% Site configuration parameter was changed
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "configuration", "configure"]
}).
-doc("
Site configuration parameter was changed

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#m_config_update{}` properties:

*   module: `atom`
*   key: `term`
*   value: `term`
").
-callback observe_m_config_update(#m_config_update{}, z:context()) -> any().
-callback pid_observe_m_config_update(pid(), #m_config_update{}, z:context()) -> any().

-optional_callbacks([ observe_m_config_update/2, pid_observe_m_config_update/3 ]).

% %% Site configuration parameter was changed
% %% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "configuration", "configure"]
}).
-doc("
Site configuration parameter was changed

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#m_config_update_prop{}` properties:

*   module: `unknown`
*   key: `unknown`
*   prop: `unknown`
*   value: `unknown`
").
-callback observe_m_config_update_prop(#m_config_update_prop{}, z:context()) -> any().
-callback pid_observe_m_config_update_prop(pid(), #m_config_update_prop{}, z:context()) -> any().

-optional_callbacks([ observe_m_config_update_prop/2, pid_observe_m_config_update_prop/3 ]).

%% Fetch the data for an import of a resource. Returns data in the format
%% used by m_rsc_export and m_rsc_import. Either returns the JSON data, the
%% imported resource id, or the resource id and a map with a mapping from URIs to
%% resource ids.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "import_and_migration", "import"]
}).
-doc("
Fetch the data for an import of a resource. Returns data in the format used by m_rsc_export and m_rsc_import.
Either returns the JSON data, the imported resource id, or the resource id and a map with a mapping from URIs to
resource ids.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

{ok, map()} | {ok, m_rsc:resource_id()} | {ok, {m_rsc:resource_id(), map()}} | {error, term()} | undefined

`#rsc_import_fetch{}` properties:

*   uri: `binary`
").
-callback observe_rsc_import_fetch(#rsc_import_fetch{}, z:context()) -> Result when
    Result :: {ok, map()}
            | {ok, m_rsc:resource_id()}
            | {ok, {m_rsc:resource_id(), map()}}
            | {error, term()}
            | undefined.
-callback pid_observe_rsc_import_fetch(pid(), #rsc_import_fetch{}, z:context()) -> Result when
    Result :: {ok, map()}
            | {ok, m_rsc:resource_id()}
            | {ok, {m_rsc:resource_id(), map()}}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_rsc_import_fetch/2, pid_observe_rsc_import_fetch/3 ]).

%% Enrich a fetched resource export with import metadata.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "import_and_migration", "import"]
}).
-doc("
Enrich the decoded resource-export envelope with import metadata. The response
headers belong to `final_url`, after any redirects. Return the updated envelope.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

`#rsc_import_fetch_result{}` properties:

*   uri: `binary() | string()` — the requested resource URI.
*   final_url: `string()` — the final response URL.
*   headers: `[{string(), string()}]` — response headers, defaulting to `[]`.
").
-callback observe_rsc_import_fetch_result(#rsc_import_fetch_result{}, Acc, z:context()) -> Acc when
    Acc :: map().
-callback pid_observe_rsc_import_fetch_result(pid(), #rsc_import_fetch_result{}, Acc, z:context()) -> Acc when
    Acc :: map().

-optional_callbacks([ observe_rsc_import_fetch_result/3, pid_observe_rsc_import_fetch_result/4 ]).

%% A resource import has completed.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "import_and_migration", "import"]
}).
-doc("
A resource import has completed. The options describe this particular import;
recursively imported resources can have different options.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

`#rsc_import_done{}` properties:

*   id: `m_rsc:resource_id()` — the imported local resource.
*   uri: `binary()` — its source URI.
*   options: `m_rsc_import:options()` — import options, defaulting to `[]`.
").
-callback observe_rsc_import_done(#rsc_import_done{}, z:context()) -> any().
-callback pid_observe_rsc_import_done(pid(), #rsc_import_done{}, z:context()) -> any().

-optional_callbacks([ observe_rsc_import_done/2, pid_observe_rsc_import_done/3 ]).

%% Extend a resource export envelope, not its resource properties.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "export"]
}).
-doc("
Extend the full resource-export envelope returned by `m_rsc_export:full/2`.
The accumulator is the export map, not the nested resource-properties map.
Return the updated export envelope.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

`#rsc_export_done{}` properties:

*   id: `m_rsc:resource_id()` — the exported local resource.
").
-callback observe_rsc_export_done(#rsc_export_done{}, Acc, z:context()) -> Acc when
    Acc :: map().
-callback pid_observe_rsc_export_done(pid(), #rsc_export_done{}, Acc, z:context()) -> Acc when
    Acc :: map().

-optional_callbacks([ observe_rsc_export_done/3, pid_observe_rsc_export_done/4 ]).

%% Notification for fetching #media_import_props{} from different modules.
%% This is used by z_media_import.erl for fetching properties and medium information (map)
%% about resources.  The metadata is the result returned by z_url_metadata.
%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "media_resource", "import"]
}).
-doc("
Notification to translate or map a file after upload, before insertion into the database Used in mod_video to queue
movies for conversion to mp4. You can set the post_insert_fun to something like fun(Id, Medium, Context) to receive
the medium record as it is inserted.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

modified `#media_upload_preprocess{}`

`#media_import{}` properties:

*   url: `binary`
*   host_rev: `list`
*   mime: `binary`
*   metadata: `tuple`
").
-callback observe_media_import(#media_import{}, z:context()) -> Result when
    Result :: #media_import_props{}
            | [ #media_import_props{} ]
            | undefined.
-callback pid_observe_media_import(pid(), #media_import{}, z:context()) -> Result when
    Result :: #media_import_props{}
            | [ #media_import_props{} ]
            | undefined.

-optional_callbacks([ observe_media_import/2, pid_observe_media_import/3 ]).

%% Notification to translate or map a file after upload, before insertion into the database
%% Used in mod_video to queue movies for conversion to mp4.
%% You can set the post_insert_fun to something like fun(Id, Medium, Context) to receive the
%% medium record as it is inserted.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_uploads", "media_resource", "transform"]
}).
-doc("
Notification to translate or map a file after upload, before insertion into the database Used in mod_video to queue
movies for conversion to mp4. You can set the post_insert_fun to something like fun(Id, Medium, Context) to receive
the medium record as it is inserted.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

modified `#media_upload_preprocess{}`

`#media_upload_preprocess{}` properties:

*   id: `union`
*   mime: `binary`
*   file: `file:filename_all()|undefined`
*   original_filename: `file:filename_all()|undefined`
*   medium: `z_media_identify:media_info()`
*   post_insert_fun: `function|undefined`
").
-callback observe_media_upload_preprocess(#media_upload_preprocess{}, z:context()) -> Result when
    Result :: #media_upload_preprocess{}
            | undefined.
-callback pid_observe_media_upload_preprocess(pid(), #media_upload_preprocess{}, z:context()) -> Result when
    Result :: #media_upload_preprocess{}
            | undefined.

-optional_callbacks([ observe_media_upload_preprocess/2, pid_observe_media_upload_preprocess/3 ]).

-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "file_uploads"]
}).
-doc("
Notification to compose upload transformations after sanitization and before archival. The folded accumulator is a
`#media_upload_preprocess{}` record or an error. Observers must propagate errors unchanged. Replacement files must be
written inside `temp_dir`, which core cleans up after archival or failure.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

modified `#media_upload_preprocess{}` or `{error, Reason}`

`#media_upload_prepare{}` properties:

*   options: `list`
*   temp_dir: `file:filename_all()`
").
-callback observe_media_upload_prepare(#media_upload_prepare{}, Acc, z:context()) -> Acc when
    Acc :: #media_upload_preprocess{} | {error, term()}.
-callback pid_observe_media_upload_prepare(pid(), #media_upload_prepare{}, Acc, z:context()) -> Acc when
    Acc :: #media_upload_preprocess{} | {error, term()}.
-optional_callbacks([observe_media_upload_prepare/3, pid_observe_media_upload_prepare/4]).

%% Notification that a medium file has been uploaded.
%% This is the moment to change properties, modify the file etc.
%% The folded accumulator is the map with updated medium properties.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_uploads", "media_resource", "edit"]
}).
-doc("
Notification that a medium file has been uploaded. This is the moment to change properties, modify the file etc. The
folded accumulator is the map with updated medium properties.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

modified medium properties map

`#media_upload_props{}` properties:

*   id: `m_rsc:resource_id()|insert_rsc`
*   mime: `binary`
*   archive_file: `file:filename_all()|undefined`
*   options: `list`
").
-callback observe_media_upload_props(#media_upload_props{}, Acc, z:context()) -> Result when
    Acc :: MediumRecord,
    Result :: MediumRecord,
    MediumRecord :: #{ binary() => term() }.
-callback pid_observe_media_upload_props(pid(), #media_upload_props{}, Acc, z:context()) -> Result when
    Acc :: MediumRecord,
    Result :: MediumRecord,
    MediumRecord :: #{ binary() => term() }.

-optional_callbacks([ observe_media_upload_props/3, pid_observe_media_upload_props/4 ]).

%% Notification that a medium file has been uploaded.
%% This is the moment to change resource properties, modify the file etc.
%% The folded accumulator is the map with updated resource properties.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "file_uploads", "media_resource", "edit"]
}).
-doc("
Notification that a medium file has been uploaded. This is the moment to change resource properties, modify the file
etc. The folded accumulator is the map with updated resource properties.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

modified resource properties map

`#media_upload_rsc_props{}` properties:

*   id: `m_rsc:resource_id()|insert_rsc`
*   mime: `binary`
*   archive_file: `unknown`
*   options: `list`
*   medium: `z_media_identify:media_info()`
").
-callback observe_media_upload_rsc_props(#media_upload_rsc_props{}, Acc, z:context()) -> Result when
    Acc :: RscProps,
    Result :: RscProps,
    RscProps :: m_rsc:props().
-callback pid_observe_media_upload_rsc_props(pid(), #media_upload_rsc_props{}, Acc, z:context()) -> Result when
    Acc :: RscProps,
    Result :: RscProps,
    RscProps :: m_rsc:props().

-optional_callbacks([ observe_media_upload_rsc_props/3, pid_observe_media_upload_rsc_props/4 ]).

%% Notification to import a medium record from external source. This is called for non-file
%% medium records, for example embedded video.  If the medium record is not recognized then it
%% will not be imported. The handling module is responsible for sanitizing and inserting the medium
%% record.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "media_resource", "import"]
}).
-doc("
Notification to import a medium record from external source. This is called for non-file medium records, for example
embedded video. If the medium record is not recognized then it will not be imported. The handling module is responsible
for sanitizing and inserting the medium record.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`ok | {error, term()}`.

`#media_import_medium{}` properties:

*   id: `m_rsc:resource_id()`
*   medium: `map`
").
-callback observe_media_import_medium(#media_import_medium{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.
-callback pid_observe_media_import_medium(pid(), #media_import_medium{}, z:context()) -> Result when
    Result :: ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_media_import_medium/2, pid_observe_media_import_medium/3 ]).

%% Notification that a medium file has been changed (notify)
%% The id is the resource id, medium contains the medium's property list.
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "media_resource", "edit"]
}).
-doc("
Notification that a medium file has been changed (notify) The id is the resource id, medium contains the medium’s
complete property map.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#media_replace_file{}` properties:

*   id: `m_rsc:resource_id()`
*   medium: `map|undefined`
").
-callback observe_media_replace_file(#media_replace_file{}, z:context()) -> any().
-callback pid_observe_media_replace_file(pid(), #media_replace_file{}, z:context()) -> any().

-optional_callbacks([ observe_media_replace_file/2, pid_observe_media_replace_file/3 ]).

%% Media update done notification. action is 'insert', 'update' or 'delete'
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "media_resource", "edit"]
}).
-doc("
Media update done notification. action is ‘insert’, ‘update’ or ‘delete’

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

`#media_update_done{}` properties:

*   action: `insert|update|delete`
*   id: `m_rsc:resource_id()`
*   pre_is_a: `list`
*   post_is_a: `list`
*   pre_props: `map|undefined`
*   post_props: `map|undefined`
").
-callback observe_media_update_done(#media_update_done{}, z:context()) -> any().
-callback pid_observe_media_update_done(pid(), #media_update_done{}, z:context()) -> any().

-optional_callbacks([ observe_media_update_done/2, pid_observe_media_update_done/3 ]).

%% Modify the options for an image preview url or tag. This is called for every
%% image url generation, except if the 'original' image option is passed. The mediaclass
%% in the options is not yet expanded.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "image_management", "transform"]
}).
-doc("
Modify the options for an image preview url or tag. This is called for every image url generation, except if the
‘original’ image option is passed. The mediaclass in the options is not yet expanded.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

modified property list of image options

`#media_preview_options{}` properties:

*   id: `m_rsc:resource_id()|undefined`
*   width: `non_neg_integer`
*   height: `non_neg_integer`
*   options: `proplists:proplist()`
").
-callback observe_media_preview_options(#media_preview_options{}, Acc, z:context()) -> Result when
    Acc :: ImageOptions,
    Result :: ImageOptions,
    ImageOptions :: proplists:proplist().
-callback pid_observe_media_preview_options(pid(), #media_preview_options{}, Acc, z:context()) -> Result when
    Acc :: ImageOptions,
    Result :: ImageOptions,
    ImageOptions :: proplists:proplist().

-optional_callbacks([ observe_media_preview_options/3, pid_observe_media_preview_options/4 ]).

%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "image_management", "transform"]
}).
-doc("""
Contribute normalized resource edit settings to the signed preview revision.
Return a list with `{Module, Settings}` prepended to the accumulator. Contributions
must be stable terms and include every persistent setting affecting image edits.
The core hashes the sorted contributions; they do not enter the rendering pipeline.

Called when generating preview URLs and checking preview retention. This must be
inexpensive and must not download or inspect source files. The `original` image
option bypasses revision tracking. `#media_preview_revision.id` is the resource id.

Type: [foldl](/id/doc_developerguide_notifications#notification-foldl).
""").
-callback observe_media_preview_revision(#media_preview_revision{}, Acc, z:context()) -> Result when
    Acc :: [{module(), term()}],
    Result :: [{module(), term()}].
-callback pid_observe_media_preview_revision(pid(), #media_preview_revision{}, Acc, z:context()) -> Result when
    Acc :: [{module(), term()}],
    Result :: [{module(), term()}].

-optional_callbacks([ observe_media_preview_revision/3, pid_observe_media_preview_revision/4 ]).

%% Request a translation of a list of strings. The resulting translations must
%% be in the same order as the request. This notification is handled by modules
%% that interface to external translation services like DeepL or Google Translate.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "localization_and_translation", "translated_text", "api_and_integration", "send_and_receive"]
}).
-doc("
Request a translation of a list of strings. The resulting translations must be in the same order as the request. This notification is handled by modules that interface to external translation services like DeepL or Google Translate. Return {ok, List} | {error, Reason} | undefined.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#translate{}` properties:

*   from: `atom`
*   to: `atom`
*   texts: `list`
").
-callback observe_translate(#translate{}, z:context()) -> Result when
    Result :: {ok, Translations}
            | {error, term()}
            | undefined,
    Translations :: [ {binary(), undefined | binary()} ].
-callback pid_observe_translate(pid(), #translate{}, z:context()) -> Result when
    Result :: {ok, Translations}
            | {error, term()}
            | undefined,
    Translations :: [ {binary(), undefined | binary()} ].

-optional_callbacks([ observe_translate/2, pid_observe_translate/3 ]).

%% Try to detect the language of a translation. Set is_editable_only to false
%% to detect any language, even if the language is not enabled for the site.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "localization_and_translation", "language_code", "parse"]
}).
-doc("
Try to detect the language of a translation. Set is_editable_only to false to detect any language, even if the language is not enabled for the site. Return atom() | undefined.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#language_detect{}` properties:

*   text: `binary`
*   is_editable_only: `boolean`
").
-callback observe_language_detect(#language_detect{}, z:context()) -> Result when
    Result :: z_language:language_code()
            | undefined.
-callback pid_observe_language_detect(pid(), #language_detect{}, z:context()) -> Result when
    Result :: z_language:language_code()
            | undefined.

-optional_callbacks([ observe_language_detect/2, pid_observe_language_detect/3 ]).

% %% Send a notification that the resource 'id' is added to the query query_id.
% %% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "search_and_discovery", "query"]
}).
-doc("
Send a notification that the resource ‘id’ is added to the query query_id.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#rsc_query_item{}` properties:

*   query_id: `m_rsc:resource_id()`
*   match_id: `m_rsc:resource_id()`
").
-callback observe_rsc_query_item(#rsc_query_item{}, z:context()) -> any().
-callback pid_observe_rsc_query_item(pid(), #rsc_query_item{}, z:context()) -> any().

-optional_callbacks([ observe_rsc_query_item/2, pid_observe_rsc_query_item/3 ]).

%% Add extra javascript with the {% script %} tag. (map)
%% Used to let modules inject extra javascript depending on the arguments of the {% script %} tag.
%% Type: map
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "user_interface_and_interaction", "javascript", "render"]
}).
-doc("
Add extra javascript with the {% script %} tag. (map) Used to let modules inject extra javascript depending on the
arguments of the {% script %} tag. Must return an iolist()

Type:

[map](/id/doc_developerguide_notifications#notification-map)

Return:

`#scomp_script_render{}` properties:

*   is_nostartup: `boolean`
*   args: `list`
").
-callback observe_scomp_script_render(#scomp_script_render{}, z:context()) -> iodata().
-callback pid_observe_scomp_script_render(pid(), #scomp_script_render{}, z:context()) -> iodata().

-optional_callbacks([ observe_scomp_script_render/2, pid_observe_scomp_script_render/3 ]).

%% Render the javascript for a custom action event type.
%% The custom event type must be a tuple, for example:
%% ``{% wire type={live id=myid} action={...} %}</code>``
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "user_interface_and_interaction", "javascript"]
}).
-doc("
Render the javascript for a custom action event type. The custom event type must be a tuple, for example: `{% wire
type={live id=myid} action={...} %}</code>` Must return {ok, Javascript, Context}

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#action_event_type{}` properties:

*   event: `tuple`
*   trigger_id: `string`
*   trigger: `string`
*   postback_js: `iolist`
*   postback_pickled: `string|binary`
*   action_js: `iolist`
").
-callback observe_action_event_type(#action_event_type{}, z:context()) -> Result when
    Result :: {ok, Javascript, z:context()}
            | undefined,
    Javascript :: iodata().
-callback pid_observe_action_event_type(pid(), #action_event_type{}, z:context()) -> Result when
    Result :: {ok, Javascript, z:context()}
            | undefined,
    Javascript :: iodata().

-optional_callbacks([ observe_action_event_type/2, pid_observe_action_event_type/3 ]).

%% Find an import definition for a CSV file by checking the filename of the to be imported file.
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "import_and_migration", "structured_data", "import"
    ]
}).
-doc("
Find an import definition for a CSV file by checking the filename of the to be imported file.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#import_csv_definition{}` or `undefined` (in which case the column headers are used as property names)

`#import_csv_definition{}` properties:

*   basename: `binary`
*   filename: `file:filename_all()`
").
-callback observe_import_csv_definition(#import_csv_definition{}, z:context()) -> Result when
    Result :: {ok, #import_data_def{}}
            | ok
            | {error, term()}
            | undefined.
-callback pid_observe_import_csv_definition(pid(), #import_csv_definition{}, z:context()) -> Result when
    Result :: {ok, #import_data_def{}}
            | ok
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_import_csv_definition/2, pid_observe_import_csv_definition/3 ]).

%% Handle a new file received in the 'files/dropbox' folder of a site.
%% Unhandled files are deleted after an hour. If the handler returns 'ok' then
%% the file is moved from the files/processing folder to files/handled.
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "file_uploads", "api_and_integration", "upload"
    ]
}).
-doc("
Handle a new file received in the ‘files/dropbox’ folder of a site. Unhandled files are deleted after an hour. If
the handler returns ‘ok’ then the file is moved from the files/processing folder to files/handled. folder.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#dropbox_file{}` properties:

*   filename: `file:filename_all()`
*   basename: `binary`
").
-callback observe_dropbox_file(#dropbox_file{}, z:context()) -> Result when
    Result :: ok
            | {ok, processing}
            | undefined.
-callback pid_observe_dropbox_file(pid(), #dropbox_file{}, z:context()) -> Result when
    Result :: ok
            | {ok, processing}
            | undefined.

-optional_callbacks([ observe_dropbox_file/2, pid_observe_dropbox_file/3 ]).

%% Try to identify a file, returning a map with file properties.
%% Most interesting keys for the returned map:
%% ``<<"mime">>``, ``<<"width">>``, ``<<"height">>``, ``<<"orientation">>``
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "media_resource", "metadata", "parse"]
}).
-doc("
Try to identify a file, returning a map with file properties.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

map with binary keys, especially `<<\"mime\">>`, `<<\"width\">>`, `<<\"height\">>`, `<<\"orientation\">>`

`#media_identify_file{}` properties:

*   filename: `file:filename_all()`
*   original_filename: `binary`
*   extension: `binary`
").
-callback observe_media_identify_file(#media_identify_file{}, z:context()) -> Result when
    Result :: MimeData
            | undefined,
    MimeData :: #{ binary() => term() }.
-callback pid_observe_media_identify_file(pid(), #media_identify_file{}, z:context()) -> Result when
    Result :: MimeData
            | undefined,
    MimeData :: #{ binary() => term() }.

-optional_callbacks([ observe_media_identify_file/2, pid_observe_media_identify_file/3 ]).

%% Try to find a filename extension for a mime type (example: ``<<".jpg">>``)
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "identifier", "query"]
}).
-doc("
Try to find a filename extension for a mime type (example: `<<\".jpg\">>`)

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

Extension (for example `<<\".png\">>`) or `undefined`

`#media_identify_extension{}` properties:

*   mime: `binary`
*   preferred: `undefined|binary`
").
-callback observe_media_identify_extension(#media_identify_extension{}, z:context()) -> Result when
    Result :: Extension
            | undefined,
    Extension ::binary().
-callback pid_observe_media_identify_extension(pid(), #media_identify_extension{}, z:context()) -> Result when
    Result :: Extension
            | undefined,
    Extension ::binary().

-optional_callbacks([ observe_media_identify_extension/2, pid_observe_media_identify_extension/3 ]).

%% Request to generate a HTML media viewer for a resource. The HTML data can not contain any
%% Javascript, as it might be serialized. This could happen if the correct cookies are not yet
%% set or if the media viewer is part of a direct DOM update.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "media_management", "media_resource", "html", "render"]
}).
-doc("
Request to generate a HTML media viewer for a resource. The HTML data can not contain any Javascript, as it might be
serialized. This could happen if the correct cookies are not yet set or if the media viewer is part of a direct DOM update.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, Html}` or `undefined`

`#media_viewer{}` properties:

*   id: `unknown`
*   props: `z_media_identify:media_info()`
*   filename: `union`
*   options: `list`
").
-callback observe_media_viewer(#media_viewer{}, z:context()) -> Result when
    Result :: {ok, HTML}
            | undefined,
    HTML :: iodata().
-callback pid_observe_media_viewer(pid(), #media_viewer{}, z:context()) -> Result when
    Result :: {ok, HTML}
            | undefined,
    HTML :: iodata().

-optional_callbacks([ observe_media_viewer/2, pid_observe_media_viewer/3 ]).

-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "image_management", "media_resource"]
}).
-doc("
Prepare a replacement stored preview for `m_media:ensure_preview/2`. The
`#media_preview_recreate{}` record contains the resource `id` and the current
medium map in `props`. The caller has checked edit permission.

Type: [first](/id/doc_developerguide_notifications#notification-first)

Return `undefined` for an unhandled medium. For a supported medium, return
`{ok, TemporaryFile, ImageInfo}` or `{error, Reason}` using
`z_media_preview_source:download/2` or `z_media_preview_source:prepare/2`.
On success, `m_media` takes ownership of the temporary file and attaches it
only if the medium is unchanged. Observers should leave the resource and
medium untouched.
").
-callback observe_media_preview_recreate(#media_preview_recreate{}, z:context()) ->
    z_media_preview_source:result() | undefined.
-callback pid_observe_media_preview_recreate(pid(), #media_preview_recreate{}, z:context()) ->
    z_media_preview_source:result() | undefined.
-optional_callbacks([observe_media_preview_recreate/2, pid_observe_media_preview_recreate/3]).

%% See if there is a 'still' image preview of a media item. (eg posterframe of a movie)
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "image_management", "media_resource", "query"]
}).
-doc("
See if there is a ‘still’ image preview of a media item. (eg posterframe of a movie) Return:: `{ok, ResourceId}` or `undefined`

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#media_stillimage{}` properties:

*   id: `m_rsc:resource_id()|undefined`
*   props: `z_media_identify:media_info()`
").
-callback observe_media_stillimage(#media_stillimage{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | undefined.
-callback pid_observe_media_stillimage(pid(), #media_stillimage{}, z:context()) -> Result when
    Result :: {ok, m_rsc:resource_id()}
            | undefined.

-optional_callbacks([ observe_media_stillimage/2, pid_observe_media_stillimage/3 ]).

%% Optionally wrap HTML with external content so that it adheres to the cookie/privacy
%% settings of the current site visitor. Typically called with a 'first' by the code that
%% generated the media viewer HTML, as that code has the knowledge if viewing the generated code
%% has any privacy or cookie implications.
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "media_management", "privacy_and_consent", "render", "privacy"
    ]
}).
-doc("
Optionally wrap HTML with external content so that it adheres to the cookie/privacy settings of the current site
visitor. Typically called with a ‘first’ by the code that generated the media viewer HTML, as that code has the
knowledge if viewing the generated code has any privacy or cookie implications.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

{ok, HTML} or undefined

`#media_viewer_consent{}` properties:

*   id: `m_rsc:resource_id()|undefined`
*   consent: `union`
*   html: `iodata`
*   viewer_props: `z_media_identify:media_info()`
*   viewer_options: `list`
").
-callback observe_media_viewer_consent(#media_viewer_consent{}, z:context()) -> Result when
    Result :: {ok, HTML}
            | undefined,
    HTML :: iodata().
-callback pid_observe_media_viewer_consent(pid(), #media_viewer_consent{}, z:context()) -> Result when
    Result :: {ok, HTML}
            | undefined,
    HTML :: iodata().

-optional_callbacks([ observe_media_viewer_consent/2, pid_observe_media_viewer_consent/3 ]).

%% Fetch list of handlers for survey submits.
%% Type: foldr
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "surveys", "forms", "query"]
}).
-doc("
Fetch list of handlers for survey submits.

Type:

[foldr](/id/doc_developerguide_notifications#notification-foldr)

Return:

list with tuples: `[ {handler_name, TitleForDisplay}, ... ]`

`#survey_get_handlers{}` properties: none
").
-callback observe_survey_get_handlers(#survey_get_handlers{}, Acc, z:context()) -> Result when
    Acc :: Handlers,
    Result :: Handlers,
    Handlers :: [ {HandlerName, DisplayTitle} ],
    HandlerName :: atom(),
    DisplayTitle :: binary().
-callback pid_observe_survey_get_handlers(pid(), #survey_get_handlers{}, Acc, z:context()) -> Result when
    Acc :: Handlers,
    Result :: Handlers,
    Handlers :: [ {HandlerName, DisplayTitle} ],
    HandlerName :: atom(),
    DisplayTitle :: binary().

-optional_callbacks([ observe_survey_get_handlers/3, pid_observe_survey_get_handlers/4 ]).

%% A survey has been filled in and submitted.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "surveys", "forms", "send_and_receive"]
}).
-doc("
A survey has been filled in and submitted.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`undefined`, `ok`, `{ok, Context | #render{}}`, `{save, Context | #render{}` or `{error, term()}`

`#survey_submit{}` properties:

*   id: `m_rsc:resource_id()`
*   handler: `binary|undefined`
*   answers: `list`
*   missing: `list`
*   answers_raw: `list`
*   submit_args: `proplists:proplist()`
").
-callback observe_survey_submit(#survey_submit{}, z:context()) -> Result when
    Result :: ok
            | {ok, z:context() | #render{}}
            | {save, z:context() | #render{}}
            | {error, term()}
            | undefined.
-callback pid_observe_survey_submit(pid(), #survey_submit{}, z:context()) -> Result when
    Result :: ok
            | {ok, z:context() | #render{}}
            | {save, z:context() | #render{}}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_survey_submit/2, pid_observe_survey_submit/3 ]).

%% Check if the current user is allowed to download a survey.
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "surveys", "authorization_and_access_control", "authorize"
    ]
}).
-doc("
Check if the current user is allowed to download a survey.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`true`, `false` or `undefined`

`#survey_is_allowed_results_download{}` properties:

*   id: `m_rsc:resource_id()`
").
-callback observe_survey_is_allowed_results_download(#survey_is_allowed_results_download{}, z:context()) -> Result when
    Result ::boolean()
            | undefined.
-callback pid_observe_survey_is_allowed_results_download(pid(), #survey_is_allowed_results_download{}, z:context()) -> Result when
    Result :: boolean()
            | undefined.

-optional_callbacks([ observe_survey_is_allowed_results_download/2, pid_observe_survey_is_allowed_results_download/3 ]).

%% Check if a question (page block) is a submitting question.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "surveys", "boolean", "compare"]
}).
-doc("
Check if a question (page block) is a submitting question.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`true`, `false` or `undefined`

`#survey_is_submit{}` properties:

*   block: `map`
").
-callback observe_survey_is_submit(#survey_is_submit{}, z:context()) -> Result when
    Result ::boolean()
            | undefined.
-callback pid_observe_survey_is_submit(pid(), #survey_is_submit{}, z:context()) -> Result when
    Result :: boolean()
            | undefined.

-optional_callbacks([ observe_survey_is_submit/2, pid_observe_survey_is_submit/3 ]).

%% Add header columns for export. The values are the names of the answers and
%% the text displayed above the column. The ``text`` format is for a complete export, the
%% ``html`` format is for the limited result overview of the Survey Results Editor.
%% Type: foldl
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "surveys", "structured_data", "export", "format"
    ]
}).
-doc("
Add header columns for export. The values are the names of the answers and the text displayed above the column. The
`text` format is for a complete export, the `html` format is for the limited result overview of the Survey Results Editor.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`list( {binary(), binary() | #trans{}} )`

`#survey_result_columns{}` properties:

*   id: `m_rsc:resource_id()`
*   handler: `binary|undefined`
*   format: `html|text`
").
-callback observe_survey_result_columns(#survey_result_columns{}, Acc, z:context()) -> Result when
    Acc :: Columns,
    Result :: Columns,
    Columns :: [ {QuestionName, Title} ],
    QuestionName :: binary(),
    Title :: binary() | z:trans().
-callback pid_observe_survey_result_columns(pid(), #survey_result_columns{}, Acc, z:context()) -> Result when
    Acc :: Columns,
    Result :: Columns,
    Columns :: [ {QuestionName, Title} ],
    QuestionName :: binary(),
    Title :: binary() | z:trans().

-optional_callbacks([ observe_survey_result_columns/3, pid_observe_survey_result_columns/4 ]).

%% Modify row with answers for export. The header columns are given and the
%% values that are known are set in the folded value. The user_id is the user who
%% filled in the answers for this row.
%% Type: foldl
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "surveys", "structured_data", "export", "format"
    ]
}).
-doc("
Modify row with answers for export. The header columns are given and the values that are known are set in the folded
value. The user_id is the user who filled in the answers for this row.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

`#{ binary() => iodata() }`

`#survey_result_column_values{}` properties:

*   id: `m_rsc:resource_id()`
*   handler: `binary|undefined`
*   format: `html|text`
*   user_id: `m_rsc:resource_id()`
*   answer: `proplists:proplist()`
*   columns: `list`
").
-callback observe_survey_result_column_values(#survey_result_column_values{}, Acc, z:context()) -> Result when
    Acc :: ColumnValues,
    Result :: ColumnValues,
    ColumnValues :: #{ QuestionName => Value },
    QuestionName :: binary(),
    Value :: iodata().
-callback pid_observe_survey_result_column_values(pid(), #survey_result_column_values{}, Acc, z:context()) -> Result when
    Acc :: ColumnValues,
    Result :: ColumnValues,
    ColumnValues :: #{ QuestionName => Value },
    QuestionName :: binary(),
    Value :: iodata().

-optional_callbacks([ observe_survey_result_column_values/3, pid_observe_survey_result_column_values/4 ]).

%% Put a value into the typed key/value store
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "database", "structured_data", "edit"
    ]
}).
-doc("
Put a value into the typed key/value store

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#tkvstore_put{}` properties:

*   type: `unknown`
*   key: `unknown`
*   value: `unknown`
").
-callback observe_tkvstore_put(#tkvstore_put{}, z:context()) -> ok | undefined.
-callback pid_observe_tkvstore_put(pid(), #tkvstore_put{}, z:context()) -> ok | undefined.

-optional_callbacks([ observe_tkvstore_put/2, pid_observe_tkvstore_put/3 ]).

%% Get a value from the typed key/value store
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "database", "structured_data", "query"
    ]
}).
-doc("
Get a value from the typed key/value store

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#tkvstore_get{}` properties:

*   type: `unknown`
*   key: `unknown`
").
-callback observe_tkvstore_get(#tkvstore_get{}, z:context()) -> term() | undefined.
-callback pid_observe_tkvstore_get(pid(), #tkvstore_get{}, z:context()) -> term() | undefined.

-optional_callbacks([ observe_tkvstore_get/2, pid_observe_tkvstore_get/3 ]).

%% Delete a value from the typed key/value store
%% Type: notify
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification",
        "database", "structured_data", "edit"
    ]
}).
-doc("
Delete a value from the typed key/value store

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#tkvstore_delete{}` properties:

*   type: `unknown`
*   key: `unknown`
").
-callback observe_tkvstore_delete(#tkvstore_delete{}, z:context()) -> any().
-callback pid_observe_tkvstore_delete(pid(), #tkvstore_delete{}, z:context()) -> any().

-optional_callbacks([ observe_tkvstore_delete/2, pid_observe_tkvstore_delete/3 ]).

%% Push some information to the debug page in the user-agent.
%% Will be displayed with io_lib:format("~p: ~p~n", [What, Arg]), be careful with escaping information!
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "development_and_debugging", "monitor"]
}).
-doc("
Push some information to the debug page in the user-agent. Will be displayed with io_lib:format(“~p: ~p~n”,
[What, Arg]), be careful with escaping information!

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`#debug{}` properties:

*   what: `unknown`
*   unknown: `unknown`
").
-callback observe_debug(#debug{}, z:context()) -> any().
-callback pid_observe_debug(pid(), #debug{}, z:context()) -> any().

-optional_callbacks([ observe_debug/2, pid_observe_debug/3 ]).

%% Broadcast some file changed, used for livereload by mod_development
%% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "development_and_debugging", "monitor"]
}).
-doc("
Broadcast some file changed, used for livereload by mod_development

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)

Return:

return value is ignored

`#filewatcher{}` properties:

*   verb: `modify|create|delete`
*   file: `binary`
*   basename: `binary`
*   extension: `binary`
").
-callback observe_filewatcher(#filewatcher{}, z:context()) -> any().
-callback pid_observe_filewatcher(pid(), #filewatcher{}, z:context()) -> any().

-optional_callbacks([ observe_filewatcher/2, pid_observe_filewatcher/3 ]).

%% A prepared external resource is ready for import. Type: first.
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "import_and_migration", "import"]
}).
-doc("""
Import a prepared external resource instead of its default importer.

Type: [first](/id/doc_developerguide_notifications#notification-first). The first
observer returning anything other than `undefined` handles the item. This is a
replacement hook, not a property transformation fold.

Declare `-behaviour(zotonic_observer)` and export `observe_import_resource/2` or
`pid_observe_import_resource/3`. Both callbacks are optional. The behaviour does
not define records: **include `zotonic_core/include/zotonic.hrl`** in every module
using `#import_resource{}`.

```erlang
-behaviour(zotonic_observer).
-include_lib("zotonic_core/include/zotonic.hrl").
-export([observe_import_resource/2]).

observe_import_resource(#import_resource{
    source = #{importer := mod_import_feed, feed := Feed},
    item = Item
}, Context) ->
    my_importer:import(Item, Feed, Context);
observe_import_resource(_, _) ->
    undefined.
```

## Payload

* `item`: a map with binary source `uri` and binary-keyed resource `props`.
  Optional `edges` contains `{Predicate, Object}` pairs; references can be local
  IDs, names, source URIs or remote resource-reference maps. `medium` is a source
  URL, a media description map, or `undefined`. Importers may add fields, such as
  `id`, `media_aliases`, or the native feed's `zotonic_export` and `native_options`.
* `related`: known related item maps, not a fully fetched recursive graph. Entries
  marked `is_reference => true` have only identity information. Their presence
  does not imply ownership or `is_dependent` on the imported resource.
* `source`: importer metadata. `importer` identifies the producer. Feeds use
  `#{importer => mod_import_feed, feed => Settings}`; native imports use
  `#{importer => m_rsc_import, uri => Uri}`. Feed settings omit lease tokens and
  saved ACL groups.
* `options`: native import options when applicable, otherwise an empty list.
  Feed-specific policy is in the source's `feed` settings.
* `raw`: original parsed input. For feeds this is XML, optionally accompanied by
  WordPress JSON; for native imports it is the decoded resource export.

## Timing and permissions

Feed entries notify after preparation and unchanged/deleted checks, inside their
entry transaction. Native resource imports notify after category eligibility is
checked but before reference mapping can create resources. Local-URI lookups do
not notify. Resource properties and raw input remain untrusted; handlers must use
normal resource/media APIs, sanitize input and enforce import policies.

The supplied context retains the importing user's permissions. No automatic
`sudo` or transaction is introduced by `z_import_resource:import/3`. Reuse the
supplied context for delegation and writes. Delegating the same URI to another
participating importer does not notify again; different URIs do. Thus native feed
roots notify once and recursively imported resources can notify separately.

## Results

* `undefined`: continue to other observers, then the default importer.
* `{ok, Id}`: the observer has completed the import. The resource must be editable
  by the importing user.
* `{ok, Id, UriToIdMap}`: additionally return imported related resources. Keys must
  be binary source URIs and values integer IDs visible to the importing user.
* `{skip, Reason}`: deliberately skip. Feeds record the skip; `m_rsc_import`
  returns `{error, {skipped, Reason}}` to preserve its public result contract.
* `{error, Reason}`: fail. Feeds roll back their entry transaction; other importers
  retain their own transaction policy. External effects cannot be rolled back.

Malformed results return `{error, invalid_observer_result}` and inaccessible IDs
return `{error, eacces}`. Do not return success before asynchronous writes finish.
The caller retains import history and completion handling: native imports save
import options and emit `#rsc_import_done{}` even when an observer handles them.

This notification is emitted by the feed and native resource importers. CSV/XLSX,
WordPress WXR/datamodel imports and ordinary media uploads do not yet emit it.
""").
-callback observe_import_resource(#import_resource{}, z:context()) -> z_import_resource:observer_result().

-doc("""
PID-aware variant of `observe_import_resource/2` with the same contract. `Pid` is
the observing module's process ID. Include `zotonic_core/include/zotonic.hrl` to
use the notification record; the behaviour declaration alone does not define it.
""").
-callback pid_observe_import_resource(pid(), #import_resource{}, z:context()) -> z_import_resource:observer_result().

-optional_callbacks([ observe_import_resource/2, pid_observe_import_resource/3 ]).

%% mod_export - return the {ok, Disposition} for the content disposition.
%% The content disposition is either ``<<"inline">>`` or ``<<"attachment">>``.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "export"]
}).
-doc("
mod_export - return the {ok, Disposition} for the content disposition.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

{ok, <<”inline”>>} or {ok, <<”attachment”>>}

`#export_resource_content_disposition{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
*   content_type: `binary`
").
-callback observe_export_resource_content_disposition(#export_resource_content_disposition{}, z:context()) -> Result when
    Result :: {ok, Disposition}
            | undefined,
    Disposition :: binary().
-callback pid_observe_export_resource_content_disposition(pid(), #export_resource_content_disposition{}, z:context()) -> Result when
    Result :: {ok, Disposition}
            | undefined,
    Disposition :: binary().

-optional_callbacks([ observe_export_resource_content_disposition/2, pid_observe_export_resource_content_disposition/3 ]).

%% mod_export - Check if the resource or dispatch is visible for export.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "authorization_and_access_control", "export"]
}).
-doc("
mod_export - Check if the resource or dispatch is visible for export.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`true` or `false`

`#export_resource_visible{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
").
-callback observe_export_resource_visible(#export_resource_visible{}, z:context()) -> boolean() | undefined.
-callback pid_observe_export_resource_visible(pid(), #export_resource_visible{}, z:context()) -> boolean() | undefined.

-optional_callbacks([ observe_export_resource_visible/2, pid_observe_export_resource_visible/3 ]).

%% mod_export - Determine the mime type for the export.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "metadata", "export"]
}).
-doc("
mod_export - Determine the mime type for the export.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, \"text/csv\"})` for the dispatch rule/id export.

`#export_resource_content_type{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
").
-callback observe_export_resource_content_type(#export_resource_content_type{}, z:context()) -> Result when
    Result :: {ok, binary() | string()}
            | undefined.
-callback pid_observe_export_resource_content_type(pid(), #export_resource_content_type{}, z:context()) -> Result when
    Result :: {ok, binary() | string()}
            | undefined.

-optional_callbacks([ observe_export_resource_content_type/2, pid_observe_export_resource_content_type/3 ]).

%% mod_export - return the {ok, Filename} for the content disposition.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "identifier", "export"]
}).
-doc("
mod_export - return the {ok, Filename} for the content disposition.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, Filename}}` or `undefined`

`#export_resource_filename{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
*   content_type: `binary`
").
-callback observe_export_resource_filename(#export_resource_filename{}, z:context()) -> Result when
    Result :: {ok, binary() | string()}
            | undefined.
-callback pid_observe_export_resource_filename(pid(), #export_resource_filename{}, z:context()) -> Result when
    Result :: {ok, binary() | string()}
            | undefined.

-optional_callbacks([ observe_export_resource_filename/2, pid_observe_export_resource_filename/3 ]).

%% mod_export - Fetch the header for the export.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "export"]
}).
-doc("
mod_export - Fetch the header for the export.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, list()|binary()}`, `{ok, list()|binary(), ContinuationState}` or `{error, Reason}`

`#export_resource_header{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
*   content_type: `binary`
").
-callback observe_export_resource_header(#export_resource_header{}, z:context()) -> Result when
    Result :: {ok, binary() | [ binary() ]}
            | {ok, binary() | [ binary() ], State}
            | {error, term()}
            | undefined,
    State :: term().
-callback pid_observe_export_resource_header(pid(), #export_resource_header{}, z:context()) -> Result when
    Result :: {ok, binary() | [ binary() ]}
            | {ok, binary() | [ binary() ], State}
            | {error, term()}
            | undefined,
    State :: term().

-optional_callbacks([ observe_export_resource_header/2, pid_observe_export_resource_header/3 ]).

%% mod_export - fetch a row for the export, can return a list of rows, a binary, and optionally a continuation state.
%% Where Values is [ term() ], i.e. a list of opaque values, to be formatted with #export_resource_format.
%% Return the empty list of values to signify the end of the data stream.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "export"]
}).
-doc("
mod_export - fetch a row for the export, can return a list of rows, a binary, and optionally a continuation state.
Where Values is [ term() ], i.e. a list of opaque values, to be formatted with #export_resource_format. Return
the empty list of values to signify the end of the data stream.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, Values|binary()}`, `{ok, Values|binary(), ContinuationState}` or `{error, Reason}`

`#export_resource_data{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
*   content_type: `binary`
*   state: `term`
").
-callback observe_export_resource_data(#export_resource_data{}, z:context()) -> Result when
    Result :: {ok, binary() | Values}
            | {ok, binary() | Values, State}
            | {error, term()}
            | undefined,
    Values :: [ term() ],
    State :: term().
-callback pid_observe_export_resource_data(pid(), #export_resource_data{}, z:context()) -> Result when
    Result :: {ok, binary() | Values}
            | {ok, binary() | Values, State}
            | {error, term()}
            | undefined,
    Values :: [ term() ],
    State :: term().

-optional_callbacks([ observe_export_resource_data/2, pid_observe_export_resource_data/3 ]).

%% mod_export - Encode a single data element.
%% Type: first
-doc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "notification", "export_and_syndication", "serialize", "export"
    ]
}).
-doc("
mod_export - Encode a single data element.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, binary()}`, `{ok, binary(), ContinuationState}` or `{error, Reason}`

`#export_resource_encode{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
*   content_type: `binary`
*   data: `term`
*   state: `term`
").
-callback observe_export_resource_encode(#export_resource_encode{}, z:context()) -> Result when
    Result :: {ok, binary()}
            | {ok, binary(), State}
            | {error, term()}
            | undefined,
    State :: term().
-callback pid_observe_export_resource_encode(pid(), #export_resource_encode{}, z:context()) -> Result when
    Result :: {ok, binary()}
            | {ok, binary(), State}
            | {error, term()}
            | undefined,
    State :: term().

-optional_callbacks([ observe_export_resource_encode/2, pid_observe_export_resource_encode/3 ]).

%% mod_export - Fetch the footer for the export. Should cleanup the continuation state, if needed.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "export_and_syndication", "export"]
}).
-doc("
mod_export - Fetch the footer for the export. Should cleanup the continuation state, if needed.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`{ok, binary()}` or `{error, Reason}`

`#export_resource_footer{}` properties:

*   dispatch: `atom`
*   id: `m_rsc:resource_id()|undefined`
*   content_type: `binary`
*   state: `term`
").
-callback observe_export_resource_footer(#export_resource_footer{}, z:context()) -> Result when
    Result :: {ok, binary()}
            | {error, term()}
            | undefined.
-callback pid_observe_export_resource_footer(pid(), #export_resource_footer{}, z:context()) -> Result when
    Result :: {ok, binary()}
            | {error, term()}
            | undefined.

-optional_callbacks([ observe_export_resource_footer/2, pid_observe_export_resource_footer/3 ]).

%% Handle a javascript notification from the postback handler. The ``message`` is the the request,
%% ``trigger`` the id of the element which triggered the postback, and ``target`` the
%% id of the element which should receive possible updates. ``#postback_notify`` is also used as an event.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "user_interface_and_interaction", "javascript"]
}).
-doc("
Handle a javascript notification from the postback handler. The `message` is the the request, `trigger` the id of the
element which triggered the postback, and `target` the id of the element which should receive possible updates.
`#postback_notify` is also used as an event.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`undefined` or `#context{}` with the result of the postback

`#postback_notify{}` properties:

*   message: `unknown`
*   trigger: `unknown`
*   target: `unknown`
*   data: `unknown`
").
-callback observe_postback_notify(#postback_notify{}, z:context()) -> Result when
    Result :: z:context()
            | undefined.
-callback pid_observe_postback_notify(pid(), #postback_notify{}, z:context()) -> Result when
    Result :: z:context()
            | undefined.

-optional_callbacks([ observe_postback_notify/2, pid_observe_postback_notify/3 ]).

%% Determine the URL fetch options for fetching the content of an URL. Used by z_fetch.erl.
%% Type: first
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "api_and_integration", "http", "url", "configure"]
}).
-doc("
Determine the URL fetch options for fetching the content of an URL. Used by z_fetch.erl.

Type:

[first](/id/doc_developerguide_notifications#notification-first)

Return:

`z_url_fetch:options()`

`#url_fetch_options{}` properties:

*   method: `get|post|put|delete`
*   host: `binary`
*   url: `binary`
*   options: `z_url_fetch:options()`
").
-callback observe_url_fetch_options(#url_fetch_options{}, z:context()) -> Result when
    Result :: z_url_fetch:options()
            | undefined.
-callback pid_observe_url_fetch_options(pid(), #url_fetch_options{}, z:context()) -> Result when
    Result :: z_url_fetch:options()
            | undefined.

-optional_callbacks([ observe_url_fetch_options/2, pid_observe_url_fetch_options/3 ]).

%% Delegates the request processing.
%% Type: foldl
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "api_and_integration", "http", "send_and_receive"]
}).
-doc("
Delegates the request processing.

Type:

[foldl](/id/doc_developerguide_notifications#notification-foldl)

Return:

updated `z:context()`

`#middleware{}` properties:

*   on: `guard|rejected|request|welformed|handled`

The `guard` phase runs before controller callbacks, with proxy and cookie metadata
initialized. It can return a context with `request_guard_response = {Status, Body}`
(an HTTP 400..599 status and binary body). Response headers set on that context are
preserved. Before sending this response, core emits `rejected` synchronously.
It does not run `request`, `welformed`, `handled`, or controller rendering.
The returned context from `rejected` is ignored and observer exceptions cannot
change the rejection response. Observers must return the context for other observers
and initialize authentication themselves if needed; early requests are not authenticated.
Keep rejection observers bounded and best-effort: they execute on the request process.

Guards can set `request_guard_result` to a server-owned map containing `source`
(the producing module atom), `guard_action`, `guard_reason`, and `crawl_behavior`
(binary classifications). Actions are `allow`, `would_throttle`, or `throttle`;
crawl behavior is `normal`, `excessive`, or `unknown`. Reasons are producer-defined
bounded values, not client input. Consumers must select supported sources and fields,
never forward the entire map or include client identifiers. Guards may keep additional
internal fields such as `retry_after`. This contract belongs to core, not a consumer.
For normally handled requests, the result remains available in the `handled` phase.
Optional telemetry consumers decide whether any enrichment or recording is needed.
").
-callback observe_middleware(#middleware{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().
-callback pid_observe_middleware(pid(), #middleware{}, Acc, z:context()) -> Result when
    Acc :: z:context(),
    Result :: z:context().

-optional_callbacks([ observe_middleware/3, pid_observe_middleware/4 ]).

% Reload all template, modules etc. Triggered by manual request.
% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "development_and_debugging", "module_management", "edit"]
}).
-doc("
Reloads templates, modules, translations, and other indexed development files after a manual request.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)
").
-callback observe_development_reload(development_reload, z:context()) -> any().
-callback pid_observe_development_reload(pid(), development_reload, z:context()) -> any().

-optional_callbacks([ observe_development_reload/2, pid_observe_development_reload/3 ]).

% Perform a 'make' on Zotonic, reload all new beam files. Triggered by manual request.
% Type: notify
-doc(#{
    zotonic_keywords => ["reference", "backend_developer", "notification", "development_and_debugging", "module_management", "configure"]
}).
-doc("
Runs the development make process and reloads newly compiled BEAM files after a manual request.

Type:

[notify](/id/doc_developerguide_notifications#notification-notify)
").
-callback observe_development_make(development_make, z:context()) -> any().
-callback pid_observe_development_make(pid(), development_make, z:context()) -> any().

-optional_callbacks([ observe_development_make/2, pid_observe_development_make/3 ]).
