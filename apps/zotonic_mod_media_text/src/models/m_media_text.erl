%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Queue, extract and persist document text, including existing media.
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

-module(m_media_text).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model", "media_management", "pivot_index"
    ]
}).
-moduledoc("
Queues document text extraction and persists the resulting text on a resource's
medium. Use this model to refresh a single document or schedule a pass over
existing document, text and JSON uploads managed by `mod_media_text`.

## Calling interface

The `m.media_text.xberg_status` model path reports Xberg availability for the
configured execution path and requires `use` permission on `mod_admin`.
It returns `mode` (`local`, `remote` or `configuration_error`) and `available`.
Remote mode also reports `local_fallback_available` when fallback is enabled.
Remote capabilities use the existing bounded cache; a version probe is not a
full sandboxed extraction check. Unknown paths return `{error, unknown_path}`.

Extraction operations are direct Erlang functions, not HTTP model routes. Use a context for the target site and the requesting
user; the public queueing functions enforce the permissions described below.

```erlang
m_media_text:reindex(ResourceId, Context).
m_media_text:reindex_all(Context).
```

Both calls return after queueing work, before extraction or search indexing has
finished. `ok` does not establish that extraction will succeed or, for PDF/Office
files, that Xberg is installed. Check task progress and extraction warnings when
diagnosing failures.

| Function | Behavior and result |
| --- | --- |
| `reindex/2` | Checks resource edit permission and queues extraction for the current supported medium. Returns `ok`, `{error, eacces}`, or a queue insertion error. An absent medium, unsupported MIME type or missing filename is a successful no-op after authorization. |
| `reindex_all/1` | Requires `use` permission on `mod_admin_config` and a context that is not read-only. Queues a persistent scan of existing supported media, including documents with previously extracted text. Returns `ok`, `{error, eacces}`, or a queue insertion error. |
| `supported/1` | Returns whether a MIME value belongs to the supported document, text and JSON MIME types. This does not inspect a file or check parser availability. |

For example, check a MIME value before offering document-specific functionality:

```erlang
m_media_text:supported(<<\"application/pdf\">>). % true
m_media_text:supported(<<\"image/jpeg\">>).      % false
```

## Reading extracted text

Runs of ASCII or Unicode whitespace become a single space before the 30 KiB
limit is applied. This normalization applies to every extraction format.

Read `media_text` through the existing medium interface. For example, in a
resource template:

```django
{{ id.medium.media_text|escape }}
```

The property can be absent while work is pending or when no text has been stored.
It contains plain, untrusted UTF-8 text capped at 30 KiB (30,720 bytes), with no
partial trailing character. An empty successful extraction stores empty text.
Direct text/JSON extraction reads at most 128 KiB before applying the output
limit. UTF-8 and BOM-marked UTF-16/32 are supported; HTML/XML text is extracted
with the markup parser. Other text, including RTF and JSON, remains source text.
See `mod_media_text` for encoding and conversion limitations.
The property is not an extraction status field. The standard pivot template
already includes it after page-block text; custom templates must escape it too.

## Task lifecycle and consistency

The maintenance scan captures an upper resource ID and queues batches of 100.
Individual tasks are keyed by resource and file identity, allowing separate file
generations to be handled without replacing an executing task. Identity consists
of filename, digest, creation time and MIME type.

Tasks retrieve files through the storage abstraction. Text and JSON are read
directly in Erlang; PDF and Office files use Xberg through the media sandbox.
Extraction or storage failures are retried twice, after five and ten minutes. A successful store flushes medium/resource caches and queues a
resource pivot. A stale task whose medium was replaced or deleted completes
without writing its result.

## Internal entry points

`enqueue/3`, `backfill/3`, `run/4`, `identity/1` and `store/4` support upload hooks,
the task queue and persistence. They are exported for trusted internal callers;
they do not enforce the public resource-edit or maintenance ACL checks. Do not
expose them directly as user-triggered operations. Use `reindex/2` or
`reindex_all/1` at an authorization boundary.

`store/4` locks and rechecks the medium's identity before updating `media_text`.
It returns `ok` for a successful update or a stale result that was discarded,
and `{error, Reason}` for a database failure. It also reapplies the text limit,
so internal callers cannot bypass the stored-text bound.
").
-behaviour(zotonic_model).
-export([m_get/3]).
-export([reindex/2, reindex_all/1, backfill/3, enqueue/3, run/4, identity/1, supported/1, store/4]).
-include_lib("zotonic_core/include/zotonic.hrl").

%% Restrict tool probes and operational status to administrators.
-spec m_get(Path, Msg, Context) -> Result when
    Path :: list(binary()), Msg :: zotonic_model:opt_msg(),
    Context :: z:context(), Result :: zotonic_model:return().
m_get([<<"xberg_status">> | Rest], _Msg, Context) ->
    case z_acl:is_allowed(use, mod_admin, Context) of
        true -> {ok, {xberg_status(), Rest}};
        false -> {error, eacces}
    end;
m_get(_, _, _) -> {error, unknown_path}.

xberg_status() ->
    case z_media_runner_pool:runners() of
        {ok, []} -> #{mode => local, available => local_xberg_available()};
        {ok, Runners} ->
            Available = case z_media_imagemagick:installations() of
                {ok, Installed} ->
                    lists:any(fun
                        ({Runner, {ok, #{xberg := #{available := true, text_version := 1}}}}) ->
                            lists:member(Runner, Runners);
                        (_) -> false
                    end, Installed);
                {error, _} -> false
            end,
            Fallback = not Available
                andalso z_config:get(media_runner_local_fallback, false) =:= true
                andalso local_xberg_available(),
            #{mode => remote, available => Available, local_fallback_available => Fallback};
        {error, _} -> #{mode => configuration_error, available => false}
    end.

local_xberg_available() ->
    maps:get(available, z_media_xberg:local(), false).

%% Site-wide maintenance is restricted to administrators with configuration access.
%% Capture an upper bound so ongoing uploads cannot extend this pass indefinitely.
-spec reindex_all(Context) -> ok | {error, term()} when Context :: z:context().
reindex_all(Context) ->
    case not z_acl:is_read_only(Context) andalso z_acl:is_allowed(use, mod_admin_config, Context) of
        true ->
            LastId = z_db:q1("select coalesce(max(id), 0) from medium", Context),
            case z_pivot_rsc:insert_task(?MODULE, backfill, <<"all">>, [0, LastId], Context) of
                {ok, _} -> ok;
                {error, _} = Error -> Error
            end;
        false -> {error, eacces}
    end.

%% Persistent, bounded scan. Each extraction keeps its usual retry and stale-file
%% checks. A failed batch is retried by the task queue without advancing its cursor.
-spec backfill(AfterId, LastId, Context) -> ok | {delay, integer(), list()} when
    AfterId :: non_neg_integer(), LastId :: non_neg_integer(), Context :: z:context().
backfill(AfterId, LastId, Context) ->
    {ok, Media} = z_db:qmap_props("
        select * from medium
        where id > $1 and id <= $2 and (mime = any($3::varchar[])
            or mime like 'text/_%'
            or mime like 'application/_%+json')
          and filename is not null and filename <> ''
        order by id limit 100",
        [AfterId, LastId, supported_mimes()], [{keys, binary}], Context),
    case Media of
        [] -> ok;
        _ ->
            lists:foreach(fun(#{<<"id">> := Id} = Medium) ->
                ok = enqueue(Id, Medium, Context)
            end, Media),
            #{<<"id">> := NextId} = lists:last(Media),
            {delay, 1, [NextId, LastId]}
    end.

-spec reindex(Id, Context) -> ok | {error, term()} when
    Id :: m_rsc:resource_id(), Context :: z:context().
reindex(Id, Context) ->
    case z_acl:rsc_editable(Id, Context) of
        true -> enqueue(Id, m_media:get(Id, Context), Context);
        false -> {error, eacces}
    end.

-spec enqueue(Id, Medium, Context) -> ok | {error, term()} when
    Id :: m_rsc:resource_id(), Medium :: map() | undefined, Context :: z:context().
enqueue(Id, #{<<"filename">> := Filename, <<"mime">> := Mime} = Medium, Context)
        when is_binary(Filename), Filename =/= <<>> ->
    case supported(Mime) of
        true ->
            Identity = identity(Medium),
            Key = z_convert:to_binary(Id),
            %% Different generations must not replace a currently executing task.
            Unique = <<Key/binary, ":", (binary:encode_hex(crypto:hash(sha256, term_to_binary(Identity))))/binary>>,
            case z_pivot_rsc:insert_task(?MODULE, run, Unique, [Id, Identity, 0], Context) of
                {ok, _} -> ok;
                {error, _} = Error -> Error
            end;
        false -> ok
    end;
enqueue(_, _, _) -> ok.

-spec identity(Medium) -> map() when Medium :: map() | undefined.
identity(Medium) when is_map(Medium) ->
    maps:with([<<"filename">>, <<"digest">>, <<"created">>, <<"mime">>], Medium);
identity(_) -> #{}.

-spec supported(Mime) -> boolean() when Mime :: term().
supported(Mime) ->
    media_text_extract:is_text(Mime) orelse lists:member(Mime, supported_mimes()).

supported_mimes() ->
    [
        <<"application/json">>,
        <<"application/x-ndjson">>,
        <<"application/pdf">>,
        <<"application/msword">>,
        <<"application/vnd.ms-excel">>,
        <<"application/vnd.ms-powerpoint">>,
        <<"application/vnd.openxmlformats-officedocument.wordprocessingml.document">>,
        <<"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet">>,
        <<"application/vnd.openxmlformats-officedocument.presentationml.presentation">>,
        <<"application/vnd.oasis.opendocument.text">>,
        <<"application/vnd.oasis.opendocument.spreadsheet">>,
        <<"application/vnd.oasis.opendocument.presentation">>
    ].

-spec run(Id, Identity, Attempt, Context) -> ok | {delay, integer(), list()} when
    Id :: m_rsc:resource_id(), Identity :: map(), Attempt :: non_neg_integer(), Context :: z:context().
run(Id, Identity, Attempt, Context) ->
    case identity(m_media:get(Id, Context)) of
        Identity ->
            Result = case z_file_request:lookup_file(maps:get(<<"filename">>, Identity), Context) of
                {ok, Info} ->
                    case z_file_request:content_file(Info, Context) of
                        {ok, File} ->
                            Mime = maps:get(<<"mime">>, Identity),
                            case media_text_extract:is_text(Mime) of
                                true -> media_text_extract:extract(File, Mime);
                                false -> z_media_xberg:extract(File, Context)
                            end;
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error -> Error
            end,
            case Result of
                {ok, Text} ->
                    case store(Id, Identity, Text, Context) of
                        ok -> ok;
                        {error, Reason} -> retry(Id, Identity, Attempt, Reason, Context)
                    end;
                {error, Reason} -> retry(Id, Identity, Attempt, Reason, Context)
            end;
        _ -> ok
    end.

retry(Id, Identity, Attempt, Reason, _Context) ->
    ?LOG_WARNING(#{text => <<"Document text extraction failed">>, in => zotonic_mod_media_text,
        id => Id, result => error, reason => log_reason(Reason), attempt => Attempt}),
    case Attempt < 2 of
        true -> {delay, 300 * (Attempt + 1), [Id, Identity, Attempt + 1]};
        false -> ok
    end.

%% Do not put document text or parser output into site logs.
log_reason({sandbox_command, Reason, _Output}) -> Reason;
log_reason({media_runner_processing, _Output}) -> media_runner_processing;
log_reason(Reason) -> Reason.

-spec store(Id, Identity, Text, Context) -> ok | {error, term()} when
    Id :: m_rsc:resource_id(), Identity :: map(), Text :: binary(), Context :: z:context().
store(Id, Identity, Text, Context) ->
    Result = z_db:transaction(fun(Ctx) ->
        case z_db:qmap_props_row("select * from medium where id = $1 for update", [Id],
                                [{keys, binary}], Ctx) of
            {ok, Medium} ->
                case identity(Medium) =:= Identity of
                    true -> z_db:update(medium, Id, #{<<"media_text">> => z_media_xberg:text(Text)}, Ctx);
                    false -> stale
                end;
            {error, enoent} -> stale;
            {error, _} = Error -> Error
        end
    end, Context),
    case Result of
        {ok, _} ->
            z_depcache:flush({medium, Id}, Context),
            z_depcache:flush(Id, Context),
            z_pivot_rsc:insert_queue(Id, Context),
            ok;
        stale -> ok;
        {error, _} = Error -> Error;
        {rollback, Reason} -> {error, Reason}
    end.
