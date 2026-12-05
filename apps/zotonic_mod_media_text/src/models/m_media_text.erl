%% Copyright 2026 Marc Worrell. SPDX-License-Identifier: Apache-2.0
-module(m_media_text).
-moduledoc("Queue and persist derived document text. reindex/2 checks resource edit\npermission; reindex_all/1 checks configuration-maintenance permission and queues\na persistent scan of existing media. backfill/3, enqueue/3 and run/4 are internal\ncallbacks, not HTTP model routes. Updates lock the medium and compare its file\nidentity, so a deleted or replaced upload never receives an old job's text.").
-export([reindex/2, reindex_all/1, backfill/3, enqueue/3, run/4, identity/1, supported/1, store/4]).
-include_lib("zotonic_core/include/zotonic.hrl").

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
        where id > $1 and id <= $2 and mime = any($3::varchar[])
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
    lists:member(Mime, supported_mimes()).

supported_mimes() ->
    [
        <<"application/pdf">>, <<"application/msword">>,
        <<"application/vnd.ms-excel">>, <<"application/vnd.ms-powerpoint">>,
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
                        {ok, File} -> z_media_xberg:extract(File, Context);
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
