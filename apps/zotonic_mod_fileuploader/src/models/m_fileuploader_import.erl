%% Copyright 2026 Marc Worrell. Licensed under the Apache License, Version 2.0.
-module(m_fileuploader_import).
-moduledoc(#{
    zotonic_keywords => ["reference", "backend_developer", "model", "file_uploads", "media_management"]
}).
-moduledoc("""
Import folders as media resources, optionally grouped in collections with `haspart` edges.
Paths are validated metadata, never filesystem destinations. Import bookkeeping is stored
in `fileuploader_import` and `fileuploader_import_item`, not in resource names.

All endpoints require a writable admin session. Sessions belong to the authenticated user;
resource creation, reuse and connections also enforce normal resource and edge ACLs.

POST endpoints:

* `candidates`: Find the most recent session matching `entries` and import options.
* `session`: Create a session and return `import_id`.
* `collection`: Create or reuse a collection at `relative_path` in `import_id`.
* `reuse`: Return the saved file's `id` only if its original SHA-256 `digest` matches.
  Return an empty map for an unsaved or deleted file, or `file_changed` for different content.
* `link`: Retry connecting a saved file to its collection.

The manifest `entries` contains maps with `path` and boolean `directory`. Files also
have `size` (bytes) and `modified` (milliseconds since the epoch). At most 10,000 distinct
paths and 1 MiB of combined path text are accepted. Options include `nested`, `is_published`, `subject_id`, `predicate`,
`collection_category` and `content_group_id`. Options are fixed when the session is created;
per-file requests cannot redirect a resumed import to a different destination.

Matching uses the full manifest and options. The UI explicitly offers resume or a new import,
including for completed sessions whose final response might have been lost. File content is
verified before reuse. Resource insertion and recording its ID share a transaction; file
connection progress is recorded separately so connection failures can be retried.

Sessions expire after 30 days of inactivity. Daily cleanup deletes only session bookkeeping,
never imported resources. Older name-based imports cannot be resumed through these sessions;
existing resource names are left unchanged. Per user, bookkeeping is limited to 100 sessions,
100,000 items and 10 MiB of path text; concurrent session creation shares a database lock.
""").
-behaviour(zotonic_model).
-export([m_get/3, m_post/3, insert_file/4, connect/3, valid_path/1, manifest/1, manage_schema/2, cleanup/1]).
-include_lib("zotonic_core/include/zotonic.hrl").

%% Folder imports expose write operations only.
-spec m_get(Path, Msg, Context) -> Result when
    Path :: list(), Msg :: zotonic_model:opt_msg(), Context :: z:context(),
    Result :: zotonic_model:return().
m_get(_Path, _Msg, _Context) ->
    {error, unknown_path}.

-spec m_post(Path, Msg, Context) -> Result when
    Path :: list(), Msg :: zotonic_model:opt_msg(), Context :: z:context(), Result :: zotonic_model:post_return().
m_post([Operation], #{payload := Data}, Context)
        when (Operation =:= <<"candidates">> orelse Operation =:= <<"session">>), is_map(Data) ->
    session_request(Operation, Data, Context);
m_post([<<"reuse">>], #{payload := #{<<"digest">> := Digest} = Data}, Context)
        when is_binary(Digest), byte_size(Digest) =:= 64 ->
    with_import(Data, fun(_Path, Key, _Options) ->
        case item(Key, Context) of
            {false, undefined, _, _} -> {ok, #{}};
            {false, Id, StoredDigest, _} ->
                case reuse(Id, Digest, StoredDigest, Context) of
                    {ok, Id} -> {ok, #{id => Id}};
                    Error -> Error
                end;
            _ -> {error, badarg}
        end
    end, Context);
m_post([<<"collection">>], #{payload := Data}, Context) when is_map(Data) ->
    with_import(Data, fun(Path, Key, Options) ->
        transaction(Key, fun(Ctx) ->
            case {collection_category(Options, Ctx), parent(Path, Options, Ctx)} of
                {{ok, Category}, {ok, Parent}} ->
                    Props = (dependent_props(props(Options), Parent, Ctx))#{<<"category_id">> => Category,
                        <<"title">> => lists:last(binary:split(Path, <<"/">>, [global])),
                        <<"fileuploader_relative_path">> => Path},
                    case item(Key, Ctx) of
                        {true, undefined, _, _} -> collection_result(store(Key, m_rsc:insert(Props, Ctx), undefined, Ctx), Parent, Key, Ctx);
                        {true, Id, _, _} ->
                            case z_acl:rsc_editable(Id, Ctx) andalso m_rsc:is_a(Id, collection, Ctx) of
                                true -> collection_result({ok, Id}, Parent, Key, Ctx);
                                false -> {error, eacces}
                            end;
                        _ -> {error, badarg}
                    end;
                {{error, _} = Error, _} -> Error;
                {_, {error, _} = Error} -> Error
            end
        end, Context)
    end, Context);
m_post([<<"link">>], #{payload := Data}, Context) when is_map(Data) ->
    with_import(Data, fun(Path, Key, Options) ->
        connect_item(Path, Key, Options, Context)
    end, Context);
m_post(_, _, _) -> {error, badarg}.

%% Normal uploads are unchanged. Import files use a stable identity per relative path.
-spec insert_file(File, Props, Data, Context) -> Result when
    File :: file:filename_all(), Props :: map(), Data :: term(), Context :: z:context(),
    Result :: {ok, integer()} | {error, term()}.
insert_file(File, Props, #{<<"import_id">> := _} = Data, Context) ->
    with_import(Data, fun(Path, Key, Options) ->
        case z_crypto:hex_sha2_file(File) of
            {ok, Digest} ->
                transaction(Key, fun(Ctx) ->
                    case {item(Key, Ctx), parent(Path, Options, Ctx)} of
                        {{false, undefined, _, _}, {ok, Parent}} ->
                            RscProps = (dependent_props(maps:merge(maps:remove(<<"content_group_id">>, Props), props(Options)), Parent, Ctx))#{<<"fileuploader_relative_path">> => Path},
                            store(Key, m_media:insert_file(File, RscProps, [], Ctx), Digest, Ctx);
                        {{false, Id, StoredDigest, _}, {ok, _}} ->
                            reuse(Id, Digest, StoredDigest, Ctx);
                        {_, {error, _} = Error} -> Error;
                        _ -> {error, badarg}
                    end
                end, Context);
            {error, _} = Error -> Error
        end
    end, Context);
insert_file(File, Props, Data, Context) ->
    m_media:insert_file(File, file_props(Props, Data, Context), [], Context).

%% Check current permissions before revealing whether a content digest matches.
reuse(Id, Digest, StoredDigest, Context) ->
    case z_acl:rsc_editable(Id, Context) andalso m_rsc:is_a(Id, media, Context) of
        false -> {error, eacces};
        true when Digest =:= StoredDigest -> {ok, Id};
        true -> {error, file_changed}
    end.

file_props(Props, #{<<"subject_id">> := Id, <<"predicate">> := <<"haspart">>}, Context) ->
    dependent_props(Props, Id, Context);
file_props(Props, _, _) -> Props.

%% Apply the site default on creation, including folders nested within a new import.
%% Top-level imports and reused resources retain their existing dependency setting.
dependent_props(Props, undefined, _) -> Props;
dependent_props(Props, Parent, Context) ->
    case m_rsc:is_a(Parent, collection, Context)
            andalso m_config:get_boolean(mod_admin, rsc_dialog_is_dependent, Context) of
        true -> Props#{<<"is_dependent">> => true};
        false -> Props
    end.

%% Session options, destination and ownership are authoritative server-side data.
with_import(#{<<"import_id">> := Import, <<"relative_path">> := Path}, Fun, Context)
        when is_binary(Import), byte_size(Import) >= 16, byte_size(Import) =< 64 ->
    case allowed(Context) of
        false -> {error, eacces};
        true ->
            case valid_path(Path) of
                false -> {error, invalid_path};
                true ->
                    case z_db:q1("select options from fileuploader_import where id=$1 and user_id=$2
                            and modified > now() - interval '30 days'", [Import, z_acl:user(Context)], Context) of
                        undefined -> {error, enoent};
                        Encoded ->
                            Options = (z_json:decode(Encoded))#{<<"import_id">> => Import},
                            Key = {Import, Path},
                            case item(Key, Context) of
                                undefined -> {error, enoent};
                                _ ->
                                    z_db:q("update fileuploader_import set modified=now() where id=$1", [Import], Context),
                                    Fun(Path, Key, Options)
                            end
                    end
            end
    end;
with_import(_, _, _) -> {error, badarg}.

allowed(Context) ->
    is_integer(z_acl:user(Context)) andalso not z_acl:is_read_only(Context)
        andalso z_acl:is_allowed(use, mod_admin, Context).

-spec valid_path(Path) -> boolean() when Path :: term().
valid_path(Path) when is_binary(Path), byte_size(Path) > 0, byte_size(Path) =< 4096 ->
    Parts = binary:split(Path, <<"/">>, [global]),
    length(Parts) =< 32 andalso z_string:sanitize_utf8(Path) =:= Path
        andalso lists:all(fun(P) ->
            P =/= <<>> andalso P =/= <<".">> andalso P =/= <<"..">>
                andalso byte_size(P) =< 255
                andalso re:run(P, <<"[\\\\\\x00-\\x1f\\x7f]">>, [{capture, none}]) =:= nomatch
        end, Parts);
valid_path(_) -> false.

path_hash(Path) -> z_crypto:hex_sha2(Path).

item({Import, Path}, Context) ->
    z_db:q_row("select is_directory, rsc_id, digest, is_connected from fileuploader_import_item
        where import_id=$1 and path_hash=$2 and relative_path=$3", [Import, path_hash(Path), Path], Context).

existing(Key, Context) ->
    case item(Key, Context) of
        {true, Id, _, _} -> Id;
        _ -> undefined
    end.

store({Import, Path}, {ok, Id}, Digest, Context) ->
    1 = z_db:q("update fileuploader_import_item set rsc_id=$3, digest=$4, is_connected=false
        where import_id=$1 and path_hash=$2", [Import, path_hash(Path), Id, Digest], Context),
    {ok, Id};
store(_, Error, _, _) -> Error.

parent(Path, #{<<"nested">> := true, <<"import_id">> := Import} = Data, Context) ->
    case binary:split(Path, <<"/">>, [global]) of
        [_] -> root_parent(Data, Context);
        Parts ->
            ParentPath = iolist_to_binary(lists:join(<<"/">>, lists:droplast(Parts))),
            case existing({Import, ParentPath}, Context) of
                undefined -> {error, missing_parent};
                Id ->
                    case z_acl:rsc_editable(Id, Context) andalso m_rsc:is_a(Id, collection, Context) of
                        true -> {ok, Id};
                        false -> {error, eacces}
                    end
            end
    end;
parent(_, Data, Context) -> root_parent(Data, Context).

%% Only collection containment supports folder imports into an existing page.
root_parent(#{<<"subject_id">> := Id, <<"predicate">> := <<"haspart">>}, Context)
        when is_integer(Id) ->
    case z_acl:rsc_editable(Id, Context) andalso m_rsc:is_a(Id, collection, Context) of
        true -> {ok, Id};
        false -> {error, eacces}
    end;
root_parent(#{<<"subject_id">> := _}, _) -> {error, badarg};
root_parent(_, _) -> {ok, undefined}.

%% Category names or ids are accepted, but only within the collection hierarchy.
%% m_rsc:insert still enforces the caller's insert ACL for the chosen category.
collection_category(#{<<"subject_id">> := Id, <<"predicate">> := <<"haspart">>}, Context) ->
    %% Use the original destination for every level, not the newly created parent.
    %% Query collections contain a query definition, which uploaded folders lack.
    Category = case m_rsc:is_a(Id, query, Context) of
        true -> collection;
        false -> m_rsc:p(Id, category_id, Context)
    end,
    validate_collection_category(Category, Context);
collection_category(Data, Context) ->
    validate_collection_category(maps:get(<<"collection_category">>, Data, collection), Context).

validate_collection_category(Category, Context) ->
    case is_atom(Category) orelse is_binary(Category) orelse is_integer(Category) of
        true ->
            case m_category:name_to_id(Category, Context) of
                {ok, Id} ->
                    case m_category:is_a(Id, collection, Context) of
                        true -> {ok, Id};
                        false -> {error, invalid_collection_category}
                    end;
                {error, _} -> {error, invalid_collection_category}
            end;
        false -> {error, invalid_collection_category}
    end.

props(Data) ->
    Base = #{<<"is_published">> => z_convert:to_bool(maps:get(<<"is_published">>, Data, false))},
    case maps:get(<<"content_group_id">>, Data, undefined) of
        Id when is_integer(Id) -> Base#{<<"content_group_id">> => Id};
        _ -> Base
    end.

collection_result({ok, Id}, Parent, Key, Context) ->
    case link(Parent, Id, Context) of
        {ok, _} ->
            connected(Key, Context),
            {ok, #{id => Id, url => z_html:unescape(z_dispatcher:url_for(admin_edit_rsc, [{id, Id}], Context))}};
        {error, _} = Error -> throw({rollback, Error})
    end;
collection_result(Error, _, _, _) -> Error.

link(undefined, _Id, _Context) -> {ok, true};
link(Parent, Id, Context) -> m_edge:insert(Parent, haspart, Id, Context).

transaction({Import, _}, Fun, Context) ->
    case z_db:transaction(fun(Ctx) ->
        %% Lock the session row, shared with cleanup and concurrent retries.
        case z_db:q1("select id from fileuploader_import where id=$1 for update", [Import], Ctx) of
            undefined -> throw({rollback, {error, enoent}});
            _ -> ok
        end,
        case Fun(Ctx) of
            {error, _} = Error -> throw({rollback, Error});
            Result -> Result
        end
    end, Context) of
        {rollback, {error, _} = Error} -> Error;
        {rollback, _} -> {error, import_failed};
        Result -> Result
    end.

%% Record connection progress separately from storing the file. A failed edge can be retried.
-spec connect(Id, Data, Context) -> Result when
    Id :: integer(), Data :: map(), Context :: z:context(), Result :: {ok, term()} | {error, term()}.
connect(Id, Data, Context) ->
    with_import(Data, fun(Path, Key, Options) ->
        case item(Key, Context) of
            {false, Id, _, _} -> connect_item(Path, Key, Options, Context);
            _ -> {error, enoent}
        end
    end, Context).

connect_item(Path, Key, Options, Context) ->
    transaction(Key, fun(Ctx) ->
        case {item(Key, Ctx), parent(Path, Options, Ctx)} of
            {{false, Id, _, _}, {ok, Parent}} when is_integer(Id) ->
                case z_acl:rsc_editable(Id, Ctx) of
                    true ->
                        case link(Parent, Id, Ctx) of
                            {ok, _} = Result -> connected(Key, Ctx), Result;
                            Error -> Error
                        end;
                    false -> {error, eacces}
                end;
            {_, {error, _} = Error} -> Error;
            _ -> {error, enoent}
        end
    end, Context).

connected({Import, Path}, Context) ->
    z_db:q("update fileuploader_import_item set is_connected=true where import_id=$1 and path_hash=$2",
        [Import, path_hash(Path)], Context),
    z_db:q("update fileuploader_import set modified=now(), is_complete=not exists
        (select 1 from fileuploader_import_item where import_id=$1 and (rsc_id is null or not is_connected))
        where id=$1", [Import], Context),
    ok.

session_request(Operation, Data, Context) ->
    case allowed(Context) of
        false -> {error, eacces};
        true ->
            case {manifest(maps:get(<<"entries">>, Data, undefined)), session_options(Data, Context)} of
                {{ok, Entries}, {ok, Options}} -> session_request(Operation, Entries, Options, Context);
                {{error, _} = Error, _} -> Error;
                {_, {error, _} = Error} -> Error
            end
    end.

session_request(Operation, Entries, Options, Context) ->
    Signature = z_crypto:hex_sha2(term_to_binary({Options, Entries})),
    User = z_acl:user(Context),
    case Operation of
        <<"candidates">> ->
            Rows = z_db:q("select id, created, is_complete from fileuploader_import
                where user_id=$1 and signature=$2 and modified > now() - interval '30 days'
                order by modified desc limit 1", [User, Signature], Context),
            {ok, [#{import_id => Id, created => Created, is_complete => Complete}
                || {Id, Created, Complete} <- Rows]};
        <<"session">> ->
            Import = z_ids:id(32),
            case z_db:transaction(fun(Ctx) ->
                session_capacity(User, Entries, Ctx),
                1 = z_db:q("insert into fileuploader_import (id,user_id,signature,options) values ($1,$2,$3,$4)",
                    [Import, User, Signature, z_json:encode(Options)], Ctx),
                lists:foreach(fun({Path, IsDirectory, Size, Modified}) ->
                    1 = z_db:q("insert into fileuploader_import_item
                        (import_id,path_hash,relative_path,is_directory,size,last_modified) values ($1,$2,$3,$4,$5,$6)",
                        [Import, path_hash(Path), Path, IsDirectory, Size, Modified], Ctx)
                end, Entries),
                {ok, #{import_id => Import}}
            end, Context) of
                {rollback, {error, session_limit}} -> {error, session_limit};
                {rollback, _} -> {error, import_failed};
                Result -> Result
            end
    end.

%% Serialize quota checks across connections and nodes, separately for each site/user.
session_capacity(User, Entries, Context) ->
    z_db:q("select pg_advisory_xact_lock(hashtext(current_schema() || ':fileuploader_import'), $1)",
        [User], Context),
    z_db:q("delete from fileuploader_import where user_id=$1 and modified < now() - interval '30 days'",
        [User], Context),
    Sessions = z_db:q1("select count(*) from fileuploader_import where user_id=$1", [User], Context),
    {Items, Bytes} = z_db:q_row("select count(*), coalesce(sum(octet_length(i.relative_path)), 0)
        from fileuploader_import_item i join fileuploader_import s on s.id=i.import_id
        where s.user_id=$1", [User], Context),
    PathBytes = lists:sum([byte_size(Path) || {Path, _, _, _} <- Entries]),
    case Sessions < 100 andalso Items + length(Entries) =< 100000
            andalso Bytes + PathBytes =< 10 * 1024 * 1024 of
        true -> ok;
        false -> throw({rollback, {error, session_limit}})
    end.

%% Bound and canonicalize the manifest, including distinct file/directory paths.
-spec manifest(Value) -> {ok, list()} | {error, badarg} when Value :: term().
manifest(Entries) when is_list(Entries), length(Entries) > 0, length(Entries) =< 10000 ->
    try
        Items = lists:sort([manifest_entry(E) || E <- Entries]),
        Paths = [P || {P, _, _, _} <- Items],
        true = lists:sum([byte_size(P) || P <- Paths]) =< 1024 * 1024,
        true = length(Paths) =:= length(lists:usort(Paths)),
        {ok, Items}
    catch error:_ -> {error, badarg} end;
manifest(_) -> {error, badarg}.

manifest_entry(#{<<"path">> := Path, <<"directory">> := true}) ->
    true = valid_path(Path),
    {Path, true, 0, 0};
manifest_entry(#{<<"path">> := Path, <<"directory">> := false,
        <<"size">> := Size, <<"modified">> := Modified})
        when is_integer(Size), Size > 0, Size =< 9007199254740991,
             is_integer(Modified), Modified >= 0, Modified =< 9007199254740991 ->
    true = valid_path(Path),
    {Path, false, Size, Modified}.

session_options(Data, Context) ->
    Keys = [<<"subject_id">>, <<"predicate">>, <<"collection_category">>, <<"content_group_id">>],
    Options = (maps:with(Keys, Data))#{
        <<"nested">> => maps:get(<<"nested">>, Data, false) =:= true,
        <<"is_published">> => maps:get(<<"is_published">>, Data, false) =:= true},
    case valid_options(Options) of
        true -> session_options_validated(Options, Context);
        false -> {error, badarg}
    end.

valid_options(Options) ->
    Predicate = maps:get(<<"predicate">>, Options, undefined),
    Category = maps:get(<<"collection_category">>, Options, collection),
    (Predicate =:= undefined orelse Predicate =:= <<"haspart">>)
        andalso (Category =:= collection orelse valid_id(Category)
            orelse (is_binary(Category) andalso byte_size(Category) > 0 andalso byte_size(Category) =< 255))
        andalso lists:all(fun(Key) ->
            case maps:find(Key, Options) of error -> true; {ok, Id} -> valid_id(Id) end
        end, [<<"subject_id">>, <<"content_group_id">>]).

valid_id(Id) -> is_integer(Id) andalso Id > 0 andalso Id =< 2147483647.

session_options_validated(Options, Context) ->
    case {root_parent(Options, Context), collection_category(Options, Context),
            maps:get(<<"content_group_id">>, Options, undefined)} of
        {{ok, Parent}, {ok, Category}, Group} when Group =:= undefined; is_integer(Group) ->
            %% Freeze the destination's content group along with the other session options.
            GroupOptions = case Parent of
                undefined -> Options;
                _ -> Options#{<<"content_group_id">> => m_rsc:p(Parent, content_group_id, Context)}
            end,
            {ok, GroupOptions#{<<"collection_category">> => Category}};
        {{error, _} = Error, _, _} -> Error;
        {_, {error, _} = Error, _} -> Error;
        _ -> {error, badarg}
    end.

-spec cleanup(Context) -> ok when Context :: z:context().
cleanup(Context) ->
    z_db:q("delete from fileuploader_import where modified < now() - interval '30 days'", Context),
    ok.

-spec manage_schema(Version, Context) -> ok when
    Version :: z_module_manager:manage_schema(), Context :: z:context().
manage_schema(_, Context) ->
    z_db:q("create table if not exists fileuploader_import (
        id varchar(64) primary key,
        user_id integer not null references rsc(id) on delete cascade,
        signature varchar(64) not null,
        options text not null,
        is_complete boolean not null default false,
        created timestamp with time zone not null default now(),
        modified timestamp with time zone not null default now())", Context),
    z_db:q("create index if not exists fileuploader_import_match on fileuploader_import(user_id,signature)", Context),
    z_db:q("create index if not exists fileuploader_import_modified on fileuploader_import(modified)", Context),
    %% Hash the index key to support UTF-8 paths up to 4096 bytes; always check the full path on lookup.
    z_db:q("create table if not exists fileuploader_import_item (
        import_id varchar(64) not null references fileuploader_import(id) on delete cascade,
        path_hash varchar(64) not null,
        relative_path text not null,
        is_directory boolean not null,
        size bigint not null,
        last_modified bigint not null,
        digest varchar(64),
        rsc_id integer references rsc(id) on delete set null,
        is_connected boolean not null default false,
        primary key (import_id,path_hash))", Context),
    z_db:q("create index if not exists fileuploader_import_item_rsc on fileuploader_import_item(rsc_id)", Context),
    z_db:q("create index if not exists fileuploader_import_item_pending on fileuploader_import_item(import_id)
        where rsc_id is null or not is_connected", Context),
    z_db:flush(Context),
    ok.
