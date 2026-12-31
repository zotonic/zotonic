%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Local media for a transfer link. Only the source assigns file numbers.
%% A request never supplies a filesystem path. The destination stages changed files and
%% verifies the complete set before starting the database restore.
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

-module(backup_transfer_media).
-export([references/1, index/3, lookup/2, download/4, download/5, verify_reused/2, reset_derivatives/1, install/2]).

-export([protect/4, rollback/3, discard/2]).
-export_type([incoming/0]).

-type incoming() :: {file:filename_all(), binary(), binary()}.

-include_lib("kernel/include/file.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-include_lib("zotonic_core/include/zotonic_file.hrl").

-define(WORKERS, 6).

%% Called inside the same exported snapshot as pg_dump. CAFS objects can
%% back several logical names, including both a derivative and an original.
-spec references(z:context()) -> [{binary(), boolean() | {binary(), binary()}}].
references(C) ->
    Path = case has_table(<<"filename_cafs">>, C) of
        true -> "select case when f.hash is null then m.name else
                    'cafs/sha256/' || substr(f.hash,1,2) || '/' || substr(f.hash,3,2) || '/' || f.hash
                 end as path, m.owned from names m left join filename_cafs f on f.filename=m.name";
        false -> "select name as path, owned from names"
    end,
    %% Retain the actual URL even when the source has since switched to local uploads.
    Remote = case has_table(<<"filestore">>, C) of
        true -> ", fs.service, fs.location from media left join filestore fs
                    on fs.path='archive/' || media.path and not fs.is_deleted and fs.error is null";
        false -> ", null, null from media"
    end,
    Rows = z_db:q([
        "with names as (
            select filename as name, is_deletable_file as owned from medium
            union all
            select preview_filename, is_deletable_preview from medium
         ), paths as (", Path, "),
         media as (select path, bool_or(owned) as owned from paths where path <> '' group by path)
         select media.path, media.owned", Remote, " order by media.path collate \"C\""
    ], [], C, 60000),
    lists:map(fun
        ({Name, Owned, undefined, undefined}) -> {Name, Owned};
        ({Name, _, Service, Url}) -> {Name, {Service, Url}}
    end, Rows).

%% The JSON lines index is itself a checksummed download. This keeps the
%% status response small even for sites with many thousands of originals.
-spec index(list(), file:filename_all(), z:context()) -> tuple().
index(Refs, File, C) ->
    Root = z_path:media_archive(C),
    {ok, F} = file:open(File, [write, exclusive, raw, binary]),
    try
        ok = file:write(F, <<"ZMEDIA2\n">>),
        Paths = lists:filtermap(fun({Name, Required}) ->
            Path = checked_path(Root, Name),
            case file:read_link_info(Path) of
                {ok, #file_info{type = regular, size = Size}} ->
                    {ok, Hash} = z_crypto:hex_sha2_file(Path),
                    ok = verify_name(Name, Hash),
                    ok = file:write(F, [z_json:encode(#{path => Name, size => Size, sha256 => Hash}), $\n]),
                    {true, Name};
                {error, enoent} when Required =:= false -> false;
                {error, enoent} when is_tuple(Required) ->
                    {Service, Url} = Required,
                    ok = file:write(F, [z_json:encode(#{path => Name, service => Service, url => Url}), $\n]),
                    false;
                _ -> error(media_unavailable)
            end
        end, Refs),
        {Root, list_to_tuple(Paths)}
    after
        ok = file:close(F)
    end.

lookup(<<"media-", Number/binary>>, {Root, Paths}) when byte_size(Number) =< 12 ->
    try
        Id = binary_to_integer(Number),
        Number = integer_to_binary(Id),
        Path = checked_path(Root, element(Id, Paths)),
        {ok, #file_info{type = regular}} = file:read_link_info(Path),
        {file, Path}
    catch error:_ -> denied end;
lookup(_, _) -> denied.

%% Never follow a symlink inside an archive, including a symlink to a
%% directory. Check again at download/publication, not just at indexing.
checked_path(Root, Name) when is_binary(Name), byte_size(Name) =< 4096 ->
    relative = filename:pathtype(Name),
    nomatch = binary:match(Name, [<<0>>, <<"\\">>]),
    lists:foldl(fun
        (Part, _) when Part =:= <<>>; Part =:= <<".">>; Part =:= <<"..">> ->
            error(invalid_media_path);
        (Part, Parent) ->
            Path = filename:join(Parent, Part),
            case file:read_link_info(Path) of
                {ok, #file_info{type = symlink}} -> error(invalid_media_path);
                {ok, _} -> Path;
                {error, enoent} -> Path;
                _ -> error(media_unavailable)
            end
    end, Root, binary:split(Name, <<"/">>, [global])).

verify_name(<<"cafs/", _/binary>> = Name, Hash) ->
    <<"archive/", Name/binary>> = m_cafs:path(Hash),
    ok;
verify_name(_, _) -> ok.

-record(batch, {ref = make_ref(), files = [], reused = [], downloaded_bytes = 0, reused_bytes = 0}).

-spec download(Index, Dir, Fetch, Context) -> {Files, Reused, Stats} when
    Index :: file:filename_all(),
    Dir :: file:filename_all(),
    Fetch :: fun((binary(), map(), file:filename_all()) -> file:filename_all()),
    Context :: z:context(),
    Files :: [incoming()],
    Reused :: [{binary(), non_neg_integer(), binary()}],
    Stats :: map().
download(Index, Dir, Fetch, Context) ->
    download(Index, Dir, Fetch, copy, Context).

download(Index, Dir, Fetch, Mode, Context) ->
    Root = z_path:media_archive(Context),
    {ok, F} = file:open(Index, [read, raw, binary, read_ahead]),
    try
        {ok, <<"ZMEDIA2\n">>} = file:read_line(F),
        Transfer = fun
            (remote, Info) -> check_remote(Info, Mode, Context);
            (Id, Info) -> transfer_file(Id, Info, Root, Dir, Fetch)
        end,
        #batch{files = Files, reused = Reused, downloaded_bytes = DB, reused_bytes = RB} =
            receive_files(F, Transfer, 1, <<>>, 0, #batch{}),
        {Files, Reused, #{downloaded_files => length(Files), downloaded_bytes => DB,
                          reused_files => length(Reused), reused_bytes => RB}}
    after
        file:close(F)
    end.

%% Each worker sends exactly one result. Bound both hashing and downloads,
%% and wait for every outstanding write before cleaning up the staging area.
receive_files(eof, _, _, _, 0, Batch) ->
    Batch;
receive_files(F, Transfer, Id, Previous, Active, #batch{ref = Ref} = Batch)
        when F =:= eof; Active =:= ?WORKERS ->
    receive
        {Ref, error} ->
            drain(Ref, Active - 1),
            error(media_download_failed);
        {Ref, Result} ->
            receive_files(F, Transfer, Id, Previous, Active - 1, collect(Result, Batch))
    end;
receive_files(F, Transfer, Id, Previous, Active, #batch{ref = Ref} = Batch) ->
    try next_file(F, Previous, Id, Transfer, Ref) of
        eof -> receive_files(eof, Transfer, Id, Previous, Active, Batch);
        {remote, Name} -> receive_files(F, Transfer, Id, Name, Active, Batch);
        Name -> receive_files(F, Transfer, Id + 1, Name, Active + 1, Batch)
    catch Class:Reason:Stack ->
        drain(Ref, Active),
        erlang:raise(Class, Reason, Stack)
    end.

next_file(F, Previous, Id, Transfer, Ref) ->
    case file:read_line(F) of
        eof -> eof;
        {error, Reason} -> error(Reason);
        {ok, Line} ->
            #{<<"path">> := Name} = Info = z_json:decode(Line),
            true = is_binary(Name) andalso Name > Previous,
            case Info of
                #{<<"url">> := _} ->
                    ok = Transfer(remote, Info),
                    {remote, Name};
                _ ->
                    Parent = self(),
                    spawn_link(fun() ->
                        Result = try Transfer(Id, Info) catch _:_ -> error end,
                        Parent ! {Ref, Result}
                    end),
                    Name
            end
    end.

%% A full Move imports its own credentials. Copy and --keep-storage must
%% resolve every omitted object using the destination's read permissions.
check_remote(_, move, _) -> ok;
check_remote(#{<<"service">> := Service, <<"url">> := Url}, _, Context)
        when is_binary(Service), is_binary(Url) ->
    Request = #filestore_credentials_revlookup{service = Service, location = Url},
    case z_notifier:first(Request, Context) of
        {ok, #filestore_credentials{credentials = #{allow_read := false}}} ->
            unreadable(Url);
        {ok, #filestore_credentials{}} -> ok;
        _ -> unreadable(Url)
    end.

%% Only expose a hostname. URLs may contain private paths or signed queries.
unreadable(Url) ->
    Host = case uri_string:parse(Url) of
        #{host := H} when byte_size(H) =< 255 -> H;
        _ -> <<"unknown">>
    end,
    error({destination_filestore_required, Host}).

transfer_file(Id, #{<<"path">> := Name, <<"size">> := Size, <<"sha256">> := Hash} = Info,
              Root, Dir, Fetch) ->
    Path = checked_path(Root, Name),
    ok = verify_name(Name, Hash),
    case matches(Path, Size, Hash) of
        true -> {reused, Name, Size, Hash};
        false ->
            Action = <<"media-", (integer_to_binary(Id))/binary>>,
            Tmp = filename:join(Dir, Action),
            Tmp = Fetch(Action, Info, Tmp),
            {downloaded, Name, Size, Hash, Tmp}
    end.

collect({reused, Name, Size, Hash}, #batch{reused = Files, reused_bytes = Bytes} = B) ->
    B#batch{reused = [{Name, Size, Hash}|Files], reused_bytes = Bytes + Size};
collect({downloaded, Name, Size, Hash, Tmp}, #batch{files = Files, downloaded_bytes = Bytes} = B) ->
    B#batch{files = [{Tmp, Name, Hash}|Files], downloaded_bytes = Bytes + Size}.

drain(_, 0) -> ok;
drain(Ref, N) -> receive {Ref, _} -> drain(Ref, N - 1) end.

matches(Path, Size, Hash) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = regular, size = Size}} -> z_crypto:hex_sha2_file(Path) =:= {ok, Hash};
        _ -> false
    end.

%% Copy allows writes during download. Recheck under maintenance before
%% restoring the database so a concurrent edit or deletion fails closed.
-spec verify_reused(list(), z:context()) -> ok.
verify_reused(Reused, C) ->
    Root = z_path:media_archive(C),
    lists:foreach(fun({Name, Size, Hash}) ->
        matches(checked_path(Root, Name), Size, Hash) orelse error(media_changed)
    end, Reused).

%% Use the transaction's search path, including during a schema swap.
has_table(Name, C) ->
    z_db:q1("select to_regclass($1) is not null", [Name], C).

%% Drop generation claims and cached results in the incoming schema only.
%% Keep provenance, pins and shared originals. A regenerated object needs a
%% fresh CAFS entry so it can be queued for upload again. Never issue remote
%% deletes for omitted files.
-spec reset_derivatives(z:context()) -> ok.
reset_derivatives(C) ->
    Queue = has_table(<<"filestore_queue">>, C),
    case Queue of
        true -> z_db:q("delete from filestore_queue where starts_with(path, 'preview/')", C);
        false -> ok
    end,
    case has_table(<<"cafs_derivative">>, C) of
        true ->
            Cleanup = case Queue of
                true -> "delete from filestore_queue where path in (
                            select 'archive/cafs/sha256/' || substr(hash,1,2) || '/' ||
                                substr(hash,3,2) || '/' || hash from discarded)";
                false -> "select count(*) from discarded"
            end,
            z_db:q(["with outputs as (
                        delete from cafs_derivative returning output_hash
                     ), discarded as (
                        delete from cafs c where c.hash in (select output_hash from outputs)
                          and c.state='ready'
                          and not exists (select 1 from filename_cafs f where f.hash=c.hash)
                          and not exists (select 1 from cafs_pin p where p.hash=c.hash)
                        returning hash
                     ) ", Cleanup], [], C, 60000),
            ok;
        false -> ok
    end.

-spec install(list(), z:context()) -> ok.
install(Files, C) ->
    Root = z_path:media_archive(C),
    lists:foreach(fun({Tmp, Name, _Hash}) ->
        Path = checked_path(Root, Name),
        ok = filelib:ensure_dir(Path),
        case file:rename(Tmp, Path) of
            ok -> ok;
            {error, exdev} -> publish_across_devices(Tmp, Path)
        end
    end, Files),
    ok.

%% A site may mount backup/ and archive/ on different filesystems. Publish
%% only a complete file, even when it must first be copied to the target disk.
publish_across_devices(Tmp, Path) ->
    Stage = filename:join(filename:dirname(Path), <<".transfer-", (z_ids:id())/binary>>),
    try
        {ok, Size} = file:copy(Tmp, Stage),
        Size = filelib:file_size(Tmp),
        ok = file:rename(Stage, Path)
    after
        file:delete(Stage)
    end.

%% Only downloads can change the archive. install/2 publishes by rename,
%% so a link keeps the old inode alive without copying its contents.
-spec protect([incoming()], binary(), binary() | undefined, z:context()) -> binary().
protect(Files, Dir, Password, C) ->
    Root = z_path:media_archive(C),
    Entries = lists:map(fun({_, Name, Hash}) ->
        Path = checked_path(Root, Name),
        Entry = #{path => Name, incoming => Hash},
        case file:read_link_info(Path) of
            {error, enoent} -> Entry;
            {ok, #file_info{type = regular}} ->
                Saved = saved_path(Dir, Name),
                {ok, OldHash} = z_crypto:hex_sha2_file(Path),
                ok = preserve(Path, Saved, Password),
                Entry#{saved => OldHash};
            _ -> error(media_unavailable)
        end
    end, Files),
    Index = filename:join(Dir, <<"media.json">>),
    ok = file:write_file(Index, z_json:encode(Entries), [exclusive, sync]),
    case Password of
        undefined -> ok;
        _ ->
            {ok, _} = backup_file_crypto:password_encrypt(Index, Password),
            ok = file:delete(Index)
    end,
    {ok, Digest} = z_crypto:hex_sha2_file(index_path(Dir, Password)),
    Digest.

%% Use flat, destination-generated filenames, never media paths under backup/.
saved_path(Dir, Name) ->
    filename:join(Dir, binary:encode_hex(crypto:hash(sha256, Name))).

index_path(Dir, undefined) -> filename:join(Dir, <<"media.json">>);
index_path(Dir, _) -> filename:join(Dir, <<"media.json.enc">>).

preserve(Path, Saved, undefined) ->
    case file:make_link(Path, Saved) of
        ok -> ok;
        {error, Why} when Why =:= exdev; Why =:= enotsup; Why =:= eperm; Why =:= emlink ->
            {ok, Size} = file:copy(Path, Saved),
            Size = filelib:file_size(Path),
            ok;
        {error, Reason} -> error(Reason)
    end;
preserve(Path, Saved, Password) ->
    {ok, Saved} = backup_file_crypto:password_encrypt(Path, Saved, Password),
    ok.

%% Verify the entire set before changing any paths. A restore may be
%% repeated after interruption. Never remove a subsequent, unrelated edit.
-spec rollback(map(), binary() | undefined, z:context()) -> ok | {error, atom()}.
rollback(Rollback, Password, C) ->
    try
        #{<<"directory">> := Generation, <<"hash">> := Digest} = Rollback,
        Dir = rollback_dir(Generation, C),
        Index = index_path(Dir, Password),
        ok = verify_saved(Index, Digest),
        Entries = backup_file_crypto:with_plaintext(Index, Password, fun(File) ->
            {ok, Json} = file:read_file(File),
            z_json:decode(Json)
        end),
        Root = z_path:media_archive(C),
        Actions = lists:map(fun(Entry) -> undo_action(Entry, Root, Dir, Password) end, Entries),
        lists:foreach(fun
            (skip) -> ok;
            ({remove, Name}) -> ok = file:delete(checked_path(Root, Name));
            ({restore, Name, Saved}) ->
                Path = checked_path(Root, Name),
                ok = filelib:ensure_dir(Path),
                backup_file_crypto:with_plaintext(Saved, Password, fun(File) -> publish_across_devices(File, Path) end)
        end, Actions)
    catch
        error:media_changed -> {error, media_changed};
        _:_ -> {error, incomplete}
    end.

undo_action(#{<<"path">> := Name, <<"incoming">> := Incoming} = Entry, Root, Dir, Password) ->
    Path = checked_path(Root, Name),
    Current = case file:read_link_info(Path) of
        {ok, #file_info{type = regular}} ->
            {ok, Hash} = z_crypto:hex_sha2_file(Path),
            Hash;
        {error, enoent} -> absent;
        _ -> error(media_changed)
    end,
    case maps:find(<<"saved">>, Entry) of
        error when Current =:= absent -> skip;
        error when Current =:= Incoming -> {remove, Name};
        {ok, Current} -> skip;
        {ok, Digest} when Current =:= Incoming; Current =:= absent ->
            Saved = saved_path(Dir, Name),
            {ok, #file_info{type = regular}} = file:read_link_info(Saved),
            ok = backup_file_crypto:with_plaintext(Saved, Password, fun(File) -> verify_saved(File, Digest) end),
            {restore, Name, Saved};
        _ -> error(media_changed)
    end.

verify_saved(File, Hash) ->
    {ok, #file_info{type = regular}} = file:read_link_info(File),
    {ok, Hash} = z_crypto:hex_sha2_file(File),
    ok.

rollback_dir(Generation, C) when is_binary(Generation) ->
    match = re:run(Generation, <<"^rollback-[a-z]{24}\\z">>, [{capture, none}]),
    Dir = filename:join(backup_create:dir(C), Generation),
    {ok, #file_info{type = directory}} = file:read_link_info(Dir),
    Dir.

-spec discard(binary(), z:context()) -> ok.
discard(Generation, C) ->
    try
        ok = file:del_dir_r(rollback_dir(Generation, C))
    catch _:_ ->
        ?LOG_WARNING(#{text => <<"Could not remove previous transfer safety backup">>}),
        ok
    end.
