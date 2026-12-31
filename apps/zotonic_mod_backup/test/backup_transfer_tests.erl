-module(backup_transfer_tests).
-export([check_copy/2]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/src/smtp/z_email_queue.hrl").

link_test() ->
    Token = binary:copy(<<"a">>, 64),
    Link = <<"https://source.example/backup/transfer#", Token/binary>>,
    ?assertEqual({ok, <<"source.example">>}, backup_transfer:source(Link)),
    Move = <<"https://source.example/backup/transfer#move-", Token/binary>>,
    ?assertEqual({ok, <<"source.example">>}, backup_transfer:source(Move)),
    lists:foreach(fun(Bad) ->
        ?assertEqual({error, invalid_link}, backup_transfer:source(Bad))
    end, [undefined, [Link], <<Link/binary, "\n">>, <<Link/binary, "?x">>,
          binary:replace(Link, <<"https:">>, <<"http:">>),
          binary:replace(Link, <<"source">>, <<"foo@source">>),
          binary:replace(Link, <<"/backup">>, <<":8080/backup">>),
          binary:replace(Link, Token, <<"short">>)]).

access_test() ->
    C = #context{site = zotonic_mod_backup},
    ?assertEqual({error, eacces}, backup_transfer:share(C)),
    ?assertEqual({error, eacces}, backup_transfer:share(C#context{user_id=1, acl_is_read_only=true})),
    Link = <<"https://source.example/backup/transfer#", (binary:copy(<<"a">>, 64))/binary>>,
    ?assertEqual({error, untrusted_source}, backup_transfer:pull(Link, <<"source.example">>, <<"zotonic_mod_backup">>, C)).

%% Exercise both halves with an in-memory HTTPS transport. Only the external
%% side effects are mocked. Files, manifest hashes and session state are real.
copy_test_() ->
    z_test_support:isolated({timeout, 45, fun() ->
        Dir = filename:join(<<"/tmp">>, z_ids:id(24)),
        Mods = [z_notifier, z_path, z_email_server, backup_create, backup_restore, z_context, z_ip_address, z_mqtt,
                z_url_fetch, z_sites_manager, backup_config, m_site, jobs],
        try
            ok = file:make_dir(Dir),
            ok = z_config:set(data_dir, Dir),
            {ok, _} = z_maintenance:start_link(source),
            {ok, _} = z_maintenance:start_link(destination),
            lists:foreach(fun(M) -> meck:new(M, [passthrough]) end, Mods),
            meck:expect(z_email_server, queue_barrier, fun() -> ok end),
            ok = mnesia:start(),
            {atomic, ok} = mnesia:create_table(email_queue, [{attributes, record_info(fields, email_queue)}]),
            seed_mail(),
            queue_replay(Dir),
            meck:expect(m_site, environment, fun(#context{site=source}) -> production end),
            meck:expect(backup_config, allow_backup_download, fun(_) -> true end),
            meck:expect(backup_config, allow_manual_backup, fun(_) -> true end),
            Dest = filename:join(Dir, <<"destination">>),
            ok = file:make_dir(Dest),
            meck:expect(z_path, media_archive, fun
                (#context{site=destination}) -> Dest;
                (_) -> Dir
            end),
            meck:expect(backup_create, dir, fun(_) -> Dir end),
            check_media_files(Dir),
            meck:expect(jobs, run, fun(mod_backup, F) -> F() end),
            meck:expect(z_context, is_site_url, fun(_, _) -> false end),
            meck:expect(z_ip_address, is_public_name, fun(<<"source.example">>) -> true end),
            meck:expect(z_mqtt, publish, fun(_, _, _) -> ok end),
            meck:expect(z_sites_manager, restart, fun(destination) -> ok end),
            meck:expect(backup_create, transfer_snapshot, fun(Name, SnapshotMode, _) ->
                Db = <<Name/binary, ".sql.gz">>,
                Media = <<"original.jpg">>,
                ok = file:write_file(filename:join(Dir, Db), atom_to_binary(SnapshotMode)),
                ok = file:write_file(filename:join(Dir, Media), <<"media">>),
                #{database => Db, media => [
                    {<<"cold.jpg">>, {<<"s3">>, <<"https://bucket.example/media/cold.jpg">>}},
                    {Media, true},
                    {<<"preview.jpg">>, {<<"s3">>, <<"https://bucket.example/media/preview.jpg">>}}]}
            end),
            Roots = [#{<<"service">> => <<"s3">>, <<"url">> => <<"https://bucket.example/media">>}],
            meck:expect(backup_config, filestore_locations, fun(_) -> Roots end),
            Test = self(),
            meck:expect(backup_create, safety_backup, fun(_, _, _, _, _) -> Test ! safety, ok end),
            meck:expect(backup_restore, restore_transfer, fun(Db, Media, production, Mode, RestoreContext) ->
                ?assertEqual(Roots, z_context:get(backup_source_filestore_locations, RestoreContext)),
                ?assertEqual(<<"source">>, z_context:get(backup_source_site, RestoreContext)),
                ExpectedMode = case Mode of copy -> <<"copy">>; _ -> <<"move">> end,
                {ok, ExpectedMode} = file:read_file(Db),
                [{Original, <<"original.jpg">>, _}] = Media,
                {ok, <<"media">>} = file:read_file(Original),
                Test ! restore,
                ok
            end),
            meck:expect(backup_config, has_remote_media, fun(_) -> false end),
            Read = fun(Preview) ->
                meck:expect(z_notifier, first, fun
                    (#filestore_credentials_revlookup{service = <<"s3">>, location = Url}, _) ->
                        case filename:basename(Url) of
                            <<"preview.jpg">> when Preview =:= missing -> undefined;
                            Name ->
                                {ok, #filestore_credentials{
                                    service = <<"s3">>,
                                    service_url = <<"https://bucket.example/media">>,
                                    location = Url,
                                    credentials = #{
                                        allow_read => Name =:= <<"cold.jpg">> orelse Preview =:= true,
                                        allow_upload => false
                                    }
                                }}
                        end;
                    (Msg, C) -> meck:passthrough([Msg, C])
                end)
            end,
            Read(true),
            lost_claim(),
            copy_pause(expire),
            copy_pause(kill),
            run_copy(normal),
            ?assertEqual(safety, receive A -> A after 1000 -> timeout end),
            ?assertEqual(restore, receive B -> B after 1000 -> timeout end),
            run_copy(transfer_failed),
            Read(missing),
            run_copy(destination_filestore_required),
            Read(false),
            run_copy(destination_filestore_required),
            ?assertEqual(1, meck:num_calls(backup_create, safety_backup, 5)),
            ?assertEqual(1, meck:num_calls(backup_restore, restore_transfer, 5)),
            ?assertEqual(1, meck:num_calls(z_sites_manager, restart, 1)),
            Read(true),
            run_transfer(copy, normal, [allow_writes]),
            ?assertEqual(2, meck:num_calls(backup_create, safety_backup, 5)),
            ?assertEqual(2, meck:num_calls(backup_restore, restore_transfer, 5)),
            ?assertEqual(2, meck:num_calls(z_sites_manager, restart, 1)),
            %% A move brings the source provider. Keeping storage needs a
            %% destination provider, just like a copy.
            Read(missing),
            run_transfer(move_keep_storage, destination_filestore_required),
            run_transfer(move, normal),
            Read(true),
            run_transfer(move_keep_storage, normal),
            ?assertEqual(1, meck:num_calls(backup_restore, restore_transfer, ['_', '_', production, move, '_'])),
            ?assertEqual(1, meck:num_calls(backup_restore, restore_transfer, ['_', '_', production, move_keep_storage, '_'])),
            run_transfer(move, cancel),
            run_transfer(move, interrupted_restore),
            ok = file:delete(filename:join(Dir, <<"original.jpg">>)),
            ok = file:del_dir(Dest),
            ?assertEqual({ok, ["maintenance"]}, file:list_dir(Dir))
        after
            mnesia:stop(),
            meck:unload(Mods),
            file:del_dir_r(Dir)
        end
    end}).

%% Block the first six requests until all have started. This tests real
%% overlap without relying on transfer timing or a particular worker order.
check_media_files(Dir) ->
    C = #context{site=source},
    Index = filename:join(Dir, <<"media.index">>),
    Names = [integer_to_binary(I) || I <- lists:seq(11, 24)],
    lists:foreach(fun(N) -> ok = file:write_file(filename:join(Dir,N), N) end, Names),
    Paths = backup_transfer_media:index([{N,true} || N <- Names] ++ [{<<"remote">>,false}], Index, C),
    ?assertEqual(denied, backup_transfer_media:lookup(<<"media-../1">>, Paths)),
    ?assertEqual(denied, backup_transfer_media:lookup(<<"media-15">>, Paths)),
    Gate = spawn_link(fun() ->
        Workers = [receive {started, P} -> P after 3000 -> error(no_parallelism) end
                   || _ <- lists:seq(1,6)],
        lists:foreach(fun(P) -> P ! proceed end, Workers)
    end),
    Fetch = fun(Action, #{<<"path">> := N}, Tmp) ->
        case N < <<"17">> of
            true -> Gate ! {started,self()}, receive proceed -> ok after 4000 -> error(timeout) end;
            false -> ok
        end,
        {file, Path} = backup_transfer_media:lookup(Action, Paths),
        {ok, N} = file:read_file(Path),
        ok = file:write_file(Tmp,N),
        Tmp
    end,
    Target = #context{site=destination},
    {Files, [], Stats} = backup_transfer_media:download(Index, Dir, Fetch, Target),
    ?assertEqual(Names, lists:sort([N || {_,N,_} <- Files])),
    ?assertEqual(#{reused_files => 0, reused_bytes => 0, downloaded_files => 14, downloaded_bytes => 28}, Stats),
    ok = backup_transfer_media:install(Files, Target),
    EmptyIndex = <<Index/binary, ".empty">>,
    ok = file:write_file(EmptyIndex, <<"ZMEDIA2\n">>),
    ?assertEqual({[], [], #{reused_files => 0, reused_bytes => 0, downloaded_files => 0, downloaded_bytes => 0}},
                 backup_transfer_media:download(EmptyIndex, Dir, Fetch, Target)),
    ok = file:delete(EmptyIndex),
    Dest = z_path:media_archive(Target),
    Local = fun(Name) -> filename:join(Dest, Name) end,
    NoFetch = fun(_, _, _) -> error(unexpected_download) end,
    {[], Matches, All} = backup_transfer_media:download(Index, Dir, NoFetch, Target),
    ?assertEqual(#{reused_files => 14, reused_bytes => 28, downloaded_files => 0, downloaded_bytes => 0}, All),
    ok = backup_transfer_media:verify_reused(Matches, Target),
    ok = file:write_file(Local(<<"18">>), <<"xx">>),
    ?assertError(media_changed, backup_transfer_media:verify_reused(Matches, Target)),
    ok = file:write_file(Local(<<"19">>), <<"x">>),
    ok = file:delete(Local(<<"20">>)),
    {Changed, Same, Mixed} = backup_transfer_media:download(Index, Dir, Fetch, Target),
    ?assertEqual([<<"18">>, <<"19">>, <<"20">>], lists:sort([N || {_,N,_} <- Changed])),
    ?assertEqual(#{reused_files => 11, reused_bytes => 22, downloaded_files => 3, downloaded_bytes => 6}, Mixed),
    ok = backup_transfer_media:verify_reused(Same, Target),
    Generation = <<"rollback-", (z_ids:identifier(24))/binary>>,
    Safety = filename:join(Dir, Generation),
    ok = file:make_dir(Safety),
    Hash = backup_transfer_media:protect(Changed, Safety, undefined, Target),
    Undo = #{<<"directory">> => Generation, <<"hash">> => Hash},
    {ok, Saved} = file:list_dir(Safety),
    ?assertEqual(3, length(Saved)), % two replacements and the manifest
    {ok, #file_info{links = 2}} = file:read_file_info(Local(<<"18">>)),
    {ok, #file_info{links = 1}} = file:read_file_info(Local(<<"11">>)),
    [First] = [F || {_, <<"18">>, _} = F <- Changed],
    ok = backup_transfer_media:install([First], Target),
    ok = backup_transfer_media:rollback(Undo, undefined, Target),
    ?assertEqual({ok, <<"xx">>}, file:read_file(Local(<<"18">>))),
    ?assertEqual({ok, <<"x">>}, file:read_file(Local(<<"19">>))),
    ?assertEqual({error, enoent}, file:read_file(Local(<<"20">>))),
    {Again, _, _} = backup_transfer_media:download(Index, Dir, Fetch, Target),
    ok = backup_transfer_media:install(Again, Target),
    ok = file:write_file(Local(<<"20">>), <<"later edit">>),
    ?assertEqual({error, media_changed}, backup_transfer_media:rollback(Undo, undefined, Target)),
    ?assertEqual({ok, <<"18">>}, file:read_file(Local(<<"18">>))),
    ok = file:write_file(Local(<<"20">>), <<"20">>),
    ?assertEqual({error, incomplete}, backup_transfer_media:rollback(Undo#{<<"hash">> := <<"bad">>}, undefined, Target)),
    [Object|_] = Saved -- ["media.json"],
    Protected = filename:join(Safety, Object),
    Hidden = filename:join(Safety, <<"missing">>),
    ok = file:rename(Protected, Hidden),
    ?assertEqual({error, incomplete}, backup_transfer_media:rollback(Undo, undefined, Target)),
    ?assertEqual({ok, <<"20">>}, file:read_file(Local(<<"20">>))),
    ok = file:rename(Hidden, Protected),
    ok = backup_transfer_media:rollback(Undo, undefined, Target),
    ok = backup_transfer_media:rollback(Undo, undefined, Target),
    ?assertEqual({ok, <<"xx">>}, file:read_file(Local(<<"18">>))),
    ?assertEqual({ok, <<"x">>}, file:read_file(Local(<<"19">>))),
    ?assertEqual({error, enoent}, file:read_file(Local(<<"20">>))),
    ok = backup_transfer_media:discard(Generation, Target),
    ?assertNot(filelib:is_dir(Safety)),
    ok = file:make_dir(Safety),
    Password = z_ids:id(24),
    {Encrypted, _, _} = backup_transfer_media:download(Index, Dir, Fetch, Target),
    Digest = backup_transfer_media:protect(Encrypted, Safety, Password, Target),
    ?assertNot(filelib:is_file(filename:join(Safety, <<"media.json">>))),
    {ok, #file_info{links = 1}} = file:read_file_info(Local(<<"18">>)),
    ok = backup_transfer_media:install(Encrypted, Target),
    EncryptedUndo = Undo#{<<"hash">> := Digest},
    ?assertEqual({error, incomplete}, backup_transfer_media:rollback(EncryptedUndo, <<"wrong">>, Target)),
    ?assertEqual({ok, <<"20">>}, file:read_file(Local(<<"20">>))),
    ok = backup_transfer_media:rollback(EncryptedUndo, Password, Target),
    ?assertEqual({ok, <<"xx">>}, file:read_file(Local(<<"18">>))),
    ?assertEqual({error, enoent}, file:read_file(Local(<<"20">>))),
    ok = backup_transfer_media:discard(Generation, Target),
    {Final, _, _} = backup_transfer_media:download(Index, Dir, Fetch, Target),
    ok = backup_transfer_media:install(Final, Target),
    lists:foreach(fun(N) ->
        {ok, N} = file:read_file(Local(N)),
        ok = file:delete(Local(N))
    end, Names),
    ?assertError(invalid_media_path, backup_transfer_media:index([{<<"../1">>,true}], <<Index/binary,".path">>, C)),
    ?assertError(media_unavailable, backup_transfer_media:index([{<<"absent">>,true}], <<Index/binary,".missing">>, C)),
    Link = filename:join(Dir, <<"link">>),
    ok = file:make_symlink(filename:join(Dir,<<"11">>), Link),
    ?assertError(invalid_media_path, backup_transfer_media:index([{<<"link">>,true}], <<Index/binary,".link">>, C)),
    lists:foreach(fun(N) -> ok = file:delete(filename:join(Dir,N)) end,
                  Names ++ [<<"link">>, <<"media.index">>, <<"media.index.path">>,
                            <<"media.index.missing">>, <<"media.index.link">>]).

%% Exercise a lost acknowledgement and retries after partial installation.
queue_replay(Dir) ->
    File = filename:join(Dir, <<"queue">>),
    ok = z_maintenance:enter(#{mode => read_only}, source),
    ok = z_maintenance:enter(#{mode => read_only}, destination),
    %% An upload can expire during review. Cancellation must recover its bytes.
    [#email_queue{email = Email} = Q] = mnesia:dirty_read(email_queue, <<"retry">>),
    Upload = z_email_server:tempfile(),
    ok = file:write_file(Upload, <<"hello">>),
    Local = Email#email{attachments = [12, #upload{tmpfile = Upload}]},
    mnesia:dirty_write(Q#email_queue{email = Local}),
    ok = z_email_queue_transfer:snapshot(File, source),
    ok = file:delete(Upload),
    check_invalid_queue(File, Q),
    ok = z_email_queue_transfer:check(File, <<"source">>, destination),
    ok = z_email_queue_transfer:resume(File, source),
    assert_mail(source),
    ?assertError(email_id_conflict, z_email_queue_transfer:check(File, <<"another">>, destination)),
    ?assertError(email_id_conflict, z_email_queue_transfer:install(File, destination)),
    assert_mail(source),
    ok = z_email_queue_transfer:retire(File, source),
    ok = z_email_queue_transfer:retire(File, source),
    ok = z_email_queue_transfer:install(File, destination),
    ok = z_email_queue_transfer:install(File, destination),
    assert_mail(destination),
    ok = z_maintenance:leave(manual, destination),
    ok = z_maintenance:leave(manual, source),
    ok = file:delete(File),
    seed_mail().

check_invalid_queue(File, Q) ->
    {ok, <<"ZMAIL1", Size:64, Record:Size/binary, 0:64>> = Original} = file:read_file(File),
    Frame = <<Size:64, Record/binary>>,
    ok = file:write_file(File, [<<"ZMAIL1">>, Frame, Frame, <<0:64>>]),
    ?assertError(email_id_conflict, z_email_queue_transfer:check(File, <<"source">>, destination)),
    Invalid = term_to_binary(Q#email_queue{pickled_context = {pickled_context, undefined, 2, bad}}),
    ok = file:write_file(File, <<"ZMAIL1", (byte_size(Invalid)):64, Invalid/binary, 0:64>>),
    ?assertError(invalid_mail_context, z_email_queue_transfer:check(File, <<"source">>, destination)),
    ok = file:write_file(File, Original).

seed_mail() ->
    lists:foreach(fun({Id, Site, Sent}) ->
        mnesia:dirty_write(#email_queue{id = Id, retry_on = {9999,1,2}, retry = 4,
            created = {1700,2,3}, sent = Sent, last_error = <<"451 try later">>,
            recipient = <<"user@example.invalid">>,
            email = #email{subject = <<"test">>, attachments = [12, #upload{data = <<"hello">>}]},
            pickled_context = {pickled_context, Site, 2, #{user_id => 42}}})
    end, [{<<"retry">>, source, undefined}, {<<"sent">>, source, {1701,1,1}},
          {<<"existing">>, destination, undefined}, {<<"other">>, other, undefined}]).

assert_mail(Owner) ->
    [Q] = mnesia:dirty_read(email_queue, <<"retry">>),
    ?assertMatch(#email_queue{retry_on = {9999,1,2}, retry = 4, created = {1700,2,3},
        sent = undefined, last_error = <<"451 try later">>,
        email = #email{attachments = [12, #upload{data = <<"hello">>}]},
        pickled_context = {pickled_context, Owner, 2, #{user_id := 42}}}, Q),
    lists:foreach(fun({Id, Site}) ->
        [Row] = mnesia:dirty_read(email_queue, Id),
        ?assertEqual(Site, z_context:depickle_site(Row#email_queue.pickled_context))
    end, [{<<"sent">>, source}, {<<"existing">>, destination}, {<<"other">>, other}]),
    ?assertEqual(4, mnesia:table_info(email_queue, size)).

run_copy(Expected) -> run_transfer(copy, Expected).

%% The destination may never receive the session. A claim alone cannot
%% take the source out of service or prepare a snapshot.
lost_claim() ->
    Source = #context{site=source},
    Token = binary:copy(<<"a">>, 64),
    {ok, Server} = backup_transfer_source:start_link(Token, move, Source),
    #{session := Session} = backup_transfer_source:request(<<"claim-move-v4">>, Token, Source),
    ?assertMatch(#{manifest := claimed}, sys:get_state(Server)),
    ?assertEqual(normal, z_maintenance:state(source)),
    ?assertEqual(denied, backup_transfer_source:request(<<"database">>, Session, Source)),
    ok = gen_server:stop(Server).

%% Hold an admitted task open so no snapshot can start. Losing the source
%% session must release just its own hold, even on an untrappable exit.
copy_pause(Exit) ->
    C = #context{site=source},
    Token = z_url:hex_encode_lc(crypto:strong_rand_bytes(32)),
    Ticket = z_maintenance:run(task, fun() -> z_maintenance:delegate(task, C) end, C),
    {ok, Server} = backup_transfer_source:start_link(Token, copy, C),
    unlink(Server),
    Ref = monitor(process, Server),
    ?assertEqual(normal, z_maintenance:state(C)),
    #{session := Session} = backup_transfer_source:request(<<"claim-copy-v2">>, Token, C),
    ?assertEqual(normal, z_maintenance:state(C)),
    #{status := pending} = backup_transfer_source:request(<<"status">>, Session, C),
    #{path := Stage} = sys:get_state(Server),
    ?assertEqual(draining, z_maintenance:state(C)),
    ?assertEqual({error, maintenance}, z_maintenance:run(task, fun() -> error(started) end, C)),
    case Exit of
        expire ->
            ok = z_maintenance:enter(#{mode => read_only}, C),
            #{timer := Timer} = sys:get_state(Server),
            Server ! {timeout, Timer, expire};
        kill -> exit(Server, kill)
    end,
    receive {'DOWN', Ref, process, Server, _} -> ok after 1000 -> error(source_timeout) end,
    ok = z_maintenance:callback(Ticket, true, fun() -> ok end, C),
    case Exit of
        expire ->
            ?assertMatch(#{mode := read_only}, z_maintenance:hold(manual, C)),
            ok = z_maintenance:leave(manual, C);
        kill -> ok
    end,
    await_cleanup(Stage, C, 100).

%% The maintenance and staging directory monitors run independently.
await_cleanup(Stage, C, N) ->
    case {z_maintenance:status(C), file:read_file_info(Stage)} of
        {#{state := normal}, {error, enoent}} -> ok;
        _ when N > 0 -> timer:sleep(10), await_cleanup(Stage, C, N-1);
        Other -> error({cleanup_timeout, Other})
    end.

run_transfer(Mode, Expected) -> run_transfer(Mode, Expected, []).

run_transfer(Mode, Expected, Policy) ->
    {SourceMode, Prefix, WrongClaim, WrongMode} = case Mode of
        copy -> {copy, <<>>, <<"claim-move-v4">>, move};
        _ -> {move, <<"move-">>, <<"claim-copy-v2">>, copy}
    end,
    Source = #context{site=source},
    Token = z_url:hex_encode_lc(crypto:strong_rand_bytes(32)),
    {ok, Server} = backup_transfer_source:start_link(Token, SourceMode, Policy, Source),
    Ref = monitor(process, Server),
    ?assertEqual(denied, backup_transfer_source:request(WrongClaim, Token, Source)),
    ?assertEqual(denied, backup_transfer_source:request(<<"claim-copy-v2">>, <<"bad">>, Source)),
    Responses = atomics:new(1, []),
    meck:expect(z_url_fetch, fetch, fun(<<"https://source.example/backup/transfer/", Action/binary>>, Options) ->
        false = proplists:get_value(autoredirect, Options),
        [{<<"x-zotonic-transfer">>, Key}] = proplists:get_value(headers, Options),
        Req = (z_test_support:request())#{headers => #{<<"x-zotonic-transfer">> => Key}},
        Ctx = z_context:set_q(<<"action">>, Action, Source#context{
            cowreq = Req, cowenv = #{cowmachine_forwarded_proto => <<"https">>}
        }),
        {Reply, _} = controller_backup_transfer:process(<<"GET">>, undefined, undefined, Ctx),
        denied = backup_transfer_source:request(<<"claim-copy-v2">>, Token, Source),
        denied = backup_transfer_source:request(<<"database">>, Token, Source),
        Body = case Reply of
            {file, Path} ->
                case {Mode, Policy} of
                    {copy, []} -> ?assertEqual(read_only, z_maintenance:state(source));
                    {copy, [allow_writes]} -> ?assertEqual(normal, z_maintenance:state(source));
                    _ -> ok
                end,
                {ok, Data} = file:read_file(Path),
                Bytes = case {Expected, Action} of
                    {transfer_failed, <<"media-1">>} -> binary:copy(<<"x">>, byte_size(Data));
                    _ -> Data
                end,
                ok = file:write(proplists:get_value(device, Options), Bytes),
                <<>>;
            Json when Action =:= <<"claim-copy-v2">>; Action =:= <<"claim-move-v4">> ->
                #{<<"session">> := Session} = z_json:decode(Json),
                denied = backup_transfer_source:request(<<"config">>, Session, Source),
                Json;
            Json -> Json
        end,
        %% Lose the first response after the source has made its decision.
        case (Action =:= <<"move-complete">> orelse Action =:= <<"move-cancel">>)
                andalso atomics:add_get(Responses, 1, 1) =:= 1 of
            true -> {error, timeout};
            false -> {ok, {"", [], byte_size(Body), Body}}
        end
    end),
    Link = <<"https://source.example/backup/transfer#", Prefix/binary, Token/binary>>,
    Old = process_flag(trap_exit, true),
    try
        ?assertEqual({error, mode_mismatch},
            backup_transfer:start({pull, Link, WrongMode}, <<"destination-1">>, #context{site=destination})),
        {ok, Pid, Pid} = backup_transfer:start({pull, Link, Mode}, <<"destination-1">>, #context{site=destination}),
        Mon = monitor(process, Pid),
        receive {'DOWN', Mon, process, Pid, Result} -> ?assertEqual(case Expected of cancel -> normal; interrupted_restore -> normal; _ -> Expected end, Result) after 8000 -> error(timeout) end,
        receive {'DOWN', Ref, process, Server, normal} -> ok after 1000 -> error(source_timeout) end,
        %% Download and restore never transfer delivery ownership.
        assert_mail(source),
        case {Mode, Expected} of
            {copy, _} -> ?assertMatch(#{state := normal}, z_maintenance:status(source));
            {_, normal} ->
                ?assertEqual(read_only, z_maintenance:state(source)),
                ?assertEqual(read_only, z_maintenance:state(destination)),
                ?assertEqual(denied, backup_handover:acknowledge(<<"move-complete">>, Token, Source)),
                ?assertEqual({error, handover_failed}, backup_handover:decide(complete, destination)),
                ?assertEqual(offline, z_maintenance:state(destination)),
                ?assertEqual([], mnesia:dirty_read(email_queue, <<"retry">>)),
                ?assertEqual({error, invalid_phase}, backup_handover:decide(cancel, destination)),
                ok = backup_handover:decide(complete, destination),
                ?assertEqual(normal, z_maintenance:state(destination)),
                ?assertEqual(read_only, z_maintenance:state(source)),
                assert_mail(destination),
                ok = backup_handover:recover(source),
                seed_mail();
            _ ->
                %% A damaged download must still allow the operator to cancel.
                case Expected of
                    cancel -> damaged_spool();
                    interrupted_restore ->
                        H = z_maintenance:hold(transfer, destination),
                        ok = z_maintenance:change(transfer, H, H#{phase => <<"restoring">>, mode => offline}, destination),
                        Name = z_utils:name_for_site(backup_transfer, destination),
                        Worker = spawn(fun() -> receive stop -> ok end end),
                        true = register(Name, Worker),
                        ?assertNot(backup_handover:can_cancel(destination)),
                        ?assertEqual({error, invalid_phase}, backup_handover:decide(cancel, destination)),
                        ?assertEqual({error, transfer_in_progress}, backup_handover:recover(destination)),
                        WRef = monitor(process, Worker),
                        Worker ! stop,
                        receive {'DOWN', WRef, process, Worker, normal} -> ok after 1000 -> error(worker_timeout) end;
                    _ -> ok
                end,
                ?assert(backup_handover:can_cancel(destination)),
                %% Simulate a source restart with volatile queue storage.
                mnesia:dirty_delete(email_queue, <<"retry">>),
                ?assertEqual({error, handover_failed}, backup_handover:decide(cancel, destination)),
                ?assertEqual({error, invalid_phase}, backup_handover:decide(complete, destination)),
                assert_mail(source),
                ?assertEqual({error, retry_cancellation}, backup_handover:recover(destination)),
                ok = backup_handover:decide(cancel, destination),
                ?assertEqual(normal, z_maintenance:state(source)),
                ?assertEqual(offline, z_maintenance:state(destination)),
                assert_mail(source),
                ok = backup_handover:recover(destination)
        end,
        receive {'EXIT', Pid, _} -> ok after 0 -> ok end,
        receive {'EXIT', Server, _} -> ok after 0 -> ok end
    after
        process_flag(trap_exit, Old)
    end.

damaged_spool() ->
    Dir = binary_to_list(z_config:get(data_dir)),
    [Spool] = filelib:wildcard(filename:join([Dir, "maintenance", "destination-*.mail"])),
    ok = file:write_file(Spool, <<"damaged">>),
    ?assertEqual({error, handover_failed}, backup_handover:decide(complete, destination)),
    ?assertMatch(#{phase := <<"ready">>}, z_maintenance:hold(transfer, destination)).

admin_transfer_test_() ->
    {timeout, 60, fun() ->
        Context = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
        ok = z_module_manager:activate_await(mod_backup, Context),
        Url = z_dispatcher:url_for(backup_transfer, [{action, <<"claim-copy-v2">>}], Context),
        ?assertMatch({_, _}, binary:match(Url, <<"/backup/transfer/claim">>)),
        %% Render the parent too, so a hidden transfer widget fails the test.
        Vars = [{transfer_sources, [<<"source.example">>]}, {has_remote_media, true},
                {backup_config, #{ok => true}}],
        Ctx = z_context:set_csp_nonce(Context#context{
            cowreq = z_test_support:request(),
            cowenv = #{cowmachine_remote => {127,0,0,1}, cowmachine_forwarded_proto => <<"https">>}
        }),
        Content = z_template:render("admin_backup.tpl", Vars, Ctx),
        {Output, _} = z_render:render_to_iolist(Content, Ctx),
        Html = iolist_to_binary(Output),
        ?assertMatch({_, _}, binary:match(Html, <<"source.example">>)),
        ?assertMatch({_, _}, binary:match(Html, <<"name=\"transfer_mode\"">>)),
        ?assertMatch({_, _}, binary:match(Html, <<"value=\"move_keep_storage\"">>)),
        ?assertMatch({_, _}, binary:match(Html, <<"name=\"transfer_link\"">>)),
        ?assertMatch({_, _}, binary:match(Html, <<"name=\"confirm_site\"">>)),
        %% Only the Move dialog can authorize sharing security files.
        Dialog = fun(Args) ->
            Rendered = z_template:render("_dialog_backup_share.tpl", Args, Ctx),
            {Body, _} = z_render:render_to_iolist(Rendered, Ctx),
            iolist_to_binary(Body)
        end,
        Copy = Dialog([]),
        Move = Dialog([{is_move, true}]),
        ?assertMatch({_, _}, binary:match(Copy, <<"name=\"read_only\" value=\"1\" checked">>)),
        ?assertEqual(nomatch, binary:match(Copy, <<"name=\"tls\"">>)),
        ?assertMatch({_, _}, binary:match(Move, <<"name=\"tls\"">>)),
        ?assertMatch({_, _}, binary:match(Move, <<"id=\"backup-move-share\"">>))
    end}.

%% Use transaction-local fixtures. No writes to the sandbox site's tables.
destination_state_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    ok = z_notifier:observe(backup_post_restore, {?MODULE, check_copy}, Context),
    try
        ?assertEqual({rollback, checked}, z_db:transaction(fun check_destination/1, Context))
    after
        z_notifier:detach(backup_post_restore, Context)
    end.

check_destination(C) ->
    Previous = <<"previous_", (z_ids:id(16))/binary>>,
    Old = [$", Previous, $"],
    z_db:q(["CREATE SCHEMA ", Old], C),
    z_db:q("CREATE TEMP TABLE config (module text, key text, value text, props bytea,
            created timestamp, modified timestamp)", C),
    z_db:q("CREATE TEMP TABLE module (name text primary key, is_active boolean, schema_version int)", C),
    z_db:q("CREATE TEMP TABLE pivot_task_queue (id serial primary key, module text,
            function text, key text, due timestamp, props bytea, error_count int)", C),
    z_db:q("SET LOCAL search_path TO pg_temp", C),
    ?assertNot(backup_restore:has_named_storage(C)),
    z_db:q("insert into config(module,key,value) values ('mod_filestore','locations_secret','{}')", C),
    ?assertNot(backup_restore:has_named_storage(C)),
    z_db:q("update config set value=$1", [z_json:encode(#{locations => #{acceptance => #{}}})], C),
    ?assert(backup_restore:has_named_storage(C)),
    z_db:q("truncate config", C),
    lists:foreach(fun(Table) ->
        z_db:q(["CREATE TABLE ", Old, ".", Table, " AS SELECT * FROM ", Table], C)
    end, ["config", "module", "pivot_task_queue"]),
    z_db:q(["INSERT INTO ", Old, ".config (module,key,value) VALUES ('site','marker','local')"], C),
    z_db:q(["INSERT INTO ", Old, ".module VALUES ('local',true,1),('shared',true,9),('remote',false,2)"], C),
    z_db:q(["INSERT INTO ", Old, ".pivot_task_queue (id,key,error_count) VALUES (42,'local',2)"], C),
    z_db:q("INSERT INTO module VALUES ('shared',false,3),('remote',true,4)", C),
    z_db:q("INSERT INTO pivot_task_queue (key) VALUES ('remote')", C),
    Event = #backup_post_restore{source_environment=production, destination_environment=acceptance},
    ok = backup_restore:prepare_copy(Previous, Event, C),
    ?assertEqual([{<<"local">>,true,undefined}, {<<"remote">>,false,4}, {<<"shared">>,true,3}],
                 z_db:q("SELECT name,is_active,schema_version FROM module ORDER BY name", C)),
    ?assertEqual(43, z_db:q1("INSERT INTO pivot_task_queue (key) VALUES ('next') RETURNING id", C)),
    ?assertEqual(<<"checked">>, z_db:q1("SELECT value FROM config", C)),
    z_db:q("TRUNCATE config", C),
    ?assertEqual({error, post_restore_failed},
                 backup_restore:prepare_copy(Previous, Event#backup_post_restore{source_environment=development}, C)),
    {rollback, checked}.

check_copy(#backup_post_restore{source_environment=production, destination_environment=acceptance}, C) ->
    [{42, <<"local">>, 2}] = z_db:q("SELECT id,key,error_count FROM pivot_task_queue", C),
    1 = z_db:q("UPDATE config SET value='checked' WHERE value='local'", C),
    ok;
check_copy(_, _) ->
    {error, rejected}.

media_references_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    ?assertEqual({rollback, checked}, z_db:transaction(fun check_references/1, C)).

check_references(C) ->
    z_db:q("create temp table medium (filename text, preview_filename text,
                is_deletable_file boolean, is_deletable_preview boolean)", C),
    z_db:q("set local search_path to pg_temp", C),
    z_db:q("insert into medium values ('original','stored',true,true),
                ('alias',null,true,false),('remote',null,true,false)", C),
    ?assertEqual([{<<"alias">>,true},{<<"original">>,true},{<<"remote">>,true},{<<"stored">>,true}],
                 backup_transfer_media:references(C)),
    z_db:q("create temp table filestore (path text, is_deleted boolean, error text, service text, location text)", C),
    z_db:q("insert into filestore values ('archive/remote',false,null,'s3','https://a.example/remote')", C),
    z_db:q("create temp table cafs (hash text primary key, state text default 'ready')", C),
    z_db:q("create temp table cafs_pin (hash text)", C),
    z_db:q("create temp table filename_cafs (filename text,hash text)", C),
    z_db:q("create temp table cafs_derivative (output_hash text references cafs(hash))", C),
    z_db:q("create temp table filestore_queue (path text)", C),
    H = z_crypto:hex_sha2(<<"original">>),
    D = z_crypto:hex_sha2(<<"generated">>),
    <<"archive/", Path/binary>> = m_cafs:path(H),
    z_db:q("insert into cafs(hash) values ($1),($2)", [H,D], C),
    z_db:q("insert into filename_cafs values ('original',$1),('alias',$1)", [H], C),
    z_db:q("insert into cafs_derivative values ($1),($2)", [H,D], C),
    z_db:q("insert into filestore_queue values ($1),($2),('preview/thumb')",
           [m_cafs:path(H),m_cafs:path(D)], C),
    ?assertEqual([{Path,true},{<<"remote">>,{<<"s3">>,<<"https://a.example/remote">>}},{<<"stored">>,true}], backup_transfer_media:references(C)),
    ok = backup_transfer_media:reset_derivatives(C),
    ?assertEqual([{H}], z_db:q("select hash from cafs", C)),
    ?assertEqual([], z_db:q("select * from cafs_derivative", C)),
    ?assertEqual([{m_cafs:path(H)}], z_db:q("select path from filestore_queue", C)),
    {rollback, checked}.
