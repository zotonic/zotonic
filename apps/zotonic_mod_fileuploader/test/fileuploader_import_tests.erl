-module(fileuploader_import_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

path_test() ->
    ?assert(m_fileuploader_import:valid_path(<<"Holiday/Beach/photo.jpg">>)),
    ?assert(m_fileuploader_import:valid_path(unicode:characters_to_binary("Vakantie/東京/foto.jpg"))),
    lists:foreach(fun(Path) -> ?assertNot(m_fileuploader_import:valid_path(Path)) end,
        [undefined, [], <<>>, <<"/absolute">>, <<"../escape">>, <<"a/../b">>,
         <<"a//b">>, <<"a/./b">>, <<"a\\b">>, <<"a",0,"b">>, <<255>>, binary:copy(<<"a/">>, 33)]).

unauthorized_import_test() ->
    Data = #{payload => #{<<"import_id">> => <<"1234567890123456">>, <<"relative_path">> => <<"folder">>}},
    ?assertEqual({error, eacces}, m_fileuploader_import:m_post([<<"collection">>], Data, #context{})),
    ?assertEqual({error, eacces}, m_fileuploader_import:m_post([<<"collection">>], Data,
        #context{user_id=1, acl_is_read_only=true})),
    ?assertEqual({error, eacces}, m_fileuploader_import:m_post([<<"link">>], Data, #context{})),
    ?assertEqual({error, badarg}, m_fileuploader_import:m_post([<<"collection">>], #{payload => #{}}, #context{})).

collection_category_test_() ->
    z_test_support:isolated({foreach, fun category_setup/0, fun category_cleanup/1, [
        fun() -> assert_category(#{}, 10) end,
        fun() -> assert_category(#{<<"collection_category">> => <<"course_folder">>}, 11) end,
        fun() -> assert_category(#{<<"collection_category">> => 11}, 11) end,
        fun rejects_non_collection_category/0,
        fun connects_import_to_edited_collection/0,
        fun rejects_non_collection_parent/0,
        fun retries_flat_import_connection/0,
        fun dependent_collection_defaults/0,
        fun dependent_file_defaults/0,
        fun inherits_destination_category/0,
        fun query_destination_uses_collection/0,
        fun resource_names_are_not_assigned/0,
        fun resume_requires_matching_content/0,
        fun sessions_require_ownership/0,
        fun lost_response_reuses_saved_resource/0,
        fun manifest_session_options/0,
        fun rejects_malformed_options/0,
        fun checks_acl_before_digest/0,
        fun authorizes_before_hashing/0,
        fun freezes_content_group/0,
        fun enforces_session_capacity/0
    ]}).

category_setup() ->
    Modules = [z_db, m_category, m_rsc, m_edge, m_media, m_config, z_dispatcher],
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, Modules),
    meck:expect(z_db, transaction, fun(F, C) ->
        try F(C) catch throw:{rollback, Reason} -> {rollback, Reason} end
    end),
    meck:expect(z_db, q, fun(_, _, _) -> 1 end),
    session_fixture(#{}, <<"folder">>),
    meck:new(z_crypto, [no_link, passthrough]),
    meck:expect(z_crypto, hex_sha2_file, fun(_) -> {ok, binary:copy(<<"a">>, 64)} end),

    meck:expect(m_category, name_to_id, fun
        (collection, _) -> {ok, 10};
        (<<"course_folder">>, _) -> {ok, 11};
        (Id, _) when is_integer(Id) -> {ok, Id};
        (_, _) -> {error, {unknown_category, undefined}}
    end),
    meck:expect(m_category, is_a, fun(Id, collection, _) -> Id =:= 10 orelse Id =:= 11 end),
    meck:expect(m_rsc, is_a, fun
        (Id, collection, _) -> Id =:= 200;
        (_, query, _) -> false
    end),
    meck:expect(m_rsc, p, fun(_, category_id, _) -> 10 end),
    meck:expect(m_config, get_boolean, fun(mod_admin, rsc_dialog_is_dependent, _) -> false end),
    meck:expect(m_media, insert_file, fun(_, _, _, _) -> {ok, 101} end),
    meck:expect(m_edge, insert, fun(_, haspart, _, _) -> {ok, 300} end),
    meck:expect(m_rsc, insert, fun(_, _) -> {ok, 100} end),
    meck:expect(z_dispatcher, url_for, fun(_, _, _) -> <<"/admin/media">> end),
    [z_crypto | Modules].

category_cleanup(Modules) -> lists:foreach(fun meck:unload/1, Modules).

category_import(Options) ->
    Data = maps:merge(#{<<"import_id">> => <<"1234567890123456">>,
        <<"relative_path">> => <<"folder">>}, Options),
    session_fixture(Options, maps:get(<<"relative_path">>, Data)),
    m_fileuploader_import:m_post([<<"collection">>], #{payload => Data}, #context{user_id=1}).

assert_category(Options, Expected) ->
    ?assertMatch({ok, #{id := 100}}, category_import(Options)),
    [Props] = [P || {_, {m_rsc, insert, [P, _]}, _} <- meck:history(m_rsc)],
    ?assertEqual(Expected, maps:get(<<"category_id">>, Props)).

rejects_non_collection_category() ->
    %% The transaction wrapper rolls validation errors back before any insert.
    lists:foreach(fun(Category) ->
        ?assertEqual({error, invalid_collection_category},
            category_import(#{<<"collection_category">> => Category}))
    end, [12, <<"unknown">>, #{}]),
    ?assertEqual(0, meck:num_calls(m_rsc, insert, '_')).

connects_import_to_edited_collection() ->
    ?assertMatch({ok, #{id := 100}}, category_import(#{
        <<"nested">> => true, <<"subject_id">> => 200, <<"predicate">> => <<"haspart">>})),
    ?assert(meck:called(m_edge, insert, [200, haspart, 100, '_'])).

rejects_non_collection_parent() ->
    ?assertEqual({error, eacces}, category_import(#{
        <<"nested">> => true, <<"subject_id">> => 201, <<"predicate">> => <<"haspart">>})),
    ?assertEqual(0, meck:num_calls(m_rsc, insert, '_')).

retries_flat_import_connection() ->
    session_fixture(#{<<"subject_id">> => 200, <<"predicate">> => <<"haspart">>}, <<"folder/file.txt">>),
    meck:expect(z_db, q_row, fun(_, _, _) -> {false, 100, binary:copy(<<"a">>, 64), false} end),
    Data = #{<<"import_id">> => <<"1234567890123456">>,
        <<"relative_path">> => <<"folder/file.txt">>, <<"nested">> => false,
        <<"subject_id">> => 200, <<"predicate">> => <<"haspart">>},
    ?assertMatch({ok, _}, m_fileuploader_import:m_post([<<"link">>],
        #{payload => Data}, #context{user_id=1})),
    ?assert(meck:called(m_edge, insert, [200, haspart, 100, '_'])),
    ?assertEqual(0, meck:num_calls(m_rsc, insert, '_')).

dependent_collection_defaults() ->
    lists:foreach(fun(Enabled) ->
        meck:expect(m_config, get_boolean, fun(mod_admin, rsc_dialog_is_dependent, _) -> Enabled end),
        meck:reset(m_rsc),
        ?assertMatch({ok, _}, category_import(#{})),
        ?assertMatch({ok, _}, category_import(#{<<"subject_id">> => 200, <<"predicate">> => <<"haspart">>})),
        %% Nested folders also become dependent when the import starts on Media.
        %% A parent lookup succeeds, while the new child does not exist yet.
        ?assertMatch({ok, _}, category_import(#{<<"nested">> => true, <<"relative_path">> => <<"folder/child">>})),
        Props = [P || {_, {m_rsc, insert, [P, _]}, _} <- meck:history(m_rsc)],
        ?assertEqual([false, Enabled, Enabled], [maps:get(<<"is_dependent">>, P, false) || P <- Props]),
        ok
    end, [false, true]).

dependent_file_defaults() ->
    lists:foreach(fun(Enabled) ->
        meck:expect(m_config, get_boolean, fun(mod_admin, rsc_dialog_is_dependent, _) -> Enabled end),
        meck:reset(m_media),
        Base = #{<<"is_dependent">> => false},
        Into = #{<<"subject_id">> => 200, <<"predicate">> => <<"haspart">>},
        lists:foreach(fun(Data) ->
            session_fixture(Data, <<"folder/file.txt">>),
            ?assertEqual({ok, 101}, m_fileuploader_import:insert_file(<<"fixture.txt">>, Base, Data, #context{user_id=1}))
        end, [#{}, Into, Into#{<<"predicate">> => <<"depiction">>},
            Into#{<<"subject_id">> => 201},
            Into#{<<"import_id">> => <<"1234567890123456">>, <<"relative_path">> => <<"folder/file.txt">>}]),
        Props = [P || {_, {m_media, insert_file, [_, P, _, _]}, _} <- meck:history(m_media)],
        ?assertEqual([false, Enabled, false, false, Enabled], [maps:get(<<"is_dependent">>, P) || P <- Props])
    end, [false, true]).

inherits_destination_category() ->
    meck:expect(m_rsc, p, fun(200, category_id, _) -> 11 end),
    Destination = #{<<"subject_id">> => 200, <<"predicate">> => <<"haspart">>,
        <<"nested">> => true, <<"collection_category">> => collection},
    assert_category(Destination, 11),
    meck:reset(m_rsc),
    assert_category(Destination#{<<"relative_path">> => <<"folder/child">>}, 11).

query_destination_uses_collection() ->
    %% is_a covers both query itself and any query subcategory.
    meck:expect(m_rsc, is_a, fun
        (200, collection, _) -> true;
        (200, query, _) -> true
    end),
    Destination = #{<<"subject_id">> => 200, <<"predicate">> => <<"haspart">>,
        <<"nested">> => true, <<"collection_category">> => <<"course_folder">>},
    assert_category(Destination, 10),
    meck:reset(m_rsc),
    assert_category(Destination#{<<"relative_path">> => <<"folder/child">>}, 10).

%% Persisted options are independent of the per-file request's destination fields.
session_fixture(Options, CurrentPath) ->
    meck:expect(z_db, q1, fun(SQL, [Import | _], _) ->
        case lists:prefix("select options", SQL) of
            true -> z_json:encode(Options);
            false -> Import
        end
    end),
    meck:expect(z_db, q_row, fun(_, [_, _, Path], _) ->
        case Path =:= CurrentPath of
            true -> {filename:extension(Path) =:= <<>>, undefined, undefined, false};
            false -> {true, 200, undefined, true}
        end
    end).

manifest_test() ->
    File = #{<<"path">> => <<"root/file">>, <<"directory">> => false,
        <<"size">> => 20, <<"modified">> => 123},
    Dir = #{<<"path">> => <<"root">>, <<"directory">> => true},
    ?assertEqual(m_fileuploader_import:manifest([File, Dir]), m_fileuploader_import:manifest([Dir, File])),
    ?assertEqual({error, badarg}, m_fileuploader_import:manifest([File, File])),
    ?assertEqual({error, badarg}, m_fileuploader_import:manifest([File#{<<"size">> => -1}])),
    ?assertEqual({error, badarg}, m_fileuploader_import:manifest([Dir#{<<"path">> => <<"../root">>}])),
    ?assertEqual({error, badarg}, m_fileuploader_import:manifest([])).

resource_names_are_not_assigned() ->
    ?assertMatch({ok, _}, category_import(#{})),
    [Props] = [P || {_, {m_rsc, insert, [P, _]}, _} <- meck:history(m_rsc)],
    ?assertNot(maps:is_key(<<"name">>, Props)),
    session_fixture(#{}, <<"root/file.txt">>),
    ?assertEqual({ok, 101}, m_fileuploader_import:insert_file(<<"fixture.txt">>, #{}, import_data(), #context{user_id=1})),
    [FileProps] = [P || {_, {m_media, insert_file, [_, P, _, _]}, _} <- meck:history(m_media)],
    ?assertNot(maps:is_key(<<"name">>, FileProps)),
    ?assert(meck:called(z_db, q, ['_', ['_', '_', 101, binary:copy(<<"a">>, 64)], '_'])).

import_data() -> #{<<"import_id">> => <<"1234567890123456">>, <<"relative_path">> => <<"root/file.txt">>}.

resume_requires_matching_content() ->
    session_fixture(#{}, <<"root/file.txt">>),
    meck:expect(m_rsc, is_a, fun(101, media, _) -> true end),
    Digest = binary:copy(<<"a">>, 64),
    meck:expect(z_db, q_row, fun(_, _, _) -> {false, 101, Digest, true} end),
    Data = (import_data())#{<<"digest">> => Digest},
    ?assertEqual({ok, #{id => 101}}, m_fileuploader_import:m_post([<<"reuse">>], #{payload => Data}, #context{user_id=1})),
    ?assertEqual({error, file_changed}, m_fileuploader_import:m_post([<<"reuse">>],
        #{payload => Data#{<<"digest">> => binary:copy(<<"b">>, 64)}}, #context{user_id=1})),
    ?assertEqual(0, meck:num_calls(m_media, insert_file, '_')).

sessions_require_ownership() ->
    meck:expect(z_db, q1, fun(_, [_, User], _) ->
        ?assertEqual(1, User), undefined
    end),
    Data = (import_data())#{<<"digest">> => binary:copy(<<"a">>, 64)},
    lists:foreach(fun(Operation) ->
        ?assertEqual({error, enoent}, m_fileuploader_import:m_post([Operation],
            #{payload => Data}, #context{user_id=1}))
    end, [<<"link">>, <<"collection">>, <<"reuse">>]),
    ?assertEqual({error, enoent}, m_fileuploader_import:connect(101, Data, #context{user_id=1})),
    ?assertEqual({error, enoent}, m_fileuploader_import:insert_file(<<"fixture.txt">>, #{}, Data, #context{user_id=1})),
    ?assertEqual(0, meck:num_calls(m_edge, insert, '_')),
    ?assertEqual(0, meck:num_calls(m_media, insert_file, '_')).

lost_response_reuses_saved_resource() ->
    session_fixture(#{}, <<"root/file.txt">>),
    meck:expect(z_db, q_row, fun(_, _, _) -> {false, 101, binary:copy(<<"a">>, 64), false} end),
    meck:expect(m_rsc, is_a, fun(101, media, _) -> true end),
    ?assertEqual({ok, 101}, m_fileuploader_import:insert_file(<<"fixture.txt">>, #{}, import_data(), #context{user_id=1})),
    ?assertEqual(0, meck:num_calls(m_media, insert_file, '_')),
    ?assertMatch({ok, _}, m_fileuploader_import:connect(101, import_data(), #context{user_id=1})).

manifest_session_options() ->
    meck:expect(z_db, q, fun(_, [User, Signature], _) ->
        ?assertEqual(1, User), ?assertEqual(64, byte_size(Signature)), []
    end),
    Data = #{<<"entries">> => [#{<<"path">> => <<"folder">>, <<"directory">> => true}], <<"nested">> => true},
    ?assertEqual({ok, []}, m_fileuploader_import:m_post([<<"candidates">>], #{payload => Data}, #context{user_id=1})),
    ?assertEqual({error, eacces}, m_fileuploader_import:m_post([<<"session">>], #{payload => Data}, #context{})).

rejects_malformed_options() ->
    Base = #{<<"entries">> => [#{<<"path">> => <<"folder">>, <<"directory">> => true}]},
    lists:foreach(fun(Options) ->
        ?assertEqual({error, badarg}, m_fileuploader_import:m_post([<<"session">>],
            #{payload => maps:merge(Base, Options)}, #context{user_id=1}))
    end, [#{<<"predicate">> => #{<<"large">> => binary:copy(<<"x">>, 10000)}},
        #{<<"subject_id">> => 2147483648}, #{<<"content_group_id">> => -1},
        #{<<"collection_category">> => binary:copy(<<"x">>, 256)}]),
    ?assertEqual(0, meck:num_calls(z_db, transaction, '_')).

checks_acl_before_digest() ->
    session_fixture(#{}, <<"root/file.txt">>),
    Digest = binary:copy(<<"a">>, 64),
    meck:expect(z_db, q_row, fun(_, _, _) -> {false, 101, Digest, true} end),
    meck:new(z_acl, [passthrough]),
    try
        meck:expect(z_acl, rsc_editable, fun(101, _) -> false end),
        lists:foreach(fun(Hash) ->
            ?assertEqual({error, eacces}, m_fileuploader_import:m_post([<<"reuse">>],
                #{payload => (import_data())#{<<"digest">> => Hash}}, #context{user_id=1}))
        end, [Digest, binary:copy(<<"b">>, 64)]),
        ?assertEqual({error, eacces}, m_fileuploader_import:insert_file(
            <<"fixture.txt">>, #{}, import_data(), #context{user_id=1}))
    after meck:unload(z_acl) end.

authorizes_before_hashing() ->
    ?assertEqual({error, eacces}, m_fileuploader_import:insert_file(
        <<"fixture.txt">>, #{}, import_data(), #context{})),
    meck:expect(z_db, q1, fun(_, _, _) -> undefined end),
    ?assertEqual({error, enoent}, m_fileuploader_import:insert_file(
        <<"fixture.txt">>, #{}, import_data(), #context{user_id=1})),
    ?assertEqual(0, meck:num_calls(z_crypto, hex_sha2_file, '_')).

freezes_content_group() ->
    lists:foreach(fun(Options) ->
        meck:reset(m_media),
        session_fixture(Options, <<"root/file.txt">>),
        ?assertEqual({ok, 101}, m_fileuploader_import:insert_file(<<"fixture.txt">>,
            #{<<"content_group_id">> => 999}, import_data(), #context{user_id=1})),
        [Props] = [P || {_, {m_media, insert_file, [_, P, _, _]}, _} <- meck:history(m_media)],
        ?assertEqual(maps:get(<<"content_group_id">>, Options, undefined),
            maps:get(<<"content_group_id">>, Props, undefined))
    end, [#{}, #{<<"content_group_id">> => 300}]),
    meck:expect(m_rsc, p, fun
        (200, category_id, _) -> 10;
        (200, content_group_id, _) -> 300
    end),
    meck:expect(z_db, q1, fun(_, _, _) -> 0 end),
    meck:expect(z_db, q_row, fun(_, _, _) -> {0, 0} end),
    Data = #{<<"entries">> => [#{<<"path">> => <<"folder">>, <<"directory">> => true}],
        <<"subject_id">> => 200, <<"predicate">> => <<"haspart">>, <<"content_group_id">> => 999},
    ?assertMatch({ok, _}, m_fileuploader_import:m_post([<<"session">>], #{payload => Data}, #context{user_id=1})),
    [Encoded] = [E || {_, {z_db, q, [_, [_, 1, _, E], _]}, _} <- meck:history(z_db)],
    ?assertEqual(300, maps:get(<<"content_group_id">>, z_json:decode(Encoded))).

enforces_session_capacity() ->
    Data = #{<<"entries">> => [#{<<"path">> => <<"folder">>, <<"directory">> => true}]},
    lists:foreach(fun({Sessions, Items, Bytes, Expected}) ->
        meck:reset(z_db),
        meck:expect(z_db, q1, fun(_, [1], _) -> Sessions end),
        meck:expect(z_db, q_row, fun(_, [1], _) -> {Items, Bytes} end),
        Result = m_fileuploader_import:m_post([<<"session">>], #{payload => Data}, #context{user_id=1}),
        case Expected of
            ok -> ?assertMatch({ok, #{import_id := _}}, Result);
            session_limit ->
                ?assertEqual({error, session_limit}, Result),
                ?assertEqual([], [SQL || {_, {z_db, q, [SQL, _, _]}, _} <- meck:history(z_db),
                    lists:prefix("insert into", SQL)])
        end,
        [FirstSQL | _] = [SQL || {_, {z_db, q, [SQL, _, _]}, _} <- meck:history(z_db)],
        ?assert(lists:prefix("select pg_advisory_xact_lock", FirstSQL))
    end, [{0,0,0,ok}, {100,0,0,session_limit}, {0,100000,0,session_limit},
        {0,0,10*1024*1024,session_limit}, {99,99999,10*1024*1024-6,ok}]).

manifest_byte_limit_test() ->
    Path = binary:copy(<<"a">>, 250),
    Entries = [#{<<"path">> => <<(integer_to_binary(N))/binary, "/", Path/binary>>, <<"directory">> => true}
        || N <- lists:seq(1, 5000)],
    ?assertEqual({error, badarg}, m_fileuploader_import:manifest(Entries)).
