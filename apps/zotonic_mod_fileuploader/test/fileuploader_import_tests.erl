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
        fun query_destination_uses_collection/0
    ]}).

category_setup() ->
    Modules = [z_db, m_category, m_rsc, m_edge, m_media, m_config, z_dispatcher],
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, Modules),
    meck:expect(z_db, transaction, fun(F, C) ->
        try F(C) catch throw:{rollback, Reason} -> {rollback, Reason} end
    end),
    meck:expect(z_db, q, fun(_, _, _) -> [] end),
    meck:expect(z_db, q1, fun(_, _, _) -> undefined end),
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
    Modules.

category_cleanup(Modules) -> lists:foreach(fun meck:unload/1, Modules).

category_import(Options) ->
    Data = maps:merge(#{<<"import_id">> => <<"1234567890123456">>,
        <<"relative_path">> => <<"folder">>}, Options),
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
    meck:expect(z_db, q1, fun(_, _, _) -> 100 end),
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
        meck:sequence(z_db, q1, 3, [200, undefined]),
        ?assertMatch({ok, _}, category_import(#{<<"nested">> => true, <<"relative_path">> => <<"folder/child">>})),
        Props = [P || {_, {m_rsc, insert, [P, _]}, _} <- meck:history(m_rsc)],
        ?assertEqual([false, Enabled, Enabled], [maps:get(<<"is_dependent">>, P, false) || P <- Props]),
        meck:expect(z_db, q1, fun(_, _, _) -> undefined end)
    end, [false, true]).

dependent_file_defaults() ->
    lists:foreach(fun(Enabled) ->
        meck:expect(m_config, get_boolean, fun(mod_admin, rsc_dialog_is_dependent, _) -> Enabled end),
        meck:reset(m_media),
        Base = #{<<"is_dependent">> => false},
        Into = #{<<"subject_id">> => 200, <<"predicate">> => <<"haspart">>},
        lists:foreach(fun(Data) ->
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
    meck:sequence(z_db, q1, 3, [200, undefined]),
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
    meck:sequence(z_db, q1, 3, [200, undefined]),
    assert_category(Destination#{<<"relative_path">> => <<"folder/child">>}, 10).
