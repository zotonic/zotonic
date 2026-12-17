%% Regression checks for contextual admin uploads. No site or uploaded files are needed.
%% Run every mock fixture in a peer VM: CI also runs live site/background workers.
-module(fileuploader_drop_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include("../include/fileuploader.hrl").

drop_test_() ->
    z_test_support:isolated({foreach, fun setup/0, fun cleanup/1, [
        fun rejects_multiple_replacements/0,
        fun processes_selection_order/0,
        fun mixed_limits/0,
        fun replacement_options/0,
        fun returns_created_media_id/0
    ]}).

setup() ->
    Modules = [z_fileuploader, z_multipart_parse, z_notifier, z_crypto, z_render, z_mqtt, z_trans, m_media, m_rsc],
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, Modules),
    meck:expect(z_multipart_parse, init_config, fun(_) ->
        #{max_files => 2, max_file_length => 10, max_content_length => 10}
    end),
    meck:expect(z_notifier, first, fun mod_fileuploader:observe_fileuploader_size/2),
    meck:expect(z_fileuploader, status, fun(_, _) -> {ok, #{is_complete => true, size => 5, pid => self()}} end),
    meck:expect(z_crypto, depickle, fun(_, _) -> {media_upload, 1, 0, 1, source, hash, 6, filename} end),
    meck:expect(z_fileuploader, stop, fun(_, _) -> ok end),
    meck:expect(z_fileuploader, take, fun(_, _, _) -> {error, enoent} end),
    meck:expect(m_rsc, rid, fun(Id, _) -> Id end),
    meck:expect(m_media, replace_file, fun(_, Id, _, _, _) -> {ok, Id} end),
    meck:expect(m_media, insert_file, fun(_, _, _, _) -> {ok, 123} end),
    meck:expect(z_render, growl, fun(_, C) -> C end),
    meck:expect(z_render, growl_error, fun(_, C) -> C end),
    meck:expect(z_render, wire, fun(_, C) -> C end),
    meck:expect(z_mqtt, publish, fun(_, _, _) -> ok end),
    meck:expect(z_trans, trans, fun(Text, _) -> Text end),
    Modules.

cleanup(Modules) ->
    lists:foreach(fun meck:unload/1, Modules).

rejects_multiple_replacements() ->
    Result = mod_fileuploader:event(event(#{<<"id">> => 123, <<"is_medium">> => true}, [
        #{<<"upload">> => <<"one">>}, #{<<"upload">> => <<"two">>}
    ]), #context{}),
    ?assertEqual(true, z_context:get(fileuploader_failed, Result)),
    ?assertEqual(0, meck:num_calls(z_fileuploader, take, '_')),
    ?assertEqual(2, meck:num_calls(z_fileuploader, stop, '_')),
    ?assert(meck:called(z_render, wire, [{unmask, [{target, <<"zone">>}]}, '_'])).

replacement_options() ->
    Status = #upload{filename = <<"new.jpg">>, tmpfile = <<"/tmp/new.jpg">>},
    meck:expect(z_fileuploader, take, fun(_, _, _) -> {ok, Status} end),
    lists:foreach(fun({Update, Keep, ExpectedUpdate, ExpectedKeep}) ->
        mod_fileuploader:event(event(#{<<"id">> => 123, <<"is_medium">> => true,
            <<"media_metadata_update">> => Update, <<"media_metadata_keep_text">> => Keep},
            [#{<<"upload">> => <<"one">>}]), #context{}),
        ?assert(meck:called(m_media, replace_file, [<<"/tmp/new.jpg">>, 123, '_',
            [{media_metadata_update, ExpectedUpdate}, {media_metadata_keep_text, ExpectedKeep}], '_']))
    end, [{true, false, true, false}, {false, true, false, true},
          {<<"true">>, <<"false">>, false, true}]).

mixed_limits() ->
    C = #context{},
    Token = #{<<"media_upload_token">> => <<"token">>, <<"upload">> => <<"placeholder">>},
    File = #{<<"upload">> => <<"session">>, <<"size">> => 1},
    Ref = #fileuploader{name = <<"session">>},
    Result = mod_fileuploader:event(event(#{}, [File, Token]), C),
    ?assert(z_context:get(fileuploader_failed, Result)),
    ?assertEqual(0, meck:num_calls(z_fileuploader, take, '_')),
    ?assertEqual({error, too_large}, z_media_upload:validate_args([{a, Ref}, {b, Token}], C)),
    ?assertEqual({error, too_large}, z_media_upload:check_batch([File, File, File], C)),
    ?assertEqual({error, duplicate_upload}, z_media_upload:check_batch([File, File], C)),
    ?assertMatch({ok, [{a, {fileuploader, <<"session">>, {_, 5}}}]}, z_media_upload:validate_args([{a, Ref}], C)),
    ?assertEqual(ok, z_media_upload:check_batch([File, #upload{data = <<"12345">>}], C)),
    meck:expect(z_fileuploader, status, fun(_, _) -> {error, enoent} end),
    ?assertEqual({error, enoent}, z_media_upload:check_batch([Ref], C)).

processes_selection_order() ->
    mod_fileuploader:event(event(#{}, [
        #{<<"name">> => <<"0000000001">>, <<"upload">> => <<"second">>},
        #{<<"name">> => <<"0000000000">>, <<"upload">> => <<"first">>}
    ]), #context{}),
    Names = [Name || {_, {z_fileuploader, take, [Name, {_, 5}, _]}, _} <- meck:history(z_fileuploader)],
    ?assertEqual([<<"first">>, <<"second">>], Names).

event(Data, Files) ->
    #z_msg_v1{data = [{<<"data">>, Data}, {<<"target">>, <<"zone">>}, {<<"fileuploader">>, Files}]}.


validation_test_() ->
    z_test_support:isolated({setup,
        fun() ->
            lists:foreach(fun(M) -> meck:new(M, [no_link]) end, [z_notifier, z_media_identify, z_acl]),
            meck:expect(z_notifier, first, fun(#acl_max_upload_size{}, _) -> 100 end),
            meck:expect(z_media_identify, guess_mime, fun(_) -> <<"text/plain">> end),
            meck:expect(z_acl, is_allowed, fun(insert, #acl_media{}, _) -> false end)
        end,
        fun(_) -> lists:foreach(fun meck:unload/1, [z_notifier, z_media_identify, z_acl]) end,
        fun(_) -> [
            ?_assertEqual({error, file_too_large}, validate(101)),
            ?_assertEqual({error, file_not_allowed}, validate(100)),
            ?_assertEqual({error, missing_fileinfo}, validate(0)),
            ?_test(begin
                meck:expect(z_acl, is_allowed, fun(insert, #acl_media{}, _) -> true end),
                ?assertEqual({ok, true}, validate(100))
            end)
        ] end}).

validate(Size) ->
    m_fileuploader:m_post([<<"validate">>],
        #{payload => #{<<"filename">> => <<"test.txt">>, <<"size">> => Size}}, #context{}).


editor_dependent_default_test_() ->
    z_test_support:isolated({setup,
        fun() -> meck:new(m_config, [no_link]) end,
        fun(_) -> meck:unload(m_config) end,
        fun(_) -> [?_test(begin
            meck:expect(m_config, get_value, fun(mod_admin, rsc_dialog_is_dependent, _) -> Value end),
            ?assertEqual({ok, {Expected, []}}, m_fileuploader:m_get([<<"editor_is_dependent">>], undefined, #context{}))
        end) || {Value, Expected} <- [{undefined,true}, {<<>>,true}, {<<"false">>,false}, {<<"true">>,true}, {false,false}]] end}).


returns_created_media_id() ->
    meck:expect(z_fileuploader, take, fun(_, _, _) ->
        {ok, #upload{filename = <<"test.txt">>, tmpfile = <<"/tmp/test.txt">>}}
    end),
    Result = mod_fileuploader:event(event(#{<<"is_dependent">> => true}, [#{<<"upload">> => <<"upload">>}]), #context{}),
    ?assertEqual(123, z_context:get(fileuploader_media_id, Result)),
    ?assertEqual(false, z_context:get(fileuploader_failed, Result)),
    ?assert(meck:called(m_media, insert_file, [<<"/tmp/test.txt">>,
        #{<<"is_published">> => true, <<"is_dependent">> => true, <<"original_filename">> => <<"test.txt">>}, [], '_'])).

%% Exercise real upload workers: authorization must happen before any status,
%% write or cancellation, even when another client knows the upload name.
upload_ownership_test() ->
    {ok, _} = application:ensure_all_started(gproc),
    Owner = #context{site=upload_security_test, user_id=101},
    Anonymous = z_context:set(session_id, <<"anonymous-owner">>, Owner#context{user_id=undefined}),
    lists:foreach(fun(Context) ->
        Name = z_ids:id(32),
        {ok, Pid} = z_fileuploader:start_link(Name, <<"test.txt">>, 4, Context),
        try
            {ok, #{uploaded_file := File}} = z_fileuploader:status(Name, Context),
            Foreign = [Context#context{site=other_site}, Context#context{user_id=102},
                #context{site=upload_security_test},
                z_context:set(session_id, <<"another-session">>, Anonymous)],
            lists:foreach(fun(Other) ->
                ?assertEqual({error, enoent}, z_fileuploader:status(Name, Other)),
                ?assertEqual({error, enoent}, z_fileuploader:upload(Name, 0, <<"evil">>, Other)),
                ?assertEqual({error, enoent}, m_fileuploader:status(Name, Other)),
                ?assertEqual({error, enoent}, m_fileuploader:m_post([<<"delete">>, Name], undefined, Other))
            end, Foreign),
            ReadOnly = Context#context{acl_is_read_only=true},
            ?assertMatch({ok, _}, z_fileuploader:status(Name, ReadOnly)),
            ?assertEqual({error, eacces}, z_fileuploader:upload(Name, 0, <<"evil">>, ReadOnly)),
            ?assertEqual({error, eacces}, z_fileuploader:stop(Name, ReadOnly)),
            ?assertEqual({error, file_incomplete}, z_fileuploader:take(Name, Context)),
            ?assertMatch({ok, #{received := 0}}, z_fileuploader:status(Name, Context)),
            ?assertMatch({ok, #{is_complete := true}}, z_fileuploader:upload(Name, 0, <<"safe">>, Context)),
            ?assertEqual({ok, <<"safe">>}, file:read_file(File)),
            lists:foreach(fun(Other) ->
                ?assertEqual({error, file_not_found}, mod_fileuploader:observe_validate_query_args(
                    #validate_query_args{}, {ok, [{<<"file">>, #fileuploader{name=Name}}]}, Other))
            end, [ReadOnly | Foreign]),
            ?assertEqual({ok, <<"safe">>}, file:read_file(File)),
            ?assertEqual({error, complete}, z_fileuploader:upload(Name, 0, <<"late">>, Context)),
            ?assertEqual({error, eacces}, z_fileuploader:take(Name, ReadOnly)),
            ?assertEqual({error, stale_upload}, z_fileuploader:take(Name, {self(), 4}, Context)),
            ?assertEqual({error, stale_upload}, z_fileuploader:take(Name, {Pid, 3}, Context)),
            {ok, #upload{tmpfile=Taken}} = z_fileuploader:take(Name, {Pid, 4}, Context),
            ?assertEqual({ok, <<"safe">>}, file:read_file(Taken)),
            ?assertEqual({error, enoent}, z_fileuploader:take(Name, Context)),
            ok = file:delete(Taken),
            ?assertEqual({error, enoent}, z_fileuploader:status(Name, Context))
        after
            case is_process_alive(Pid) of true -> gen_server:stop(Pid); false -> ok end
        end
    end, [Owner, Anonymous]).
